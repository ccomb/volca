"""HTTP client for the Volca HTTP API, dispatched by OpenAPI operationId.

Design
------
The client fetches the engine's OpenAPI spec once (from
``GET /api/v1/openapi.json``) and builds a dispatch table keyed on
``operationId``. Each public method is a thin typed wrapper that calls
``self._call("operation_id", **python_kwargs)`` and lets the dispatcher
handle path substitution, query-string assembly, and JSON decoding.

This removes ~250 lines of hand-written query-param plumbing and
decouples pyvolca's PyPI release cadence from engine endpoint changes:
when the engine renames a query parameter, pyvolca picks it up on the
next spec fetch with no code change. See ``README.md`` for the
user-facing view.

Kwarg name translation
----------------------
Python wrappers use snake_case kwargs (``process_id``, ``min_quantity``).
The OpenAPI spec carries the original Servant names (``processId``,
``min-quantity``). ``_call`` canonicalizes by trying each kwarg name
against a list of candidate wire names:

  1. The name as-is (``name``, ``limit``)
  2. snake_case → camelCase (``process_id`` → ``processId``)
  3. snake_case → kebab-case (``min_quantity`` → ``min-quantity``)

and picks the first that matches a spec parameter. Unknown kwargs raise
``VolcaError`` so typos are caught at call time.

Substitutions and parameter values
----------------------------------
If a wrapper is called with ``substitutions=[{...}]`` or
``parameters=[ParameterValue(...)]``, ``_call`` upgrades the operation from
GET to POST and sends them in the body. Works transparently for
``get_inventory``, ``get_supply_chain``, and ``get_impacts``: all the
endpoints that have POST-with-substitutions variants in the Servant API.
"""

from __future__ import annotations

import csv
import io
import json
import urllib.parse
import uuid
import warnings
from collections.abc import Mapping
from concurrent.futures import ThreadPoolExecutor
from datetime import date
from enum import Enum
from pathlib import Path
from typing import Any, Iterable, Literal, Sequence, get_args

import requests

from .types import (
    Aggregates,
    ComplianceDeclarations,
    DatabaseTarget,
    FlowListTarget,
    FlowsTarget,
    MethodCollectionTarget,
    UnitDefinition,
    Activity,
    ActivityComparison,
    ActivityDetail,
    ActivityInput,
    AggregateOp,
    AggregateResult,
    AggregateScope,
    BatchScores,
    MonteCarloResult,
    BioExchange,
    CharacterizationResult,
    ClassificationFilter,
    ClassificationSystem,
    CollectionCoverage,
    ConsumerResult,
    ConsumersResponse,
    ContributingActivities,
    Attribution,
    AttributionLike,
    Group,
    GroupCandidates,
    GroupContributions,
    GroupSet,
    ContributingFlows,
    DatabaseComparison,
    DatabaseInfo,
    DatabaseStatus,
    Exchange,
    ExchangeSelector,
    ExplainCFResult,
    FlowFactors,
    FactorMatch,
    ScoringRow,
    Flow,
    FlowDetail,
    FlowMapping,
    InventoryResult,
    LCIABatchResult,
    LCIAResult,
    MappingStatus,
    MatchMode,
    MatchModeLike,
    Method,
    MethodDetail,
    MethodFactor,
    NewMethodFactor,
    Parameter,
    ParameterName,
    FormulaCheck,
    Scenario,
    FormulaLanguage,
    ParameterValue,
    PathResult,
    Product,
    Preset,
    PrimaryProfile,
    ReducedModel,
    SearchCounts,
    ScoreDifference,
    SearchResults,
    SensitivityResult,
    ServerVersion,
    SetAmount,
    SetFormula,
    SetDryMass,
    SetSupplier,
    SetComment,
    SetWetMass,
    ActivityEdit,
    SetPrice,
    SetParameter,
    Substitution,
    SupplyChain,
    TechInput,
    WasteOutput,
    _drop_none,
    parse_exchange_detail,
)
from . import _compat
from .compare_scores import CategoryPair, DatabaseScoreComparison, MethodComparison, join, pair_categories, scale_to_left


class VolcaError(Exception):
    """Error from the Volca API."""

    def __init__(self, message: str, status_code: int | None = None, body: str = ""):
        self.status_code = status_code
        self.body = body
        super().__init__(message)


# The name up to pyvolca 0.16, kept so that a script that catches it still runs.
VoLCAError = VolcaError


class ExportNoteWarning(UserWarning):
    """A note an export says about itself, as the engine's report sorts it.

    ``level`` is ``"refused"`` (a reader that checks the format may refuse the
    whole file), ``"unlinked"`` (flows the reading software will not link,
    kept under their source names) or ``"changed"`` (the file says less or
    differently than the source); a level this client does not know reads as
    ``"changed"``. ``items`` are the first ten things the note concerns, or
    none from a package, whose ``EXPORT-REPORT.json`` names them; ``count`` is
    how many it concerns in all. The message is the sentence, then
    each item on a line of its own.
    """

    def __init__(self, level: str, sentence: str, items: list[str], count: int):
        self.level = level if level in ("refused", "unlinked") else "changed"
        self.sentence = sentence
        self.items = items
        self.count = count
        super().__init__("".join([sentence, *("\n  " + item for item in items)]))

    def __reduce__(self):
        # Rebuilt from its four parts: the message alone does not give them back.
        return (type(self), (self.level, self.sentence, self.items, self.count))


def _warn_export_notes(headers: Any, packaged: bool = False) -> None:
    """Warn once per note of an export's ``X-Volca-Export-Report``, refusals
    first, once for the notes that did not fit, and, when the answer is a
    package and a note names items or some did not fit, once more pointing at
    ``EXPORT-REPORT.json`` inside it; from an
    engine sending no report, or one that does not read, once per line of
    ``X-Volca-Export-Warnings``."""
    try:
        report = json.loads(urllib.parse.unquote(headers.get("X-Volca-Export-Report", "")))
        notes = [ExportNoteWarning(n["level"], n["sentence"], list(n["items"]), int(n["count"])) for n in report["notes"]]
        omitted = int(report["omitted"])
    except (ValueError, KeyError, TypeError):
        for line in urllib.parse.unquote(headers.get("X-Volca-Export-Warnings", "")).split("\n"):
            if line:
                warnings.warn(line, stacklevel=3)
        return
    for note in notes:
        warnings.warn(note, stacklevel=3)
    if omitted > 0:
        warnings.warn(ExportNoteWarning("changed", f"{omitted} more notes did not fit in the answer", [], 0), stacklevel=3)
    if packaged and (any(note.count > 0 for note in notes) or omitted > 0):
        warnings.warn(ExportNoteWarning("changed", REPORT_POINTER, [], 0), stacklevel=3)


REPORT_POINTER = "Read EXPORT-REPORT.json in the zip for every note, with its items."
"""The line closing a package's notes (``reportPointer``): its headers name no item."""


CHAIN_REFUSED_PREFIX = "Refused: the chain of "
"""How the engine's refusal of a chain begins (``chainRefusedPrefix``)."""


class ChainRefused(VolcaError):
    """The engine refused a calculation that sums a process's chain: the chain
    reaches inputs that only a database not loaded would supply, and a score
    would count them as zero (wire revision 124). The message names the main
    ones; the supply chain of the process names them all. Loading the database
    that supplies them lifts the refusal.

    The chain may instead run a process the allocation gate refused, such as a
    block of several products kept whole: the message names it and why. A
    database read under an allocation key that divides it lifts the refusal.
    """


# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------


def _snake_to_camel(s: str) -> str:
    """``process_id`` → ``processId``."""
    head, *tail = s.split("_")
    return head + "".join(p.capitalize() for p in tail)


def _snake_to_kebab(s: str) -> str:
    """``min_quantity`` → ``min-quantity``."""
    return s.replace("_", "-")


def _is_uuid(s: str) -> bool:
    """Whether ``s`` is a UUID written the way the engine's URLs accept it.

    Canonical dashed form only: Python also reads ``{...}``, ``urn:uuid:...``
    and the undashed 32 characters, which the engine's parser refuses, and
    letting those through would send the caller a 400 from the far end
    instead of a message naming what is wrong.
    """
    try:
        return str(uuid.UUID(s)) == s.casefold()
    except (ValueError, AttributeError, TypeError):
        return False


def _candidate_wire_names(py_name: str) -> list[str]:
    """Wire names to try for a Python kwarg, in priority order.

    The same Python name may map to different wire forms depending on
    whether the spec places it in ``path`` (Servant uses camelCase) or in
    ``query`` (Servant sometimes uses snake_case, sometimes kebab-case,
    sometimes camelCase: the aggregate endpoint is snake_case, for
    example). Return every plausible form; the caller matches against
    the spec's parameter list.
    """
    seen = []
    for cand in (py_name, _snake_to_camel(py_name), _snake_to_kebab(py_name)):
        if cand not in seen:
            seen.append(cand)
    return seen


_EXPORT_FORMATS = frozenset(
    {"simapro", "ecospold1", "ecospold2", "ilcd", "brightway", "openlca"}
)
"""Target keywords accepted by ``POST /api/v1/db/{dbName}/export``.

Mirrors the engine's ``parseExportFormat`` (case-folded). Validated
client-side so a typo fails before the round-trip with the same message
shape the engine would have returned."""


_METHOD_EXPORT_FORMATS = frozenset({"simapro", "csv", "openlca", "ilcd"})
"""Target keywords accepted by ``POST /api/v1/method-collections/{name}/export``.

Mirrors the engine's ``parseMethodExportFormat``: a space of its own,
smaller than the database export formats."""


RefDataKind = Literal["flow-synonyms", "compartment-mappings", "units"]
"""Reference-data families sharing the same ``/api/v1/{kind}`` URL scheme.

Each family exposes list / load / unload / delete / upload at the same
paths, so the client's reference-data methods take the ``kind`` as an
argument instead of cloning five methods per family. The Literal lets
pyright reject a typo at check time; ``_ref_kind`` still validates at
runtime for untyped callers."""

_REF_DATA_KINDS = frozenset(get_args(RefDataKind))


def _ref_kind(kind: str) -> str:
    """Validate a reference-data ``kind``, or raise before any request."""
    if kind not in _REF_DATA_KINDS:
        raise VolcaError(
            f"unknown reference data kind: {kind!r} "
            f"(expected {'|'.join(sorted(_REF_DATA_KINDS))})"
        )
    return kind


_FORMATTED_SCALARS = (str, int, float)


def _format_query_value(value: Any) -> Any:
    """Convert a Python value to a query-string-ready form.

    Booleans become ``"true"``/``"false"``. Lists remain lists (requests
    encodes repeated keys for list values). :class:`enum.Enum` members are
    serialised via their ``.value`` so StrEnums round-trip cleanly.
    Everything else is stringified.
    """
    if value is None:
        return None
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, Enum):
        return _format_query_value(value.value)
    if isinstance(value, _FORMATTED_SCALARS):
        return str(value)
    if isinstance(value, list):
        return [_format_query_value(v) for v in value]
    return str(value)


def _mode_word(exact: bool) -> str:
    return "exact" if exact else "contains"


def _coerce_class_filter(c: dict | tuple) -> dict:
    """Normalize one classification filter to the wire ``DeleteClassFilter``.

    Accepts a ``{"system", "value", "mode"?}`` dict or a
    ``(system, value, mode?)`` tuple, ``mode`` being one of ``contains``,
    ``exact``, ``starts-with``, ``not-contains``, ``not-exact`` or
    ``not-starts-with`` (the engine refuses any other word). The earlier ``exact`` flag is still read, as a bool in a dict or in
    the tuple's third place, and means ``exact`` or ``contains``; an entry that
    gives both it and a mode is ambiguous and refused. With neither, the mode
    is ``contains``. The wire always carries the mode, never the flag.
    Raises VolcaError on a malformed entry rather than silently dropping fields.
    """
    if isinstance(c, dict):
        missing = {"system", "value"} - set(c)
        if missing:
            raise VolcaError(
                f"Classification filter missing keys: {sorted(missing)}. "
                "Expected {'system', 'value', 'mode'?}."
            )
        if "mode" in c and "exact" in c:
            raise VolcaError(
                "Classification filter gives both mode and exact: say it with "
                "mode or exact, not both."
            )
        mode = c["mode"] if "mode" in c else _mode_word(bool(c.get("exact", False)))
        return {"system": c["system"], "value": c["value"], "mode": mode}
    if isinstance(c, (tuple, list)):
        if len(c) not in (2, 3):
            raise VolcaError(
                f"Classification filter tuple must be (system, value[, mode]); "
                f"got {len(c)} items."
            )
        system, value = c[0], c[1]
        third = c[2] if len(c) == 3 else False
        mode = _mode_word(third) if isinstance(third, bool) else third
        return {"system": system, "value": value, "mode": mode}
    raise VolcaError(
        f"Classification filter must be a dict or tuple, got {type(c).__name__}."
    )


def _resolve_page_args(
    page: int | None,
    page_size: int | None,
    limit: int | None,
    offset: int | None,
) -> tuple[int | None, int]:
    """Reconcile the page/page_size convenience kwargs with wire-level limit/offset.

    Returns ``(wire_limit, wire_offset)``. ``wire_limit`` may be None, which
    leaves it off the request entirely so the engine applies its own
    default page size (matching what the web UI gets).

    Raises VolcaError if the kwargs combination cannot map to a single
    unambiguous ``(offset, limit)``. The page-style and wire-style families
    cannot mix, and ``page=N`` without ``page_size`` is rejected: we refuse
    to fabricate a page size, since assuming one would silently misalign
    the offset whenever the engine's default differs.
    """
    page_style = page is not None or page_size is not None
    wire_style = offset is not None  # bare `limit=N` is just a cap, not pagination
    if page_style and wire_style:
        raise VolcaError(
            "Mix of page-style (page=, page_size=) and wire-style (offset=) "
            "pagination kwargs. Use one or the other."
        )
    if page is not None and page_size is None:
        raise VolcaError(
            "page=N requires an explicit page_size=M: offset cannot be derived "
            "from page alone without committing to a page size."
        )
    if page is not None and page < 1:
        raise VolcaError(f"page must be >= 1, got {page}")
    if page_size is not None and page_size < 1:
        raise VolcaError(f"page_size must be >= 1, got {page_size}")
    if page_style:
        # page_size alone (no page=) means "page 1 with this size".
        return page_size, ((page or 1) - 1) * (page_size or 0)
    return limit, offset or 0


SubstitutionLike = Substitution | dict
"""A :class:`Substitution` or a legacy ``{"from", "to", "consumer"}`` dict.

``consumer`` is optional: omit it for a global swap. The dict form is
accepted for backwards-compat one-liner ergonomics; the typed form is
preferred (catches typos at construction time)."""


def _substitution_body(
    substitutions: list[SubstitutionLike] | None,
    parameters: list[ParameterValue] | None = None,
) -> dict:
    """Build the request body for substitution endpoints.

    Accepts :class:`Substitution` instances or the legacy dict form with
    ``from`` / ``to`` keys and an optional ``consumer`` key (omit it for a
    global swap), and the parameter values the database is read at.
    """

    def coerce(s: SubstitutionLike) -> dict:
        if isinstance(s, Substitution):
            return s.to_wire()
        # dict form: validate the required keys here so typos like
        # ``"comsumer"`` fail with a clear error rather than at the engine.
        missing = {"from", "to"} - set(s)
        if missing:
            raise VolcaError(
                f"Substitution dict missing keys: {sorted(missing)}. "
                "Use a Substitution(from_pid=, to_pid=, consumer=) instead."
            )
        body = {"from": s["from"], "to": s["to"]}
        if "consumer" in s:
            body["consumer"] = s["consumer"]
        return body

    body: dict = {"substitutions": [coerce(s) for s in substitutions or []]}
    if parameters:
        body["parameters"] = [p.to_wire() for p in parameters]
    return body


# ---------------------------------------------------------------------------
# Spec loader
# ---------------------------------------------------------------------------


class _Operation:
    """Dispatch entry for a single operationId.

    Immutable after the spec is parsed. Built by ``_parse_spec``.
    """

    __slots__ = ("operation_id", "method", "path_template", "path_params", "query_params")

    def __init__(
        self,
        operation_id: str,
        method: str,
        path_template: str,
        path_params: list[str],
        query_params: list[str],
    ):
        self.operation_id = operation_id
        self.method = method
        self.path_template = path_template
        self.path_params = path_params
        self.query_params = query_params

    @property
    def wire_names(self) -> set[str]:
        return set(self.path_params) | set(self.query_params)


def _parse_spec(spec: dict) -> dict[str, _Operation]:
    """Walk an OpenAPI spec and index operations by ``operationId``.

    Only operations that carry an explicit ``operationId`` are indexed;
    infrastructure endpoints like ``/auth`` and ``/version`` (which have
    no matching entry in ``API.Resources``) are skipped.
    """
    ops: dict[str, _Operation] = {}
    for path, item in spec.get("paths", {}).items():
        for method, op in item.items():
            if not isinstance(op, dict):
                continue
            operation_id = op.get("operationId")
            if not operation_id:
                continue
            path_params: list[str] = []
            query_params: list[str] = []
            for param in op.get("parameters", []):
                loc = param.get("in")
                name = param.get("name")
                if loc == "path":
                    path_params.append(name)
                elif loc == "query":
                    query_params.append(name)
            ops[operation_id] = _Operation(
                operation_id=operation_id,
                method=method.upper(),
                path_template=path,
                path_params=path_params,
                query_params=query_params,
            )
    return ops


def _groups_body(groups: list[Group], attribution: AttributionLike | None) -> dict:
    """The groups and reading every group route takes; left out, the reading is the engine's default."""
    body: dict = {"groups": [g.to_wire() for g in groups]}
    if attribution is not None:
        body["attribution"] = Attribution(attribution).value
    return body


def _part_body(groups: list[Group], attribution: AttributionLike | None, group: str | None, limit: int | None) -> dict:
    """The body asking for one group's part, or the rest's when ``group`` is left out."""
    body = _groups_body(groups, attribution)
    if group is not None:
        body["group"] = group
    if limit is not None:
        body["limit"] = limit
    return body


# ---------------------------------------------------------------------------
# Public client
# ---------------------------------------------------------------------------


class Client:
    """HTTP client for the Volca HTTP API.

    Usage::

        c = Client(db="agribalyse-3.2", password="1234")
        plants = c.search_activities(name="at plant")
        chain = c.get_supply_chain(plants[0].process_id, name="at farm")

    Substitutions can be passed to ``get_supply_chain``, ``get_inventory``,
    and ``get_impacts`` to compute results with a different upstream
    supplier, fast::

        subs = [{"from": old_pid, "to": new_pid, "consumer": consumer_pid}]
        result = c.get_impacts(pid, method_id=mid, substitutions=subs)
    """

    def __init__(
        self,
        base_url: str = "http://localhost:8080",
        db: str = "",
        password: str = "",
    ):
        """Build a client targeting one Volca server and one default database.

        Args:
            base_url: Server URL (no trailing slash needed).
            db: Default database name. Used by every operation that takes a
                ``dbName`` path capture; pass ``db_name=`` per call to override.
            password: Bearer token sent in the Authorization header on every
                request. The Server class reads this from ``server.password``
                in the engine TOML.
        """
        self.base_url = base_url.rstrip("/")
        self.db = db
        self._session = requests.Session()
        # JSON where a route offers it; a route serving only a file still answers.
        self._session.headers["Accept"] = "application/json, */*;q=0.5"
        if password:
            self._session.headers["Authorization"] = f"Bearer {password}"
        # Lazily fetched on first _call() invocation.
        self._operations: dict[str, _Operation] | None = None
        # One-shot wire-compatibility gate (see _ensure_compatible). The
        # engine's advertised wire revision is cached alongside so per-feature
        # gates (_require_wire) don't refetch it.
        self._checked = False
        self._server_wire: int | None = None
        # Loaded methods, fetched on the first call that has to resolve a
        # method or a collection (see _resolve_method), emptied whenever a
        # collection is loaded or unloaded. Emptied and refilled in place,
        # never rebound: methods belong to the engine, not to a database, so
        # the clones use() hands out share this one list and one invalidation.
        self._methods_cache: list[Method] = []

    # -- Spec / dispatch plumbing --

    def _load_operations(self) -> dict[str, _Operation]:
        """Fetch the OpenAPI spec and build the dispatch table (cached)."""
        if self._operations is None:
            self._ensure_compatible()
            spec = self._json(self._session.get(f"{self.base_url}/api/v1/openapi.json"))
            self._operations = _parse_spec(spec)
        return self._operations

    def _ensure_compatible(self) -> None:
        """One-shot wire-compatibility gate, run before the first real call.

        Placed inside the spec-fetch branch so it fires once per client, right
        before we first depend on the engine's wire. A client handed a
        preloaded operation table (the offline fixtures) never reaches it
        through dispatch; only a wire-gated capability (:meth:`_require_wire`)
        forces the check, since it must ask the live engine.
        ``get_version`` is a direct GET, so this does not recurse.
        """
        if self._checked:
            return
        sv = self.get_version()
        _compat.check(sv)
        self._server_wire = sv.wire_version
        self._checked = True

    def _require_wire(self, minimum: int, feature: str, engine_hint: str) -> None:
        """Refuse ``feature`` unless the engine's wire revision is >= ``minimum``.

        For capabilities where an older engine would not merely lack the
        feature but silently misread the request (it drops the unknown wire
        key), the request must never be sent at all. ``engine_hint`` is the
        first engine release advertising ``minimum``, shown in the error.
        """
        self._ensure_compatible()
        wire = self._server_wire
        if wire is None or wire < minimum:
            spoken = "pre-1" if wire is None else str(wire)
            raise VolcaError(
                f"{feature} needs engine wire revision >= {minimum}; this "
                f"engine speaks wire {spoken}. Upgrade the engine to "
                f">= v{engine_hint}."
            )

    def refresh_stubs(self) -> None:
        """Fetch the OpenAPI spec from the server and refresh the dispatch table.

        Also regenerates the `.pyi` type stubs in the installed pyvolca
        package directory so IDE autocomplete reflects the current engine.
        Useful when the engine is upgraded without reinstalling pyvolca.

        This is the explicit "the engine was upgraded" path, the likeliest
        place to meet a wire *change*, so it forgets the cached wire and
        re-runs the gate against the live engine before fetching a spec
        pyvolca can't decode. Without the reset, a client that first met an
        older engine would keep refusing wire-gated capabilities after an
        in-place upgrade.
        """
        self._checked = False
        self._server_wire = None
        self._ensure_compatible()
        spec = self._json(self._session.get(f"{self.base_url}/api/v1/openapi.json"))
        self._operations = _parse_spec(spec)
        from . import _stub_gen
        _stub_gen.write_stubs_for_spec(spec)

    # -- Method resolution --
    #
    # Every LCIA URL carries a collection *and* a method: the engine keys its
    # CF caches by collection, since one UUID can live in several. Callers
    # rarely know or care which collection carries "Water use", so these two
    # helpers answer it from the engine instead of making the caller guess.

    def _loaded_methods(self, refresh: bool = False) -> list[Method]:
        """Every method the engine has loaded, cached on the client.

        Empty means "not looked yet", so an engine that answered nothing once
        is asked again rather than refusing every later call for the life of
        the client.
        """
        # ponytail: no lock, so a thread fan-out warming a cold cache repeats
        # the request rather than waiting; add one if the extra GETs ever show.
        if refresh or not self._methods_cache:
            self._methods_cache[:] = self.list_methods()
        return self._methods_cache

    def _resolve_method(
        self, method_id: str, collection: str | None
    ) -> tuple[str, str]:
        """Map a method UUID *or name* to the ``(collection, uuid)`` a URL needs.

        A UUID with an explicit collection is passed straight through: no
        lookup, no round-trip. Anything else is matched against the engine's
        loaded methods, which is what lets ``get_impacts(pid, "Water use")``
        work without the caller knowing the collection. An unknown or
        ambiguous name is an error naming the candidates, never a guess.
        """
        if not isinstance(method_id, str):
            raise VolcaError(
                "method_id must be a method UUID or a method name, got "
                f"{type(method_id).__name__}."
            )
        if collection is not None and _is_uuid(method_id):
            return collection, method_id

        needle = method_id.strip().casefold()

        def match(methods: list[Method]) -> list[Method]:
            return [
                m
                for m in methods
                # The engine writes UUIDs in lower case and reads them in
                # either, so an id is compared the way a name is.
                if (m.id.casefold() == needle or m.name.casefold() == needle)
                and (collection is None or m.collection == collection)
            ]

        warm = bool(self._methods_cache)
        hits = match(self._loaded_methods())
        if not hits and warm:
            # A collection may have been loaded since we last looked.
            hits = match(self._loaded_methods(refresh=True))
        if not hits:
            where = "" if collection is None else f" in collection {collection!r}"
            raise VolcaError(
                f"No loaded method named or identified by {method_id!r}{where}. "
                "See list_methods()."
            )
        if len({(m.collection, m.id) for m in hits}) > 1:
            candidates = ", ".join(sorted(f"{m.collection}/{m.id}" for m in hits))
            raise VolcaError(
                f"{method_id!r} matches several loaded methods ({candidates}). "
                "Pass collection= to choose one."
            )
        return hits[0].collection, hits[0].id

    def _method_uuid(self, feature: str, method_id: str, collection: str | None) -> str:
        """The UUID of a method given by UUID or name, for the method routes.

        A UUID goes straight to the URL: these routes look a method up across
        every loaded collection themselves, and refuse one several collections
        carry, so resolving here would only add a round-trip and turn the
        engine's own answer into a client-side refusal. An engine before wire
        29 ignores the ``collection`` parameter and answers from whichever
        collection loaded first, so naming one there is refused before any
        request.
        """
        if collection is not None:
            self._require_wire(29, f"{feature}(collection=...)", engine_hint="0.15.0")
        if _is_uuid(method_id):
            return method_id
        return self._resolve_method(method_id, collection)[1]

    def _resolve_collection(self, collection: str | None) -> str:
        """The collection a whole-collection call runs against.

        With a single collection loaded there is nothing to choose; with
        several, the choice is the caller's, and refusing names them rather
        than picking one.
        """
        if collection is not None:
            return collection
        names = sorted({m.collection for m in self._loaded_methods()})
        if len(names) == 1:
            return names[0]
        if not names:
            raise VolcaError(
                "No loaded collection carries a method. See "
                "list_method_collections() and load_method_collection()."
            )
        raise VolcaError(
            f"Several method collections are loaded ({', '.join(names)}); "
            "pass collection= to choose one."
        )

    def _call(
        self,
        operation_id: str,
        *,
        substitutions: list[SubstitutionLike] | None = None,
        parameters: list[ParameterValue] | None = None,
        body: dict | None = None,
        **kwargs: Any,
    ) -> Any:
        """Dispatch an OpenAPI operation by ``operationId``.

        Path captures and query parameters come from the spec. Python
        kwarg names are canonicalized against the spec's parameter list
        (see :func:`_candidate_wire_names`). ``db_name`` defaults to the
        instance's ``self.db`` when the operation expects ``dbName`` and
        it wasn't explicitly passed.

        ``body`` is the JSON request body for operations the spec declares
        as POST (e.g. ``compute_sensitivity``, ``score_activities``). If
        ``substitutions`` or ``parameters`` is given instead, the operation
        is upgraded from GET to POST with a ``SubstitutionRequest`` body;
        the two are mutually exclusive and ``substitutions`` wins.
        """
        if parameters:
            # An older engine reads the body without the values and answers at the defaults.
            self._require_wire(66, f"{operation_id}(parameters=...)", engine_hint="0.16.0")
        ops = self._load_operations()
        op = ops.get(operation_id)
        if op is None:
            raise VolcaError(
                f"Unknown operationId {operation_id!r} (not in OpenAPI spec). "
                f"Is the engine outdated, or does this operation only exist in MCP?"
            )

        # Auto-inject db_name from instance state if the op needs it and
        # the caller didn't pass it explicitly.
        if "dbName" in op.path_params and "db_name" not in kwargs and "dbName" not in kwargs:
            if not self.db:
                raise VolcaError(
                    f"Operation {operation_id!r} requires a database but "
                    f"Client(db=...) is empty. Pass db_name= explicitly or "
                    f"construct the client with db=...."
                )
            kwargs["db_name"] = self.db

        # Drop None-valued kwargs: they shouldn't become query string entries.
        kwargs = {k: v for k, v in kwargs.items() if v is not None}

        # Split kwargs into path captures vs. query params, canonicalizing names.
        path_values: dict[str, Any] = {}
        query_values: list[tuple[str, Any]] = []
        unknown: list[str] = []

        for py_name, value in kwargs.items():
            wire_name = _resolve_wire_name(py_name, op)
            if wire_name is None:
                unknown.append(py_name)
                continue
            if wire_name in op.path_params:
                path_values[wire_name] = value
            else:
                # Query param: list values emit repeated keys.
                formatted = _format_query_value(value)
                if isinstance(formatted, list):
                    for item in formatted:
                        query_values.append((wire_name, item))
                else:
                    query_values.append((wire_name, formatted))

        if unknown:
            raise VolcaError(
                f"Operation {operation_id!r} got unknown kwargs: {sorted(unknown)}. "
                f"Accepted parameters: path={sorted(op.path_params)}, "
                f"query={sorted(op.query_params)}."
            )

        # Verify all required path captures were supplied. Anything missing
        # is a bug in the calling wrapper, but surface it clearly.
        missing_path = [p for p in op.path_params if p not in path_values]
        if missing_path:
            raise VolcaError(
                f"Operation {operation_id!r} missing required path captures: "
                f"{missing_path}"
            )

        # Substitute path captures. The spec uses `{name}` placeholders.
        url_path = op.path_template
        for name, value in path_values.items():
            url_path = url_path.replace("{" + name + "}", urllib.parse.quote(str(value), safe=""))
        url = self.base_url + url_path

        # Upgrade to POST when substitutions are supplied; otherwise an
        # explicit body (spec-declared POST operations) is sent as-is.
        method = op.method
        if substitutions or parameters:
            method = "POST"
            body = _substitution_body(substitutions, parameters)
        elif body is not None and method not in ("POST", "PUT"):
            raise VolcaError(
                f"operation {operation_id!r} is {method} and takes no JSON body"
            )

        # Send.
        if method == "GET":
            r = self._session.get(url, params=query_values)
        elif method == "POST":
            r = self._session.post(url, params=query_values, json=body or {})
        elif method == "DELETE":
            r = self._session.delete(url, params=query_values)
        elif method == "PUT":
            r = self._session.put(url, params=query_values, json=body or {})
        else:
            raise VolcaError(f"Unsupported HTTP method {method!r} for {operation_id!r}")

        return self._json(r)

    # -- Response parsing --

    @staticmethod
    def _json(r: requests.Response):
        """Parse JSON response, raising a clear error on failure."""
        try:
            r.raise_for_status()
        except requests.HTTPError:
            if r.status_code == 422 and r.text.startswith(CHAIN_REFUSED_PREFIX):
                raise ChainRefused(r.text, status_code=r.status_code, body=r.text) from None
            # The engine's refusals are plain sentences that name every fault; only a proxy's page is cut.
            body = r.text[:200] if r.text.lstrip().startswith("<") else r.text
            raise VolcaError(
                f"{r.status_code} {r.reason} for {r.request.method} {r.url}: {body}",
                status_code=r.status_code,
                body=r.text,
            ) from None
        if not r.content:
            raise VolcaError(
                f"Empty response for {r.request.method} {r.url} (status {r.status_code})",
                status_code=r.status_code,
                body="",
            )
        try:
            return r.json()
        except requests.exceptions.JSONDecodeError:
            hint = ""
            if "<!DOCTYPE" in r.text[:50] or "<html" in r.text[:50]:
                if r.history:
                    hint = (
                        f" (redirected from {r.history[0].url}; "
                        "auth headers are dropped on redirect, try using https://)"
                    )
                else:
                    hint = " (got HTML: is the URL correct?)"
            raise VolcaError(
                f"Non-JSON response for {r.request.method} {r.url} "
                f"(status {r.status_code}){hint}",
                status_code=r.status_code,
                body=r.text,
            ) from None

    # -- Session state --

    def use(self, db_name: str) -> "Client":
        """Return a new client targeting a different database.

        Shares the underlying HTTP session, dispatch table, and any other
        Client-level state with the original; only ``db`` is overridden.
        New fields added to :meth:`Client.__init__` propagate automatically
        (no manual mirror to keep in sync).
        """
        c = object.__new__(Client)
        c.__dict__ = self.__dict__.copy()
        c.db = db_name
        return c

    def get_version(self) -> ServerVersion:
        """Return server build metadata: version, git hash/tag, build target.

        Uses a direct HTTP call: ``/api/v1/version`` has no operationId
        since it predates the Resources ADT.
        """
        return ServerVersion.from_json(
            self._json(self._session.get(f"{self.base_url}/api/v1/version"))
        )

    # ------------------------------------------------------------------
    # Typed wrappers
    # ------------------------------------------------------------------
    #
    # Each wrapper is a 2–3 line thunk around self._call. The dispatcher
    # handles URL assembly and query encoding. Wrappers exist only to
    # provide:
    #
    #   - Python-idiomatic kwargs (snake_case) with type hints
    #   - Dataclass return types
    #   - IDE autocomplete for the common operations
    #
    # Operations without a hand-written wrapper are still reachable via
    # ``client.call(operation_id, **kw)``, see the ``call`` method below.

    def call(self, operation_id: str, **kwargs: Any) -> Any:
        """Escape hatch: call any OpenAPI operation by operationId.

        Returns the raw JSON (no dataclass wrapping). Use this for
        operations that don't have an ergonomic wrapper yet, or for new
        endpoints added after the installed pyvolca was released.
        """
        return self._call(operation_id, **kwargs)

    # -- Database management --

    def list_databases(self) -> list[DatabaseInfo]:
        """List every database declared in the engine config.

        The typed entries carry ``depends_on``, so callers can derive
        cross-DB dependency sets from declared topology rather than
        hardcoding allowlists.
        """
        raw = self._call("list_databases")["databases"]
        return [DatabaseInfo.from_json(d) for d in raw]

    def load_database(self, db_name: str) -> dict:
        """Load a database into memory so it answers queries.

        Declared dependencies are loaded first; has no effect if the
        database is already loaded.
        """
        return self._require_success(
            self._call("load_database", db_name=db_name), "load_database"
        )

    def unload_database(self, db_name: str) -> dict:
        """Unload a database from memory to free RAM. The disk copy is kept.

        Refused if another loaded database still depends on it.
        """
        return self._require_success(
            self._call("unload_database", db_name=db_name), "unload_database"
        )

    def terms_to_accept(self, db_name: str | None = None) -> list[dict]:
        """The terms of use to accept before reading a database.

        Its own, and those of every database it depends on, when their
        publisher asks its readers to accept them: until then, the engine
        answers 403 to every request reading it. Each entry is
        ``{"database", "text", "fingerprint", "usage"}``, once per text.
        ``usage`` is what the terms let the publisher see of the computations:
        ``None`` when nothing is counted, ``"anonymous"`` for counts alone,
        ``"organizations"`` for the counts with each reader's organization and
        email domain. Empty when nothing is asked, and against an engine older
        than wire revision 78.
        """
        root = self._db(db_name)
        databases = {d.name: d for d in self.list_databases()}
        if root not in databases:
            raise VolcaError(f"Database not found: {root}")
        pending, seen, terms = [root], set(), {}
        while pending:
            name = pending.pop(0)
            if name in seen or name not in databases:
                continue
            seen.add(name)
            licence = databases[name].licence or {}
            fingerprint = licence.get("acceptance")
            if fingerprint and fingerprint not in terms:
                terms[fingerprint] = {"database": name, "text": licence["text"], "fingerprint": fingerprint, "usage": licence.get("usage")}
            pending.extend(databases[name].depends_on)
        return list(terms.values())

    def accept_terms(self, db_name: str | None = None) -> list[dict]:
        """Accept, for this client, the terms :meth:`terms_to_accept` returns.

        Call it only once the person running the code has read those terms
        and agreed to them: accepting binds them, not the client. The
        acceptance lasts as long as the client. Returns the terms accepted::

            for t in c.terms_to_accept():
                print(t["text"])
                if t["usage"]:
                    print("Computations are counted for the publisher:", t["usage"])
            if input("Do you accept these terms? [y/N] ") == "y":
                c.accept_terms()
        """
        terms = self.terms_to_accept(db_name)
        accepted = set(filter(None, (self._session.cookies.get("volca_terms") or "").split(".")))
        accepted |= {t["fingerprint"] for t in terms}
        self._session.cookies.set("volca_terms", ".".join(sorted(accepted)))
        return terms

    def derive_database(
        self,
        new_name: str,
        allocation: str | None = None,
        db_name: str | None = None,
        *,
        system_model: str | Path | None = None,
        parent: bool = False,
    ) -> dict:
        """Make a parent or a child of a database, under ``new_name``.

        ``parent=True`` reads the database's files again keeping every block
        of several products whole, each declared share turned into a price.
        ``system_model`` divides a parent into a child: the text of a system
        model's TOML file, or the path of one, which names the property every
        block is divided by and the exceptions, each with its own property,
        its reason, and the processes it takes::

            name = "Agribalyse, economic"
            version = "1.0.0"

            [allocation]
            default = "price"

            [[allocation.exceptions]]
            key = "wet mass"
            reason = "Dairies weigh their milk, not its price."
            classification = { system = "Category", value = "Agricultural\\\\Food\\\\Cheese production" }

        Give one of the two. ``allocation="none"``, the form before system
        models, still asks for a parent and warns; a property there is refused,
        since a database is no longer read from its files under one. The source is untouched and every database stays
        loadable side by side, so two divisions of one study can be compared.

        This is a full load, not a copy: seconds to minutes on a large
        database. Refused when a parent is asked of a database that is not
        read from its files, a child of a database that is not a parent, when
        the model does not read, or when an exception takes or divides nothing;
        a refusal names what went wrong.

        Returns the engine's ``LoadDatabaseResponse`` dict, as
        :meth:`load_database` does: ``"database"`` describes the new database
        and ``"deps"`` how each of its dependencies loaded.
        """
        self._require_wire(85, "derive_database", engine_hint="0.16.0")
        if allocation is not None:
            if allocation != "none":
                raise VolcaError(
                    f"derive_database: {allocation} is no longer read from the files: "
                    "derive a parent with parent=True, then a child from it with a system_model"
                )
            warnings.warn(
                'derive_database(new_name, "none") is now derive_database(new_name, parent=True). '
                f"The allocation argument keeps working until pyvolca {_compat.RENAMED_REMOVED_IN} removes it.",
                DeprecationWarning,
                stacklevel=2,
            )
            parent = True
        if parent == (system_model is not None):
            raise VolcaError("derive_database: give parent=True or a system_model, one of the two")
        if isinstance(system_model, Path):
            system_model = system_model.read_text(encoding="utf-8")
        body = {"parent": True} if parent else {"systemModel": system_model}
        return self._require_success(
            self._call("derive_database", db_name=self._db(db_name), new_name=new_name, body=body),
            "derive_database",
        )

    def create_database(self, new_name: str, depends: list[str]) -> dict:
        """Create an empty database of your own under ``new_name``, to write
        processes into with :meth:`create_activities`.

        Its processes take their suppliers from itself and from the databases
        ``depends`` names, each already loaded: search them for suppliers,
        since the new database holds none. An empty ``depends``, for processes
        of emissions and resources alone or a chain written whole, needs wire
        revision 165. It is kept across restarts and can be deleted. Refused
        when ``depends`` names a database not loaded, when the name is taken,
        or when the hosting quota is met.

        Returns the engine's ``LoadDatabaseResponse`` dict, as
        :meth:`load_database` does: ``"database"`` describes the new database,
        under the name it was registered with.
        """
        self._require_wire(129, "create_database", engine_hint="0.20.0")
        if not depends:
            self._require_wire(165, "create_database with no dependency", engine_hint="0.22.0")
        return self._require_success(
            self._call("create_database", new_name=new_name, body={"depends": depends}),
            "create_database",
        )

    def system_model(self, *, db_name: str | None = None) -> dict:
        """The system model a child is divided by::

            {"text": "name = ...",
             "exceptions": [{"key": "wet mass", "reason": "...",
                             "processes": [{"activity": "...", "name": "..."}]}],
             "substitutions": [{"coproduct": "...", "block": "...", "coproductName": "...",
                                "replaces": "...", "replacedProcess": "...",
                                "replacedProduct": "...", "ratio": 21.5, "reason": "..."}]}

        ``text`` is the model's file as written; each exception lists the
        processes of the parent it takes, read on the parent as now loaded.
        Each substitution names a coproduct the model does not divide, and the
        process of the parent it is credited against, ``ratio`` units of that
        process's product per unit of the coproduct (wire revision 91; an
        older engine sends no ``substitutions``).
        Refused on a database that is not a child, or whose parent is not
        loaded. Needs wire revision 85.
        """
        self._require_wire(85, "system_model", engine_hint="0.16.0")
        target = urllib.parse.quote(self._db(db_name), safe="")
        return self._json(self._session.get(f"{self.base_url}/api/v1/db/{target}/system-model"))

    # -- Database write operations --
    #
    # These mutate a loaded database (copy / delete / relink / export /
    # dependency wiring). The engine does NOT register them as Resources, so
    # they carry no operationId and are unreachable through the OpenAPI
    # dispatcher. Each method therefore builds its URL directly, exactly like
    # load_database / unload_database above.
    #
    # An engine older than wire revision 51 reports failures in-band with
    # HTTP 200, so _require_success surfaces those as VolcaError rather than
    # letting a failed call look like a success.

    def _db(self, db_name: str | None) -> str:
        """Resolve the target database, falling back to ``self.db``.

        Raises VolcaError when neither an explicit ``db_name`` nor a
        client-level default is available, and never silently targets ``""``.
        """
        name = db_name or self.db
        if not name:
            raise VolcaError(
                "No database specified and Client(db=...) is empty. "
                "Pass db_name= or construct the client with db=...."
            )
        return name

    @staticmethod
    def _require_success(payload: dict, action: str) -> dict:
        """Raise VolcaError if the engine reported an in-band failure.

        An engine older than wire revision 51 answers a failure with HTTP 200
        and ``{"success": false, "message": ...}``, or ``{"tag": "LoadFailed",
        "error": ...}`` for a load, which would otherwise look like a success.
        Newer engines answer an HTTP error, which ``_json`` already raises on.
        """
        if payload.get("success") is False:
            raise VolcaError(
                f"{action} failed: {payload.get('message', 'no message')}"
            )
        if payload.get("tag") == "LoadFailed":
            raise VolcaError(f"{action} failed: {payload.get('error', 'no message')}")
        return payload

    def _upload(
        self,
        url_path: str,
        source: str | Path | bytes,
        name: str,
        description: str | None,
        action: str,
        extra_params: dict | None = None,
    ) -> dict:
        """POST an octet-stream upload; metadata travels in query params.

        ``source`` is a filesystem path (streamed from disk by ``requests``,
        never fully read into memory) or raw ``bytes``. Shared by every
        upload endpoint (databases, method collections, and each reference
        data family), since they all take the same query-param + streamed
        body shape.

        A rejection (missing name, plan cap reached, file too large,
        extraction failure) raises VolcaError, whether the engine answers it
        with an HTTP error or, before wire revision 51, in-band.
        """
        params: dict = {"name": name, **(extra_params or {})}
        if description:
            params["description"] = description
        headers = {"Content-Type": "application/octet-stream"}
        url = f"{self.base_url}{url_path}"
        if isinstance(source, bytes):
            payload = self._json(
                self._session.post(url, params=params, data=source, headers=headers)
            )
        else:
            with open(source, "rb") as fh:
                payload = self._json(
                    self._session.post(url, params=params, data=fh, headers=headers)
                )
        return self._require_success(payload, action)

    def copy_database(self, new_name: str, db_name: str | None = None) -> dict:
        """Copy a loaded database in memory under a new name.

        ``new_name`` is a path segment; the source defaults to ``self.db``.
        Returns the engine's ``ActivateResponse`` dict
        (``{"success", "message", "database"?}``). Raises VolcaError if the
        engine refuses the copy.
        """
        src = self._db(db_name)
        payload = self._json(
            self._session.post(f"{self.base_url}/api/v1/db/{src}/copy/{new_name}")
        )
        return self._require_success(payload, "copy_database")

    def delete_activities(
        self,
        *,
        name: str = "",
        location: str = "",
        product: str = "",
        classifications: list[dict | tuple] | None = None,
        exact: bool = False,
        keep: list[str] | None = None,
        extra: list[str] | None = None,
        ids: list[str] | None = None,
        exclude_name: list[str] | None = None,
        exclude_location: list[str] | None = None,
        dry_run: bool = False,
        note: str | None = None,
        source: dict | None = None,
        db_name: str | None = None,
        spare: bool,
    ) -> dict:
        """Delete activities selected by filter, or exactly the ``ids`` list.

        Builds a ``DeleteSelectionRequest``: the filter fields select the whole
        matching set, ``keep`` spares matched process ids, and ``extra`` adds
        ones the filter missed. ``classifications`` is a list of
        ``{"system", "value", "mode"}`` dicts or ``(system, value, mode)``
        tuples, ``mode`` being ``contains``, ``exact``, ``starts-with``,
        ``not-contains``, ``not-exact`` or ``not-starts-with``; the ``not-``
        forms leave out what they match. The older
        ``exact`` flag is still read in place of ``mode``.

        ``exclude_name`` and ``exclude_location`` leave out the processes whose
        name, or location, they find, whatever else the filter matched.

        ``spare`` has no default, because the two answers delete different
        things. ``True`` keeps every matched process that a remaining one still
        uses, however far upstream: removing what stays needs would leave it
        with a hole. ``False`` deletes every matched process and cuts the
        remaining ones' links to it.

        ``dry_run=True`` changes nothing and answers what a real call would do:
        the same counts, the same refusals.

        ``ids`` names the selection verbatim instead of filtering; the filter
        arguments (and ``exact``) and the exclusions must then stay unset: the
        modes are exclusive, mirroring the engine. A process of several
        products written in Volca goes whole, by its activity id alone or by
        the ids of its products together.

        Needs an engine speaking wire revision 114 (>= v0.19.0): an older one
        drops the ``spare`` key it does not know, so a delete meant to spare
        would cut. pyvolca refuses to send the request rather than let the
        engine guess.

        Returns the ``DeleteSelectionResponse`` dict (``{"success", "message",
        "deleted", "spared", "transient", "warnings"}``); ``spared`` counts the
        matched processes kept because the remaining ones use them. Raises
        VolcaError on ``success=false``.

        ``note`` says why, in a sentence: it is kept in the database's history
        (:meth:`database_history`) and in the changes report its export
        carries. Needs wire revision 79.

        ``source`` says where the figures come from, as ``{"document": ...,
        "page": 7, "passage": ...}`` (page and passage are optional): it is
        kept beside the reason. Needs wire revision 111.
        """
        if ids is not None and (
            name
            or location
            or product
            or classifications
            or exact
            or exclude_name
            or exclude_location
        ):
            raise VolcaError(
                "delete_activities: ids cannot be combined with the filter "
                "arguments (name/location/product/classifications/exact) or "
                "the exclusions (exclude_name/exclude_location)"
            )
        # Omit blank filters entirely: sending "name":"" makes the engine treat
        # an empty string as a real (unsatisfiable) name filter, so a
        # product-only delete would match nothing and still report success.
        body: dict = {
            "classifications": [
                _coerce_class_filter(c) for c in (classifications or [])
            ],
            "exact": exact,
            "keep": keep or [],
            "extra": extra or [],
            "spare": spare,
        }
        for key, value in (("name", name), ("location", location), ("product", product)):
            if value:
                body[key] = value
        for key, value in (
            ("excludeName", exclude_name),
            ("excludeLocation", exclude_location),
        ):
            if value:
                # A bare string is one exclusion, not one per letter.
                body[key] = [value] if isinstance(value, str) else list(value)
        if dry_run:
            body["dryRun"] = True
        if ids is not None:
            body["ids"] = list(ids)
        self._require_wire(114, "delete_activities", engine_hint="0.19.0")
        body.update(self._stated(note, source, "delete_activities"))
        target = self._db(db_name)
        payload = self._json(
            self._session.post(
                f"{self.base_url}/api/v1/db/{target}/delete", json=body
            )
        )
        return self._require_success(payload, "delete_activities")

    def create_activities(
        self,
        activities: "list[ActivityInput] | ActivityInput",
        db_name: str | None = None,
        *,
        note: str | None = None,
        source: dict | None = None,
    ) -> dict:
        """Write new activities into a database that can hold them.

        Each activity's ``process_id`` is minted by the engine from its name,
        its location, and the name and unit of its product (you do not choose
        it), and comes back in ``written``. Writing the same activity twice is therefore
        a conflict, not a second row; use :meth:`replace_activity` to correct
        one that is already there.

        Only a database of your own accepts writes: one you uploaded, or a
        copy. A database the engine reads from its configuration is background
        data the whole installation shares, and is refused.

        A batch is judged as a whole. If anything is wrong the engine reports
        every complaint at once and writes nothing, so a ten-line inventory is
        fixed in one round trip.

        Returns ``{"written": [process_id], "wholeProcesses": [...],
        "transient": bool, "warnings": [...]}``. A process of several products
        is kept whole and read as one process per product: ``written`` lists
        each of them, and ``wholeProcesses`` says which come together, as
        ``{"processId": ..., "products": [process_id]}`` whose ``processId``
        is what reads and corrects the whole (wire revision 167).
        ``transient`` is true when the edit lives in memory only; ``warnings``
        carries what the engine wants you to know but would not refuse over
        (a brand-new biosphere flow no method characterizes yet, for one).

        Needs an engine speaking wire revision 5 (the routes do not exist
        before it, and an absent route is a 404 that reads exactly like a
        misspelled database name).

        ``note`` says why, in a sentence: it is kept in the database's history
        (:meth:`database_history`) and in the changes report its export
        carries. Needs wire revision 79.

        ``source`` says where the figures come from, as ``{"document": ...,
        "page": 7, "passage": ...}`` (page and passage are optional): it is
        kept beside the reason. Needs wire revision 111.
        """
        batch = [activities] if isinstance(activities, ActivityInput) else list(activities)
        self._require_wire(5, "create_activities", engine_hint="0.9.5")
        self._require_input_wire(batch, "create_activities")
        target = self._db(db_name)
        return self._json(
            self._session.post(
                f"{self.base_url}/api/v1/db/{target}/activities",
                json={"activities": [a.to_wire() for a in batch], **self._stated(note, source, "create_activities")},
            )
        )

    def replace_activity(
        self,
        process_id: str,
        activity: "ActivityInput",
        db_name: str | None = None,
        *,
        note: str | None = None,
        source: dict | None = None,
    ) -> dict:
        """Rewrite one activity the database already holds, keeping its identity.

        ``process_id`` must be the identity ``activity`` mints to; that is,
        the name, the location, and the product name and unit must be the ones
        the row already has, spelling and case included. Change any of those and you are describing a different
        activity, which the engine refuses rather than writing to a second row;
        create that one and delete the old one instead.

        Returns the same shape as :meth:`create_activities`.

        ``note`` says why, in a sentence: it is kept in the database's history
        (:meth:`database_history`) and in the changes report its export
        carries. Needs wire revision 79.

        ``source`` says where the figures come from, as ``{"document": ...,
        "page": 7, "passage": ...}`` (page and passage are optional): it is
        kept beside the reason. Needs wire revision 111.
        """
        self._require_wire(5, "replace_activity", engine_hint="0.9.5")
        self._require_input_wire([activity], "replace_activity")
        target = self._db(db_name)
        return self._json(
            self._session.put(
                f"{self.base_url}/api/v1/db/{target}/activity/{process_id}",
                # The URL carries the source as JSON: requests would flatten a dict.
                params={
                    key: json.dumps(value) if key == "source" else value
                    for key, value in self._stated(note, source, "replace_activity").items()
                },
                json=activity.to_wire(),
            )
        )

    def edit_exchanges(
        self,
        process_id: str,
        *,
        remove: Sequence[ExchangeSelector] = (),
        set_amounts: Sequence[SetAmount] = (),
        add_inputs: Sequence[TechInput] = (),
        add_biosphere: Sequence[BioExchange] = (),
        add_waste_outputs: Sequence[WasteOutput] = (),
        name: str | None = None,
        location: str | None = None,
        description: list[str] | None = None,
        set_parameters: Sequence[SetParameter] = (),
        set_formulas: Sequence[SetFormula] = (),
        set_prices: Sequence[SetPrice] = (),
        set_dry_masses: Sequence[SetDryMass] = (),
        set_wet_masses: Sequence[SetWetMass] = (),
        set_suppliers: Sequence[SetSupplier] = (),
        set_comments: Sequence[SetComment] = (),
        remove_parameters: Sequence[str] = (),
        set_documentation: Mapping[str, str | None] | None = None,
        set_classifications: Mapping[str, str | None] | None = None,
        set_dates: Mapping[str, date | str | None] | None = None,
        set_edition: Mapping[str, str | int | None] | None = None,
        set_quality_rating: Mapping[str, str | float | None] | None = None,
        note: str | None = None,
        source: dict | None = None,
        db_name: str | None = None,
    ) -> dict:
        """Change what one activity consumes and emits, its texts or its parameters, keeping the activity.

        This reaches what :meth:`replace_activity` cannot: an activity that came
        in from a database file. Its identity was minted by whichever parser
        read it, so no description addresses it, and a description could not
        carry back its classification, synonyms, parameters, pedigree or
        coproducts anyway. Here you name only the lines that change, and
        everything else stays as it was.

        The lines of a process of several products are corrected on the whole,
        named by its bare identifier, as :attr:`ActivityDetail.whole_process`
        gives it.

        Only the inventory side is addressable. The reference product and any
        coproduct carry the activity's identity and its allocation, so no
        selector reaches them: :meth:`set_products` changes what a process
        makes. Their price alone can change here: ``set_prices``
        names each product by its flow id, and ``pricesSet`` counts the
        products priced. A price is what a process is shared by when its author
        or :meth:`derive_database` shares it by ``"price"``. Needs wire
        revision 84. Their dry mass too: ``set_dry_masses`` states it per unit
        of each product, and ``dryMassesSet`` counts the products reached; it is
        what a process is shared by when its author or a system model shares it
        by ``"dry mass"``. Needs wire revision 87. Their wet mass too:
        ``set_wet_masses`` states it per unit of each product, which on a
        product in litres or cubic metres is its density, and ``wetMassesSet``
        counts the products reached; sharing by ``"wet mass"`` weighs it before
        the line's own amount. Needs wire revision 89.

        A selector that names nothing is refused rather than treated as done.
        One that names several lines applies to all of them, and the counts come
        back per selector, in the order you stated them::

            {"removed": [2], "amountsSet": [], "added": 1, "textsSet": [],
             "transient": False, "warnings": [...]}

        ``name``, ``location`` and ``description`` (one string per paragraph,
        an empty list clears it) restate the activity's texts under the process
        id it already has. An activity written with :meth:`create_activities`
        is refused a new name or location, which make its identity: rewrite it
        with :meth:`replace_activity` instead. ``textsSet`` names the texts
        rewritten.

        ``set_parameters`` adds or replaces parameters of the activity,
        ``set_formulas`` gives lines a formula (see :meth:`formula_language`),
        and ``remove_parameters`` removes parameters once the formulas set here
        no longer read them. With every change in, each line whose formula no
        longer gives its amount takes the formula's value; ``restated`` lists
        those lines by ``position``, with the amount moved ``from`` and ``to``.

        ``set_suppliers`` moves inputs to another supplier, in this database
        or a dependency, and links an input that named none: each line keeps
        its amount, unit, formula, comment, pedigree and place, and
        ``suppliersSet`` counts the lines moved. Needs wire revision 108.

        ``set_comments`` writes the comment of lines already there, to say for
        instance where a figure comes from, or takes it away with ``None``;
        ``commentsSet`` counts the lines reached. Lines one selector names are
        refused when their comments differ. Needs wire revision 163.

        ``set_documentation``, ``set_classifications``, ``set_dates`` and
        ``set_edition`` each map a name to its value, or to ``None`` to erase
        it; what they do not name stays::

            client.edit_exchanges(
                "a_b",
                set_documentation={"Technology": "Washed and dried.", "Sampling": None},
                set_dates={"created": "2025-11-02"},
                set_edition={"referenceYear": 2025, "version": "01.00.000"},
            )

        A section of documentation is named by its heading, a classification
        by its system, a date ``created``, ``lastRevised`` or ``stated``.
        ``textsSet`` names each one. Needs wire revision 143.

        ``set_quality_rating`` sets the criteria of the process's data quality
        rating the same way, ``{"inventoryValues.precision": "2.5",
        "dataConnections.representativeness": "not applicable"}``: an expert's
        judgement, from ``"1.0"`` to ``"4.0"`` by halves, or ``"5.0"``. Needs
        wire revision 153.

        Each line of :meth:`get_activity` carries the selector that reaches it
        (``selector``), including a line no provider is named for, which is
        selected by its flow and location.

        Only a database of your own accepts edits: copy a configured one first.

        Needs an engine speaking wire revision 7, 56 for the texts, 73
        for the parameters and formulas, and 76 for a selector by flow of an
        input or a waste output.

        ``note`` says why, in a sentence: it is kept in the database's history
        (:meth:`database_history`) and in the changes report its export
        carries. Needs wire revision 79.

        ``source`` says where the figures come from, as ``{"document": ...,
        "page": 7, "passage": ...}`` (page and passage are optional): it is
        kept beside the reason. Needs wire revision 111.
        """
        self._require_wire(7, "edit_exchanges", engine_hint="0.9.5")
        edit = ActivityEdit(
            process_id,
            remove=remove,
            set_amounts=set_amounts,
            add_inputs=add_inputs,
            add_biosphere=add_biosphere,
            add_waste_outputs=add_waste_outputs,
            name=name,
            location=location,
            description=description,
            set_parameters=set_parameters,
            set_formulas=set_formulas,
            set_prices=set_prices,
            set_dry_masses=set_dry_masses,
            set_wet_masses=set_wet_masses,
            set_suppliers=set_suppliers,
            set_comments=set_comments,
            remove_parameters=remove_parameters,
            set_documentation=set_documentation or {},
            set_classifications=set_classifications or {},
            set_dates=set_dates or {},
            set_edition=set_edition or {},
            set_quality_rating=set_quality_rating or {},
        )
        self._require_edit_wire(edit, "edit_exchanges")
        target = self._db(db_name)
        return self._json(
            self._session.post(
                f"{self.base_url}/api/v1/db/{target}/activity/{process_id}/exchanges",
                json={**edit.fields(), **self._stated(note, source, "edit_exchanges")},
            )
        )

    def set_products(
        self,
        process_id: str,
        products: Sequence[Product],
        shared_by: str | None = None,
        *,
        note: str | None = None,
        source: dict | None = None,
        db_name: str | None = None,
    ) -> dict:
        """Give a process every product it makes from now on, or another way to
        share it between them.

        ``process_id`` is the process of any of its products, or the bare
        identifier of a process of several. ``products`` replaces those it
        makes: one left out is no longer made, and a price or a mass left out
        of one it already made stays as it was. ``shared_by`` is ``"price"``,
        ``"wet mass"``, ``"dry mass"`` or ``"shares"``, for two products or
        more::

            client.set_products(
                "a",
                [Product("white sugar", 1.0, "kg", share=86), Product("molasses", 0.25, "kg", share=14)],
                "shares",
            )

        Answers as :meth:`edit_exchanges` does, ``products`` naming the
        process of each product, in the order given. Needs wire revision 167.

        ``note`` says why and ``source`` where the figures come from, as in
        :meth:`edit_exchanges`.
        """
        self._require_wire(167, "set_products", engine_hint="0.22.0")
        target = self._db(db_name)
        made = _drop_none({"products": [p.to_wire() for p in products], "sharedBy": shared_by})
        return self._json(
            self._session.post(
                f"{self.base_url}/api/v1/db/{target}/activity/{process_id}/exchanges",
                json={"setProducts": made, **self._stated(note, source, "set_products")},
            )
        )

    def edit_activities(
        self,
        edits: Sequence[ActivityEdit],
        *,
        note: str | None = None,
        source: dict | None = None,
        db_name: str | None = None,
    ) -> dict:
        """Edit several activities as one change: what :meth:`edit_exchanges`
        does for one, for each :class:`ActivityEdit`.

        Every edit is judged before anything is written, and one refused edit
        refuses them all. The database is then rebuilt, relinked and saved
        once rather than once per activity, which on a large database is most
        of what an edit costs. An activity is named once per call, two
        products of one activity included::

            client.edit_activities(
                [
                    ActivityEdit("a_b", set_amounts=[SetAmount(ExchangeSelector.biosphere_flow("f-1"), 0.2)]),
                    ActivityEdit("c_d", remove=[ExchangeSelector.input_from("e_f")]),
                ],
                note="Measured on site",
            )

        The answer lists each activity's report, as :meth:`edit_exchanges`
        gives it, in the order of ``edits``, then ``transient`` and the
        ``warnings`` of the change once::

            {"edited": [{"removed": [], "amountsSet": [1], ...}, ...],
             "transient": False, "warnings": []}

        ``note`` says why, for every activity edited. Needs wire revision 107.

        ``source`` says where the figures come from, as ``{"document": ...,
        "page": 7, "passage": ...}`` (page and passage are optional): it is
        kept beside the reason. Needs wire revision 111.
        """
        if not edits:
            raise ValueError("edit_activities needs at least one ActivityEdit")
        self._require_wire(107, "edit_activities", engine_hint="0.17.0")
        for edit in edits:
            self._require_edit_wire(edit, "edit_activities")
        target = self._db(db_name)
        return self._json(
            self._session.post(
                f"{self.base_url}/api/v1/db/{target}/activities/exchanges",
                json={"edits": [e.to_wire() for e in edits], **self._stated(note, source, "edit_activities")},
            )
        )

    def supply_missing_product(
        self,
        product: str,
        provider: str,
        *,
        supplier_activity: str | None = None,
        note: str | None = None,
        source: dict | None = None,
        db_name: str | None = None,
    ) -> dict:
        """Give a missing product a supplier wherever the database asks for it.

        Every input that asks for ``product`` (naming ``supplier_activity``,
        or no supplier activity when it is ``None``) and that nothing answers
        moves to ``provider``, keeping its amount, formula and comment: the
        :class:`SetSupplier` edits :meth:`edit_activities` would make, one per
        activity, found by the engine. ``product`` and ``supplier_activity``
        are the ``name`` and ``supplierActivity`` of a gap of
        :meth:`get_gap_report`::

            client.supply_missing_product("barley", "a_b", note="Local mill")

        One line the provider cannot supply refuses the whole change. Answers
        as :meth:`edit_activities` does. Needs wire revision 109.

        ``source`` says where the figures come from, as ``{"document": ...,
        "page": 7, "passage": ...}`` (page and passage are optional): it is
        kept beside the reason. Needs wire revision 111.
        """
        self._require_wire(109, "supply_missing_product", engine_hint="0.17.0")
        target = self._db(db_name)
        body: dict = {"product": product, "provider": provider}
        if supplier_activity is not None:
            body["supplierActivity"] = supplier_activity
        return self._json(
            self._session.post(
                f"{self.base_url}/api/v1/db/{target}/missing-suppliers/supply",
                json={**body, **self._stated(note, source, "supply_missing_product")},
            )
        )

    def _require_input_wire(self, activities: "list[ActivityInput]", method: str) -> None:
        """Refuse, before sending it, what an older engine ignores while answering success."""
        if any(line.spread is not None for a in activities for line in [*a.inputs, *a.biosphere, *a.waste_outputs]):
            self._require_wire(140, f"{method}(a line with a distribution)", engine_hint="0.21.0")
        if any(a.documentation or a.classifications or a.dates or a.edition for a in activities):
            self._require_wire(143, f"{method}(documentation=, classifications=, dates=, edition=)", engine_hint="0.21.0")
        if any(a.quality_rating for a in activities):
            self._require_wire(153, f"{method}(quality_rating=)", engine_hint="0.21.0")
        if any(a.products or a.shared_by is not None for a in activities):
            self._require_wire(167, f"{method}(products=, shared_by=)", engine_hint="0.22.0")

    def _require_edit_wire(self, edit: ActivityEdit, feature: str) -> None:
        """Refuse, before sending it, an edit the engine is too old to make."""
        if edit.name is not None or edit.location is not None or edit.description is not None:
            self._require_wire(56, f"{feature}(name=, location=, description=)", engine_hint="0.15.0")
        if edit.set_parameters or edit.set_formulas or edit.remove_parameters:
            self._require_wire(73, f"{feature}(set_parameters=, set_formulas=, remove_parameters=)", engine_hint="0.16.0")
        if any(s.by_flow for s in [*edit.remove, *(a.select for a in edit.set_amounts), *(f.select for f in edit.set_formulas)]):
            self._require_wire(76, f"{feature}(a selector by flow for an input or a waste output)", engine_hint="0.16.0")
        if edit.set_prices:
            self._require_wire(84, f"{feature}(set_prices=)", engine_hint="0.16.0")
        if edit.set_dry_masses:
            self._require_wire(87, f"{feature}(set_dry_masses=)", engine_hint="0.16.1")
        if edit.set_wet_masses:
            self._require_wire(89, f"{feature}(set_wet_masses=)", engine_hint="0.16.1")
        if edit.set_suppliers:
            self._require_wire(108, f"{feature}(set_suppliers=)", engine_hint="0.17.0")
        if edit.set_comments:
            self._require_wire(163, f"{feature}(set_comments=)", engine_hint="0.22.0")
        if any(a.spread is not None or a.remove_spread for a in edit.set_amounts) or any(
            line.spread is not None for line in [*edit.add_inputs, *edit.add_biosphere, *edit.add_waste_outputs]
        ):
            self._require_wire(140, f"{feature}(a distribution set, added or removed)", engine_hint="0.21.0")
        if edit.set_documentation or edit.set_classifications or edit.set_dates or edit.set_edition:
            self._require_wire(143, f"{feature}(set_documentation=, set_classifications=, set_dates=, set_edition=)", engine_hint="0.21.0")
        if edit.set_quality_rating:
            self._require_wire(153, f"{feature}(set_quality_rating=)", engine_hint="0.21.0")

    # -- Changing a method collection of one's own -------------------------

    def _method_collection_url(self, collection: str, *rest: str) -> str:
        return "/".join([f"{self.base_url}/api/v1/method-collections", urllib.parse.quote(collection, safe=""), *rest])

    def _edit_method_factors(self, feature: str, collection: str, body: dict) -> dict:
        self._require_wire(42, feature, engine_hint="0.15.0")
        return self._json(self._session.post(self._method_collection_url(collection, "factors"), json=_drop_none(body)))

    def copy_method_collection(self, collection: str, new_name: str) -> dict:
        """Copy a method collection under a new name, in order to change it.

        A collection the configuration declares, or one built into the engine,
        is never changed in place: copy it, then change the copy. The copy
        scores exactly as its source before any change and is loaded at once.
        A source with files of its own cannot be deleted while a copy reading
        them exists. The copy is known by the slug of ``new_name`` (lower case,
        words joined by dashes); a name another collection already has is
        refused. Returns the collection made, whose ``name`` is the one the
        next call takes.

        Needs an engine speaking wire revision 42.
        """
        self._require_wire(42, "copy_method_collection", engine_hint="0.15.0")
        return self._json(self._session.post(self._method_collection_url(collection, "copy", urllib.parse.quote(new_name, safe=""))))

    def create_method_collection(self, new_name: str) -> dict:
        """Create an empty method collection of your own under ``new_name``.

        It holds no impact category: fill it one at a time with
        :meth:`import_method_category`. It is loaded at once and kept in its
        own journal, so after an engine restart it stays unloaded until
        :meth:`load_method_collection` loads it. The collection is known by
        the slug of ``new_name`` (lower case, words joined by dashes); a name
        another collection already has is refused. Returns the collection
        made, whose ``name`` is the one the next call takes.

        Needs an engine speaking wire revision 130.
        """
        self._require_wire(130, "create_method_collection", engine_hint="0.20.0")
        return self._json(self._session.post(self._method_collection_url(new_name, "create")))

    def set_method_factor(
        self,
        collection: str,
        method_id: str,
        flow_id: str,
        new_value: float,
        *,
        location: str | None = None,
        value: float | None = None,
    ) -> dict:
        """Change the value of one characterization factor of a collection of your own.

        The factor is named by its category (``method_id``), its flow and its
        location (``None`` for a factor written for no location). When several
        factors answer there, give ``value``, the present value of the one to
        change; two identical factors cannot be changed one by one, only
        together through :meth:`set_method_factors`. A collection the
        configuration declares is refused: copy it with
        :meth:`copy_method_collection` first.

        Returns ``{"line", "touched", "before", "after"}``: the journal line
        recording the change, and the factor's value before and after.
        """
        return self._edit_method_factors(
            "set_method_factor",
            collection,
            {"op": "set", "methodId": method_id, "flowId": flow_id, "newValue": new_value, "location": location, "value": value},
        )

    def remove_method_factor(
        self,
        collection: str,
        method_id: str,
        flow_id: str,
        *,
        location: str | None = None,
        value: float | None = None,
    ) -> dict:
        """Remove one characterization factor of a collection of your own.

        Named as in :meth:`set_method_factor`, and refused on the same grounds.
        """
        return self._edit_method_factors(
            "remove_method_factor",
            collection,
            {"op": "remove", "methodId": method_id, "flowId": flow_id, "location": location, "value": value},
        )

    def add_method_factor(self, collection: str, method_id: str, factor: NewMethodFactor) -> dict:
        """Add a characterization factor to a category of a collection of your own.

        Refused when a factor is already written for that flow at that place:
        change its value with :meth:`set_method_factor` instead.
        """
        return self._edit_method_factors(
            "add_method_factor",
            collection,
            {"op": "add", "methodId": method_id, "factor": factor.to_wire()},
        )

    def scale_method_factors(self, collection: str, match: FactorMatch, scale: float) -> dict:
        """Multiply by ``scale`` every factor ``match`` reaches.

        A selector that reaches no factor is refused rather than passed off as
        done; ``touched`` in the answer says how many changed.
        """
        return self._edit_method_factors(
            "scale_method_factors",
            collection,
            {"op": "scale", "match": match.to_wire(), "scale": scale},
        )

    def set_method_factors(self, collection: str, match: FactorMatch, value: float) -> dict:
        """Set to ``value`` every factor ``match`` reaches, refused as :meth:`scale_method_factors` is."""
        return self._edit_method_factors(
            "set_method_factors",
            collection,
            {"op": "set-all", "match": match.to_wire(), "newValue": value},
        )

    def _edit_method_categories(self, feature: str, collection: str, body: dict) -> dict:
        self._require_wire(43, feature, engine_hint="0.15.0")
        return self._json(self._session.post(self._method_collection_url(collection, "categories"), json=_drop_none(body)))

    def add_method_category(
        self,
        collection: str,
        name: str,
        unit: str,
        *,
        impact_category: str | None = None,
        methodology: str | None = None,
    ) -> dict:
        """Add an impact category to a collection of your own.

        It starts with no factor: add them with :meth:`add_method_factor`,
        naming the category by the ``methodId`` the answer gives. A name
        already in use is refused. ``impact_category`` is the name when not
        given.

        Needs an engine speaking wire revision 43.
        """
        return self._edit_method_categories(
            "add_method_category",
            collection,
            {"op": "add", "name": name, "unit": unit, "impactCategory": impact_category, "methodology": methodology},
        )

    def import_method_category(self, collection: str, csv: str) -> dict:
        """Import one impact category and its factors, from the text of a method CSV.

        ``csv`` holds exactly one category, in the layout the engine reads for
        a method file; a compartment is written ``top/sub``, with a qualifier
        after a comma and never as a third segment, and each row's ``unit`` is
        a flow unit spelt as the engine's unit table spells it. A text that
        cannot be read as written is refused with each defect named by the
        lines it is on in the text, and nothing is recorded. The category and
        its factors are one change of the collection, undone together by
        :meth:`undo_method_edit`. A name already in use is refused. The
        answer's ``methodId`` names the category made.

        Needs an engine speaking wire revision 130.
        """
        self._require_wire(130, "import_method_category", engine_hint="0.20.0")
        return self._edit_method_categories("import_method_category", collection, {"op": "import", "csv": csv})

    def rename_method_category(self, collection: str, method_id: str, name: str) -> dict:
        """Rename an impact category of a collection of your own.

        The scoring sets and the unregionalized categories naming it follow,
        so they keep scoring it. A name already in use is refused.
        """
        return self._edit_method_categories("rename_method_category", collection, {"op": "rename", "methodId": method_id, "name": name})

    def set_method_category_unit(self, collection: str, method_id: str, unit: str) -> dict:
        """Change the unit an impact category of a collection of your own is expressed in."""
        return self._edit_method_categories("set_method_category_unit", collection, {"op": "set-unit", "methodId": method_id, "unit": unit})

    def remove_method_category(self, collection: str, method_id: str) -> dict:
        """Remove an impact category of a collection of your own, with its factors.

        Refused while a scoring set weighs it, naming the set. Undone with
        :meth:`undo_method_edit`, which puts it back with its factors.
        """
        return self._edit_method_categories("remove_method_category", collection, {"op": "remove", "methodId": method_id})

    def scoring_sets(self, collection: str) -> list[dict]:
        """The scoring sets of a loaded collection, each read as rows.

        Each set gives its ``name``, ``unit`` and ``displayMultiplier``; its
        ``rows``, each with the ``variable`` that names it, its ``label``, its
        ``terms`` (``RowGrouped`` with the ``categories`` it adds up, each
        with its ``methodId`` and ``coefficient``, or ``RowWritten`` with a
        ``formula`` that is no such sum), its ``normalization`` (the
        string ``"Infinity"`` for a row a file counts as zero) and
        ``weight``; its ``scores``, each with its ``formula`` and whether it
        is the ``sumOfRows`` a new row joins; the ``variables`` a formula
        can read, each with the category it reads or the label of its row;
        and whether it ``weighs``, a score taking a category otherwise than
        once or adding up normalized categories (wire revision 105).

        Needs an engine speaking wire revision 45.
        """
        self._require_wire(45, "scoring_sets", engine_hint="0.15.0")
        return self._json(self._session.get(self._method_collection_url(collection, "scoring-sets")))

    def _edit_scoring_sets(self, feature: str, collection: str, body: dict) -> dict:
        self._require_wire(45, feature, engine_hint="0.15.0")
        return self._json(self._session.post(self._method_collection_url(collection, "scoring-sets"), json=_drop_none(body)))

    def create_scoring_set(self, collection: str, name: str, rows: list[ScoringRow], *, unit: str | None = None) -> dict:
        """Create a scoring set in a collection of your own, from its rows.

        Its ``Single score`` adds up the rows that have a weight. ``unit`` is
        ``Pt`` when not given. Every change to a set is one journal line,
        undone whole with :meth:`undo_method_edit`.
        """
        return self._edit_scoring_sets(
            "create_scoring_set",
            collection,
            {"op": "create", "set": name, "unit": unit, "rows": [r.to_wire() for r in rows]},
        )

    def remove_scoring_set(self, collection: str, name: str) -> dict:
        """Remove a scoring set of a collection of your own."""
        return self._edit_scoring_sets("remove_scoring_set", collection, {"op": "remove", "set": name})

    def rename_scoring_set(self, collection: str, name: str, new_name: str) -> dict:
        """Rename a scoring set of a collection of your own."""
        return self._edit_scoring_sets("rename_scoring_set", collection, {"op": "rename", "set": name, "name": new_name})

    def set_scoring_set_unit(self, collection: str, name: str, unit: str) -> dict:
        """Change the unit a scoring set's scores are expressed in."""
        return self._edit_scoring_sets("set_scoring_set_unit", collection, {"op": "set-unit", "set": name, "unit": unit})

    def set_scoring_set_multiplier(self, collection: str, name: str, multiplier: float | None) -> dict:
        """Set the multiplier a scoring set's values are shown with, or drop it with ``None``."""
        return self._edit_scoring_sets("set_scoring_set_multiplier", collection, {"op": "set-multiplier", "set": name, "multiplier": multiplier})

    def add_scoring_row(self, collection: str, set_name: str, row: ScoringRow) -> dict:
        """Add a row to a scoring set; with a weight, it joins the score that adds up the rows.

        A score written otherwise is left as it is. A label already in use is refused.
        """
        return self._edit_scoring_sets("add_scoring_row", collection, {"op": "add-row", "set": set_name, "row": row.to_wire()})

    def change_scoring_row(self, collection: str, set_name: str, variable: str, row: ScoringRow) -> dict:
        """Make the row of ``variable`` (from :meth:`scoring_sets`) the row given."""
        return self._edit_scoring_sets(
            "change_scoring_row",
            collection,
            {"op": "change-row", "set": set_name, "variable": variable, "row": row.to_wire()},
        )

    def remove_scoring_row(self, collection: str, set_name: str, variable: str) -> dict:
        """Remove the row of ``variable``, refused while a score reads it other than as a sum of rows."""
        return self._edit_scoring_sets("remove_scoring_row", collection, {"op": "remove-row", "set": set_name, "variable": variable})

    def set_scoring_formula(self, collection: str, set_name: str, variable: str, formula: str) -> dict:
        """Write the formula of a computed ``variable``, refused when it names nothing the set holds."""
        return self._edit_scoring_sets(
            "set_scoring_formula",
            collection,
            {"op": "set-formula", "set": set_name, "variable": variable, "formula": formula},
        )

    def set_score(self, collection: str, set_name: str, score: str, formula: str) -> dict:
        """Add a score to a scoring set, or write its formula."""
        return self._edit_scoring_sets("set_score", collection, {"op": "set-score", "set": set_name, "score": score, "formula": formula})

    def remove_score(self, collection: str, set_name: str, score: str) -> dict:
        """Remove a score of a scoring set."""
        return self._edit_scoring_sets("remove_score", collection, {"op": "remove-score", "set": set_name, "score": score})

    def undo_method_edit(self, collection: str, *, line: int | None = None) -> dict:
        """Undo a change, by writing its inverse as a new journal line.

        Without ``line``, undoes the latest change still in effect, so calling
        it again walks back one more, and never reaches what a copy took from
        its source's configuration. With ``line``, undoes that line whatever
        it is: naming an undo line redoes the change it undid. A selector is
        undone by restoring the values it replaced, which is refused, naming
        the factor, when a later line changed one of them.
        """
        self._require_wire(42, "undo_method_edit", engine_hint="0.15.0")
        params = {} if line is None else {"line": line}
        return self._json(self._session.post(self._method_collection_url(collection, "undo"), params=params))

    def method_history(self, collection: str) -> list[dict]:
        """The journal of a collection, one entry per line.

        Each entry gives its ``line``, when it was written (``at``), the public
        name of the account that wrote it (``by``, ``None`` when the engine was
        not told; wire revision 104), its
        ``kind`` (``change``, ``undo`` or ``configuration``, for what a copy
        took from its source's configuration), the line it ``undoes``, whether
        it is ``inEffect``, and the ``change`` it made. A collection the
        configuration declares has an empty history.
        """
        self._require_wire(42, "method_history", engine_hint="0.15.0")
        return self._json(self._session.get(self._method_collection_url(collection, "history")))

    def search_method_flows(self, collection: str, q: str, *, limit: int | None = None) -> list[dict]:
        """The flows a loaded collection characterizes whose name holds every word of ``q``.

        Once per direction and compartment, the flow named exactly as ``q`` first,
        then the closest names, with the flow id and compartment a new factor
        for that flow is written with (50 at most unless ``limit`` says
        otherwise). ``unit`` is the unit of the factor; ``flowUnit`` is the
        flow's own, the one to write it on a process in, ``None`` when the
        collection does not state it and on a pattern or exception row. An
        engine before wire revision 165 sends no ``flowUnit`` and lists by name.
        """
        self._require_wire(42, "search_method_flows", engine_hint="0.15.0")
        params: dict = {"q": q}
        if limit is not None:
            params["limit"] = limit
        return self._json(self._session.get(self._method_collection_url(collection, "flows"), params=params))

    def relink(
        self, dep_db: str, mapping_csv: str, db_name: str | None = None
    ) -> dict:
        """Re-link a database against a dependency using a mapping CSV.

        ``mapping_csv`` is the CSV *text*, sent inline so the engine needs no
        filesystem access. Each row maps a source (``source_product`` or
        ``source_id``, with an optional ``source_location``) to a target
        (``target_product`` or ``target_id``, with an optional
        ``target_location``); a row with no target keeps its input unlinked,
        and columns the engine does not know are ignored. ``conversion``, with
        ``source_unit`` and ``target_unit``, says how many source units one
        target unit holds (a car of 1200 kg is 1 p: ``1200``, ``kg``, ``p``;
        urea counted "as N" is ``2.17``, ``kg``, ``kg``). It always applies;
        one that contradicts the unit table between two units of different sizes
        (``0.2778`` from MJ to kWh) refuses the file. ``direction`` is
        ``opposite`` when the target counts the demand the other way than the
        supplier the line was written for (a wastewater market of reference
        -1 m3 mapped to a treatment of reference +1 m3), ``same`` or blank
        otherwise. It changes nothing on a SimaPro, ILCD or EcoSpold 1
        database, whose lines already take their supplier's sign.
        Returns the
        ``RelinkResponse`` dict (``{"dbName", "unresolvedBefore",
        "unresolvedAfter", "crossDBLinks", "dependsOn"}``). Since wire revision
        169 it also says what became of the suppliers a process model recorded,
        by the key of their row: ``kept``, those the mapping names and does not
        move, being found by their identifier alone; ``elsewhere``, those found
        in another database than the one recorded
        (``{"supplier", "database"}``), whose amounts may differ; ``several``,
        those that several databases hold and the one recorded does not
        (``{"supplier", "databases"}``); and ``lost``, those no database holds
        any more.
        """
        target = self._db(db_name)
        body = {"depDb": dep_db, "mappingCsv": mapping_csv}
        return self._json(
            self._session.post(
                f"{self.base_url}/api/v1/db/{target}/relink", json=body
            )
        )

    def relink_from_file(
        self, dep_db: str, mapping_path: str, db_name: str | None = None
    ) -> dict:
        """Read a mapping CSV file and call :meth:`relink` with its text."""
        csv_text = Path(mapping_path).read_text(encoding="utf-8")
        return self.relink(dep_db, csv_text, db_name=db_name)

    def export_database(
        self,
        fmt: str,
        db_name: str | None = None,
        *,
        metadata: bool = True,
        package: str | None = None,
        flows_like: FlowsTarget | Sequence[FlowsTarget] | None = None,
        software: str | None = None,
        aggregates: Aggregates | None = None,
        declarations: ComplianceDeclarations | None = None,
    ) -> bytes:
        """Export a loaded database, returning the bytes of a zip: the export
        with its metadata.

        ``fmt`` is one of ``simapro|ecospold1|ecospold2|ilcd|brightway|openlca``,
        validated client-side; an unknown value raises VolcaError before any
        request. ``openlca`` needs wire revision 61.

        The zip holds the LCA file at its root (a single file, or a zip for
        EcoSpold 2, ILCD and openLCA trees), an RO-Crate
        ``ro-crate-metadata.json`` naming it and describing the licence the
        database is served under, its digest and the release of every database
        it links to, ``EXPORT-REPORT.json`` with every note of the export, and
        ``ro-crate-preview.html``, a page to read first. A dependency with no
        release declared (see :meth:`set_release`) is named as such.

        ``metadata=False`` returns the file alone. A database whose data modify
        an original's (see :attr:`DatabaseInfo.keeps_its_changes_report`; not
        one written from an empty database) keeps its metadata, which carry
        ``CHANGES.md``, the report of every change and its reason: pyvolca
        asks for them anyway and warns that it did. For another Volca to make
        the database again with its history, see :meth:`package_database`. ``package="ro-crate"``
        asks for the default by name, with a :class:`DeprecationWarning`; it
        keeps working until pyvolca 1.0 removes it.

        ``flows_like`` writes every emission and resource under the name and
        identifier of the one target flow it is the same as: a
        :class:`FlowListTarget`, :class:`DatabaseTarget` or
        :class:`MethodCollectionTarget`, or several, asked in order. The
        report on every flow, ``FLOW-RENAMING.csv``, comes beside the file;
        with ``metadata=False`` the bytes are then a zip of the two. Needs wire
        revision 131, 133 for several targets. ``software`` names the download
        and the package's page after a software :meth:`list_software` lists;
        it renames no flow, which ``flows_like`` does, with a
        :class:`FlowListTarget` of the list the software links to. Needs wire
        revision 135.

        ``aggregates`` (:class:`Aggregates`, ILCD only, wire revision 136)
        writes chosen processes a second time as aggregated datasets, with the
        scores of a method collection, life cycle models and the scores of each unit
        process when asked; with ``flows_like`` they name the flows as the
        unit processes do (wire revision 138). ``declarations``
        (:class:`ComplianceDeclarations`, ILCD only, wire revision 137) writes
        on every dataset its owner and the profile of the Environmental
        Footprint it meets.

        An engine before wire revision 135 is asked for ``ro-crate`` by name,
        and its package keeps the file under ``payload/``; one before 49
        cannot package an export, and the file comes alone with a warning.

        The engine streams the payload as raw bytes. What the export says about
        itself arrives in the ``X-Volca-Export-Report`` response header and is
        surfaced through :mod:`warnings`, one :class:`ExportNoteWarning` per
        note with its level (an engine before wire revision 134 sends only
        ``X-Volca-Export-Warnings``, surfaced line by line). Raises VolcaError on an HTTP error, a 403 when a
        licence keeps the database from being shared:
        :attr:`DatabaseInfo.sharing_refusal` says which and why.
        """
        fmt_norm = fmt.strip().lower()
        if fmt_norm not in _EXPORT_FORMATS:
            raise VolcaError(
                f"unknown export format: {fmt!r} "
                f"(expected {'|'.join(sorted(_EXPORT_FORMATS))})"
            )
        if fmt_norm == "openlca":
            self._require_wire(61, "export_database('openlca')", engine_hint="0.15.0")
        if package is not None:
            warnings.warn(
                f'package="ro-crate" is now the default; package= keeps working until pyvolca {_compat.RENAMED_REMOVED_IN} removes it.',
                DeprecationWarning,
                stacklevel=2,
            )
            if package.strip().lower() != "ro-crate":
                raise VolcaError(f"unknown package: {package!r} (expected ro-crate)")
            if not metadata:
                raise VolcaError(
                    "ask either package or metadata=False, not both: the first asks "
                    "for the export with its metadata, the second for the file alone"
                )
        targets = _flows_targets(flows_like)
        if fmt_norm != "ilcd" and (aggregates is not None or declarations is not None):
            raise VolcaError("aggregates and declarations are written by the ILCD export only")
        if targets:
            self._require_wire(131 if len(targets) == 1 else 133, "export_database(flows_like=...)", engine_hint="0.20.0")
        if software is not None:
            self._require_wire(135, "export_database(software=...)", engine_hint="0.20.0")
        if aggregates is not None:
            self._require_wire(138 if targets else 136, "export_database(aggregates=...)" + (" with flows_like" if targets else ""), engine_hint="0.21.0")
        if declarations is not None:
            self._require_wire(137, "export_database(declarations=...)", engine_hint="0.21.0")
            if isinstance(declarations.profile, PrimaryProfile) and declarations.profile.review.quality is None:
                self._require_wire(153, "export_database(declarations=...) with a review stating no quality", engine_hint="0.21.0")
        body: dict = {"format": fmt_norm}
        if targets:
            body["flowsLike"] = targets[0].to_wire() if len(targets) == 1 else [t.to_wire() for t in targets]
        if software is not None:
            body["software"] = software
        if aggregates is not None:
            body["aggregates"] = aggregates.to_wire()
        if declarations is not None:
            body["declarations"] = declarations.to_wire()
        target = self._db(db_name)
        if not metadata and self._keeps_its_changes_report(target):
            warnings.warn(
                f"{target} modifies an original's data: it is exported with its metadata, which carry its changes report",
                stacklevel=2,
            )
            metadata = True
        self._ensure_compatible()
        wire = self._server_wire or 0
        if not metadata:
            if wire >= 135:
                body["metadata"] = False
        elif wire < 49:
            warnings.warn("this engine cannot package an export: the file comes alone", stacklevel=2)
        elif wire < 135:
            body["package"] = "ro-crate"
        resp = self._session.post(
            f"{self.base_url}/api/v1/db/{target}/export",
            json=body,
            headers={"Accept": "application/octet-stream"},
        )
        if resp.status_code >= 400:
            raise VolcaError(
                f"export_database failed (HTTP {resp.status_code}): "
                f"{resp.text[:500]}"
            )
        _warn_export_notes(resp.headers, packaged=wire >= 135 and metadata)
        return resp.content

    def package_database(
        self,
        db_name: str | None = None,
        include_original: bool = False,
        without_authors: Sequence[str] = (),
    ) -> bytes:
        """The package of a loaded database for another Volca, which makes it
        again with its history, returned as the bytes of a zip.

        It holds ``journal.jsonl``, every change as the engine wrote it, empty
        when there is none, ``CHANGES.md`` when there is one,
        the relink mapping ``relink.csv`` when the database is loaded with one,
        ``ro-crate-preview.html`` and an RO-Crate ``ro-crate-metadata.json``
        saying what the journal replays on: the files the database was uploaded
        with, those of another database, for a copy or a parent, or nothing,
        for a database written from an empty one. No data written in a format:
        :meth:`export_database` writes those for a software. Needs wire
        revision 149.

        An uploaded database's package always carries its files, under
        ``original/``, as they were uploaded, each by its digest, and comes
        back as one database. To send its changes alone, package a copy of it.
        An engine older than wire revision 160 packages such a database only
        once it was changed, and as a copy: without its files unless asked,
        and as two databases once they came along.

        With ``include_original``, the package of a copy or a parent also
        carries the files of the original: a Volca holding no database of the
        original's release makes one of them. That of a database owning its
        files is the same either way. Needs wire revision 154.

        The journal and ``CHANGES.md`` say who made each change, by account
        and public name. ``without_authors`` lists the public names to leave
        out, as :meth:`database_history` gives them in ``by``: their changes stay,
        unsigned, those their account signed with another name included, and the
        rest of the journal is kept byte for byte. A name someone wrote in a
        reason or a source stays. Needs wire revision 161.

        Raises VolcaError on an HTTP error: a 400 for a database the engine's
        configuration declares, one divided by a system model, or one whose
        files are not on the engine's disk, which
        :attr:`DatabaseInfo.package_refusal` says before asking, or for an
        original whose files cannot travel, which
        :attr:`DatabaseInfo.package_original` says, or for a name no change is
        signed with; a 403 when a licence keeps the database from being shared,
        which :attr:`DatabaseInfo.sharing_refusal` says before asking.
        """
        self._require_wire(154 if include_original else 149, "package_database", engine_hint="0.21.0")
        if without_authors:
            self._require_wire(161, "package_database(without_authors=)", engine_hint="0.22.0")
        target = self._db(db_name)
        params: dict[str, str | list[str]] = {}
        if include_original:
            params["original"] = "true"
        if without_authors:
            # A bare string is one name, not one per letter.
            params["without-author"] = [without_authors] if isinstance(without_authors, str) else list(without_authors)
        resp = self._session.post(
            f"{self.base_url}/api/v1/db/{target}/package",
            params=params or None,
            headers={"Accept": "application/octet-stream"},
        )
        if resp.status_code >= 400:
            raise VolcaError(
                f"package_database failed (HTTP {resp.status_code}): {resp.text[:500]}"
            )
        return resp.content

    def document_file(self, path: str, db_name: str | None = None) -> bytes:
        """The bytes of a file a database ships with a literature entry.

        ``path`` is one of the ``files`` a literature entry of the database's
        setup ``documentation`` lists, such as ``external_docs/report.pdf``;
        only an ILCD package ships any. Raises VolcaError on an HTTP error,
        a 404 when the documentation lists no such file or the package does
        not hold it, a 403 when the database's ``licence`` refuses downloads.
        """
        self._require_wire(40, "document_file", engine_hint="0.15.0")
        target = self._db(db_name)
        resp = self._session.get(
            f"{self.base_url}/api/v1/db/{target}/files/{urllib.parse.quote(path)}",
            headers={"Accept": "application/octet-stream"},
        )
        if resp.status_code >= 400:
            raise VolcaError(
                f"document_file failed (HTTP {resp.status_code}): {resp.text[:500]}"
            )
        return resp.content

    def set_licence(self, licence: dict, db_name: str | None = None) -> dict:
        """Set the licence an uploaded database is published under.

        ``licence`` names one by its ``kind``: ``{"kind": "standard", "id":
        "CC-BY-4.0"}`` for a standard licence (:meth:`licences` lists them),
        ``{"kind": "own", "text": ..., "refused": ["download", ...],
        "attribution": True, "accept": True, "usage": "anonymous"}`` for an
        own one, or ``{"kind": "unstated"}``. ``usage`` counts the computations
        made on the database for its publisher, ``"anonymous"`` or with each
        reader's ``"organizations"``; it needs ``accept``, since readers accept
        the clause with the text, and is left out to count nothing. A
        licence this returns can be sent back as it came. A database whose
        licence refuses ``download`` answers :meth:`export_database` and
        :meth:`document_file` with a 403, and so does every copy of it.
        Returns the licence now in force, with the permissions it settles.
        Raises VolcaError on an HTTP error: a 409 for a database whose licence
        is written elsewhere, in the configuration file or on the source a
        copy reads.
        """
        self._require_wire(41, "set_licence", engine_hint="0.15.0")
        target = self._db(db_name)
        resp = self._session.put(f"{self.base_url}/api/v1/db/{target}/licence", json=licence)
        if resp.status_code >= 400:
            raise VolcaError(f"set_licence failed (HTTP {resp.status_code}): {resp.text[:500]}")
        return resp.json()

    def licences(self) -> list[dict]:
        """The standard licences a database can be published under.

        Each carries its ``id`` (SPDX), ``name``, ``url``, the ``conditions``
        its permissions cannot say, and ``permissions``: one entry per
        permission, ``granted`` or not, and ``enforced`` when the engine
        itself holds it back.
        """
        self._require_wire(41, "licences", engine_hint="0.15.0")
        return self._json(self._session.get(f"{self.base_url}/api/v1/licences"))

    def list_flow_lists(self) -> list[dict]:
        """The lists of flows the engine's configuration names, each
        ``{"name", "description"}``, which an export names its flows after
        with ``flows_like=FlowListTarget(name)``. Needs wire revision 131."""
        self._require_wire(131, "list_flow_lists", engine_hint="0.20.0")
        return self._json(self._session.get(f"{self.base_url}/api/v1/flow-lists"))

    def list_software(self) -> list[dict]:
        """The software the engine's configuration names, each
        ``{"name", "description", "formats", "flowList"}``: the formats it
        reads, the first being the one proposed, and the list of flows it
        links to, when one is configured. An export is written for one with
        ``software=name``. Needs wire revision 132."""
        self._require_wire(132, "list_software", engine_hint="0.20.0")
        return self._json(self._session.get(f"{self.base_url}/api/v1/software"))

    def set_release(self, release: dict | None, db_name: str | None = None) -> dict | None:
        """Declare which published database an uploaded database is.

        ``release`` is ``{"name": ..., "version": ..., "systemModel": ...}``,
        the system model only when the publisher ships several (the setup's
        ``systemModels`` lists those its activities state); ``None`` clears
        it. A package exported from a database that links to this one names
        it by this release. Returns the release now declared. Raises
        VolcaError on an HTTP error: a 404 for an unknown database, a 409 for
        one the configuration file declares. Needs wire revision 48.
        """
        self._require_wire(48, "set_release", engine_hint="0.15.0")
        target = self._db(db_name)
        # json=None would send no body at all; clearing needs the literal null.
        resp = self._session.put(
            f"{self.base_url}/api/v1/db/{target}/release",
            data=json.dumps(release),
            headers={"Content-Type": "application/json"},
        )
        if resp.status_code >= 400:
            raise VolcaError(f"set_release failed (HTTP {resp.status_code}): {resp.text[:500]}")
        return resp.json()

    def set_display_name(self, name: str, db_name: str | None = None) -> str:
        """Rename an uploaded database: the name it is shown under, not the
        name it is addressed by, which its links and the databases depending
        on it keep.

        Returns the name kept, without the spaces around it. Raises
        VolcaError on an HTTP error: a 400 for a blank name, a 404 for an
        unknown database, a 409 for one the configuration file declares.
        Needs wire revision 92.
        """
        self._require_wire(92, "set_display_name", engine_hint="0.16.1")
        target = self._db(db_name)
        return self._json(self._session.put(f"{self.base_url}/api/v1/db/{target}/display-name", json=name))

    def set_description(self, description: str | None, db_name: str | None = None) -> str | None:
        """Describe an uploaded database, or clear its description with None
        or a blank text.

        Returns the description kept, without the spaces around it, or None.
        Raises VolcaError on an HTTP error: a 404 for an unknown database, a
        409 for one the configuration file declares. Needs wire revision 94.
        """
        self._require_wire(94, "set_description", engine_hint="0.16.1")
        target = self._db(db_name)
        return self._json(self._session.put(f"{self.base_url}/api/v1/db/{target}/description", json=description))

    def accept_substitution(self, release: dict, database: str, db_name: str | None = None) -> dict:
        """Accept ``database`` in place of a release a packaged database requires.

        ``release`` is one of the releases the setup's ``requiredReleases``
        lists, as it lists it. Returns the setup as it now links (see
        :meth:`get_setup`). Raises VolcaError on an HTTP error: a 404 for an
        unknown database or a release it does not require, a 409 for a
        database already loaded with the links it has. Needs wire revision 50.
        """
        self._require_wire(50, "accept_substitution", engine_hint="0.15.0")
        target = self._db(db_name)
        return self._json(
            self._session.post(
                f"{self.base_url}/api/v1/db/{target}/accept-substitution",
                json={"release": release, "database": database},
            )
        )

    def usage(self, after: int = 0) -> dict:
        """The usage log after the cursor ``after``, for whoever runs the engine.

        An engine started with ``usage_log = true`` keeps one line per
        computation on a process of a database with a declared release.
        Returns ``{"boot", "lines", "more"}``: each line carries ``seq``,
        ``at``, ``kind``, ``database``, ``process``, ``heldAs`` (the
        ``activityName``, ``productName`` and ``location`` the database gives
        the process, wire revision 54), ``reader`` and ``counted``, the
        releases the computation is counted for, each with what its publisher
        sees; ``more`` says more lines wait after these. Raises VolcaError
        with a 404 on an engine that keeps no log. Needs wire revision 53.
        """
        self._require_wire(53, "usage", engine_hint="0.15.0")
        return self._json(self._session.get(f"{self.base_url}/api/v1/usage", params={"after": after}))

    def forget_usage(self, boot: str, through: int) -> None:
        """Forget the usage lines collected, up to ``seq`` ``through``.

        ``boot`` is the one :meth:`usage` returned; a cursor from another
        start of the engine raises VolcaError with a 409. Needs wire
        revision 53.
        """
        self._require_wire(53, "forget_usage", engine_hint="0.15.0")
        resp = self._session.delete(
            f"{self.base_url}/api/v1/usage", params={"boot": boot, "through": through}
        )
        if resp.status_code >= 400:
            raise VolcaError(f"forget_usage failed (HTTP {resp.status_code}): {resp.text[:500]}")

    def export_to_file(
        self,
        fmt: str,
        out_path: str,
        db_name: str | None = None,
        *,
        metadata: bool = True,
        package: str | None = None,
        flows_like: FlowsTarget | Sequence[FlowsTarget] | None = None,
        software: str | None = None,
        aggregates: Aggregates | None = None,
        declarations: ComplianceDeclarations | None = None,
    ) -> None:
        """Export a database (see :meth:`export_database`) and write it to a file:
        a zip holding the file and its metadata, or with ``metadata=False`` the file alone.

        A database whose data modify an original's exports only with its
        metadata, and an export under other flow names comes with its renaming
        report, so ``metadata=False`` on either raises VolcaError rather than
        write a zip under the file's name."""
        target = self._db(db_name)
        if not metadata and self._keeps_its_changes_report(target):
            raise VolcaError(
                f"{target} modifies an original's data: it exports only with its metadata, which carry its "
                f"changes report, so {out_path} would hold a zip, not the file alone"
            )
        if not metadata and flows_like is not None:
            raise VolcaError(
                f"an export under other flow names comes with its renaming report, "
                f"so {out_path} would hold a zip, not the file alone: ask for its metadata"
            )
        Path(out_path).write_bytes(
            self.export_database(
                fmt,
                db_name=db_name,
                metadata=metadata,
                package=package,
                flows_like=flows_like,
                software=software,
                aggregates=aggregates,
                declarations=declarations,
            )
        )

    def _keeps_its_changes_report(self, db_name: str) -> bool:
        return any(db.name == db_name and db.keeps_its_changes_report for db in self.list_databases())

    def add_dependency(self, dep_name: str, db_name: str | None = None) -> dict:
        """Declare ``dep_name`` as a dependency of the target database.

        Returns the engine's ``DatabaseSetupInfo`` dict describing the updated
        dependency topology.
        """
        target = self._db(db_name)
        return self._json(
            self._session.post(
                f"{self.base_url}/api/v1/db/{target}/add-dependency/{dep_name}"
            )
        )

    def remove_dependency(self, dep_name: str, db_name: str | None = None) -> dict:
        """Remove ``dep_name`` from the target database's dependencies.

        Returns the updated ``DatabaseSetupInfo`` dict.
        """
        target = self._db(db_name)
        return self._json(
            self._session.post(
                f"{self.base_url}/api/v1/db/{target}/remove-dependency/{dep_name}"
            )
        )

    # -- Upload & staged-database lifecycle --
    #
    # An uploaded database lands *staged*: extracted and format-detected, but
    # not loaded. The path from archive to a usable database is
    #   upload_database → get_setup (see what deps are missing) →
    #   add_dependency (wire each) → finalize_database (build matrices, load).
    # set_data_path picks the data file when the archive holds several.

    def upload_database(
        self,
        source: str | Path | bytes,
        name: str,
        *,
        description: str | None = None,
    ) -> dict:
        """Upload a database archive; stage it under a generated slug.

        ``source`` is a path to a ZIP / CSV / XLSX archive (or its raw
        ``bytes``); ``name`` is the display name. The engine auto-detects the
        format (EcoSpold 1/2, SimaPro CSV, ILCD, OpenLCA JSON-LD, Brightway
        Excel) and stages the database without loading it. A package
        (:meth:`export_database` with ``package="ro-crate"``) is read as one
        from wire revision 50: its export is checked against the digest it
        states and staged with its licence, and the releases it was built on
        become the ``requiredReleases`` of its setup.

        A package of :meth:`package_database` makes its database again with its
        history, from wire revision 152: each database it was written on is
        found here by its release, else by its name, and the upload is refused
        naming those this engine lacks. Nothing is staged: :meth:`load_database`
        replays it. :attr:`DatabaseInfo.arrival` says what was retained.

        Returns the ``UploadResponse`` dict
        (``{"success", "message", "slug", "format"}``); ``slug`` is the name
        every later call targets. Then inspect :meth:`get_setup`, wire missing
        dependencies with :meth:`add_dependency`, and call
        :meth:`finalize_database` to build matrices and load it.

        Raises VolcaError on any rejection (uploads disabled on the plan, size
        cap exceeded, unreadable archive).
        """
        return self._upload(
            "/api/v1/db/upload", source, name, description, "upload_database"
        )

    def ensure_database(self, source: str | Path | bytes, name: str | None = None) -> str:
        """Idempotently make the archive at ``source`` a loaded database.

        The one-call form of the upload lifecycle: match by display name
        (default: the file's stem), upload only when absent, finalize the
        staged copy, load if unloaded. Returns the slug every later call
        targets: run it at the top of a script and it converges on the same
        loaded database every time instead of re-uploading. A match that is
        already loaded, even partially linked, is left untouched.

        A staged copy that is not ready to finalize raises VolcaError naming
        the blocker (missing suppliers, no activities parsed); fix it with
        :meth:`add_dependency` or :meth:`set_data_path`, then
        :meth:`finalize_database`. The gate also holds on re-runs: an upload
        left staged by an earlier failed run goes through the same readiness
        check instead of being loaded half-linked.
        """
        if name is None:
            if isinstance(source, bytes):
                raise VolcaError(
                    "ensure_database: name= is required when source is bytes"
                )
            name = Path(source).stem
        for db in self.list_databases():
            if name in (db.display_name, db.name):
                if db.status == DatabaseStatus.UNLOADED:
                    if db.is_uploaded:
                        self._finalize_when_ready(db.name, name)
                    else:
                        self.load_database(db.name)
                return db.name
        slug = self.upload_database(source, name=name)["slug"]
        self._finalize_when_ready(slug, name)
        return slug

    def _finalize_when_ready(self, slug: str, name: str) -> None:
        """Readiness gate of :meth:`ensure_database`: finalize or refuse.

        Finalizing builds the matrices and loads the database, so a staged
        copy that ``get_setup`` reports not ready raises with the concrete
        blocker instead: a half-linked database silently undercounts and
        the consumer can't tell.

        A closed database that is more than its files (edits, a relink
        mapping, a system model) has no setup to read, and the engine says
        so with a 404: loading it is what brings those back.
        """
        try:
            setup = self.get_setup(slug)
        except VolcaError as err:
            if err.status_code != 404:
                raise
            self.load_database(slug)
            return
        if setup.get("isReady", False):
            self.finalize_database(slug)
            return
        missing = setup.get("missingSuppliers") or []
        if missing:
            blocker = (
                f"missing suppliers {missing!r}; wire them with "
                "add_dependency, then finalize_database"
            )
        elif not setup.get("activityCount"):
            blocker = (
                "no activities parsed; pick the data file with "
                "set_data_path (see availablePaths in get_setup), "
                "then finalize_database"
            )
        else:
            blocker = (
                f"{setup.get('unresolvedLinks')} unresolved links; "
                "inspect get_setup"
            )
        raise VolcaError(
            f"ensure_database: {name!r} (slug {slug!r}) is not ready to "
            f"finalize: {blocker}."
        )

    def get_setup(self, db_name: str | None = None) -> dict:
        """Setup status of a staged or loaded database (``DatabaseSetupInfo``).

        Key fields: ``isReady`` (can it be finalized/loaded), ``missingSuppliers``
        and ``unresolvedLinks`` (unmet cross-database links), ``lostSuppliers``
        (inputs whose supplier was recorded and is gone: they refuse a score,
        and keep no database from being ready; wire revision 169), ``dependencies``
        (declared deps), ``dataPath`` / ``availablePaths`` (the selected data
        file and the alternatives, see :meth:`set_data_path`), ``completeness``,
        and ``supplierAmbiguities``: the inputs several activities of one
        dependency answered equally well, each naming the product asked for,
        the activity linked to and how many tied, so the supplier meant can be
        named rather than guessed (wire revision 23). ``documentation`` is what
        the database says about itself (wire revision 36): under ``export``, the
        tool that wrote the file, its format version, the day, time and project
        it was exported from; under ``systems``, each system description its
        datasets name, and under ``literature`` each literature reference it
        holds, both with a ``name``, ``category``, ``sections`` and ``files``
        (the files it ships, which :meth:`document_file` reads). A SimaPro
        export says all of it; an EcoSpold 1 database lists under
        ``literature`` the sources its datasets cite, and an ILCD package the
        sources it holds; another format leaves
        ``export`` null and both lists empty. ``licence`` is what the database is
        served under (wire revision 41), the shape :meth:`set_licence` takes
        and returns. ``release`` is which published database it is, the shape
        :meth:`set_release` takes, and ``systemModels`` the system models its
        activities state, each once (wire revision 48). ``requiredReleases``
        lists the releases a package was built on (wire revision 50), each with
        its ``state``, satisfied, missing or substituted, and the
        ``databases`` that meet it, or for a missing one those of the same
        name at another version; :meth:`accept_substitution` names another.
        """
        target = self._db(db_name)
        return self._json(self._session.get(f"{self.base_url}/api/v1/db/{target}/setup"))

    def set_data_path(self, path: str, db_name: str | None = None) -> dict:
        """Choose which data file a staged multi-file archive should use.

        ``path`` must be one of the ``availablePaths`` reported by
        :meth:`get_setup`, relative to the upload directory. Returns the
        updated ``DatabaseSetupInfo`` dict.
        """
        target = self._db(db_name)
        return self._json(
            self._session.post(
                f"{self.base_url}/api/v1/db/{target}/set-data-path", json={"path": path}
            )
        )

    def finalize_database(self, db_name: str | None = None) -> dict:
        """Build matrices for a staged database and load it (``ActivateResponse``).

        Call after dependencies resolve (:meth:`get_setup` reports
        ``isReady``). Raises VolcaError if the engine refuses it (e.g.
        unresolved suppliers).
        """
        target = self._db(db_name)
        payload = self._json(
            self._session.post(f"{self.base_url}/api/v1/db/{target}/finalize")
        )
        return self._require_success(payload, "finalize_database")

    def delete_database(self, db_name: str | None = None) -> dict:
        """Delete a database entirely: unload it and remove its uploaded files.

        Returns the ``ActivateResponse`` dict; raises VolcaError if the
        engine refuses it.
        """
        target = self._db(db_name)
        payload = self._json(self._session.delete(f"{self.base_url}/api/v1/db/{target}"))
        return self._require_success(payload, "delete_database")

    def list_presets(self) -> list[Preset]:
        """List classification presets configured in this instance.

        Each :class:`Preset` carries its ``filters`` (list of
        :class:`PresetFilter` triples). Apply by passing ``preset=p.name``
        to filtering endpoints.
        """
        return [Preset.from_json(p) for p in self._call("list_presets")]

    # -- Search --

    def search_activities(
        self,
        name: str | None = None,
        *,
        geo: str | None = None,
        product: str | None = None,
        preset: str | None = None,
        classification: str | None = None,
        classification_value: str | None = None,
        classification_match: MatchModeLike | None = None,
        page: int | None = None,
        page_size: int | None = None,
        limit: int | None = None,
        offset: int | None = None,
        sort: str | None = None,
        order: str | None = None,
        exact: bool = False,
    ) -> SearchResults[Activity]:
        """Search activities in the current database.

        All filters are AND-combined and case-insensitive. ``name`` and
        ``product`` match by substring unless ``exact=True``.

        Returns a paginated :class:`SearchResults`: iterate it to walk
        every match across all pages (subsequent pages fetched on demand),
        or use ``.page(n)`` for explicit page access. ``len(results)`` is
        the server-reported total across all pages.

        Args:
            name: Substring (or exact match) on activity name.
            geo: Geography code (``"FR"``, ``"GLO"``, ``"RoW"``…). Matches that
                location, plus every location inside it (``"US"`` also matches
                ``"US-WECC"``, ``"RER"`` matches ``"FR"``). Which place sits
                inside which comes from the engine's location table, never from
                how a code is spelled, so ``"GL"`` does not match ``"GLO"``;
                ``exact=True`` narrows it to the location itself.
            product: Substring on the reference product name.
            preset: Apply a named classification preset configured in the engine.
            classification: System name (``"ISIC rev.4 ecoinvent"``).
            classification_value: Substring within that system's value.
            classification_match: How ``classification_value`` is compared:
                :class:`MatchMode.CONTAINS` (default, substring),
                :class:`MatchMode.EXACT` (case-insensitive equality) or
                :class:`MatchMode.STARTS_WITH` (a code and those under it). Ignored
                when ``classification`` is unset.
            page: 1-based page number. Must be paired with ``page_size``:
                offset cannot be derived from page alone.
            page_size: Items per page (becomes the wire-level ``limit``).
                Alone (no ``page``) means "page 1 with this size".
            limit: Wire-level cap on returned items. Prefer ``page_size``.
            offset: Wire-level starting index. Prefer ``page`` + ``page_size``.
            sort: Sort key: ``"name"`` or ``"location"``. When set, results
                are ordered lexicographically instead of by relevance.
            order: ``"desc"`` to reverse; ascending otherwise.
            exact: When True, ``name`` and ``product`` are matched exactly.

        Returns:
            :class:`SearchResults[Activity]`, iterable across all pages.
        """
        wire_limit, wire_offset = _resolve_page_args(page, page_size, limit, offset)
        common: dict[str, Any] = dict(
            name=name,
            geo=geo,
            product=product,
            preset=preset,
            classification=classification,
            classification_value=classification_value,
            classification_mode=(
                MatchMode(classification_match).value
                if classification_match is not None
                else None
            ),
            sort=sort,
            order=order,
            exact=exact,
        )

        def fetch(o: int, l: int | None) -> dict:
            return self._call("search_activities", **common, limit=l, offset=o)

        raw = fetch(wire_offset, wire_limit)
        return SearchResults.from_raw(raw, parse=Activity.from_json, fetch=fetch)

    def resolve_activities(
        self,
        names: Iterable[str],
        *,
        by: Literal["name", "product"] = "name",
        geo: str | None = None,
        exact: bool = True,
        limit: int = 5,
        workers: int = 8,
    ) -> dict[str, list[Activity]]:
        """Resolve a batch of names to their matching activities, concurrently.

        One :meth:`search_activities` call per unique name, fanned out over
        ``workers`` threads on the client's HTTP session. This replaces the
        two patterns scripts keep hand-rolling: downloading the whole
        database to build a name→process_id dict, and per-name thread pools.

        The result maps every input name to its matches: the mapping is
        total, so misses are visible, never silently dropped:

        * ``[]``: no match; the name does not resolve.
        * one :class:`Activity`: unambiguous; ``matches[0].process_id``.
        * several: ambiguous (same name across geographies or products);
          disambiguate with ``geo=`` or inspect the candidates.

        With ``exact=False`` matches are relevance-ranked (best first), so
        ``matches[0]`` is the engine's best fuzzy guess.

        Args:
            names: Names to resolve. Duplicates are searched once.
            by: Match against activity ``"name"`` or reference ``"product"``.
            geo: Restrict every search to one geography code.
            exact: Exact (default) or substring/ranked matching.
            limit: Maximum candidates returned per name.
            workers: Concurrent searches.

        Returns:
            ``{name: matches}`` for every input name, in input order.
        """
        if by not in ("name", "product"):
            raise VolcaError(f"by= must be 'name' or 'product', got {by!r}")
        unique = list(dict.fromkeys(names))
        if not unique:
            return {}

        def search(n: str) -> list[Activity]:
            kwargs: dict[str, Any] = {by: n}
            matches = self.search_activities(
                **kwargs, geo=geo, exact=exact, limit=limit
            ).results
            if exact:
                # Engines released before the product filter honored exact=
                # return substring matches; re-check equality (same casefold
                # rule as the engine) so a near-miss never resolves silently.
                want = n.casefold()
                field = "activity_name" if by == "name" else "product_name"
                matches = [a for a in matches if getattr(a, field).casefold() == want]
            return matches

        with ThreadPoolExecutor(max_workers=min(workers, len(unique))) as pool:
            return dict(zip(unique, pool.map(search, unique)))

    def search_flows(
        self,
        query: str | None = None,
        *,
        kind: str | None = None,
        page: int | None = None,
        page_size: int | None = None,
        limit: int | None = None,
        offset: int | None = None,
        sort: str | None = None,
        order: str | None = None,
    ) -> SearchResults[Flow]:
        """Search flows in the current database.

        Three kinds of flow answer, and :attr:`Flow.kind` says which each one
        is: a technosphere product one activity makes and another consumes, a
        biosphere substance exchanged with nature, or a waste.

        Returns a paginated :class:`SearchResults[Flow]`: iterate to walk
        every match across all pages, or use ``.page(n)`` for explicit
        access. See :meth:`search_activities` for the pagination contract.

        Args:
            query: Words matched case-insensitively against flow names and
                synonyms. Every word must appear, in any order, and a word
                matches inside a longer one (``chlor`` finds
                ``Trichloroethane``). Punctuation separates words, so
                ``water fossil`` and ``water, fossil`` search alike. With no
                ``sort`` asked for, names carrying the query as typed come
                first. An empty query returns nothing.
            kind: Keep only these kinds: ``"technosphere"``, ``"biosphere"``
                or ``"waste"``. Omit for all three. Name several separated by
                commas, as in ``"biosphere,waste"``, which is what is
                exchanged with nature or discarded and the bucket
                :meth:`count_search_matches` reports as ``flows``. One kind
                needs engine wire revision 9: an older engine would drop the
                filter and answer with every kind. Several need revision 19,
                where an older engine reads the whole value as one name and
                refuses it. Either way the request is refused here first, with
                a message naming the revision, rather than sent.
            page / page_size: Web-style pagination; convert to wire-level
                ``offset`` / ``limit``.
            limit / offset: Wire-level escape hatch.
            sort: Sort key: ``"name"`` (default), ``"category"``, or ``"unit"``.
            order: ``"desc"`` to reverse; ascending otherwise.
        """
        if kind is not None:
            self._require_wire(9, "search_flows(kind=...)", engine_hint="0.10.0")
            if "," in kind:
                self._require_wire(
                    19, "search_flows(kind=...) naming several kinds", engine_hint="0.13.0"
                )
        wire_limit, wire_offset = _resolve_page_args(page, page_size, limit, offset)

        def fetch(o: int, l: int | None) -> dict:
            return self._call(
                "search_flows", q=query, kind=kind, sort=sort, order=order, limit=l, offset=o
            )

        raw = fetch(wire_offset, wire_limit)
        return SearchResults.from_raw(raw, parse=Flow.from_json, fetch=fetch)

    def count_search_matches(self, query: str) -> SearchCounts:
        """How many processes, products and flows a query matches.

        One call rather than three searches, for a search box that labels its
        tabs with counts. The three are disjoint and together cover the
        database.

        Args:
            query: The search term. Required: an empty box has nothing to
                count, and the engine refuses a blank one rather than
                answering three zeros, which would read as "this database has
                nothing".
        """
        self._require_wire(17, "count_search_matches", engine_hint="0.13.0")
        return SearchCounts.from_json(self._call("count_search_matches", q=query))

    def list_classifications(self) -> list[ClassificationSystem]:
        """List classification systems and their values for the current database.

        ``ClassificationSystem.activity_count`` tells how widely each system
        is populated, useful for picking a filter dimension with enough
        signal.
        """
        return [ClassificationSystem.from_json(c) for c in self._call("list_classifications")]

    # -- Activity details --

    def get_activity(self, process_id: str) -> ActivityDetail:
        """Fetch an activity's full detail.

        Returns a typed ActivityDetail. Use ``act.inputs`` / ``act.outputs`` /
        ``act.technosphere_inputs`` to filter exchanges instead of walking
        ``act.exchanges`` directly.
        """
        return ActivityDetail.from_json(self._call("get_activity", process_id=process_id))

    def get_inputs(self, process_id: str) -> list[Exchange]:
        """Return the input exchanges of an activity (richer metadata than ``get_activity``).

        Uses a direct HTTP call because ``/inputs`` has no operationId
        (it's a non-Resources auxiliary endpoint).
        """
        raw = self._json(
            self._session.get(
                f"{self.base_url}/api/v1/db/{self.db}/activity/{process_id}/inputs"
            )
        )
        return [parse_exchange_detail(e) for e in raw]

    def get_outputs(self, process_id: str) -> list[Exchange]:
        """Return the output exchanges of an activity. See :meth:`get_inputs` for notes."""
        raw = self._json(
            self._session.get(
                f"{self.base_url}/api/v1/db/{self.db}/activity/{process_id}/outputs"
            )
        )
        return [parse_exchange_detail(e) for e in raw]

    # -- Supply chain --

    def get_supply_chain(
        self,
        process_id: str,
        *,
        name: str | None = None,
        location: str | None = None,
        limit: int | None = None,
        min_quantity: float | None = None,
        max_depth: int | None = None,
        preset: str | None = None,
        classification_filters: list[ClassificationFilter] | None = None,
        sort: str | None = None,
        order: str | None = None,
        substitutions: list[SubstitutionLike] | None = None,
        parameters: list[ParameterValue] | None = None,
        include_edges: bool | None = None,
    ) -> SupplyChain:
        """Get the flat supply chain of an activity.

        Returns a :class:`SupplyChain`. Check ``result.has_more`` to detect
        when ``limit`` truncated ``entries`` below ``filtered_activities``:
        further downstream analysis on a truncated chain would be wrong
        without flagging the gap.

        Each entry carries its own ``unit``, and entries do not share one: it
        is the producing activity's reference-product unit, which is not
        always the unit written on the exchange that consumes it. Read it off
        the entry rather than off the activity you started from.

        Every ``quantity_per_unit`` is for one unit of the root's reference
        product (``functional_unit``), whatever amount the root declares;
        ``min_quantity`` drops the entries whose absolute value is at or below
        it.

        Args:
            max_depth: Max hops from root. 1 = direct inputs only.
            classification_filters: Restrict entries to those matching any
                of the given ClassificationFilter triples. Multiple filters
                are AND-combined by the server.
            sort: Sort key: ``"name"``, ``"location"``, ``"unit"``,
                ``"depth"``, ``"consumers"``, or ``"amount"``. Default
                orders by descending absolute quantity.
            order: ``"desc"`` to reverse; ascending otherwise.
            substitutions: When provided, the call is upgraded to POST and
                the scaling vector is recomputed with the substituted
                suppliers. Accepts :class:`Substitution` (preferred) or the
                legacy ``{"from", "to", "consumer"}`` dict form; ``consumer``
                is optional: omit it for a global swap.
            parameters: Values for input parameters: the amounts whose
                formulas read them are computed again for this call, and the
                substitutions are made on the database at those values.
        """
        classifications = [f.system for f in classification_filters or []]
        classification_values = [f.value for f in classification_filters or []]
        classification_modes = [f.mode.value for f in classification_filters or []]
        raw = self._call(
            "get_supply_chain",
            process_id=process_id,
            name=name,
            location=location,
            limit=limit,
            min_quantity=min_quantity,
            max_depth=max_depth,
            preset=preset,
            classification=classifications or None,
            classification_value=classification_values or None,
            classification_mode=classification_modes or None,
            sort=sort,
            order=order,
            include_edges=include_edges,
            substitutions=substitutions,
            parameters=parameters,
        )
        return SupplyChain.from_json(raw)

    # -- Aggregate primitive --

    def aggregate(
        self,
        process_id: str,
        scope: AggregateScope | str,
        *,
        is_input: bool | None = None,
        max_depth: int | None = None,
        filter_name: str | None = None,
        filter_name_not: list[str] | str | None = None,
        filter_unit: str | None = None,
        preset: str | None = None,
        filter_classification: list[ClassificationFilter] | None = None,
        filter_target_name: str | None = None,
        filter_consumer: str | None = None,
        filter_consumer_not: list[str] | str | None = None,
        filter_is_reference: bool | None = None,
        filter_exchange_type: str | None = None,
        group_by: str | None = None,
        aggregate: AggregateOp | str | None = None,
    ) -> AggregateResult:
        """SQL-group-by aggregation over direct exchanges, supply chain, or biosphere flows.

        Every scope counts for one unit of the activity's reference product
        (``functional_unit`` of the result), so the ``direct`` exchanges are
        the dataset's amounts divided by what the process makes net of what it
        consumes of its own product, as every other scope divides them: the
        totals and the groups are ``filtered_total_per_unit`` and
        ``quantity_per_unit``.

        Args:
            scope: :class:`AggregateScope` member (``DIRECT`` / ``SUPPLY_CHAIN``
                / ``BIOSPHERE`` / ``CONSUMPTION``) or the equivalent wire
                string. Strings are accepted for one-liner ergonomics but
                bypass static checking. ``CONSUMPTION`` rows are scaled
                technosphere edges: use it for "total X consumed upstream"
                questions. Net electricity without grid double counting::

                    aggregate(pid, "consumption", filter_name="electricity",
                              filter_consumer_not=["electricity"])

                Grass eaten by cattle across the whole chain::

                    aggregate(pid, "consumption", filter_name="grass",
                              filter_consumer="cattle")
            filter_consumer: substring match on the consuming activity's name
                (``CONSUMPTION`` scope only).
            filter_consumer_not: exclude edges whose consumer name contains
                any of these substrings (list or comma-separated string).
                Items always split on commas on the wire, so a name that
                itself contains a comma ("electricity production, hard
                coal") becomes two independent substrings; use a
                comma-free fragment of the name instead.
            filter_exchange_type: ``"technosphere"``, ``"biosphere"`` or
                ``"waste"`` keeps that kind of exchange only (``DIRECT`` scope only).
            group_by: omit for a single-bucket result (just the totals).
                Supported keys: ``"name"``, ``"flow_id"``, ``"name_prefix"``,
                ``"unit"``, ``"location"``, ``"target_name"``,
                ``"consumer_name"`` (``CONSUMPTION`` scope),
                ``"classification.<system>"``.
            aggregate: :class:`AggregateOp` member or wire string
                (``"sum_quantity"`` by default, ``"count"``, or ``"share"``).
        """
        # filter_classification goes over the wire as "System=Value[:exact|:starts-with]" strings.
        if filter_classification:
            filter_strings = [
                f"{f.system}={f.value}" + ("" if f.mode is MatchMode.CONTAINS else f":{f.mode.value}")
                for f in filter_classification
            ]
        else:
            filter_strings = None
        # filter_name_not: accept list or comma-string, send as comma-string.
        if isinstance(filter_name_not, list):
            filter_name_not_csv: str | None = ",".join(filter_name_not)
        else:
            filter_name_not_csv = filter_name_not
        if isinstance(filter_consumer_not, list):
            filter_consumer_not_csv: str | None = ",".join(filter_consumer_not)
        else:
            filter_consumer_not_csv = filter_consumer_not
        raw = self._call(
            "aggregate",
            process_id=process_id,
            scope=scope,
            is_input=is_input,
            max_depth=max_depth,
            filter_name=filter_name,
            filter_name_not=filter_name_not_csv,
            filter_unit=filter_unit,
            preset=preset,
            filter_classification=filter_strings,
            filter_target_name=filter_target_name,
            filter_consumer=filter_consumer,
            filter_consumer_not=filter_consumer_not_csv,
            filter_is_reference=filter_is_reference,
            filter_exchange_type=filter_exchange_type,
            group_by=group_by,
            aggregate=aggregate,
        )
        return AggregateResult.from_json(raw)

    # -- Consumers (reverse supply chain) --

    def get_consumers(
        self,
        process_id: str,
        *,
        name: str | None = None,
        location: str | None = None,
        product: str | None = None,
        preset: str | None = None,
        classification_filters: list[ClassificationFilter] | None = None,
        page: int | None = None,
        page_size: int | None = None,
        limit: int | None = None,
        offset: int | None = None,
        max_depth: int | None = None,
        sort: str | None = None,
        order: str | None = None,
        include_edges: bool = False,
    ) -> ConsumersResponse:
        """Find all activities that transitively consume this supplier.

        Args:
            max_depth: Max hops from supplier. 1 = direct consumers only.
            classification_filters: ClassificationFilter entries restricting
                the results. Multiple filters are AND-combined by the server.
                Mode is a :class:`MatchMode` member.
            sort: Sort key: ``"name"``, ``"location"``, ``"product"``,
                ``"amount"``, or ``"unit"``. Default orders by depth.
            order: ``"desc"`` to reverse; ascending otherwise.
            include_edges: When True, the response carries every technosphere
                edge whose endpoints are both reachable from the supplier.
                Callers can walk these to reconstruct supplier→consumer paths
                without a second ``get_path_to`` round-trip.

        Returns a :class:`ConsumersResponse` whose ``consumers`` attribute is
        a :class:`SearchResults[ConsumerResult]` (iterate it to walk every
        consumer across all pages) and whose ``edges`` attribute carries
        the traversal subgraph (empty by default).
        """
        classifications = [f.system for f in classification_filters or []]
        classification_values = [f.value for f in classification_filters or []]
        classification_modes = [f.mode.value for f in classification_filters or []]
        wire_limit, wire_offset = _resolve_page_args(page, page_size, limit, offset)
        common: dict[str, Any] = dict(
            process_id=process_id,
            name=name,
            location=location,
            product=product,
            preset=preset,
            classification=classifications or None,
            classification_value=classification_values or None,
            classification_mode=classification_modes or None,
            max_depth=max_depth,
            sort=sort,
            order=order,
            include_edges=include_edges,
        )

        def fetch(o: int, l: int | None) -> dict:
            return self._call("get_consumers", **common, limit=l, offset=o)

        raw = fetch(wire_offset, wire_limit)
        return ConsumersResponse.from_json(raw, fetch=fetch)

    def get_path_to(self, process_id: str, target: str) -> PathResult:
        """Find the shortest upstream path from process to first activity whose name matches target.

        Returns a PathResult whose path is ordered root → target. Each step
        includes cumulative_quantity_per_unit, scaling_factor, and (except the
        root) local_step_ratio. The quantities are for one unit of the root's
        reference product, the ``functional_unit`` of the result, whatever
        amount the root declares.
        """
        return PathResult.from_json(
            self._call("get_path_to", process_id=process_id, target=target)
        )

    # -- Comparison --

    def compare_activities(
        self,
        process_id: str,
        other_process_id: str,
        *,
        other_database: str | None = None,
    ) -> ActivityComparison:
        """Compare one activity with another, exchange by exchange.

        ``other_database`` names the loaded database holding the other
        activity when it is not this one, which is how an adapted copy is held
        against the dataset it was adapted from. A result whose ``identical``
        is True says the two activities say the same thing.
        """
        self._require_wire(25, "compare_activities", engine_hint="0.13.0")
        return ActivityComparison.from_json(
            self._call(
                "compare_activities",
                process_id=process_id,
                other_process_id=other_process_id,
                other_database=other_database,
            )
        )

    def compare_variants(
        self,
        process_ids: Sequence[str],
        *,
        unit: str | None = None,
        db_name: str | None = None,
    ) -> dict:
        """Several processes of one database side by side, per one unit of
        product, and the lines of one that do not follow the others::

            table = client.compare_variants(furnaces)["table"]
            for question in table["asked"].get("questions", []):
                name = table["processes"][question["process"]]["activityName"]
                finding = question["finding"]
                if finding["tag"] == "LinesOff":
                    for off in finding["lines"]:
                        print(name, off["line"]["flowName"], off["amount"], off["expected"])

        ``expected`` is what the other processes would give that line. Where
        the numbers do not say which of two lines is off, the tag is
        ``CannotTell``, and each line has ``here`` and ``elsewhere``, its
        proportion with the line in ``against``. It is a question, never an
        error: read the source before correcting anything. Nothing is asked
        of too few processes, and ``asked`` then says how many are ``needed``.

        ``lines`` is every input, emission and other product, with the amount
        of each process in the order of ``processes``, ``None`` where it has no
        such line. ``unit`` is the one the products are put per: by default,
        the one of the measure most of them share. ``setApart`` holds the
        processes that are not in the table, with the reason; ``repeated``,
        ``notFound`` and ``invalid`` the ids that are not either. ``table`` is
        ``None`` when no process is left. Needs wire revision 173.
        """
        self._require_wire(173, "compare_variants", engine_hint="0.22.0")
        body: dict[str, Any] = {"processIds": list(process_ids)}
        if unit is not None:
            body["unit"] = unit
        return self._call("compare_variants", body=body, db_name=self._db(db_name))

    def explain_score_difference(
        self,
        process_id: str,
        other_process_id: str,
        *,
        method: str,
        other_database: str | None = None,
        collection: str | None = None,
        limit: int | None = None,
        exclude_long_term: bool = False,
        open: tuple[tuple[str, str], tuple[str, str]] | None = None,
    ) -> ScoreDifference:
        """Why one process's score differs from another's, for one impact category.

        ``method`` is the impact category's id; a scoring set's total is not
        split. ``other_database`` names the loaded database holding the other
        process when it is not this one, and ``collection`` the method
        collection the impact category is read from (when omitted, the only
        loaded one that carries it, refused when several do; the answer names
        the one used). The gap is split onto the lines the two processes pair, as
        :meth:`compare_activities` pairs them; a line on both sides splits into
        what its amount changed and what its supplier changed. ``limit``
        (default 20) keeps the largest parts and sums the rest in ``others``;
        ``exclude_long_term`` is as in :meth:`score_activities`.

        A split part whose two suppliers differ carries an ``open``: ask again
        with ``open=part.open.pair`` to split those two suppliers' own gap,
        weighed on the same two roots. ``open`` is
        ``((database, process_id), (other_database, other_process_id))``.
        """
        self._require_wire(151, "explain_score_difference", engine_hint="0.21.0")
        (open_database, open_process), (other_open_database, other_open_process) = open or ((None, None), (None, None))
        return ScoreDifference.from_json(
            self._call(
                "explain_score_difference",
                process_id=process_id,
                other_process_id=other_process_id,
                method=method,
                other_database=other_database,
                collection=collection,
                limit=limit,
                exclude_long_term=exclude_long_term or None,
                open_database=open_database,
                open_process_id=open_process,
                other_open_database=other_open_database,
                other_open_process_id=other_open_process,
            )
        )

    def changes_present(
        self,
        process_id: str,
        *,
        summary: list[dict] | None = None,
        exchanges: list[dict] | None = None,
        db_name: str | None = None,
    ) -> dict:
        """Whether an activity already holds each change it is given.

        ``summary`` and ``exchanges`` are changes as a comparison writes them
        on the wire, such as the ``summary`` and ``exchanges`` of
        ``call("compare_activities", ...)``: a change made against one version
        of an activity, looked for in a later one. Returns
        ``{"summary": [...], "exchanges": [...]}``, one answer per change in
        the order given: ``"present"`` (it says what the change made it say,
        or no longer holds a removed line), ``"absent"`` (it still says what
        the change replaced), ``"different"`` or ``"line-gone"`` (the line is
        not there to judge, or several answer to its name). Needs wire
        revision 57.
        """
        self._require_wire(57, "changes_present", engine_hint="0.15.0")
        target = self._db(db_name)
        return self._json(
            self._session.post(
                f"{self.base_url}/api/v1/db/{target}/activity/{process_id}/changes-present",
                json={"summary": summary or [], "exchanges": exchanges or []},
            )
        )

    def apply_changes(
        self,
        process_id: str,
        *,
        summary: list[dict] | None = None,
        exchanges: list[dict] | None = None,
        note: str | None = None,
        source: dict | None = None,
        db_name: str | None = None,
    ) -> dict:
        """Make an activity say each change it is given that it does not say yet.

        ``summary`` and ``exchanges`` are changes as a comparison writes them,
        as for :meth:`changes_present`. A change applies only where the
        activity still says what it replaced. Returns
        ``{"summary": [...], "exchanges": [...]}``, one outcome per change in
        the order given, each ``{"outcome": ...}``: ``"applied"``,
        ``"present"``, ``"different"``, ``"line-gone"``, or
        ``"not-applicable"`` with the ``"reason"`` no edit can make it. Needs
        wire revision 60.

        ``note`` says why, in a sentence: it is kept in the database's history
        (:meth:`database_history`) and in the changes report its export
        carries. Needs wire revision 79.

        ``source`` says where the figures come from, as ``{"document": ...,
        "page": 7, "passage": ...}`` (page and passage are optional): it is
        kept beside the reason. Needs wire revision 111.
        """
        self._require_wire(60, "apply_changes", engine_hint="0.15.0")
        target = self._db(db_name)
        return self._json(
            self._session.post(
                f"{self.base_url}/api/v1/db/{target}/activity/{process_id}/apply-changes",
                json={"summary": summary or [], "exchanges": exchanges or [], **self._stated(note, source, "apply_changes")},
            )
        )

    def compare_databases(
        self, other_database: str, *, limit: int | None = None
    ) -> DatabaseComparison:
        """Compare this database with another loaded one, usually its next version.

        Activities pair in a cascade: the same process id, then the same names
        at the same location, then the same reference product at the same
        location from the same kind of activity. Each changed pair says which
        in ``matched_on``, and a key several activities answer to is listed in
        ``ambiguous`` rather than paired. ``limit`` keeps the first entries of
        each list; the counts always cover them all.
        """
        self._require_wire(25, "compare_databases", engine_hint="0.13.0")
        return DatabaseComparison.from_json(
            self._call("compare_databases", other_database=other_database, limit=limit)
        )

    def compare_method_collections(
        self,
        collection: str,
        other_collection: str,
        *,
        pairs: list[str] | None = None,
        category: str | None = None,
        limit: int | None = None,
    ) -> dict:
        """Compare two loaded method collections, category by category.

        Categories pair on their name, then on their impact category; ``pairs``
        settles the others, each written ``"base=other"``. Within a pair,
        factors pair by flow identifier, name, synonym class, CAS number, then
        pattern prefix, at one direction, compartment and location.
        ``category`` compares only the pair whose base category has that name,
        much faster than comparing them all. ``limit`` keeps the first entries
        of each list of each category; the counts cover them all.
        """
        if category is None:
            self._require_wire(31, "compare_method_collections", engine_hint="0.15.0")
        else:
            self._require_wire(32, "compare_method_collections(category=...)", engine_hint="0.15.0")
        return self._call(
            "compare_method_collections",
            collection=collection,
            other_collection=other_collection,
            pairs=pairs,
            category=category,
            limit=limit,
        )

    def profile_method_collection(self, collection: str) -> dict:
        """What each impact category of a loaded method collection holds.

        For each category: the factors per medium, how many are written for
        one location (and how many carry it at the end of their name, as
        ``"Ammonia, FR"``), how many locations, zero factors, pattern rows,
        and the duplicates, the factors one key answers to at one place.
        Compartments and locations are read as ``compare_method_collections``
        reads them.
        """
        self._require_wire(33, "profile_method_collection", engine_hint="0.15.0")
        return self._call("profile_method_collection", collection=collection)

    # -- Tree (SPA-only endpoint, no operationId, direct HTTP) --

    def get_tree(self, process_id: str) -> dict:
        """Fetch the recursive activity tree used by the analysis SPA.

        ``/tree`` has no operationId in the OpenAPI spec; it's kept for the
        SPA's lazy-expanding graph widget and intentionally not exposed as
        a Resource. Included here as a direct HTTP call for scripts that
        need the same shape.
        """
        return self._json(
            self._session.get(
                f"{self.base_url}/api/v1/db/{self.db}/activity/{process_id}/tree"
            )
        )

    # -- Inventory & impacts --

    def get_inventory(
        self,
        process_id: str,
        *,
        flow: str | None = None,
        limit: int | None = None,
        substitutions: list[SubstitutionLike] | None = None,
        parameters: list[ParameterValue] | None = None,
    ) -> InventoryResult:
        """Compute the life-cycle inventory (cumulative biosphere flows) for an activity.

        Returns an :class:`InventoryResult` with the per-elementary-flow
        totals for one unit of the activity's reference product, its
        ``functional_unit``. Use :meth:`get_impacts` to apply a
        characterization method to the inventory; use :meth:`aggregate` with ``scope="biosphere"``
        for grouped views.

        Args:
            flow: Keep the flows whose name answers this query, read the way
                :meth:`search_flows` reads it, synonyms included.
            limit: Keep this many flows, largest in absolute quantity first.
                Without it, every flow is returned. The statistics cover the
                whole inventory either way.
            substitutions: Upstream supplier swaps; see :meth:`get_supply_chain`.
            parameters: Values for input parameters; see :meth:`get_supply_chain`.
        """
        if flow is not None or limit is not None:
            # An older engine's route declares neither, so the call would be refused here without saying why.
            self._require_wire(67, "get_inventory(flow=..., limit=...)", engine_hint="0.16.0")
        return InventoryResult.from_json(
            self._call(
                "get_inventory",
                process_id=process_id,
                flow=flow,
                limit=limit,
                substitutions=substitutions,
                parameters=parameters,
            )
        )

    def get_impacts(
        self,
        process_id: str,
        method_id: str,
        *,
        collection: str | None = None,
        top_flows: int | None = None,
        substitutions: list[SubstitutionLike] | None = None,
        parameters: list[ParameterValue] | None = None,
    ) -> LCIAResult:
        """Compute the LCIA score for a single impact category on an activity.

        Use :meth:`get_impacts_batch` to retrieve every category in a method
        collection at once (and any configured scoring sets).

        Args:
            method_id: A method UUID, or the method's name ("Water use");
                a name is resolved against the engine's loaded methods.
            collection: Method collection name. Left out, it is read off the
                resolved method, so the caller needs to know only the method.
            top_flows: Max top contributing flows to return (default 5).
            substitutions: Upstream supplier swaps; see :meth:`get_supply_chain`.
            parameters: Values for input parameters; see :meth:`get_supply_chain`.
        """
        collection, method_id = self._resolve_method(method_id, collection)
        return LCIAResult.from_json(
            self._call(
                "get_impacts",
                process_id=process_id,
                collection=collection,
                method_id=method_id,
                top_flows=top_flows,
                substitutions=substitutions,
                parameters=parameters,
            )
        )

    def get_impacts_batch(
        self,
        process_id: str,
        *,
        collection: str | None = None,
        substitutions: list[SubstitutionLike] | None = None,
        exclude_long_term: bool | None = None,
        parameters: list[ParameterValue] | None = None,
        exchange_contributions: bool = False,
        top_flows: int | None = None,
    ) -> LCIABatchResult:
        """Compute LCIA for every impact category in a collection, in one call.

        The response carries the per-method :class:`LCIAResult` list plus any
        formula-based scoring sets declared in the engine config (PEF, ECS…).
        ``scoring_indicators`` gives the per-variable breakdown of each
        scoring set, pre-multiplied by the set's ``displayMultiplier``.
        ``exclude_long_term`` drops long-term emissions before scoring, the
        same switch :meth:`score_activities` carries. ``parameters`` gives
        values for input parameters, as :meth:`get_supply_chain` takes them.
        ``exchange_contributions=True`` gives each result the
        :attr:`LCIAResult.exchange_contributions` of the activity's own lines,
        which add up to its score, to group into stages; it is refused with
        ``substitutions``, and scoring-set scores are not split by line.
        ``top_flows`` sets how many top contributing flows each result lists
        (5 when left out, or the engine's limit when lower; 0 for none).

        Left without a ``collection``, the call runs against the only loaded
        one, and refuses when several are loaded rather than picking one.

        Uses a direct HTTP call: the batch endpoint has no operationId in the
        OpenAPI spec (the dispatcher primary is the single-method variant), so
        this wrapper bypasses ``_call`` and builds the URL itself.
        """
        if not self.db:
            raise VolcaError(
                "get_impacts_batch requires a database; construct Client(db=...)."
            )
        collection = self._resolve_collection(collection)
        if parameters:
            self._require_wire(66, "get_impacts_batch(parameters=...)", engine_hint="0.16.0")
        if exchange_contributions:
            self._require_wire(70, "get_impacts_batch(exchange_contributions=True)", engine_hint="0.16.0")
        if top_flows is not None:
            self._require_wire(127, "get_impacts_batch(top_flows=...)", engine_hint="0.20.0")
        url = (
            f"{self.base_url}/api/v1/db/{self.db}/activity/{process_id}"
            f"/impacts/{collection}"
        )
        params = (
            {}
            if exclude_long_term is None
            else {"exclude-long-term": _format_query_value(exclude_long_term)}
        )
        if exchange_contributions:
            params["exchange-contributions"] = _format_query_value(True)
        if top_flows is not None:
            params["top-flows"] = str(top_flows)
        if substitutions or parameters:
            r = self._session.post(
                url, json=_substitution_body(substitutions, parameters), params=params
            )
        else:
            r = self._session.get(url, params=params)
        return LCIABatchResult.from_json(self._json(r))

    def compute_sensitivity(
        self,
        process_id: str,
        method_id: str,
        perturbations: list[dict],
        *,
        collection: str | None = None,
    ) -> SensitivityResult:
        """How much one impact score moves when technosphere links are perturbed.

        Each perturbation is a dict
        ``{"consumer": pid, "supplier": pid, "delta": -0.05, "label"?: str}``:
        ``delta`` is *relative* (the coefficient becomes ``a * (1 + delta)``,
        so ``-1.0`` removes the link). Returns the ``baseline`` :class:`LCIAResult`
        plus one :class:`PerturbedResult` per perturbation, each carrying
        either the perturbed impact and its delta, or an ``error`` string when
        that perturbation could not be resolved. ``method_id`` takes a method
        name as well as a UUID, and ``collection`` is read off the resolved
        method unless you pin it.
        """
        collection, method_id = self._resolve_method(method_id, collection)
        return SensitivityResult.from_json(
            self._call(
                "compute_sensitivity",
                process_id=process_id,
                collection=collection,
                method_id=method_id,
                body={"perturbations": perturbations},
            )
        )

    def score_activities(
        self,
        process_ids: list[str],
        *,
        collection: str | None = None,
        top_flows: int | None = None,
        exclude_long_term: bool | None = None,
        parameter_sets: list[list[ParameterValue]] | None = None,
    ) -> BatchScores:
        """Score many processes in one call (every category of a collection each).

        Returns a :class:`BatchScores`: ``results`` holds one
        :class:`ScoredActivity` per process the engine could compute, while
        ``not_found`` / ``invalid`` list the ids it could not resolve and
        ``unsolvable`` those it has no answer for, each with why; inspect
        them, a partial result is not an error. ``top_flows`` caps the top
        contributors per category; ``exclude_long_term`` drops long-term
        emissions from the totals. Left without a ``collection``, the call runs
        against the only loaded one, and refuses when several are loaded rather
        than picking one. ``parameter_sets`` scores every process once at each
        set of :class:`ParameterValue`, set after set; each
        :class:`ScoredActivity` then carries the position of its set in
        ``parameter_set``.
        """
        collection = self._resolve_collection(collection)
        body: dict = {"processIds": process_ids}
        if parameter_sets:
            self._require_wire(68, "score_activities(parameter_sets=...)", engine_hint="0.16.0")
            body["parameterSets"] = [[v.to_wire() for v in values] for values in parameter_sets]
        return BatchScores.from_json(
            self._call(
                "score_activities",
                collection=collection,
                top_flows=top_flows,
                exclude_long_term=exclude_long_term,
                body=body,
            )
        )

    def run_monte_carlo(
        self,
        process_ids: list[str],
        *,
        seed: int,
        iterations: int,
        first_iteration: int = 0,
        draws: bool = False,
        collection: str | None = None,
    ) -> MonteCarloResult:
        """How uncertain the scores of these processes are (Monte Carlo).

        Each iteration draws every exchange that states a distribution, in the
        database and in every database its chain reaches, then scores every
        category of the collection; exchanges without one and characterization
        factors stay fixed. Returns a :class:`MonteCarloResult`: per process,
        the deterministic score, the coverage, and the statistics of the valid
        iterations; with ``draws=True``, each valid iteration's scores too.

        ``seed`` (at most 2**53 - 1) and the iteration numbers fix the draws:
        the same call gives the same result on the same engine and data. The
        engine caps the iterations of one call and says its cap when refusing;
        ask a longer run in slices, the next one starting at
        ``first_iteration`` where the previous stopped.
        ``iterations=0`` gives the deterministic scores and the coverage alone.
        """
        self._require_wire(141, "run_monte_carlo", engine_hint="0.21.0")
        collection = self._resolve_collection(collection)
        body: dict = {"processIds": process_ids, "seed": seed, "iterations": iterations, "firstIteration": first_iteration, "draws": draws}
        return MonteCarloResult.from_json(self._call("run_monte_carlo", collection=collection, body=body))

    def score_table(
        self,
        process_ids: list[str],
        *,
        collection: str | None = None,
        chunk: int = 100,
        workers: int = 8,
        exclude_long_term: bool | None = None,
    ) -> list[dict]:
        """Score many processes into one flat row each, in the order given.

        A row holds ``process_id``, ``activity_name``, ``product_amount`` and
        ``product_unit`` (the reference each score is per one unit of), each
        method's score under the method's name (not its category, which
        several methods share: four climate change methods in EF 3.1), and each scoring set's
        scores under the set's then the score's name: ``"ECS total"`` for a
        set declared with a ``total`` formula, ``"ECS Single score"`` for one
        built with :meth:`create_scoring_set`. The ids go in batches of ``chunk`` (a hosted engine caps a
        batch), ``workers`` at a time. ``exclude_long_term`` is as in
        :meth:`score_activities`. Raises VolcaError naming every id the
        engine did not score.
        """
        rows, unscored = self._scored_rows(process_ids, collection, chunk=chunk, workers=workers, exclude_long_term=exclude_long_term)
        if unscored:
            raise VolcaError(f"the engine did not score {unscored}")
        return rows

    def _scored_rows(
        self,
        process_ids: list[str],
        collection: str | None,
        *,
        chunk: int,
        workers: int,
        exclude_long_term: bool | None = None,
    ) -> tuple[list[dict], list[str]]:
        """The rows of :meth:`score_table`, and the ids the engine did not score."""
        collection = self._resolve_collection(collection)
        batches = [process_ids[i : i + chunk] for i in range(0, len(process_ids), chunk)]
        with ThreadPoolExecutor(workers) as pool:
            scored = list(pool.map(lambda ids: self.score_activities(ids, collection=collection, top_flows=0, exclude_long_term=exclude_long_term), batches))
        unscored = [pid for b in scored for pid in b.not_found + b.invalid + b.unscorable + [u.process_id for u in b.unsolvable] + [r.process_id for r in b.refused]]
        return [
            {
                "process_id": s.process_id,
                "activity_name": s.activity_name,
                "product_amount": s.product_amount,
                "product_unit": s.product_unit,
            }
            | {r.method_name: r.score for r in s.impacts.results}
            | {
                f"{name} {score}": value
                for name, scores in s.impacts.scoring_results.items()
                for score, value in scores.items()
            }
            for b in scored
            for s in b.results
        ], unscored

    def compare_methods(
        self,
        left_collection: str,
        right_collection: str,
        process_ids: list[str],
        *,
        forced: dict[str, str] | None = None,
        chunk: int = 100,
        workers: int = 8,
    ) -> MethodComparison:
        """Score this database's processes under two collections and pair their categories.

        Only the method varies: the database, and so every activity and its
        reference, is the same on both sides. Categories pair as in
        :func:`volca.compare_scores.pair_categories`, ``forced`` first; each
        pair's points are ``(left score, right score)`` per activity, ready
        for :func:`volca.compare_plot.scatter_grid`. ``chunk`` and ``workers``
        are as in :meth:`score_table`. Refuses one collection compared with itself.
        """
        if left_collection == right_collection:
            raise VolcaError(f"{left_collection!r} compared with itself says nothing; name two collections")
        methods = self.list_methods()
        pairing = pair_categories(
            [m for m in methods if m.collection == left_collection],
            [m for m in methods if m.collection == right_collection],
            forced,
        )
        left = self.score_table(process_ids, collection=left_collection, chunk=chunk, workers=workers)
        right = self.score_table(process_ids, collection=right_collection, chunk=chunk, workers=workers)
        return MethodComparison(pairing, join(left, right, pairing.pairs))

    def compare_database_scores(
        self,
        other_database: str,
        *,
        collection: str | None = None,
        units: dict[str, UnitDefinition] | None = None,
        chunk: int = 100,
        workers: int = 8,
    ) -> DatabaseScoreComparison:
        """Score this database and another under one collection, activity by activity.

        Only the database varies: the same data in two formats, say. Activities
        pair as :meth:`compare_databases` pairs them, and every pair is scored
        on both sides; the right score is brought to one unit of the left
        reference (``units`` is the unit table, :meth:`unit_table` when not
        given: pass it on an engine whose configuration names its own). Each method's points are ``(left score, right score)``, ready
        for :func:`volca.compare_plot.scatter_grid`. A pair the engine did not
        score, or whose references measure different things, is counted in
        ``left_out``, not drawn; what did not pair stays in ``activities``.
        Refuses one database compared with itself.
        """
        self._require_wire(86, "compare_database_scores", engine_hint="0.16.1")
        database = self._db(None)
        if database == other_database:
            raise VolcaError(f"{database!r} compared with itself says nothing; name another database")
        collection = self._resolve_collection(collection)
        # Read before the long scoring, so a missing table fails at once.
        units = self.unit_table() if units is None else units
        activities = self.compare_databases(other_database)
        pairs = activities.pairs()
        left, _ = self._scored_rows([p.base.process_id for p in pairs], collection, chunk=chunk, workers=workers)
        right, _ = self.use(other_database)._scored_rows([p.other.process_id for p in pairs], collection, chunk=chunk, workers=workers)
        left, right, left_out = scale_to_left(pairs, left, right, units)
        methods = [m for m in self.list_methods() if m.collection == collection]
        return DatabaseScoreComparison(
            activities, left_out, join(left, right, [CategoryPair(m, m, "same name") for m in methods])
        )

    def quality_report(self, db_name: str | None = None, *, limit: int | None = None) -> dict:
        """The database's structural quality report, as the engine sends it.

        ``limit`` caps the findings listed per check, worst first.
        """
        return self._call("get_quality_report", db_name=self._db(db_name), limit=limit)

    def quality_report_csv(self, db_name: str | None = None, *, limit: int | None = None) -> bytes:
        """The structural quality report as the CSV file the web page offers."""
        return self._csv(f"db/{self._db(db_name)}/quality-report.csv", {"limit": limit}, "quality_report_csv")

    def computed_quality_report(
        self, db_name: str | None = None, *, collection: str | None = None, limit: int | None = None
    ) -> dict:
        """The quality checks read from every activity's scores under ``collection``."""
        return self._call(
            "get_computed_quality_report",
            db_name=self._db(db_name),
            collection=self._resolve_collection(collection),
            limit=limit,
        )

    def computed_quality_report_csv(
        self, db_name: str | None = None, *, collection: str | None = None, limit: int | None = None
    ) -> bytes:
        """The computed quality report as the CSV file the web page offers."""
        return self._csv(
            f"db/{self._db(db_name)}/computed-quality-report.csv",
            {"collection": self._resolve_collection(collection), "limit": limit},
            "computed_quality_report_csv",
        )

    def _csv(self, path: str, params: dict, what: str) -> bytes:
        self._ensure_compatible()
        resp = self._session.get(
            f"{self.base_url}/api/v1/{path}",
            params={k: v for k, v in params.items() if v is not None},
            headers={"Accept": "text/csv"},
        )
        if resp.status_code >= 400:
            raise VolcaError(
                f"{what} failed (HTTP {resp.status_code}): {resp.text[:500]}",
                status_code=resp.status_code,
                body=resp.text,
            )
        return resp.content

    def reduced_model(
        self,
        process_id: str,
        parameters: list[ParameterName],
        *,
        collection: str | None = None,
        exclude_long_term: bool | None = None,
    ) -> ReducedModel:
        """The activity's scores as a function of some of its input parameters.

        Returns a :class:`ReducedModel` whose :meth:`ReducedModel.evaluate`
        gives every score of the collection at thousands of sets of values
        (Monte Carlo, Sobol indices) on this side, equal to what
        :meth:`score_activities` with ``parameter_sets`` would answer. The
        other parameters stay at their values. The engine refuses a parameter
        that moves an allocation share, and a model too large to send.
        """
        self._require_wire(69, "reduced_model", engine_hint="0.16.0")
        return ReducedModel.from_json(
            self._call(
                "get_reduced_model",
                process_id=process_id,
                collection=self._resolve_collection(collection),
                exclude_long_term=exclude_long_term,
                body={"parameters": [p.to_wire() for p in parameters]},
            ),
            process_id,
        )

    def formula_language(self) -> FormulaLanguage:
        """The formula language: every function and operator with its usage,
        meaning and an example, the operators by how tightly they bind, and
        the rules for numbers, names and arguments.
        """
        self._require_wire(72, "formula_language", engine_hint="0.16.0")
        return FormulaLanguage.from_json(self._call("get_formula_language"))

    def check_formula(
        self,
        formula: str,
        *,
        process_id: str | None = None,
        exchange: int | None = None,
    ) -> FormulaCheck:
        """What ``formula`` gives where it would be written, at the database's own values.

        With ``process_id`` it reads the process's parameters and named
        lines, and the database's; without, the database's parameters alone.
        ``exchange`` is the line it would be written on, by its ``position``
        among the process's exchanges: its formula is replaced, so a name that
        reads the line back is a cycle, and a parameter whose unit does not
        convert to the line's is warned. A formula that gives nothing comes
        back with its ``problem``; it is not an error.
        """
        self._require_wire(72, "check_formula", engine_hint="0.16.0")
        body: dict = {"formula": formula}
        if process_id is not None:
            body["process"] = process_id
        if exchange is not None:
            body["exchange"] = exchange
        return FormulaCheck.from_json(self._call("check_formula", body=body))

    def database_parameters(self, *, db_name: str | None = None) -> list[Parameter]:
        """The database's own parameters, which every process's formulas read
        unless the process defines its own of the same name. A process's own
        are in :meth:`get_activity`.
        """
        self._require_wire(74, "database_parameters", engine_hint="0.16.0")
        return [Parameter.from_json(p) for p in self._call("get_database_parameters", db_name=self._db(db_name))]

    def edit_database_parameters(
        self,
        *,
        set_parameters: Sequence[SetParameter] = (),
        remove_parameters: Sequence[str] = (),
        note: str | None = None,
        source: dict | None = None,
        db_name: str | None = None,
    ) -> dict:
        """Set or remove the database's own parameters, then restate every
        process that reads them: each line whose formula no longer gives its
        amount takes the formula's value. The answer names the parameters set
        and removed, and ``restatedProcesses`` the process ids that moved::

            {"parametersSet": ["distance"], "parametersRemoved": [],
             "restatedProcesses": ["a_b"], "transient": False, "warnings": []}

        Removals come after the parameters set, and are refused while a
        formula still reads the name. Only a database of your own accepts
        edits: copy a configured one first.

        ``note`` says why, in a sentence: it is kept in the database's history
        (:meth:`database_history`) and in the changes report its export
        carries. Needs wire revision 79.

        ``source`` says where the figures come from, as ``{"document": ...,
        "page": 7, "passage": ...}`` (page and passage are optional): it is
        kept beside the reason. Needs wire revision 111.
        """
        self._require_wire(74, "edit_database_parameters", engine_hint="0.16.0")
        body = {
            "setParameters": [p.to_wire() for p in set_parameters],
            "removeParameters": list(remove_parameters),
            **self._stated(note, source, "edit_database_parameters"),
        }
        return self._call("edit_database_parameters", body=body, db_name=self._db(db_name))

    def edit_flows(
        self,
        set_cas: Mapping[str, str] | None = None,
        *,
        set_subcompartment: Mapping[str, str] | None = None,
        note: str | None = None,
        source: dict | None = None,
        db_name: str | None = None,
    ) -> dict:
        """Give flows of the database a CAS number, by flow id::

            client.edit_flows({"5b0e...": "7446-09-5"})
            # {"casSet": ["5b0e..."], "casUnchanged": [],
            #  "transient": False, "warnings": []}

        The number holds for every process that exchanges the flow. It links
        the flow to the factors of methods that name the same substance
        otherwise, so scores may move. Refused: a text that is not a CAS
        number, a flow of a database this one depends on (correct it there),
        and a database the engine reads from its configuration, copy it first.

        ``set_subcompartment`` files a flow at a subcompartment, by flow id, for a resource the
        quality report finds filed nowhere in its medium::

            client.edit_flows(set_subcompartment={"9c1f...": "in ground"})
            # {"subcompartmentSet": ["9c1f..."], "subcompartmentUnchanged": [], ...}

        Every exchange of the flow goes to the flow of the same name, medium
        and unit the database files there; one must exist, and only
        one. Needs wire revision 147. From wire revision 169, ``modelMoved``
        counts those of the processes a process model computes, whose files
        name that flow since.

        ``note`` and ``source`` are those of :meth:`edit_exchanges`. Needs
        wire revision 145.
        """
        self._require_wire(147 if set_subcompartment else 145, "edit_flows", engine_hint="0.21.0")
        body = {
            **({"setCas": [{"flow": flow, "cas": cas} for flow, cas in set_cas.items()]} if set_cas else {}),
            **({"setSubcompartment": [{"flow": flow, "subcompartment": sub} for flow, sub in set_subcompartment.items()]} if set_subcompartment else {}),
            **self._stated(note, source, "edit_flows"),
        }
        return self._call("edit_flows", body=body, db_name=self._db(db_name))

    def get_recipes(self, *, db_name: str | None = None) -> dict:
        """The process model of the database: the recipes and tables it makes
        the variants of a process from::

            model = client.get_recipes()
            model["files"]    # {"bread.toml": "name = ...", "bakery.csv": "bakery,place\\n..."}
            model["blocked"]  # [{"reason": "bakery.csv, south: power is empty", "variants": [...]}]

        The other keys are those of :meth:`write_recipes`, for a write of
        these same files now, but ``made`` is empty: ``ready`` names what a
        write would make, by recipe and variant. A database without a model
        answers no file.
        Needs wire revision 169.
        """
        self._require_wire(169, "get_recipes", engine_hint="0.22.0")
        return self._call("get_recipes", db_name=self._db(db_name))

    def get_recipe_lines(self, process_id: str, *, db_name: str | None = None) -> dict:
        """Where the numbers of a process that a model computes come from::

            for line in client.get_recipe_lines(pid)["lines"]:
                line["line"], line["formula"], line["value"]  # ("fuel", "power * hours", 600.0)
                [(cell["table"], cell["row"], cell["column"], cell["value"]) for cell in line["cells"]]

        One entry for each line of the recipe, in its order. ``formula`` is
        ``None`` where the recipe writes a number. ``cells`` holds every cell
        read, with its ``sources``. ``exception`` says why this process
        departs from its recipe. ``reaches`` is the supplier or the flow, with
        the amount the process counts, zero included; a line that is not counted
        has ``None`` there, and ``notCounted`` says why. Two lines that reach the same are
        one exchange of the process, whose amount is their sum.

        A process that no model computes is refused. Needs wire revision 170.
        """
        self._require_wire(170, "get_recipe_lines", engine_hint="0.22.0")
        return self._call("get_recipe_lines", process_id=process_id, db_name=self._db(db_name))

    def try_recipes(
        self,
        files: Mapping[str, str | Mapping[str, Any] | None],
        collection: str,
        *,
        take_over: Sequence[str] = (),
        keep: Sequence[str] = (),
        db_name: str | None = None,
    ) -> dict:
        """What a write of these files would change, scored and not written::

            told = client.try_recipes({"bakery.csv": "bakery,place,power\\nnorth,IN,700\\n"}, "EF 3.1")
            for one in told["processes"]:
                one["variant"], one["fate"]  # ("north", "changes")
                one["before"]["scores"], one["after"]["scores"]

        ``files``, ``take_over`` and ``keep`` are those of
        :meth:`write_recipes`, and ``collection`` the
        method collection to score with. ``processes`` holds each process of
        the model that would appear, leave, change or stop, and those that buy
        from one of them, each with its ``exchanges`` and its ``scores``
        ``before`` and ``after``. A process that stops says why in
        ``reasons``; ``heldBack`` names the checks that would keep one from
        being made.

        A score comes with ``withoutSign``, what each process of the chain
        adds summed without its sign: a score near zero can hide large parts
        that cancel. A database whose detail the engine does not show counts
        there as one process.

        ``refusals`` says what would refuse the write, whose own answer is
        ``write``. ``unchanged`` counts the processes that do not move, and
        ``consumers`` names those written by hand that buy from one that does.
        Nothing is kept, so an engine that takes no change answers too. Needs
        wire revision 170.
        """
        self._require_wire(170, "try_recipes", engine_hint="0.22.0")
        body = {"files": dict(files), "collection": collection, **self._moved(take_over, keep)}
        return self._call("try_recipes", body=body, db_name=self._db(db_name))

    def get_recipe_sheet(
        self,
        files: Mapping[str, str | Mapping[str, Any] | None] | None = None,
        *,
        recipe: str | None = None,
        take_over: Sequence[str] = (),
        keep: Sequence[str] = (),
        db_name: str | None = None,
    ) -> dict:
        """The process model line by line, as files that are not written would
        make it::

            sheet = client.get_recipe_sheet({"bakery.csv": "bakery,place,power\\nnorth,IN,700\\n"})
            for one in sheet["variants"]:
                one["variant"], one["made"], one["waits"]
                [(line["line"], line["given"] and line["given"]["value"]) for line in one["lines"]]

        Without ``files``, the model the database holds; ``files``,
        ``take_over`` and ``keep`` are those of :meth:`write_recipes`, and
        ``recipe`` keeps the variants of one recipe. A line has under
        ``given`` what :meth:`get_recipe_lines` answers of it, ``None`` while
        it waits, and ``waits`` says for what.

        ``says`` holds each file as what it says, a form that
        :meth:`write_recipes` takes back. ``choices`` names the suppliers to
        choose: each of the ``candidates`` answers the row when ``matching``
        is true, else none does and these come nearest. ``refusals`` says what
        would refuse the write. Nothing is kept, so an engine that takes no
        change answers too. Needs wire revision 170.
        """
        self._require_wire(170, "get_recipe_sheet", engine_hint="0.22.0")
        body: dict[str, Any] = {"files": dict(files or {}), **self._moved(take_over, keep)}
        if recipe is not None:
            body["recipe"] = recipe
        return self._call("get_recipe_sheet", body=body, db_name=self._db(db_name))

    def propose_recipes(
        self,
        process_ids: Sequence[str],
        *,
        other_database: str | None = None,
        db_name: str | None = None,
    ) -> dict:
        """The files of a process model that makes processes already written,
        each as it is::

            proposed = client.propose_recipes([north, south])
            client.write_recipes(proposed["files"], take_over=proposed["takeOver"])

        What the processes share is written once, and the rest in a row for
        each; a row added to that table is one process more. They make one
        same amount of product. One written in this database becomes a variant.
        One read from the files of this database, or in ``other_database``,
        stays as it is, and its copy is the variant. In this database,
        the copy waits for another name or place. An engine before wire
        revision 172 refuses a process read from the files of this database.

        ``files`` holds each file as what it says, which
        :meth:`get_recipe_sheet`, :meth:`try_recipes` and
        :meth:`write_recipes` take. ``unstated`` names, by process, what it
        states that the files do not. Nothing is written. Needs wire revision
        170.
        """
        self._require_wire(170, "propose_recipes", engine_hint="0.22.0")
        body: dict[str, Any] = {"processIds": list(process_ids)}
        if other_database is not None:
            body["otherDatabase"] = other_database
        return self._call("propose_recipes", body=body, db_name=self._db(db_name))

    def write_recipes(
        self,
        files: Mapping[str, str | Mapping[str, Any] | None],
        *,
        take_over: Sequence[str] = (),
        keep: Sequence[str] = (),
        note: str | None = None,
        source: dict | None = None,
        db_name: str | None = None,
    ) -> dict:
        """Write files of the process model of the database, by name, and
        compute its processes again::

            told = client.write_recipes({"bakery.csv": "bakery,place,power\\nnorth,IN,900\\n", "old.toml": None})
            [one["processId"] for one in told["made"]]

        A file sent replaces the one of its name, ``None`` removes it, and a
        file not named stays. All or nothing: a refusal lists every fault, by
        file and row.

        A file can also be given as all that it is to say (wire revision 170):
        ``{"columns": [...], "rows": [[...]]}`` for a table, its cells as
        text, and the keys and values of a recipe. What says the same keeps
        its writing and its comments. One that cannot be written, such as a
        row shorter than its columns, is refused before the others are read::

            client.write_recipes({"bakery.csv": {"columns": ["bakery", "power"], "rows": [["north", "900"]]}})

        A row that lacks a value is no failure: its process is not made, and
        ``blocked`` says what is missing. The other keys: ``made`` and
        ``removed`` (the processes this write added and took out),
        ``uncounted`` (the lines that give nothing), ``lost``, ``elsewhere``
        and ``several`` (the suppliers no longer where they were found),
        ``changed`` (the rows that name something else than before),
        ``warnings``, and ``files``, with the identifiers the engine found.

        ``take_over`` names, by ``process_id``, processes written by hand that
        a row of the model makes from now on under the same name, place,
        product and unit; ``keep`` names processes the model makes no more
        after this write, to stay as processes written by hand with the
        numbers they have now. Each keeps its identifier and what buys it, and
        the answer lists them in ``takenOver`` and ``kept``. Either needs wire
        revision 170.

        ``note`` and ``source`` are those of :meth:`edit_exchanges`. Needs
        wire revision 169.
        """
        moved = self._moved(take_over, keep)
        said = any(isinstance(file, Mapping) for file in files.values())
        self._require_wire(170 if moved or said else 169, "write_recipes", engine_hint="0.22.0")
        body = {"files": dict(files), **moved, **self._stated(note, source, "write_recipes")}
        return self._call("write_recipes", body=body, db_name=self._db(db_name))

    @staticmethod
    def _moved(take_over: Sequence[str], keep: Sequence[str]) -> dict[str, list[str]]:
        """The processes that change sides with a write of a process model, left out when there is none."""
        return {name: list(ids) for name, ids in (("takeOver", take_over), ("keep", keep)) if ids}

    def database_history(self, *, db_name: str | None = None) -> list[dict]:
        """Every change made to the database, oldest first::

            {"at": "2026-10-21T09:12:03Z", "database": "my-farm", "by": "ana",
             "note": "Measured on site",
             "summary": "Edited \\"wheat production\\" (FR)",
             "details": ["Flow \\"Water\\": amount from 2.0 set to 1.5"]}

        ``by`` is the public name of the account that made it, ``None`` when
        the engine was not told, as on the desktop (wire revision 104).
        ``note`` is the reason its author gave, ``None`` when they gave none.
        ``via`` is the surface the change came through, ``"mcp"`` or
        ``"http"`` (a script an assistant drives comes through ``"http"`` too),
        and ``source`` where its figures come from, as its author cited them
        (wire revision 111; absent from an older engine).
        ``database`` is the database the change was made on: for a child, the
        changes of the parent it is divided from come first, since its data
        carry them (wire revision 100; absent from an older engine). A
        database the engine reads from its configuration has no changes of
        its own. Needs wire revision 79.
        """
        self._require_wire(79, "database_history", engine_hint="0.16.0")
        return self._call("get_database_history", db_name=self._db(db_name))

    def _stated(self, note: str | None, source: dict | None, feature: str) -> dict:
        """The ``note`` and ``source`` keys of a write, for those given."""
        if note is not None:
            self._require_wire(79, f"{feature}(note=...)", engine_hint="0.16.0")
        if source is not None:
            self._require_wire(111, f"{feature}(source=...)", engine_hint="0.18.0")
        return {
            **({"note": note} if note is not None else {}),
            **({"source": source} if source is not None else {}),
        }

    def scenarios(self, *, db_name: str | None = None) -> list[Scenario]:
        """The scenarios of the database: those it ships, then those saved
        on it. Score one by passing its ``parameters`` to a scoring request::

            high = next(s for s in client.scenarios() if s.name == "high salt")
            client.get_impacts(pid, "EF 3.1", parameters=high.parameters)
        """
        self._require_wire(75, "scenarios", engine_hint="0.16.0")
        return [Scenario.from_json(s) for s in self._call("list_scenarios", db_name=self._db(db_name))]

    def save_scenario(self, name: str, parameters: Sequence[ParameterValue], *, db_name: str | None = None) -> list[Scenario]:
        """Save parameter values under a name, replacing what that name held,
        and return the scenarios saved. Refused when a scoring request would
        refuse the values, under the name of a scenario the database ships,
        and on a database read from the engine's configuration: copy it first.
        """
        self._require_wire(75, "save_scenario", engine_hint="0.16.0")
        body = {"parameters": [p.to_wire() for p in parameters]}
        return [Scenario.from_json(s) for s in self._call("save_scenario", name=name, body=body, db_name=self._db(db_name))]

    def drop_scenario(self, name: str, *, db_name: str | None = None) -> list[Scenario]:
        """Drop a saved scenario, and return the scenarios left. Refused for
        a scenario the database ships, which comes back at every load."""
        self._require_wire(75, "drop_scenario", engine_hint="0.16.0")
        return [Scenario.from_json(s) for s in self._call("drop_scenario", name=name, db_name=self._db(db_name))]

    # -- Methods --

    def list_methods(self) -> list[Method]:
        """List every LCIA method available in the engine.

        Each :class:`Method` carries ``id``, ``name``, ``category``, ``unit``,
        ``factor_count``, and the parent ``collection``. Every ``method_id``
        argument takes either, so this list is for browsing, not for looking
        up an id before a call.
        """
        return [Method.from_json(m) for m in self._call("list_methods")]

    def get_flow_mapping(
        self, method_id: str, *, collection: str | None = None
    ) -> FlowMapping:
        """Get the characterization-factor-to-database-flow mapping coverage.

        :class:`FlowMapping.coverage_pct` summarises how many of the DB's
        biosphere flows the method has a CF for; ``flows`` is the per-flow
        breakdown including unmatched rows (``cf_value=None``). ``collection``
        names the collection to read when several carry the method.
        """
        return FlowMapping.from_json(
            self._call(
                "get_flow_mapping",
                method_id=self._method_uuid("get_flow_mapping", method_id, collection),
                collection=collection,
            )
        )

    def get_characterization(
        self,
        method_id: str,
        *,
        flow: str | None = None,
        limit: int | None = None,
        collection: str | None = None,
    ) -> CharacterizationResult:
        """Look up characterization factors for a method matched to database flows.

        Returns a :class:`CharacterizationResult` carrying ``matches`` (total
        rows the filter selected) and ``shown`` (rows actually returned under
        ``limit``). Check ``result.has_more`` to detect truncation.
        ``collection`` names the collection to read when several carry the
        method.
        """
        return CharacterizationResult.from_json(
            self._call(
                "get_characterization",
                method_id=self._method_uuid("get_characterization", method_id, collection),
                flow=flow,
                limit=limit,
                collection=collection,
            )
        )

    def explain_cf(
        self, method_id: str, flow_id: str, *, collection: str | None = None
    ) -> ExplainCFResult:
        """Explain why one flow scores with the characterization factor it does.

        ``result.explanation`` is a list of sentences written by the engine:
        show them as they are. The structured fields say the same thing in a
        form you can compare or filter on, and ``result.steps_tried`` lists the
        rungs the cascade walked before the one that answered. ``collection``
        names the collection to read when several carry the method.
        """
        return ExplainCFResult.from_json(
            self._call(
                "explain_cf",
                method_id=self._method_uuid("explain_cf", method_id, collection),
                flow_id=flow_id,
                collection=collection,
            )
        )

    def get_flow_factors(
        self, flow_id: str, *, collection: str | None = None, db_name: str | None = None
    ) -> FlowFactors:
        """Every factor the loaded method collections give one flow.

        Each collection explains, as :meth:`explain_cf` does, the methods whose
        factors reach the flow, and names those that give it none.
        ``collection`` asks one collection alone. Needs wire revision 55.
        """
        self._require_wire(55, "get_flow_factors", engine_hint="0.15.0")
        return FlowFactors.from_json(
            self._call("get_flow_factors", flow_id=flow_id, collection=collection, db_name=db_name)
        )

    def get_contributing_flows(
        self,
        process_id: str,
        method_id: str,
        *,
        collection: str | None = None,
        limit: int | None = None,
        cover_percent: float | None = None,
        by_substance: bool = False,
    ) -> ContributingFlows:
        """Which elementary flows drive a given impact category.

        Returns a :class:`ContributingFlows`, largest contribution first in
        absolute value. ``cover_percent`` (0 to 100) returns the flows until
        their ``cumulative_share_pct`` passes it, ``limit`` capping them (100
        when omitted): 80 lists the most relevant flows under the PEF rule.
        ``by_substance`` gathers the flows of one name and one medium in the
        rows of ``top_substances``, which the shares and ``cover_percent``
        then read. ``method_id`` takes a method name as well as a UUID, and
        ``collection`` is read off the resolved method unless you pin it.
        """
        if cover_percent is not None:
            # An older engine ignores the parameter and answers the first rows.
            self._require_wire(125, "get_contributing_flows(cover_percent=...)", engine_hint="0.20.0")
        if by_substance:
            # An older engine ignores the parameter and answers one row per flow.
            self._require_wire(126, "get_contributing_flows(by_substance=True)", engine_hint="0.20.0")
        collection, method_id = self._resolve_method(method_id, collection)
        return ContributingFlows.from_json(
            self._call(
                "get_contributing_flows",
                process_id=process_id,
                collection=collection,
                method_id=method_id,
                limit=limit,
                cover_percent=cover_percent,
                by_substance=by_substance or None,
            )
        )

    def get_contributing_activities(
        self,
        process_id: str,
        method_id: str,
        *,
        collection: str | None = None,
        limit: int | None = None,
        cover_percent: float | None = None,
    ) -> ContributingActivities:
        """Which upstream activities drive a given impact category.

        The rows and ``cover_percent`` read as on
        :meth:`get_contributing_flows`: 80 lists the most relevant processes
        under the PEF rule. ``method_id`` takes a method name as well as a
        UUID, and ``collection`` is read off the resolved method unless you
        pin it.
        """
        if cover_percent is not None:
            # An older engine ignores the parameter and answers the first rows.
            self._require_wire(125, "get_contributing_activities(cover_percent=...)", engine_hint="0.20.0")
        collection, method_id = self._resolve_method(method_id, collection)
        return ContributingActivities.from_json(self._call(
            "get_contributing_activities",
            process_id=process_id,
            collection=collection,
            method_id=method_id,
            limit=limit,
            cover_percent=cover_percent,
        ))

    def get_score_contributing_flows(
        self,
        process_id: str,
        collection: str,
        scoring_set: str,
        score: str,
        *,
        limit: int | None = None,
    ) -> ContributingFlows:
        """Which elementary flows drive one score of a scoring set.

        A flow's contribution is the weighted sum of its contributions to each
        indicator, so the contributions add up to the score, in the set's
        unit. A row's factor is what one unit of the flow adds to the score,
        and its ``match_kind`` is ``None``: a single score weighs several
        factors into one. A score that is not a weighted sum of its indicators
        has no such split, and the engine refuses it.
        """
        return ContributingFlows.from_json(
            self._call(
                "get_score_contributing_flows",
                process_id=process_id,
                collection=collection,
                scoring_set=scoring_set,
                score=score,
                limit=limit,
            )
        )

    def get_score_contributing_activities(
        self,
        process_id: str,
        collection: str,
        scoring_set: str,
        score: str,
        *,
        limit: int | None = None,
    ) -> ContributingActivities:
        """Which upstream activities drive one score of a scoring set.

        Same split as :meth:`get_score_contributing_flows`: an activity's
        contribution is the weighted sum of its contributions to each
        indicator, and the contributions add up to the score.
        """
        return ContributingActivities.from_json(self._call(
            "get_score_contributing_activities",
            process_id=process_id,
            collection=collection,
            scoring_set=scoring_set,
            score=score,
            limit=limit,
        ))

    # -- Groups of processes --
    #
    # A score split between named groups of processes, a process going to the
    # first group it answers, and a "rest" line, so the parts add up to the
    # total. A group can also keep the emissions of a substance (FlowCriteria).
    # Groups made ready per classification system come from group_sets();
    # group_candidates() proposes groups from one process or one flow.

    def _require_groups_wire(self, groups: list[Group], minimum: int, feature: str) -> None:
        """Refuse ``feature`` on an engine older than ``minimum``, or than the
        revision that reads a group keeping a substance when one does."""
        if any(g.flow is not None for g in groups):
            self._require_wire(max(minimum, 122), f"{feature} with a group keeping a substance", engine_hint="0.20.0")
        else:
            self._require_wire(minimum, feature, engine_hint="0.20.0")

    def group_contributions(
        self,
        process_id: str,
        groups: list[Group],
        *,
        attribution: AttributionLike | None = None,
        collection: str | None = None,
        exclude_long_term: bool | None = None,
    ) -> GroupContributions:
        """Each score of a collection split between ``groups``, plus the rest.

        For each method the groups, the rest and the databases whose licence
        withholds their detail add up to the total. ``attribution`` says what
        a group's part is (``"first-match"``, the default unless a group keeps
        a substance, or ``"own"``, see :class:`Attribution`).
        """
        self._require_groups_wire(groups, 119, "group_contributions")
        return GroupContributions.from_json(
            self._call(
                "get_group_contributions",
                process_id=process_id,
                collection=self._resolve_collection(collection),
                exclude_long_term=exclude_long_term,
                body=_groups_body(groups, attribution),
            )
        )

    def group_members(
        self,
        process_id: str,
        method_id: str,
        groups: list[Group],
        *,
        group: str | None = None,
        attribution: AttributionLike | None = None,
        collection: str | None = None,
        limit: int | None = None,
        exclude_long_term: bool | None = None,
    ) -> ContributingActivities:
        """The processes of one group, by its name, or of the rest when
        ``group`` is left out, the heaviest first, under ``groups`` and
        ``attribution`` as :meth:`group_contributions` reads them. ``method_id``
        takes a method name as well as a UUID.
        """
        self._require_groups_wire(groups, 119, "group_members")
        collection, method_id = self._resolve_method(method_id, collection)
        return ContributingActivities.from_json(
            self._call(
                "get_group_members",
                process_id=process_id,
                collection=collection,
                method_id=method_id,
                exclude_long_term=exclude_long_term,
                body=_part_body(groups, attribution, group, limit),
            )
        )

    def group_flows(
        self,
        process_id: str,
        method_id: str,
        groups: list[Group],
        *,
        group: str | None = None,
        attribution: AttributionLike | None = None,
        collection: str | None = None,
        limit: int | None = None,
        exclude_long_term: bool | None = None,
    ) -> ContributingFlows:
        """The emissions and resources of one group, by its name, or of the
        rest when ``group`` is left out, the heaviest first, under ``groups``
        and ``attribution`` as :meth:`group_contributions` reads them.
        ``total_score`` is that group's part. A database whose licence keeps
        its detail or the amounts of its exchanges lists no flow, only a line
        in ``withheld_databases``, and a root whose licence keeps those amounts
        is refused. A row's ``flow_id`` can start groups through
        :meth:`group_candidates`' ``candidate_flow``.
        """
        self._require_wire(122, "group_flows", engine_hint="0.20.0")
        collection, method_id = self._resolve_method(method_id, collection)
        return ContributingFlows.from_json(
            self._call(
                "get_group_flows",
                process_id=process_id,
                collection=collection,
                method_id=method_id,
                exclude_long_term=exclude_long_term,
                body=_part_body(groups, attribution, group, limit),
            )
        )

    def group_candidates(
        self,
        process_id: str,
        method_id: str,
        groups: list[Group],
        candidate: str | None = None,
        *,
        candidate_flow: str | None = None,
        attribution: AttributionLike | None = None,
        collection: str | None = None,
        exclude_long_term: bool | None = None,
    ) -> GroupCandidates:
        """The groups a process or a flow could start, the narrowest first.
        Each comes with its part of the score once added at the end of
        ``groups``, ready to append.

        ``candidate`` is a process id as a row of :meth:`group_members` gives
        it (``db::pid`` for a process of another database): its product, then
        each level of its classifications. ``candidate_flow`` is a flow id as
        a row of :meth:`group_flows` or :meth:`get_contributing_flows` gives
        it: the substance by its name in its compartment, by its name
        anywhere, then by its CAS. Exactly one of the two. The engine refuses
        a list already holding the most groups it takes.
        """
        if (candidate is None) == (candidate_flow is None):
            raise ValueError("group_candidates takes a candidate process or a candidate_flow, exactly one.")
        if candidate_flow is not None:
            self._require_wire(122, "group_candidates(candidate_flow=...)", engine_hint="0.20.0")
        self._require_groups_wire(groups, 120, "group_candidates")
        collection, method_id = self._resolve_method(method_id, collection)
        body = _groups_body(groups, attribution)
        if candidate is not None:
            body["candidate"] = candidate
        if candidate_flow is not None:
            body["candidateFlow"] = candidate_flow
        return GroupCandidates.from_json(
            self._call(
                "get_group_candidates",
                process_id=process_id,
                collection=collection,
                method_id=method_id,
                exclude_long_term=exclude_long_term,
                body=body,
            )
        )

    def group_sets(self) -> list[GroupSet]:
        """The sets of groups made ready for a classification system that the
        database's processes carry, the one to start with first. Each set's
        ``groups`` go to :meth:`group_contributions` as they are.
        """
        self._require_wire(120, "group_sets", engine_hint="0.20.0")
        return [GroupSet.from_json(s) for s in self._call("list_group_sets")]

    # -- Method collections --
    #
    # A method collection is an uploaded ILCD method file staged and loaded
    # independently of any database. Same list/load/unload/delete/upload shape
    # as reference data below, but its own endpoint family.

    def list_method_collections(self) -> list[dict]:
        """List every method collection the engine knows (loaded or staged).

        Each entry carries ``name``, ``displayName``, ``status``,
        ``methodCount`` and ``format``.
        """
        payload = self._json(
            self._session.get(f"{self.base_url}/api/v1/method-collections")
        )
        return payload["methods"]

    def default_method_collection(self) -> str | None:
        """The method collection the configuration offers a reader first, by
        name; ``None`` when it names none, and against an engine older than
        wire revision 52."""
        payload = self._json(
            self._session.get(f"{self.base_url}/api/v1/method-collections")
        )
        return payload.get("default")

    def load_method_collection(self, name: str) -> dict:
        """Load a staged method collection so its methods become available."""
        payload = self._json(
            self._session.post(f"{self.base_url}/api/v1/method-collections/{name}/load")
        )
        self._methods_cache.clear()
        return self._require_success(payload, "load_method_collection")

    def unload_method_collection(self, name: str) -> dict:
        """Unload a method collection from memory (the staged file is kept)."""
        payload = self._json(
            self._session.post(
                f"{self.base_url}/api/v1/method-collections/{name}/unload"
            )
        )
        self._methods_cache.clear()
        return self._require_success(payload, "unload_method_collection")

    def delete_method_collection(self, name: str) -> dict:
        """Delete a method collection: unload it and remove its staged file."""
        payload = self._json(
            self._session.delete(f"{self.base_url}/api/v1/method-collections/{name}")
        )
        self._methods_cache.clear()
        return self._require_success(payload, "delete_method_collection")

    def available_method_collections(self) -> list[dict]:
        """The method collections the engine offers to download and load in one
        step (wire revision 103).

        Each entry carries ``name``, ``publisher``, ``version``, ``licence``
        (an SPDX identifier, absent when the file states none), ``sourceUrl``,
        ``size`` in bytes, ``description``, and ``installed``, true when the
        engine already knows a collection of that name.
        """
        self._require_wire(103, "available_method_collections()", engine_hint="0.16.1")
        return self._json(
            self._session.get(f"{self.base_url}/api/v1/method-collections/available")
        )

    def install_method_collection(self, name: str) -> dict:
        """Download a collection :meth:`available_method_collections` offers,
        check it is the file the engine expects, then store and load it under
        that name (wire revision 103).

        Refused when the engine is read-only, when it already knows a collection
        of that name, when the file is larger than the plan's upload limit, and
        when the file received differs from the one expected.
        """
        self._require_wire(103, "install_method_collection()", engine_hint="0.16.1")
        payload = self._json(
            self._session.post(
                f"{self.base_url}/api/v1/method-collections/available/"
                f"{urllib.parse.quote(name, safe='')}/install"
            )
        )
        self._methods_cache.clear()
        return self._require_success(payload, "install_method_collection")

    def upload_method_collection(
        self,
        source: str | Path | bytes,
        name: str,
        *,
        description: str | None = None,
        flows_from: str | None = None,
    ) -> dict:
        """Upload a method file as a staged method collection.

        ``source`` is a path to the method archive (or its raw ``bytes``).
        Same streamed-body + query-param shape as :meth:`upload_database`;
        returns the ``UploadResponse`` dict and raises VolcaError on rejection.

        A workbook of characterization factors, one per row (``Method,
        Category, Indicator, Name, Compartment, Subcompartment, CF``), becomes
        one collection per method family, listed under ``families``; the
        factors left out are under ``dropped``. Its flows take their units and
        CAS numbers from the EcoSpold 2 master data of an uploaded database.
        Without ``flows_from`` the engine takes the database the workbook was
        made for, the one that defines every flow it names, and refuses the
        workbook when there is none (wire revision 157; an older engine
        guesses only when a single database has master data).
        ``flows_from`` names a database to use all the same: the factors of
        the flows it does not define are then left out.

        An openLCA package of several method collections becomes one of
        each, named ``<name> · <its name in the package>`` and listed under
        ``families`` (wire revision 156).
        """
        if flows_from is not None:
            self._require_wire(101, "upload_method_collection(flows_from=...)", engine_hint="0.16.1")
        return self._upload(
            "/api/v1/method-collections/upload",
            source,
            name,
            description,
            "upload_method_collection",
            {"flows_from": flows_from} if flows_from is not None else None,
        )

    def export_method_collection(self, name: str, fmt: str = "simapro") -> bytes:
        """Export a loaded method collection, returning the serialized bytes.

        ``fmt`` names the target format: ``simapro`` (SimaPro method CSV),
        ``csv`` (columnar CSV, one column per impact category, the
        spreadsheet view), ``openlca`` (a zip of openLCA JSON-LD impact
        categories), or ``ilcd`` (a zip of an ILCD LCIA-method package,
        one method dataset per impact category plus its flow datasets).
        What the format cannot carry faithfully arrives in the
        ``X-Volca-Export-Report`` response header and is surfaced through
        :mod:`warnings`, one :class:`ExportNoteWarning` per note. Raises VolcaError
        on an HTTP error, including a collection that is not loaded.
        """
        fmt_norm = fmt.strip().lower()
        if fmt_norm not in _METHOD_EXPORT_FORMATS:
            raise VolcaError(
                f"unknown method export format: {fmt!r} "
                f"(expected {'|'.join(sorted(_METHOD_EXPORT_FORMATS))})"
            )
        resp = self._session.post(
            f"{self.base_url}/api/v1/method-collections/{name}/export",
            json={"format": fmt_norm},
            headers={"Accept": "application/octet-stream"},
        )
        if resp.status_code >= 400:
            raise VolcaError(
                f"export_method_collection failed (HTTP {resp.status_code}): "
                f"{resp.text[:500]}"
            )
        _warn_export_notes(resp.headers)
        return resp.content

    # -- Reference data (flow synonyms, compartment mappings, units) --
    #
    # Three families, one URL scheme (/api/v1/{kind}/...), so these methods
    # take the family as a ``kind`` argument. ``kind`` is one of
    # "flow-synonyms", "compartment-mappings", "units", validated up front.

    def list_reference_data(self, kind: RefDataKind) -> list[dict]:
        """List reference-data sets of one ``kind`` (loaded, staged, or built-in).

        Each entry carries ``name``, ``displayName``, ``status``, ``isAuto``
        (a built-in bundled set) and ``entryCount``.
        """
        payload = self._json(
            self._session.get(f"{self.base_url}/api/v1/{_ref_kind(kind)}")
        )
        return payload["items"]

    def load_reference_data(self, kind: RefDataKind, name: str) -> dict:
        """Load a staged reference-data set of ``kind`` into memory."""
        payload = self._json(
            self._session.post(f"{self.base_url}/api/v1/{_ref_kind(kind)}/{name}/load")
        )
        return self._require_success(payload, "load_reference_data")

    def unload_reference_data(self, kind: RefDataKind, name: str) -> dict:
        """Unload a reference-data set of ``kind`` from memory."""
        payload = self._json(
            self._session.post(
                f"{self.base_url}/api/v1/{_ref_kind(kind)}/{name}/unload"
            )
        )
        return self._require_success(payload, "unload_reference_data")

    def delete_reference_data(self, kind: RefDataKind, name: str) -> dict:
        """Delete a reference-data set of ``kind`` and remove its staged file."""
        payload = self._json(
            self._session.delete(f"{self.base_url}/api/v1/{_ref_kind(kind)}/{name}")
        )
        return self._require_success(payload, "delete_reference_data")

    def upload_reference_data(
        self,
        kind: RefDataKind,
        source: str | Path | bytes,
        name: str,
        *,
        description: str | None = None,
    ) -> dict:
        """Upload a reference-data CSV of ``kind`` as a staged set.

        ``source`` is a path to the CSV (or its raw ``bytes``). Same
        streamed-body + query-param shape as :meth:`upload_database`.
        """
        return self._upload(
            f"/api/v1/{_ref_kind(kind)}/upload",
            source,
            name,
            description,
            "upload_reference_data",
        )

    def get_synonym_groups(self, name: str) -> list[list[str]]:
        """Return the synonym groups of a flow-synonyms set (lists of aliases)."""
        payload = self._json(
            self._session.get(f"{self.base_url}/api/v1/flow-synonyms/{name}/groups")
        )
        return payload["groups"]

    def download_flow_synonyms(self, name: str) -> bytes:
        """Download a flow-synonyms set as its raw CSV bytes.

        Raises VolcaError on an HTTP error (e.g. the set does not exist).
        """
        resp = self._session.get(
            f"{self.base_url}/api/v1/flow-synonyms/{name}/download"
        )
        if resp.status_code >= 400:
            raise VolcaError(
                f"download_flow_synonyms failed (HTTP {resp.status_code}): "
                f"{resp.text[:500]}",
                status_code=resp.status_code,
                body=resp.text,
            )
        return resp.content

    def download_units(self, name: str) -> bytes:
        """Download a unit table as its raw CSV bytes.

        Raises VolcaError on an HTTP error (e.g. the table does not exist).
        """
        self._require_wire(81, "download_units", engine_hint="0.16.0")
        resp = self._session.get(
            f"{self.base_url}/api/v1/units/{urllib.parse.quote(name, safe='')}/download"
        )
        if resp.status_code >= 400:
            raise VolcaError(
                f"download_units failed (HTTP {resp.status_code}): "
                f"{resp.text[:500]}",
                status_code=resp.status_code,
                body=resp.text,
            )
        return resp.content

    def unit_table(self, name: str = "Default units") -> dict[str, UnitDefinition]:
        """A unit table read into a dict, keyed by each unit as the table writes it.

        The columns are read by position (unit, measure, factor) after the
        header, as the engine reads them. The engine also reads a unit written
        in another case or spacing; this dict holds only the spellings the
        table lists. "Default units" is the built-in table, absent from an
        engine whose configuration names its own.
        """
        rows = csv.reader(io.StringIO(self.download_units(name).decode("utf-8")))
        next(rows, None)
        return {
            unit.strip(): UnitDefinition(dimension.strip(), float(factor))
            for unit, dimension, factor in (row[:3] for row in rows if row)
        }

    # -- Flow, method & instance detail --

    def get_flow(self, flow_id: str, db_name: str | None = None) -> FlowDetail:
        """Detail of one flow: its record, unit, and how many exchanges use it."""
        target = self._db(db_name)
        return FlowDetail.from_json(
            self._json(self._session.get(f"{self.base_url}/api/v1/db/{target}/flow/{flow_id}"))
        )

    def get_flow_activities(
        self, flow_id: str, db_name: str | None = None, *, role: str | None = None
    ) -> list[Activity]:
        """Activities on one side of a flow, or both.

        Args:
            flow_id: The flow to ask about.
            db_name: Database to ask; the current one by default.
            role: ``"producer"`` for the activities that make the flow (for
                an emission, those that emit it), ``"consumer"`` for those
                that use it (for a resource, those that take it), ``"any"`` or
                omitted for both. An engine older than wire revision 121
                answers no producer for an emission. Needs engine wire revision 16; an older engine would
                ignore the parameter and answer with both sides, so the
                request is refused rather than sent.

        Note that both sides together are narrower than asking for both: an
        avoided product is an exchange on the flow that neither makes it for
        sale nor consumes it, and only the unfiltered call lists it.
        """
        if role is not None:
            self._require_wire(16, "get_flow_activities(role=...)", engine_hint="0.13.0")
        target = self._db(db_name)
        raw = self._json(
            self._session.get(
                f"{self.base_url}/api/v1/db/{target}/flow/{flow_id}/activities",
                params=None if role is None else {"role": role},
            )
        )
        return [Activity.from_json(a) for a in raw]

    def get_method(
        self, method_id: str, *, collection: str | None = None
    ) -> MethodDetail:
        """Detail of one LCIA method: unit, category, methodology, factor count.

        ``collection`` names the collection to read when several carry the
        method.
        """
        return MethodDetail.from_json(
            self._json(
                self._session.get(
                    f"{self.base_url}/api/v1/method/{self._method_uuid('get_method', method_id, collection)}",
                    params={"collection": collection},
                )
            )
        )

    def get_method_factors(
        self, method_id: str, *, collection: str | None = None
    ) -> list[MethodFactor]:
        """The characterization factors of a method (flow, direction, value).

        ``collection`` names the collection to read when several carry the
        method.
        """
        raw = self._json(
            self._session.get(
                f"{self.base_url}/api/v1/method/{self._method_uuid('get_method_factors', method_id, collection)}/factors",
                params={"collection": collection},
            )
        )
        return [MethodFactor.from_json(f) for f in raw]

    def get_mapping_status(
        self,
        method_id: str,
        db_name: str | None = None,
        *,
        collection: str | None = None,
    ) -> MappingStatus:
        """How well a method's factors map onto a database's biosphere flows.

        Reports the cascade breakdown (matched by UUID / CAS / name / synonym),
        the ``coverage`` fraction, and the ``unmapped_flows`` still without a CF.
        ``collection`` names the collection to read when several carry the
        method.
        """
        target = self._db(db_name)
        return MappingStatus.from_json(
            self._json(
                self._session.get(
                    f"{self.base_url}/api/v1/db/{target}"
                    f"/method/{self._method_uuid('get_mapping_status', method_id, collection)}/mapping",
                    params={"collection": collection},
                )
            )
        )

    def get_collection_coverage(
        self, collection: str, db_name: str | None = None
    ) -> CollectionCoverage:
        """How much of a database a whole method collection characterizes.

        Counts the distinct emission and resource flows at least one of the
        collection's methods resolves a factor for, with the same lookup
        scoring uses. Distinct across methods: their factors overlap, so the
        per-method figures from :meth:`get_mapping_status` do not add up to
        this number.
        """
        target = self._db(db_name)
        return CollectionCoverage.from_json(
            self._json(
                self._session.get(
                    f"{self.base_url}/api/v1/db/{target}/method-collection/{urllib.parse.quote(collection, safe='')}/coverage"
                )
            )
        )

    def get_stats(self) -> dict:
        """Return the engine's runtime statistics.

        ``memory`` is what the engine holds (``held_bytes``), the most it may
        hold (``limit_bytes``), at which it stops, and whether the first is
        ``close_to_limit``: ``None`` for an engine given no limit, absent before
        wire revision 162. The tables the engine builds after a load, or
        for a first score, show up to a minute later, and a database replaced
        under its name up to ten. ``memory_used_bytes`` counts data no longer
        used as well, so it goes up and down while nothing is loaded or
        unloaded.

        Keys are already snake_case on the wire, so this returns the raw dict.
        """
        return self._json(self._session.get(f"{self.base_url}/api/v1/stats"))


def _resolve_wire_name(py_name: str, op: _Operation) -> str | None:
    """Match a Python kwarg name to a spec parameter name, or return None."""
    spec_params = op.wire_names
    for candidate in _candidate_wire_names(py_name):
        if candidate in spec_params:
            return candidate
    return None


def _flows_targets(flows_like: FlowsTarget | Sequence[FlowsTarget] | None) -> tuple:
    """The targets ``flows_like`` names, in order; none for ``None``."""
    if flows_like is None:
        return ()
    if isinstance(flows_like, (FlowListTarget, DatabaseTarget, MethodCollectionTarget)):
        return (flows_like,)
    targets = tuple(flows_like)
    if not targets:
        raise VolcaError("flows_like names at least one target")
    return targets
