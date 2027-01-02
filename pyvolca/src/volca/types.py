"""Data types for Volca API responses."""

import dataclasses
import re
from collections.abc import Mapping, Sequence
from dataclasses import dataclass, field
from datetime import date
from enum import Enum
from typing import Any, Callable, ClassVar, Generic, Iterator, Literal, TypeVar, Union

from ._compat import warn_renamed


_CAMEL_BOUNDARY = re.compile(r"(?<!^)(?=[A-Z])")


def _to_snake(s: str) -> str:
    """camelCase → snake_case. Idempotent on already-snake strings."""
    return _CAMEL_BOUNDARY.sub("_", s).lower()


@dataclass
class FromJson:
    """Mixin: build the dataclass from a JSON dict by snake-casing keys.

    Picks only the keys that match declared fields. Subclasses with nested
    dataclass fields, recursive parsing, or envelope unwrapping should
    override `from_json`.
    """

    @classmethod
    def from_json(cls, d: dict) -> Any:
        names = {f.name for f in dataclasses.fields(cls)}
        return cls(**{k: v for k, v in ((_to_snake(k), v) for k, v in d.items()) if k in names})


class _StrEnum(str, Enum):
    """Base for str-backed enums whose f-string form is the wire value.

    Python 3.11 added :class:`enum.StrEnum`, but pyvolca still supports
    3.10, so we mimic its behavior with explicit overrides. Subclasses
    inherit equality with raw strings (from ``str``), JSON serialise as
    their value (also from ``str``), and ``str(X.A)`` / ``f"{X.A}"``
    return ``"a"`` instead of ``"X.A"``.
    """

    __str__ = str.__str__  # type: ignore[assignment]
    __format__ = str.__format__  # type: ignore[assignment]


T = TypeVar("T")


@dataclass
class SearchResults(Generic[T]):
    """Paginated wire envelope, mirrors Haskell ``SearchResults a``.

    Carries one page of results plus pagination metadata. Iterating walks
    every page lazily, fetching subsequent pages on demand via the
    ``_fetch`` callback. ``len()`` returns ``total``: the server-reported
    count across *all* pages, not just the items currently held.

    Wire fields (``results``, ``total``, ``offset``, ``limit``, ``has_more``,
    ``search_time_ms``) mirror the server type exactly. Page-style helpers
    (``page_size``, ``page(n)``) are client conveniences computed from them.

    Pages fetched during iteration are cached on the instance, so re-iterating
    replays the cache without hitting the server. Wrap in ``list(...)`` to
    materialise eagerly if you prefer.
    """

    results: list[T]
    total: int
    offset: int
    limit: int
    has_more: bool
    search_time_ms: float

    # Page fetcher: (offset, limit) -> raw JSON dict in the SearchResults
    # wire shape. ``limit`` may be None to let the server apply its own
    # default. None on detached envelopes (single-page in-memory results).
    _fetch: Callable[[int, int | None], dict] | None = field(
        default=None, repr=False, compare=False
    )
    _parse: Callable[[dict], T] | None = field(default=None, repr=False, compare=False)
    # Items fetched lazily during iteration past ``results``. Cached so that
    # a second iteration replays without re-hitting the server.
    _fetched: list[T] = field(default_factory=list, repr=False, compare=False)
    _exhausted: bool = field(default=False, repr=False, compare=False)

    @property
    def page_size(self) -> int:
        """Server-applied limit (page size for further fetches)."""
        return self.limit

    def __len__(self) -> int:
        return self.total

    def __getitem__(self, i: "int | slice") -> "T | list[T]":
        """Index or slice the *current* page only.

        Use ``list(sr)`` first when you need indexing/slicing across all
        pages; ``__getitem__`` deliberately stays local to avoid hidden
        round trips.
        """
        return self.results[i]

    def __iter__(self) -> Iterator[T]:
        """Yield items across all pages, fetching subsequent pages on demand.

        Yields the initial page, then any already-cached follow-up pages,
        then continues fetching until ``has_more`` is False. Subsequent
        iterations replay from the cache.

        Raises :class:`RuntimeError` if the server returns ``hasMore=True``
        with no items: that means the pagination contract is broken and
        silently stopping would let callers consume an incomplete result
        set without ever learning the engine misbehaved.
        """
        yield from self.results
        yield from self._fetched
        if self._exhausted or not self.has_more or self._fetch is None or self._parse is None:
            self._exhausted = True
            return
        offset = self.offset + len(self.results) + len(self._fetched)
        limit = self.limit
        while True:
            raw = self._fetch(offset, limit)
            items = [self._parse(x) for x in raw.get("results", [])]
            if not items:
                raise RuntimeError(
                    f"Server returned hasMore=True with no items at offset={offset}, "
                    f"limit={limit}. Pagination contract broken, refusing to truncate "
                    "silently. Report this to the engine team."
                )
            self._fetched.extend(items)
            yield from items
            if not raw.get("hasMore", False):
                self._exhausted = True
                return
            offset = raw.get("offset", offset) + len(items)

    def page(self, n: int, *, page_size: int | None = None) -> "SearchResults[T]":
        """Fetch a specific page (1-based). Returns a fresh SearchResults.

        ``page_size`` overrides the current ``limit`` for the fetched page;
        the returned envelope's ``limit`` reflects what the server actually
        applied.
        """
        if n < 1:
            raise ValueError(f"page must be >= 1, got {n}")
        if self._fetch is None or self._parse is None:
            raise RuntimeError(
                "SearchResults has no fetcher attached, cannot fetch additional pages. "
                "This SearchResults was likely constructed in-memory (e.g. a test fixture)."
            )
        ps = page_size if page_size is not None else self.limit
        offset = (n - 1) * ps
        raw = self._fetch(offset, ps)
        return SearchResults.from_raw(raw, parse=self._parse, fetch=self._fetch)

    @classmethod
    def from_raw(
        cls,
        raw: dict,
        *,
        parse: Callable[[dict], T],
        fetch: Callable[[int, int | None], dict] | None = None,
    ) -> "SearchResults[T]":
        """Build from the wire envelope.

        Wire keys: ``results``, ``total``, ``offset``, ``limit``, ``hasMore``,
        ``searchTimeMs``. ``fetch`` is the callback used by iteration and
        ``page(n)`` to retrieve further pages. Omit only when the envelope
        is a single-page snapshot (``hasMore=False``); otherwise iteration
        would silently truncate and the constructor raises.

        When ``fetch`` is provided (the production path), every wire key is
        required: missing fields would let pyvolca silently default to a
        truncated total or page size, which is the exact silent-undercount
        bug 0.5.0 set out to eliminate. When ``fetch`` is None (test
        fixtures), missing fields fall back to permissive defaults so
        callers can build small envelopes by hand.
        """
        items = [parse(x) for x in raw.get("results", [])]
        if fetch is not None:
            missing = {"total", "offset", "limit", "hasMore"} - set(raw)
            if missing:
                raise ValueError(
                    f"SearchResults wire envelope is missing required keys: {sorted(missing)}. "
                    "The engine's response shape changed or this isn't a SearchResults envelope."
                )
            return cls(
                results=items,
                total=raw["total"],
                offset=raw["offset"],
                limit=raw["limit"],
                has_more=raw["hasMore"],
                search_time_ms=raw.get("searchTimeMs", 0.0),
                _fetch=fetch,
                _parse=parse,
            )
        # Detached fixture: lenient defaults, but still refuse hasMore=True
        # (would silently truncate during iteration).
        has_more = raw.get("hasMore", False)
        if has_more:
            raise ValueError(
                "SearchResults envelope reports hasMore=True but no fetch callback "
                "was provided. Iteration would silently truncate. Pass fetch=, or "
                "set hasMore=False on test fixtures."
            )
        return cls(
            results=items,
            total=raw.get("total", len(items)),
            offset=raw.get("offset", 0),
            limit=raw.get("limit", len(items)),
            has_more=False,
            search_time_ms=raw.get("searchTimeMs", 0.0),
            _fetch=None,
            _parse=parse,
        )


class DatabaseStatus(_StrEnum):
    """Lifecycle state of a database in the engine.

    ``UNLOADED``: declared in the engine config but not yet loaded.
    ``PARTIALLY_LINKED``: loaded, but some cross-DB flow references could
    not be resolved against currently-loaded dependencies.
    ``LOADED``: loaded and fully linked.

    Inherits from :class:`str`, so ``dataclasses.asdict(db)["status"]``
    serialises as the bare wire string.
    """

    UNLOADED = "unloaded"
    PARTIALLY_LINKED = "partially_linked"
    LOADED = "loaded"


_NO_PACKAGE_FOR_VOLCA = "This engine makes no package for another Volca."


@dataclass
class DatabaseInfo(FromJson):
    """One entry of :meth:`Client.list_databases`.

    ``depends_on`` names the databases this one links against for cross-DB
    flow resolution, mirroring the ``dependsOn`` list surfaced by the relink
    endpoint. Derived from the engine's declared topology, not runtime state.

    ``allocation`` is the key its multi-output blocks were divided by:
    ``"declared"`` for the shares the source itself states, otherwise the name
    of the property recomputed them (``"dry mass"``, ``"wet mass"``,
    ``"price"``), or ``"none"`` for blocks kept whole. A child divided by a
    system model reports its model's default property; its exceptions are in
    :meth:`Client.system_model`. Without it a column of shares cannot say
    which of the two it is showing.
    ``source`` names the database this one was derived from, and is ``None``
    for one read straight from its files. Both are ``None`` against an engine
    older than wire revision 20.

    ``licence`` is what it is served under, its source's for a copy, the
    shape :meth:`Client.set_licence` returns. ``None`` against an engine older
    than wire revision 41, which refused no download.

    ``release`` is which published database it is, as its owner declared it:
    ``{"name", "version", "systemModel"}``, the shape
    :meth:`Client.set_release` takes. ``None`` when none is declared, and
    against an engine older than wire revision 48.

    ``modification`` says how its data differ from the files it reads:
    ``{"edited": bool, "reallocated": bool, "original": str | None}``, edited
    when its history (:meth:`Client.database_history`) holds a change,
    reallocated when its multi-output processes are divided otherwise than the
    original's. ``original`` is the name of the database whose data a modified
    one modifies, which its data never leave without their changes report;
    ``None`` for an unmodified database and for one written from an empty
    database, and absent against an engine older than wire revision 148.
    ``None`` against an engine older than wire revision 79.

    ``copied_from`` names the databases its variants were made from, each with
    the licence it is held to: ``[{"database", "licence"}]``. ``None`` until
    the database is loaded, and against an engine older than wire revision 174.

    ``sharing_refusal`` says why a licence keeps the database from being
    exported or packaged: its own, or that of a database of ``copied_from``.
    ``None`` when nothing does, and against an engine older than wire revision
    174, which asks no licence but the database's own.

    ``package_refusal`` says why it has no package for another Volca
    (:meth:`Client.package_database`): the engine's configuration declares it
    instead of it being uploaded, it is divided by a system model, or its
    files are not on the engine's disk. ``None`` when it has one. Against an
    engine older than wire revision 149, which makes none, it says so; one
    older than wire revision 160 also refuses a database that records no
    change.

    ``package_its_files`` says whether that package always carries the files
    the database was uploaded with, which are its own, so that it comes back
    as one database. ``False`` for a copy or a parent, whose package replays
    on the files of ``package_original``, for a database written from an
    empty one, when there is no package, and against an engine older than
    wire revision 160.

    ``package_original``, for a copy or a parent, whose package replays on
    the files of another database, names that one:
    ``{"name", "displayName", "refusal"}``, ``refusal`` saying why its files
    cannot travel in the package
    (``package_database(include_original=True)``), ``None`` when they can.
    ``None`` for a database that owns its files or is written from an empty
    one, when there is no package, and against an engine older than wire
    revision 154.

    ``arrival``, for a database made again from such a package, says what the
    package asked for and what stands for it here:
    ``{"origin": retained | None, "depends": [retained]}``, each ``retained``
    being ``{"asked": {"name", "release"}, "here": name}``. ``origin`` is the
    database whose files its journal replays on, with ``"carried": True`` when
    it was made of the files the package carried. ``None`` for a database made
    here, and against an engine older than wire revision 152.

    ``added`` is the moment the engine made it, in UTC to the second
    (``"2026-10-28T13:30:59Z"``), so that sorting the texts sorts by time.
    ``None`` for a database the configuration declares and for one made before
    the engine kept the moment, which is not guessed from the age of a file,
    and against an engine older than wire revision 90.
    """

    name: str
    display_name: str
    status: DatabaseStatus
    path: str
    load_at_startup: bool = False
    is_uploaded: bool = False
    activity_count: int = 0
    description: str | None = None
    format: str | None = None
    depends_on: list[str] = field(default_factory=list)
    allocation: str | None = None
    source: str | None = None
    licence: dict | None = None
    release: dict | None = None
    modification: dict | None = None
    copied_from: list[dict] | None = None
    sharing_refusal: str | None = None
    package_refusal: str | None = None
    package_its_files: bool = False
    package_original: dict | None = None
    added: str | None = None
    arrival: dict | None = None

    @property
    def modified(self) -> bool:
        """Whether its data differ from the files it reads."""
        return bool(self.modification and any(self.modification.values()))

    @property
    def keeps_its_changes_report(self) -> bool:
        """Whether its data leave only with their changes report: they modify an
        original's. Against an engine older than wire revision 148, which names
        no original, whether they are modified at all."""
        if self.modification and "original" in self.modification:
            return self.modification["original"] is not None
        return self.modified

    @classmethod
    def from_json(cls, d: dict) -> "DatabaseInfo":
        names = {f.name for f in dataclasses.fields(cls)}
        kwargs = {k: v for k, v in ((_to_snake(k), v) for k, v in d.items()) if k in names}
        kwargs["status"] = DatabaseStatus(kwargs["status"])
        if "packageRefusal" not in d:
            kwargs["package_refusal"] = _NO_PACKAGE_FOR_VOLCA
        return cls(**kwargs)


@dataclass
class ScoringIndicator(FromJson):
    """One per-variable entry inside ``LCIABatchResult.scoring_indicators``.

    ``value`` is pre-multiplied by the scoring set's ``displayMultiplier``
    (configured in the scoring TOML) and expressed in the set's display unit.
    ``category`` is the indicator's display name: the scoring set's
    ``labels`` entry when one is configured (typically for computed
    variables), otherwise the impact category the variable was resolved
    from, or as a last resort the raw variable key.
    """

    category: str
    value: float


@dataclass
class FlowContribution(FromJson):
    """Top contributing elementary flow for an impact category.

    Emitted inside ``LCIAResult.top_contributors``.
    """

    flow_name: str
    contribution: float  # in the impact unit
    share_pct: float  # 0..100
    flow_id: str
    category: str  # e.g. "air/urban air"
    cf_value: float = 0.0  # the factor the score applied; effective (contribution / quantity) where factors depend on location
    compartment: str | None = None
    match_kind: str | None = None  # how the factor was found; None when no factor in the method reaches this flow, and on every row of a single score
    absolute_share_pct: float = 0.0  # |contribution| over the sum of every flow's |contribution|, withheld lines included (wire revision 125)
    cumulative_share_pct: float = 0.0  # the same for this row and every row before it (wire revision 125)


@dataclass
class WithheldShare:
    """A dependency whose licence keeps what weighs in its scores, in one
    line: its part of the score and why it is not detailed. The detailed
    rows and these lines add up to the score (wire revision 46)."""

    database: str
    contribution: float
    share_pct: float
    reason: str

    @classmethod
    def from_json(cls, d: dict) -> "WithheldShare":
        return cls(database=d["database"], contribution=d["contribution"], share_pct=d["sharePct"], reason=d["reason"])


@dataclass
class WithheldInput:
    """A listed process of a supply chain that buys from a database whose
    licence keeps the amounts of its exchanges: its edges to that database
    are not listed, so part of its weight comes from there and not from the
    process itself (wire revision 47)."""

    consumer: str
    database: str

    @classmethod
    def from_json(cls, d: dict) -> "WithheldInput":
        return cls(consumer=d["consumer"], database=d["database"])


@dataclass
class WithheldProcesses:
    """A dependency whose licence keeps the amounts of its exchanges, in one
    line of a supply chain or an aggregation: how many of its processes are
    reached, and why they are not listed (wire revision 46)."""

    database: str
    processes: int
    reason: str

    @classmethod
    def from_json(cls, d: dict) -> "WithheldProcesses":
        return cls(database=d["database"], processes=d["processes"], reason=d["reason"])


@dataclass
class CutoffInput:
    """A product input no loaded database supplies, which the result counted
    as zero: how much of it the chain asks per unit of the activity computed,
    and by how many of its processes (wire revision 58)."""

    database: str
    product: str
    supplier: str | None  # the supplier activity the input names by name, if any
    location: str  # empty when the input names none
    unit: str
    amount: float
    consumers: int
    reasons: list[dict]  # each {"reason": code, "detail": text or None}, why no supplier was found

    @classmethod
    def from_json(cls, d: dict) -> "CutoffInput":
        return cls(
            database=d["database"],
            product=d["product"],
            supplier=d.get("supplier"),
            location=d["location"],
            unit=d["unit"],
            amount=d["amount"],
            consumers=d["consumers"],
            reasons=d["reasons"],
        )


@dataclass
class WithheldCutoffs:
    """How many unsupplied inputs a result met inside a database whose
    licence keeps its detail to itself, the one asked included, counted
    without naming them (wire revision 58)."""

    database: str
    count: int

    @classmethod
    def from_json(cls, d: dict) -> "WithheldCutoffs":
        return cls(database=d["database"], count=d["count"])


@dataclass
class ExchangeContribution:
    """What one line of an activity adds to one of its scores.

    ``position`` is the line's position among the activity's exchanges, the
    ``position`` of the exchange :meth:`Client.get_activity` lists, so lines
    can be grouped into stages (ingredients, transport, packaging) by
    whatever the caller knows of them. ``share_pct`` is negative for a line
    that lowers the score.
    """

    position: int
    contribution: float
    share_pct: float

    @classmethod
    def from_json(cls, d: dict) -> "ExchangeContribution":
        return cls(position=d["position"], contribution=d["contribution"], share_pct=d["sharePct"])


@dataclass
class ProbableMiss:
    """A flow a score read no factor for, although its method writes the same
    substance elsewhere in the flow's medium, or under a synonym.

    A flow reads the factor of its own subcompartment, of its whole medium, or
    of the one an ``if_absent`` row of the compartment table sends it to, and a
    resource then the line its name has at ``unspecified``. Ammonia
    emitted indoors scores nothing under a method that writes ammonia only for
    urban and non-urban air, and that collection writes nothing for indoor air.
    ``up_to`` is what the flow would add to the score at the largest of the
    factors in ``written_at``, in the score's unit. ``written_as`` is the names
    the method gives the substance on those lines, empty from an engine before
    wire revision 150.
    """

    flow_id: str
    flow_name: str
    category: str
    compartment: str | None
    quantity: float
    unit: str
    written_at: list[str]
    factor: float
    up_to: float
    up_to_share_pct: float
    written_as: list[str] = field(default_factory=list)

    @classmethod
    def from_json(cls, d: dict) -> "ProbableMiss":
        return cls(
            flow_id=d["flowId"],
            flow_name=d["flowName"],
            category=d["category"],
            compartment=d.get("compartment"),
            quantity=d["quantity"],
            unit=d["unit"],
            written_at=list(d["writtenAt"]),
            factor=d["factor"],
            up_to=d["upTo"],
            up_to_share_pct=d["upToSharePct"],
            written_as=list(d.get("writtenAs", [])),
        )


@dataclass
class ProbableMisses:
    """The flows a score probably missed: the ten biggest able to move it by a
    thousandth or more (all of them beside a zero score), and how many more.
    ``withheld`` says why none is shown, when a database the score reads keeps
    the amounts of its exchanges to itself."""

    shown: list[ProbableMiss] = field(default_factory=list)
    more: int = 0
    withheld: list[str] = field(default_factory=list)

    @classmethod
    def from_json(cls, d: dict) -> "ProbableMisses":
        return cls(
            shown=[ProbableMiss.from_json(m) for m in d.get("shown", [])],
            more=d.get("more", 0),
            withheld=list(d.get("withheld", [])),
        )


@dataclass
class BasisDatabase:
    """One database a score read, and how its data differ from its release.

    ``release`` is the published database it is, its source's for a copy, in
    the shape :meth:`Client.set_release` takes; ``None`` when none is declared.
    ``reads_files_of`` names the database whose files it reads, when that is
    another one. ``edited`` when its history holds a change, a child divided
    from an edited parent included; ``reallocated`` when its multi-output
    processes are divided otherwise than the original's; ``patched`` when its
    configuration patches exchanges as it loads.
    """

    name: str
    release: dict | None
    reads_files_of: str | None
    edited: bool
    reallocated: bool
    patched: bool

    @classmethod
    def from_json(cls, d: dict) -> "BasisDatabase":
        return cls(
            name=d["name"],
            release=d.get("release"),
            reads_files_of=d.get("readsFilesOf"),
            edited=d["edited"],
            reallocated=d["reallocated"],
            patched=d["patched"],
        )


@dataclass
class BasisMethods:
    """The method collection a score read: ``copy_of`` names the collection it
    was first copied from, and ``modified`` says whether its factors or
    categories differ from its files."""

    collection: str
    copy_of: str | None
    modified: bool

    @classmethod
    def from_json(cls, d: dict) -> "BasisMethods":
        return cls(collection=d["collection"], copy_of=d.get("copyOf"), modified=d["modified"])


@dataclass
class ScoreBasis:
    """What a score rests on (wire revision 99): the engine's version and
    commit, each database read (the one asked first), the method collection,
    and the substitutions and parameter values the request sent. Two scores
    compare only on the same basis."""

    engine: str
    databases: list[BasisDatabase]
    methods: BasisMethods
    substitutions: list["Substitution"] = field(default_factory=list)
    parameter_sets: list[list["ParameterValue"]] = field(default_factory=list)

    @classmethod
    def from_json(cls, d: dict) -> "ScoreBasis":
        return cls(
            engine=d["engine"],
            databases=[BasisDatabase.from_json(b) for b in d["databases"]],
            methods=BasisMethods.from_json(d["methods"]),
            substitutions=[Substitution(from_pid=x["from"], to_pid=x["to"], consumer=x.get("consumer")) for x in d.get("substitutions", [])],
            parameter_sets=[
                [ParameterValue(name=v["name"], value=v["value"], process=v.get("process")) for v in pset] for pset in d.get("parameterSets", [])
            ],
        )

    @classmethod
    def maybe(cls, d: dict | None) -> "ScoreBasis | None":
        return cls.from_json(d) if d else None


@dataclass(frozen=True)
class FunctionalUnit:
    """What the numbers of a computed response are for: ``amount`` of ``unit``
    of ``product``.

    The engine counts every computed number for one unit of the process's
    reference product, however much of it the source says the process produces,
    so ``amount`` is ``1`` and the response says so rather than leaving it to
    documentation. The amount the source declares stays on ``product_amount``,
    as declared by the dataset.
    """

    amount: float
    unit: str
    product: str

    @classmethod
    def from_json(cls, d: dict) -> "FunctionalUnit":
        amount = float(d["amount"])
        # Every number pyvolca hands out is read as being for one unit; another
        # amount would be a different meaning under the same attributes.
        if amount != 1:
            raise ValueError(
                f"functional unit for {amount} {d['unit']} of {d['product']!r}: "
                "this pyvolca reads results counted for 1 unit only"
            )
        return cls(amount=amount, unit=d["unit"], product=d["product"])


@dataclass
class LCIAResult:
    """LCIA score for one impact category on one activity.

    Returned directly by :meth:`Client.get_impacts`, and nested inside
    :class:`LCIABatchResult.results` (one entry per impact category).

    ``functional_unit`` is the basis ``score`` is reported against: one unit of
    the reference product (``FunctionalUnit(1, "kg", "cream")``) however much
    of it the source says the process produces.
    """

    method_id: str
    method_name: str
    category: str
    damage_category: str  # Deprecated: read `scoring_results`; removed with engine 0.16.0.
    score: float
    unit: str
    mapped_flows: int
    functional_unit: FunctionalUnit
    normalized_score: float | None = None  # Deprecated: read `scoring_results`; removed with engine 0.16.0.
    weighted_score: float | None = None  # in Pt. Deprecated: read `scoring_results`; removed with engine 0.16.0.
    top_contributors: list[FlowContribution] = field(default_factory=list)
    withheld: str | None = None
    """Why ``top_contributors`` is empty, when the database's licence keeps
    what weighs in its scores to itself (wire revision 44)."""
    withheld_databases: list[WithheldShare] = field(default_factory=list)
    cutoff_inputs: list[CutoffInput] = field(default_factory=list)
    """Inputs no loaded database supplies, counted as zero in this result
    (wire revision 58)."""
    withheld_cutoffs: list[WithheldCutoffs] = field(default_factory=list)
    """How many such inputs sit inside each database whose licence keeps
    its detail to itself, the one asked included."""
    exchange_contributions: list[ExchangeContribution] = field(default_factory=list)
    """What each line of the activity adds to ``score``, largest first, when
    asked with ``exchange_contributions=True`` (wire revision 70); they add up
    to the score. Empty otherwise, and when the database's licence keeps its
    detail or its inventory to itself."""
    probable_misses: ProbableMisses | None = None
    """The flows the score probably missed (wire revision 97); ``None`` in a
    batch of activities, which does not look for them."""
    basis: ScoreBasis | None = None
    """What the score rests on (wire revision 99), on the score of one method;
    ``None`` inside a collection's result, which says it once."""

    @classmethod
    def from_json(cls, d: dict) -> "LCIAResult":
        return cls(
            method_id=d["methodId"],
            method_name=d["methodName"],
            category=d["category"],
            damage_category=d["damageCategory"],
            score=d["score"],
            unit=d["unit"],
            mapped_flows=d["mappedFlows"],
            functional_unit=FunctionalUnit.from_json(d["functionalUnit"]),
            normalized_score=d.get("normalizedScore"),
            weighted_score=d.get("weightedScore"),
            top_contributors=[FlowContribution.from_json(c) for c in d.get("topContributors", [])],
            withheld=d.get("withheld"),
            withheld_databases=[WithheldShare.from_json(w) for w in d.get("withheldDatabases", [])],
            cutoff_inputs=[CutoffInput.from_json(c) for c in d.get("cutoffInputs", [])],
            withheld_cutoffs=[WithheldCutoffs.from_json(w) for w in d.get("withheldCutoffs", [])],
            exchange_contributions=[ExchangeContribution.from_json(c) for c in d.get("exchangeContributions", [])],
            probable_misses=ProbableMisses.from_json(d["probableMisses"]) if d.get("probableMisses") else None,
            basis=ScoreBasis.maybe(d.get("basis")),
        )


@dataclass
class LCIABatchResult:
    """Batch LCIA: every impact category in a method collection, for one activity.

    Returned by :meth:`Client.get_impacts_batch`. Carries the per-method
    impact results plus any formula-based scoring sets configured in the
    engine TOML (PEF, ECS, or any named set).

    ``scoring_indicators`` gives the per-variable normalized-weighted
    breakdown of each scoring set, already multiplied by the set's
    ``displayMultiplier`` and expressed in its display unit (see
    :class:`ScoringIndicator`). Lets callers render per-indicator charts
    alongside the aggregate ``scoring_results``. ``scoring_rows`` gives
    the same for every row of each set as :meth:`Client.scoring_sets` reads
    it, a row no score reads among them, its ``category`` the row's label.

    ``functional_unit`` is what every score of the activity is for, said once
    here as well as on each :class:`LCIAResult`. The result is for one
    activity; a :class:`BatchScores` of several carries one of these per
    :class:`ScoredActivity`, each with its own, since the activities need not
    be counted in the same unit.
    """

    results: list[LCIAResult]
    functional_unit: FunctionalUnit
    single_score: float | None = None  # Deprecated: read `scoring_results`; removed with engine 0.16.0.
    single_score_unit: str | None = None  # Deprecated: read `scoring_results`; removed with engine 0.16.0.
    norm_weight_set_name: str | None = None  # Deprecated: read `scoring_results`; removed with engine 0.16.0.
    available_nw_sets: list[str] = field(default_factory=list)  # Deprecated: read `scoring_results`; removed with engine 0.16.0.
    scoring_results: dict[str, dict[str, float]] = field(default_factory=dict)
    scoring_units: dict[str, str] = field(default_factory=dict)
    scoring_indicators: dict[str, dict[str, ScoringIndicator]] = field(default_factory=dict)
    scoring_rows: dict[str, dict[str, ScoringIndicator]] = field(default_factory=dict)
    scoring_errors: dict[str, str] = field(default_factory=dict)
    """Why each scoring set absent from ``scoring_results`` gives no score
    (wire revision 158)."""
    withheld: list[str] = field(default_factory=list)
    """What the database's licence keeps out of these scores, one sentence
    each (wire revision 44)."""
    cutoff_inputs: list[CutoffInput] = field(default_factory=list)
    """Inputs no loaded database supplies, counted as zero in this result
    (wire revision 58)."""
    withheld_cutoffs: list[WithheldCutoffs] = field(default_factory=list)
    """How many such inputs sit inside each database whose licence keeps
    its detail to itself, the one asked included."""
    basis: ScoreBasis | None = None
    """What these scores rest on (wire revision 99); ``None`` for an activity
    of a batch, which says it once in :attr:`BatchScores.basis`."""

    @classmethod
    def from_json(cls, d: dict) -> "LCIABatchResult":
        raw_indicators = d.get("scoringIndicators", {})
        raw_rows = d.get("scoringRows", {})
        return cls(
            results=[LCIAResult.from_json(r) for r in d.get("results", [])],
            functional_unit=FunctionalUnit.from_json(d["functionalUnit"]),
            single_score=d.get("singleScore"),
            single_score_unit=d.get("singleScoreUnit"),
            norm_weight_set_name=d.get("normWeightSetName"),
            available_nw_sets=d.get("availableNWsets", []),
            scoring_results=d.get("scoringResults", {}),
            scoring_units=d.get("scoringUnits", {}),
            scoring_indicators={
                set_name: {var: ScoringIndicator.from_json(si) for var, si in per_set.items()}
                for set_name, per_set in raw_indicators.items()
            },
            scoring_rows={set_name: {var: ScoringIndicator.from_json(si) for var, si in per_set.items()} for set_name, per_set in raw_rows.items()},
            scoring_errors=d.get("scoringErrors", {}),
            withheld=d.get("withheld", []),
            cutoff_inputs=[CutoffInput.from_json(c) for c in d.get("cutoffInputs", [])],
            withheld_cutoffs=[WithheldCutoffs.from_json(w) for w in d.get("withheldCutoffs", [])],
            basis=ScoreBasis.maybe(d.get("basis")),
        )


@dataclass
class PerturbedResult:
    """One perturbation outcome from :meth:`Client.compute_sensitivity`.

    The engine flattens an ``Either`` on the wire: a success carries
    ``impact`` and ``delta_impact`` (with ``error`` None), a failure carries
    ``error`` (with the other two None). ``perturbation`` echoes the request
    entry (including its ``label`` if one was supplied), so results correlate
    without an out-of-band index.
    """

    perturbation: dict
    impact: "LCIAResult | None"
    delta_impact: "float | None"
    error: "str | None"

    @classmethod
    def from_json(cls, d: dict) -> "PerturbedResult":
        raw_impact = d.get("impact")
        return cls(
            perturbation=d["perturbation"],
            impact=LCIAResult.from_json(raw_impact) if raw_impact is not None else None,
            delta_impact=d.get("deltaImpact"),
            error=d.get("error"),
        )


@dataclass
class SensitivityResult:
    """Sensitivity analysis: baseline impact plus one entry per perturbation.

    Returned by :meth:`Client.compute_sensitivity`. ``perturbed`` preserves
    the order of the requested perturbations. ``functional_unit`` is what the
    baseline and every perturbed score are for.
    """

    baseline: LCIAResult
    perturbed: list[PerturbedResult]
    functional_unit: FunctionalUnit
    cutoff_inputs: list[CutoffInput] = field(default_factory=list)
    """Inputs no loaded database supplies, counted as zero in the baseline
    (wire revision 58)."""
    withheld_cutoffs: list[WithheldCutoffs] = field(default_factory=list)
    """How many such inputs sit inside each database whose licence keeps
    its detail to itself, the one asked included."""

    @classmethod
    def from_json(cls, d: dict) -> "SensitivityResult":
        return cls(
            baseline=LCIAResult.from_json(d["baseline"]),
            perturbed=[PerturbedResult.from_json(p) for p in d["perturbed"]],
            functional_unit=FunctionalUnit.from_json(d["functionalUnit"]),
            cutoff_inputs=[CutoffInput.from_json(c) for c in d.get("cutoffInputs", [])],
            withheld_cutoffs=[WithheldCutoffs.from_json(w) for w in d.get("withheldCutoffs", [])],
        )


@dataclass
class ScoredActivity:
    """One process's batch impacts inside a :class:`BatchScores`.

    ``impacts`` is the same :class:`LCIABatchResult` that
    :meth:`Client.get_impacts_batch` returns for a single process.
    ``parameter_set`` is the position of the parameter set it was scored at,
    when :meth:`Client.score_activities` was given ``parameter_sets``.
    ``product_amount`` is the amount the source declares for the activity's
    reference product, as declared by the dataset and negative for a treatment
    taking in waste, and ``product_unit`` its unit. The scores are per one
    ``product_unit`` whatever the amount, which ``impacts.functional_unit``
    says, as for :attr:`Activity.product_amount`.
    Both are ``None`` for an activity without a reference product, and from
    an engine older than wire revision 80.
    """

    process_id: str
    activity_name: str
    impacts: LCIABatchResult
    parameter_set: int | None = None
    product_amount: float | None = None
    product_unit: str | None = None


@dataclass
class UnsolvableActivity:
    """A process of a batch that resolves but has no answer, and why.

    Its supply chain reaches a process the solver cannot answer for (for
    instance two processes that each take all of what the other makes), or
    its demand cannot be put to a database it reaches. ``parameter_set`` is the position
    of the set it has no answer at, when the batch gave sets: values change
    the matrix, so a process may have an answer at one set and none at
    another.
    """

    process_id: str
    reason: str
    parameter_set: int | None = None

    @classmethod
    def from_json(cls, d: dict) -> "UnsolvableActivity":
        return cls(process_id=d["processId"], reason=d["reason"], parameter_set=d.get("parameterSet"))


@dataclass
class RefusedActivity:
    """A process of a batch whose chain reaches inputs that only a database not
    loaded would supply, or runs a process the allocation gate refused (a
    block of several products kept whole): a score would count them as zero,
    so the engine refuses it (wire revision 124).

    ``count`` is how many such inputs the chain reaches (1 for a process the
    allocation gate refused), ``reason`` the
    sentence a single score of this process is refused with, naming the main
    ones. ``parameter_set`` is the position of the set it is refused at, when
    the batch gave sets.
    """

    process_id: str
    count: int
    reason: str
    parameter_set: int | None = None

    @classmethod
    def from_json(cls, d: dict) -> "RefusedActivity":
        return cls(process_id=d["processId"], count=d["count"], reason=d["reason"], parameter_set=d.get("parameterSet"))


@dataclass
class MonteCarloMethod:
    """A method of a Monte Carlo run: every list of scores follows the order of
    :attr:`MonteCarloResult.methods`."""

    method_id: str
    name: str
    unit: str

    @classmethod
    def from_json(cls, d: dict) -> "MonteCarloMethod":
        return cls(method_id=d["methodId"], name=d["name"], unit=d["unit"])


@dataclass
class InvalidIteration:
    """An iteration left out of the statistics, for every process of the run.

    ``code`` is ``nearlySingular`` (a drawn factorisation divided by a pivot
    that lost more than six digits), ``notFinite`` (a drawn score is not a
    finite number), ``unanswered`` (a drawn chain has no solution) or
    ``refused`` (a drawn chain reaches what the deterministic one did not, and
    a score refuses it)."""

    iteration: int
    code: str
    detail: str

    @classmethod
    def from_json(cls, d: dict) -> "InvalidIteration":
        return cls(iteration=d["iteration"], code=d["code"], detail=d["detail"])


@dataclass
class CutsAtZero:
    """Lines whose draw would have changed the sign of their amount, set to zero
    instead: ``iterations_with_cut`` iterations cut at least one, ``cuts``
    counts each line once per iteration that cut it. Both add up from slice to
    slice, invalid iterations included."""

    iterations_with_cut: int
    cuts: int

    @classmethod
    def from_json(cls, d: dict) -> "CutsAtZero":
        return cls(iterations_with_cut=d["iterationsWithCut"], cuts=d["cuts"])


@dataclass
class DatabaseCoverage:
    """In one database, the exchanges of the processes a process's
    deterministic chain uses, technosphere (bought from another database
    included) and biosphere apart, and how many of them state a distribution.
    Zero drawn exchanges everywhere means the process has no uncertainty to
    show."""

    database: str
    technosphere_drawn: int
    technosphere_entries: int
    biosphere_drawn: int
    biosphere_entries: int

    @classmethod
    def from_json(cls, d: dict) -> "DatabaseCoverage":
        return cls(
            database=d["database"],
            technosphere_drawn=d["technosphereDrawn"],
            technosphere_entries=d["technosphereEntries"],
            biosphere_drawn=d["biosphereDrawn"],
            biosphere_entries=d["biosphereEntries"],
        )


@dataclass
class SampleSummary:
    """The statistics of the valid iterations' scores of one method, as numpy,
    pandas and R compute them by default: percentiles interpolated linearly,
    and the deviation of a sample, divided by n - 1 (numpy needs ``ddof=1``).
    ``sd`` is ``None`` with a single valid iteration."""

    mean: float
    sd: float | None
    median: float
    percentile2_5: float
    percentile97_5: float

    @classmethod
    def from_json(cls, d: dict) -> "SampleSummary":
        return cls(mean=d["mean"], sd=d.get("sd"), median=d["median"], percentile2_5=d["percentile2_5"], percentile97_5=d["percentile97_5"])


@dataclass
class MonteCarloProcess:
    """One process of a Monte Carlo run: its ``deterministic`` score per impact
    category, its ``coverage`` per database its chain reaches (its own first),
    the ``summary`` of each category over the valid iterations (``None`` when
    none is valid), and, when asked, its ``draws``: one row per valid
    iteration, in their order, one score per category."""

    process_id: str
    activity_name: str
    product_name: str
    deterministic: list[float]
    coverage: list[DatabaseCoverage]
    summary: list[SampleSummary] | None = None
    draws: list[list[float]] | None = None

    @classmethod
    def from_json(cls, d: dict) -> "MonteCarloProcess":
        return cls(
            process_id=d["processId"],
            activity_name=d["activityName"],
            product_name=d["productName"],
            deterministic=d["deterministic"],
            coverage=[DatabaseCoverage.from_json(c) for c in d["coverage"]],
            summary=None if d.get("summary") is None else [SampleSummary.from_json(s) for s in d["summary"]],
            draws=d.get("draws"),
        )


@dataclass
class MonteCarloResult:
    """Result of :meth:`Client.run_monte_carlo` (wire revision 141).

    The draws of an iteration depend on the seed, its number and the line
    alone: the iterations ``first_iteration`` to ``first_iteration +
    iterations - 1`` of a seed are the same whichever request asks them, so a
    longer run is asked in slices, and two runs with one seed are paired
    iteration by iteration. An iteration in ``invalid_iterations`` is left out
    for every process. ``not_found``, ``invalid``, ``unscorable``,
    ``unsolvable`` and ``refused`` list the process ids left out, as
    :class:`BatchScores` does."""

    seed: int
    first_iteration: int
    iterations: int
    basis: ScoreBasis
    methods: list[MonteCarloMethod]
    invalid_iterations: list[InvalidIteration]
    cuts_at_zero: CutsAtZero
    processes: list[MonteCarloProcess]
    not_found: list[str] = field(default_factory=list)
    invalid: list[str] = field(default_factory=list)
    unscorable: list[str] = field(default_factory=list)
    unsolvable: list[UnsolvableActivity] = field(default_factory=list)
    refused: list[RefusedActivity] = field(default_factory=list)

    @classmethod
    def from_json(cls, d: dict) -> "MonteCarloResult":
        return cls(
            seed=d["seed"],
            first_iteration=d["firstIteration"],
            iterations=d["iterations"],
            basis=ScoreBasis.from_json(d["basis"]),
            methods=[MonteCarloMethod.from_json(m) for m in d["methods"]],
            invalid_iterations=[InvalidIteration.from_json(i) for i in d["invalidIterations"]],
            cuts_at_zero=CutsAtZero.from_json(d["cutsAtZero"]),
            processes=[MonteCarloProcess.from_json(p) for p in d["processes"]],
            not_found=d["notFound"],
            invalid=d["invalid"],
            unscorable=d["unscorable"],
            unsolvable=[UnsolvableActivity.from_json(u) for u in d["unsolvable"]],
            refused=[RefusedActivity.from_json(r) for r in d["refused"]],
        )


@dataclass
class BatchScores:
    """Result of :meth:`Client.score_activities` scoring many processes at once.

    ``results`` carries one :class:`ScoredActivity` per process the engine
    computed; ``not_found`` and ``invalid`` list the process ids it could not
    resolve, and ``unscorable`` those that resolve but name an activity the
    engine refuses to score (its quality report's ``unallocated`` check says
    why; wire revision 14, empty from an older engine). ``unsolvable`` lists
    those the solver has no answer for, each with why (wire revision 112,
    empty from an older engine, which refused the whole batch instead).
    ``refused`` lists those whose chain reaches inputs only a database not
    loaded would supply (wire revision 124, empty from an older engine, which
    scored them counting those inputs as zero). A non-empty list is a partial
    result to inspect, not a failure.
    """

    results: list[ScoredActivity]
    not_found: list[str]
    invalid: list[str]
    unscorable: list[str]
    unsolvable: list[UnsolvableActivity] = field(default_factory=list)
    refused: list[RefusedActivity] = field(default_factory=list)
    basis: ScoreBasis | None = None
    """What every score of the batch rests on, said once (wire revision 99);
    ``None`` from an older engine."""
    reading_notice: str | None = None
    """Said when a scoring set of the batch weighs categories by value choices:
    ISO 14044 does not allow its scores in a comparison disclosed to the
    public (wire revision 105); ``None`` otherwise or from an older engine."""

    @classmethod
    def from_json(cls, d: dict) -> "BatchScores":
        return cls(
            results=[
                ScoredActivity(
                    process_id=r["processId"],
                    activity_name=r["activityName"],
                    impacts=LCIABatchResult.from_json(r["impacts"]),
                    parameter_set=r.get("parameterSet"),
                    product_amount=r.get("productAmount"),
                    product_unit=r.get("productUnit"),
                )
                for r in d["results"]
            ],
            not_found=d["notFound"],
            invalid=d["invalid"],
            unscorable=d.get("unscorable", []),
            unsolvable=[UnsolvableActivity.from_json(u) for u in d.get("unsolvable", [])],
            refused=[RefusedActivity.from_json(r) for r in d.get("refused", [])],
            basis=ScoreBasis.maybe(d.get("basis")),
            reading_notice=d.get("readingNotice"),
        )


class MatchMode(_StrEnum):
    """How a :class:`ClassificationFilter` value is compared against the entry.

    ``EXACT``: case-insensitive equality. ``CONTAINS``: case-insensitive
    substring. ``STARTS_WITH``: the value as the start of the entry's, so a
    code takes the codes under it (``"49"`` takes ``"4923:Freight transport
    by road"``, not ``"1049: …"``). Inherits from :class:`str` so
    ``json.dumps(MatchMode.EXACT)`` and ``dataclasses.asdict(filter)["mode"]``
    both serialise as the bare string ``"exact"`` / ``"contains"``.
    """

    EXACT = "exact"
    CONTAINS = "contains"
    STARTS_WITH = "starts-with"


MatchModeLike = Union[MatchMode, Literal["exact", "contains", "starts-with"]]
"""Internal alias: a :class:`MatchMode` member or its literal string form.

Pyright autocompletes both shapes and rejects typos (``"exct"``, ``"Exact"``)
statically; the constructor normalises to :class:`MatchMode` at runtime."""


@dataclass(init=False, frozen=True)
class ClassificationFilter:
    """Filter a supply-chain/consumers query by a classification (system, value, mode).

    Matches one classification system entry, e.g.
    ``ClassificationFilter("Category", "Agricultural\\\\Food", "exact")`` or
    ``ClassificationFilter("Category", "Agricultural\\\\Food", MatchMode.EXACT)``.
    Multiple filters are AND-combined by the server.
    """

    system: str
    value: str
    mode: MatchMode = MatchMode.CONTAINS

    def __init__(
        self,
        system: str,
        value: str,
        mode: MatchModeLike = MatchMode.CONTAINS,
    ):
        if isinstance(mode, MatchMode):
            resolved = mode
        else:
            try:
                resolved = MatchMode(mode)
            except ValueError:
                valid = ", ".join(repr(m.value) for m in MatchMode)
                raise ValueError(
                    f"mode must be one of {valid} (or a MatchMode member); got {mode!r}"
                ) from None
        object.__setattr__(self, "system", system)
        object.__setattr__(self, "value", value)
        object.__setattr__(self, "mode", resolved)


class Attribution(_StrEnum):
    """What a group's part of a score is.

    ``FIRST_MATCH``: the whole chain below the first process of a group met
    on the way up from the root, what it buys included. ``OWN``: its
    processes' own emissions only. Left out, the reading is ``FIRST_MATCH``,
    unless a group keeps a substance (:class:`FlowCriteria`): only own
    emissions split by substance, so the reading is then ``OWN``, and the
    engine refuses ``FIRST_MATCH`` named with such a group.
    """

    FIRST_MATCH = "first-match"
    OWN = "own"


AttributionLike = Union[Attribution, Literal["first-match", "own"]]


class SubstanceMatch(_StrEnum):
    """How a :class:`FlowCriteria` reads its substance.

    ``SUBSTANCE``: the substance itself, by the flow's own name (case aside),
    a name the synonym registry gives the same substance, a chemical formula
    or a CAS: ``"methane"`` takes fossil and biogenic methane, never a CFC.
    ``CONTAINS``: text the flow's name contains.
    """

    SUBSTANCE = "substance"
    CONTAINS = "contains"


SubstanceMatchLike = Union[SubstanceMatch, Literal["substance", "contains"]]


@dataclass(init=False, frozen=True)
class FlowCriteria:
    """The emissions or resources a :class:`Group` keeps: a ``substance``, read
    as ``match`` says, and a ``medium`` (``"air"``, ``"water"``, ``"soil"``,
    ``"natural resource"``…), at least one of the two.

    The medium tells emissions from resources: ``FlowCriteria("CO2")`` also
    takes the carbon dioxide taken from the air, ``FlowCriteria("CO2",
    medium="air")`` only what goes to it. The engine refuses a medium it does
    not know, naming the ones it does.
    """

    substance: str | None = None
    match: SubstanceMatch = SubstanceMatch.SUBSTANCE
    medium: str | None = None

    def __init__(
        self,
        substance: str | None = None,
        match: SubstanceMatchLike = SubstanceMatch.SUBSTANCE,
        medium: str | None = None,
    ):
        try:
            resolved = SubstanceMatch(match)
        except ValueError:
            valid = ", ".join(repr(m.value) for m in SubstanceMatch)
            raise ValueError(f"match must be one of {valid} (or a SubstanceMatch member); got {match!r}") from None
        if substance is not None and not substance.strip():
            raise ValueError("A substance to keep cannot be blank.")
        if medium is not None and not medium.strip():
            raise ValueError("A medium to keep cannot be blank.")
        if substance is None and medium is None:
            raise ValueError("A group keeping flows needs a substance or a medium: without one it would take every emission.")
        if substance is None and resolved is SubstanceMatch.CONTAINS:
            raise ValueError("match='contains' reads a substance's name: give the substance.")
        object.__setattr__(self, "substance", substance)
        object.__setattr__(self, "match", resolved)
        object.__setattr__(self, "medium", medium)

    def to_wire(self) -> dict:
        written = {"name": self.substance, "match": self.match.value if self.substance is not None else None, "medium": self.medium}
        return {k: v for k, v in written.items() if v is not None}

    @classmethod
    def from_json(cls, d: dict) -> "FlowCriteria":
        return cls(substance=d.get("name"), match=d.get("match") or SubstanceMatch.SUBSTANCE, medium=d.get("medium"))


@dataclass(frozen=True)
class Group:
    """One group of a split between groups: ``name`` is the line its part gets.

    A process goes to the first group of the list it answers. ``activity_name``
    and ``product`` are contained in the process's, ``location`` answers for
    its place, ``classifications`` are alternatives within one system and all
    required across systems, and ``left_out`` leaves out what it matches. The
    engine refuses a group that keeps nothing: ``left_out`` alone is not enough.

    ``flow`` keeps only the emissions of a substance: of the group's processes,
    or of every process when the group names none (``Group("N2O",
    flow=FlowCriteria("N2O"))``). An emission then goes to the first group
    taking both its process and its substance, and the root's emissions only
    to groups naming a substance alone. Such groups read own emissions only
    (see :class:`Attribution`).
    """

    name: str
    activity_name: str | None = None
    product: str | None = None
    location: str | None = None
    classifications: tuple[ClassificationFilter, ...] = ()
    left_out: tuple[ClassificationFilter, ...] = ()
    flow: FlowCriteria | None = None

    def to_wire(self) -> dict:
        classes = [{"system": c.system, "value": c.value, "mode": c.mode.value} for c in self.classifications] + [
            {"system": c.system, "value": c.value, "mode": "not-" + c.mode.value} for c in self.left_out
        ]
        written = {
            "name": self.activity_name,
            "product": self.product,
            "location": self.location,
            "classifications": classes or None,
            "flow": self.flow.to_wire() if self.flow is not None else None,
        }
        return {"name": self.name, "filter": {k: v for k, v in written.items() if v is not None}}

    @classmethod
    def from_json(cls, d: dict) -> "Group":
        f = d["filter"]
        # The engine reads a mode case-blind and takes "equals" for "exact"; read it as it does.
        read = [(c, c["mode"].lower()) for c in f.get("classifications") or []]

        def written(c: dict, mode: str) -> ClassificationFilter:
            word = mode.removeprefix("not-")
            return ClassificationFilter(c["system"], c["value"], MatchMode("exact" if word == "equals" else word))

        return cls(
            name=d["name"],
            activity_name=f.get("name"),
            product=f.get("product"),
            location=f.get("location"),
            classifications=tuple(written(c, m) for c, m in read if not m.startswith("not-")),
            left_out=tuple(written(c, m) for c, m in read if m.startswith("not-")),
            flow=FlowCriteria.from_json(f["flow"]) if f.get("flow") else None,
        )


@dataclass
class ScoredMethod(FromJson):
    """A method a response scores: its ``id``, ``name`` and ``unit``."""

    id: str
    name: str
    unit: str


@dataclass
class GroupPart(FromJson):
    """One group's part of each score, by method id, and how many of its
    processes carry one. Once a group of the split keeps a substance, a
    process counts only when it gives the group at least one emission."""

    name: str
    scores: dict[str, float]
    activities_counted: int


@dataclass
class WithheldScores(FromJson):
    """The part of each score, by method id, of a database whose licence keeps
    its detail: its processes are in no group."""

    database: str
    scores: dict[str, float]


@dataclass
class GroupContributions:
    """A score split between groups, from :meth:`Client.group_contributions`.

    For each method, by its id, the ``groups``, the ``rest`` and the
    ``withheld_databases`` add up to the ``total``.
    """

    attribution: Attribution
    methods: list[ScoredMethod]
    total: dict[str, float]
    groups: list[GroupPart]
    rest: dict[str, float]
    withheld_databases: list[WithheldScores]
    functional_unit: FunctionalUnit

    @classmethod
    def from_json(cls, d: dict) -> "GroupContributions":
        return cls(
            attribution=Attribution(d["attribution"]),
            methods=[ScoredMethod.from_json(m) for m in d["methods"]],
            total=d["total"],
            groups=[GroupPart.from_json(g) for g in d["groups"]],
            rest=d["rest"],
            withheld_databases=[WithheldScores.from_json(w) for w in d["withheldDatabases"]],
            functional_unit=FunctionalUnit.from_json(d["functionalUnit"]),
        )


@dataclass
class GroupSet:
    """Groups made ready for one classification ``system``, from
    :meth:`Client.group_sets`: what a database whose processes carry it can be
    split by without writing a group."""

    name: str
    system: str
    groups: list[Group]

    @classmethod
    def from_json(cls, d: dict) -> "GroupSet":
        return cls(name=d["name"], system=d["system"], groups=[Group.from_json(g) for g in d["groups"]])


@dataclass
class GroupCandidate:
    """One group a process or a flow could start: the ``group``, ready to add
    at the end of the list, how many processes of the chain it takes something
    of, its part of the score once added, and the products of its heaviest
    processes."""

    group: Group
    activities_counted: int
    score: float
    examples: list[str]

    @classmethod
    def from_json(cls, d: dict) -> "GroupCandidate":
        return cls(group=Group.from_json(d["group"]), activities_counted=d["activitiesCounted"], score=d["score"], examples=d["examples"])


@dataclass
class GroupCandidates:
    """The groups a process or a flow could start, from
    :meth:`Client.group_candidates`, the narrowest first; of two that would
    take the same, the broader alone. ``total`` is the method's score of the
    root."""

    method: str
    unit: str
    total: float
    candidates: list[GroupCandidate]

    @classmethod
    def from_json(cls, d: dict) -> "GroupCandidates":
        return cls(method=d["method"], unit=d["unit"], total=d["total"], candidates=[GroupCandidate.from_json(c) for c in d["candidates"]])


@dataclass
class Activity(FromJson):
    """One activity in a database: the row returned by /activities search.

    ``process_id`` is the engine's canonical address (``activityUUID_productUUID``)
    and is what you pass to every detail endpoint (:meth:`Client.get_activity`,
    :meth:`Client.get_supply_chain`, :meth:`Client.get_impacts`, …).
    ``activity_name`` is the activity name (e.g. ``"wheat flour, at plant"``);
    ``product_name`` is the reference output product (e.g. ``"wheat flour"``);
    ``product_amount`` and ``product_unit`` are the amount of its reference
    product as declared by the dataset (typically ``1.0`` of ``"kg"`` /
    ``"mj"`` / etc.; a database imported from SimaPro or Brightway Excel
    states it in the canonical unit of its dimension, so a 1 kWh reference
    product reads ``3.6`` of ``"mj"``, and a coproduct its block states at
    0.0686462 kg reads that). It is not the basis a computed response is
    reported against: a score, an inventory, a supply chain, a path and an
    aggregate are all per **one** ``product_unit``, whatever the amount here,
    and their ``functional_unit`` says so.
    ``location`` is the
    geography code (``"FR"``, ``"GLO"``, ``"RoW"``…). A process has no name of
    its own; compose a label from ``activity_name`` + ``product_name``.

    ``allocation_percent`` is this product's share (0..100) of the parent
    activity's exchanges in a multi-output (allocated) process, e.g. a
    cheese activity that also yields whey, cream and permeate gives each
    product its own share, summing to ~100. It is ``None`` for single-output
    processes, and for a product of a block its source divided line by line,
    each input and emission by its own fraction, which leaves no share for the
    product as a whole. ``allocation_formula`` carries the raw symbolic formula when
    the source expressed the share as an expression rather than a number,
    else ``None``.

    ``mass_allocation_percent`` is the share the same product would carry if the key
    were its mass rather than what the source declared, so the two read
    side by side: the cheese above is declared 51.4 % of its block where its
    mass is 11.7 %, and a kilo of it therefore carries 4.4 times more under
    the declared key. It is ``None`` outside an activity's own product list,
    when the block's products are not all stated in a mass, and against an
    engine older than wire revision 15.

    ``block`` names the source block the process came out of, as a value to
    compare and never to read: the coproducts of one block carry the same one
    and nothing else does, which is what lets a listing gather them.
    ``block_products`` is how many products that block holds, so a page
    showing fewer rows than that knows it is showing part of a block and not
    the whole of it. Both are ``None`` against an engine older than wire
    revision 21.

    ``treats_waste`` says that the process takes in a waste, or gives out minus
    the waste it takes: a process sending it that waste writes a
    `WasteOutput`, not a `TechInput`. A treatment that a file states with a
    positive amount of a product of its own answers ``False``, and its waste is
    written as an input. It is ``None`` when the database does not hold the
    process, and against an engine older than wire revision 167.
    """

    process_id: str
    activity_name: str
    location: str
    product_name: str
    product_amount: float
    product_unit: str
    allocation_percent: float | None = None
    allocation_formula: str | None = None
    mass_allocation_percent: float | None = None
    block: str | None = None
    block_products: int | None = None
    treats_waste: bool | None = None


@dataclass
class Flow(FromJson):
    """One flow as returned by /flows.

    Mirrors the server's :code:`FlowSearchResult`. ``kind`` says which of the
    three a flow is: ``"technosphere"`` for a product one activity makes and
    another consumes, ``"biosphere"`` for a substance exchanged with nature,
    ``"waste"`` for a waste. It is ``None`` against an engine older than wire
    revision 9, which did not report it.

    ``category`` is the medium alone ("air", "water", "soil", "natural resource") and
    ``compartment`` the sub-compartment ("agricultural"), which is often all
    that tells two same-named flows apart. Only a biosphere flow has either:
    that is where "taken from nature" and "released to nature" are told apart.
    ``synonyms`` maps language code → list of synonym strings (empty when the
    database carries no synonym index).

    ``producer_count`` is how many activities make this flow, which is the
    number of ways a database offers to produce it. It is ``None`` on a flow
    no activity can produce (biosphere, waste) and against an engine older
    than wire revision 16; a zero would be the different statement that
    nothing makes it.
    """

    id: str
    name: str
    category: str
    unit_name: str
    kind: str | None = None
    compartment: str | None = None
    synonyms: dict[str, list[str]] = field(default_factory=dict)
    producer_count: int | None = None
    cas: str | None = None
    """The CAS number the database states of it, or the text it has in its
    place when that is not one (wire revision 145)."""


@dataclass
class SearchCounts(FromJson):
    """How many processes, products and flows one query matches.

    The three are disjoint and together cover the database, so they partition
    what a query found. Use them to tell which of the three a term is really
    about before listing any of them: a term matching 2 processes and 300
    flows is a substance name, not a product.

    Needs engine wire revision 17.
    """

    processes: int
    products: int
    flows: int


@dataclass
class ConsumerResult(FromJson):
    """Activity that consumes a given supplier, with BFS depth.

    ``product_amount`` is as declared by the dataset.
    """
    process_id: str
    activity_name: str
    location: str
    product_name: str
    product_amount: float
    product_unit: str
    depth: int  # hops from the queried supplier (1 = direct consumer)
    classifications: dict[str, str] = field(default_factory=dict)  # ISIC / CPC / Category, mirrors SupplyChainEntry


@dataclass
class SupplyChainEntry(FromJson):
    """One activity in a :class:`SupplyChain.entries` list.

    ``quantity_per_unit`` is the cumulative amount of this activity's reference
    product consumed for one unit of the root's reference product, in ``unit``:
    the ``functional_unit`` of the :class:`SupplyChain`, whatever amount the
    root declares.
    ``unit`` is the producing activity's reference-product unit, which for a
    database imported from SimaPro or Brightway Excel is the canonical unit of
    its dimension (``"kg"``, ``"mj"``, ``"m3"``), not the unit written on the
    exchange that consumes it. An input stated as ``0.22 kWh`` therefore shows
    up here as its equivalent in ``mj``: 1 kWh is 3.6 MJ.
    ``scaling_factor`` is the multiplier the solver applied to this activity
    for one unit of the root's reference product, which is why it equals
    ``quantity_per_unit``.
    ``classifications`` mirrors the producing activity's classifications
    (ISIC, CPC, Category, …) so callers can filter by taxonomy without a
    second :meth:`Client.get_activity` round trip.
    ``depth`` is the BFS shortest-path distance from the queried root
    (0 = the root itself), ``upstream_count`` the number of direct
    consumers of this activity inside the chain, and ``database_name``
    the database the entry lives in (they differ across linked databases).
    """

    process_id: str
    database_name: str
    activity_name: str
    location: str
    quantity_per_unit: float
    unit: str
    scaling_factor: float
    depth: int  # hops from the queried root (0 = root), BFS shortest path
    upstream_count: int
    classifications: dict[str, str] = field(default_factory=dict)


@dataclass
class PathStep:
    """One step in the supply chain path returned by get_path_to.

    Note: the /path endpoint is hand-built (aeson `object [...]`) but now
    emits camelCase keys (``processId``, ``activityName``,
    ``cumulativeQuantityPerUnit``, …) like the rest of the API.

    ``cumulative_quantity_per_unit`` is for one unit of the root's reference
    product, the ``functional_unit`` of the :class:`PathResult`.
    """
    process_id: str
    activity_name: str
    location: str
    unit: str
    cumulative_quantity_per_unit: float
    scaling_factor: float
    local_step_ratio: float | None = None  # absent on root step

    @classmethod
    def from_json(cls, d: dict) -> "PathStep":
        return cls(
            process_id=d["processId"],
            activity_name=d["activityName"],
            location=d["location"],
            unit=d["unit"],
            cumulative_quantity_per_unit=d["cumulativeQuantityPerUnit"],
            scaling_factor=d["scalingFactor"],
            local_step_ratio=d.get("localStepRatio"),
        )


@dataclass
class PathResult:
    """Shortest upstream path from a root process to a matching activity.

    ``functional_unit`` is what every quantity of the path is for.
    """
    path: list[PathStep]
    functional_unit: FunctionalUnit
    path_length: int
    total_ratio: float

    @classmethod
    def from_json(cls, d: dict) -> "PathResult":
        return cls(
            path=[PathStep.from_json(s) for s in d["path"]],
            functional_unit=FunctionalUnit.from_json(d["functionalUnit"]),
            path_length=d["path_length"],
            total_ratio=d["total_ratio"],
        )


@dataclass
class SupplyChainEdge:
    """A consumer→supplier link in the supply chain.

    ``from``/``to`` are Python keywords, so the process ids are stored under
    ``from_id``/``to_id``. ``from_db``/``to_db`` carry each endpoint's database
    name, which is required to route edges across databases (the same process
    id can exist in more than one loaded DB).
    """
    from_id: str
    from_db: str
    to_id: str
    to_db: str
    amount: float

    @classmethod
    def from_json(cls, d: dict) -> "SupplyChainEdge":
        return cls(
            from_id=d["edgeFrom"],
            from_db=d["edgeFromDb"],
            to_id=d["edgeTo"],
            to_db=d["edgeToDb"],
            amount=d["edgeAmount"],
        )


@dataclass
class SupplyChain:
    """Flat supply chain of an activity.

    ``functional_unit`` is what every quantity of the entries is for: one unit
    of the root's reference product, whatever amount the root declares
    (``root.product_amount`` stays as declared by the dataset).
    ``total_activities`` is the unfiltered upstream count; ``filtered_activities``
    is what remains after the server applies ``classification_filters`` /
    ``min_quantity`` / ``preset``. ``entries`` is the slice the server actually
    returned; it may be shorter than ``filtered_activities`` when ``limit``
    truncates. Use :attr:`has_more` to detect that case rather than comparing
    lengths by hand.
    """

    root: Activity
    functional_unit: FunctionalUnit
    total_activities: int
    filtered_activities: int
    entries: list[SupplyChainEntry] = field(default_factory=list)
    edges: list[SupplyChainEdge] = field(default_factory=list)
    withheld_databases: list[WithheldProcesses] = field(default_factory=list)
    """Dependencies whose processes are counted rather than listed, out of
    ``entries`` and ``filtered_activities``."""
    withheld_inputs: list[WithheldInput] = field(default_factory=list)
    """Listed processes buying from such a dependency, named with it, since
    the edges between them are not listed."""
    cutoff_inputs: list[CutoffInput] = field(default_factory=list)
    """Inputs no loaded database supplies, counted as zero in this result
    (wire revision 58)."""
    withheld_cutoffs: list[WithheldCutoffs] = field(default_factory=list)
    """How many such inputs sit inside each database whose licence keeps
    its detail to itself, the one asked included."""

    @property
    def has_more(self) -> bool:
        """True when the server truncated ``entries`` below ``filtered_activities``.

        Surfacing this lets callers detect silent truncation: if you passed
        ``limit=100`` and ``filtered_activities`` is 500, downstream LCA work
        would be wrong without flagging the gap.
        """
        return len(self.entries) < self.filtered_activities

    @classmethod
    def from_json(cls, d: dict) -> "SupplyChain":
        return cls(
            root=Activity.from_json(d["root"]),
            functional_unit=FunctionalUnit.from_json(d["functionalUnit"]),
            total_activities=d["totalActivities"],
            filtered_activities=d["filteredActivities"],
            entries=[SupplyChainEntry.from_json(e) for e in d["supplyChain"]],
            edges=[SupplyChainEdge.from_json(e) for e in d.get("edges", [])],
            withheld_databases=[WithheldProcesses.from_json(w) for w in d.get("withheldDatabases", [])],
            withheld_inputs=[WithheldInput.from_json(w) for w in d.get("withheldInputs", [])],
            cutoff_inputs=[CutoffInput.from_json(c) for c in d.get("cutoffInputs", [])],
            withheld_cutoffs=[WithheldCutoffs.from_json(w) for w in d.get("withheldCutoffs", [])],
        )


@dataclass
class ConsumersResponse:
    """Reverse supply chain (/consumers): paginated consumer list plus
    optional edge set. Mirrors :class:`SupplyChain` so callers have a
    uniform {entries, edges} shape in both traversal directions.

    ``consumers`` is a :class:`SearchResults[ConsumerResult]`: iterate it
    to walk every consumer across all pages. ``edges`` is populated only
    when ``include_edges=True``.
    """
    consumers: "SearchResults[ConsumerResult]"
    edges: list[SupplyChainEdge] = field(default_factory=list)

    @classmethod
    def from_json(
        cls,
        d: dict,
        *,
        fetch: Callable[[int, int | None], dict] | None = None,
    ) -> "ConsumersResponse":
        """Parse the /consumers wire envelope.

        ``fetch`` is a page fetcher returning the inner ``results`` envelope
        for ``(offset, limit)``, used by ``SearchResults`` for lazy
        iteration. The client wires this so users get pagination for free;
        callers building ConsumersResponse manually (e.g. tests) can omit
        it and the resulting SearchResults is "detached" (one page only).
        """
        inner_fetch: Callable[[int, int | None], dict] | None
        if fetch is None:
            inner_fetch = None
        else:
            page_fetch = fetch  # narrowed to non-None for the closure below

            def _fetch_results(o: int, l: int | None) -> dict:
                return page_fetch(o, l)["results"]

            inner_fetch = _fetch_results
        return cls(
            consumers=SearchResults.from_raw(
                d["results"], parse=ConsumerResult.from_json, fetch=inner_fetch,
            ),
            edges=[SupplyChainEdge.from_json(e) for e in d.get("edges", [])],
        )


# ---------------------------------------------------------------------------
# Exchanges (typed)
# ---------------------------------------------------------------------------

@dataclass(frozen=True)
class ExchangeFormula:
    """What makes an exchange's amount follow the dataset's parameters.

    ``text`` is the formula in Volca's language; ``name`` is the name other
    formulas read the amount by, when the source gives one (wire revision 64).
    """

    text: str
    name: str | None = None

    @classmethod
    def from_json(cls, d: dict | None) -> "ExchangeFormula | None":
        return cls(text=d["text"], name=d.get("name")) if d else None


def _exchange_comment(ewu: dict | None, inner: dict) -> str | None:
    """Pick the per-exchange free-text comment.

    The wire exposes it in two places: ``exComment`` flat on the
    ``ExchangeWithUnit`` envelope, and ``comment`` inside the inner
    ``Exchange`` (mirrored from the source format's free-text field).
    Prefer the flat one when present; fall back to inner.
    """
    if ewu is not None:
        flat = ewu.get("exComment")
        if flat is not None:
            return flat
    return inner.get("comment")


@dataclass(frozen=True)
class UnitDefinition:
    """A row of a unit table: the measure a unit belongs to, as the table
    spells it (``"mass"``, ``"volume"``), and how many of that measure's base
    unit it holds (``g`` is ``0.001`` of mass). The engine also reads a
    measure written as a product of base measures (``volume`` is
    ``length^3``), so two spellings can name one measure.
    """

    dimension: str
    factor: float


@dataclass(frozen=True)
class Compartment:
    """Biosphere compartment (medium + optional subcompartment).

    Frozen so it's hashable and immutable, so callers can use it as a dict key
    when grouping flows by compartment, and accidental mutation is rejected.
    """

    name: str
    sub: str | None = None

    @classmethod
    def from_json(cls, c: dict | None) -> "Compartment | None":
        if c is None:
            return None
        return cls(name=c.get("name", ""), sub=c.get("sub"))


class TechRole(_StrEnum):
    """Role a technosphere exchange plays within its host activity.

    ``REFERENCE_PRODUCT``: the activity's reference output product.
    ``COPRODUCT``: a product output the source left unallocated; an activity
    still carrying one is refused a score (see the ``unallocated`` check of
    the quality report).
    ``AVOIDED_PRODUCT``: a substitution, the product the activity displaces;
    a credit on that product's producer (wire revision 14).
    ``REFERENCE_INPUT``: the reference input (in waste-treatment activities).
    ``INPUT``: any other technosphere input.
    """

    REFERENCE_PRODUCT = "ReferenceProduct"
    COPRODUCT = "Coproduct"
    AVOIDED_PRODUCT = "AvoidedProduct"
    REFERENCE_INPUT = "ReferenceInput"
    INPUT = "Input"


def _role_is_input(role: TechRole) -> bool:
    return role in (TechRole.INPUT, TechRole.REFERENCE_INPUT)


def _role_is_reference(role: TechRole) -> bool:
    return role in (TechRole.REFERENCE_PRODUCT, TechRole.REFERENCE_INPUT)


class ClaimKind(_StrEnum):
    """How a source file designates the supplier of an exchange.

    ``PRODUCT``: the product row itself, its flow and where it has one its
    location - SimaPro, ILCD, and a Brightway row naming no activity.
    ``ID``: the supplier activity's own identifier, as EcoSpold 2 writes it.
    ``NAME``: the supplier activity by name, from a Brightway ``name`` column.
    ``NAME_ALONE``: the supplier activity by name and no product, as a
    Brightway export writes a row bought from another database (wire
    revision 71).
    ``DATASET_NUMBER``: the number the supplier dataset is published under,
    as EcoSpold 1 writes it.
    ``RECORDED``: the supplier that was found and recorded, by its
    identifier and the database it was found in; the line buys from that one
    or from nothing (wire revision 169).
    """

    PRODUCT = "ClaimByProduct"
    ID = "ClaimById"
    NAME = "ClaimByName"
    NAME_ALONE = "ClaimByNameAlone"
    DATASET_NUMBER = "ClaimByDatasetNumber"
    RECORDED = "ClaimRecorded"


@dataclass(frozen=True)
class SupplierClaim:
    """What the source said about an exchange's supplier, before linking.

    Every format designates a supplier differently, and linking overwrites
    what it resolved to; this is the claim itself, which linking never
    rewrites, so a reader can tell what the file asked for from what the
    engine found. ``value`` is the identifier, name or dataset number the
    claim carries, and is ``None`` for :attr:`ClaimKind.PRODUCT`, which names
    the supplier by the product row and carries nothing else. ``database`` is
    the one a :attr:`ClaimKind.RECORDED` supplier was found in, ``None`` when
    it is the database that holds the line, and ``None`` for every other kind.

    Wire revision 23; ``None`` on a technosphere exchange from an older engine.
    """

    kind: ClaimKind
    value: str | int | None = None
    database: str | None = None

    @classmethod
    def from_json(cls, d: dict | None) -> "SupplierClaim | None":
        if not d or "tag" not in d:
            return None
        kind = ClaimKind(d["tag"])
        if kind is ClaimKind.RECORDED:
            home = d["contents"]
            return cls(kind=kind, value=home["activity"], database=home["database"])
        return cls(kind=kind, value=d.get("contents"))


@dataclass
class TechnosphereExchange:
    """An exchange with another activity. Carries no compartment: the
    producing activity's classifications describe the product taxonomy.

    ``supplier_claim`` is how the source designated the supplier, which is not
    the same question as which activity it resolved to: ``target_process_id``
    is the answer, this is what was asked (wire revision 23).
    """

    flow_name: str
    amount: float
    unit: str
    role: TechRole
    target_activity_name: str | None
    target_location: str | None
    target_process_id: str | None
    comment: str | None = None
    supplier_claim: SupplierClaim | None = None
    formula: ExchangeFormula | None = None
    position: int | None = None
    """The line's position among the activity's exchanges, which names it in
    :attr:`LCIAResult.exchange_contributions` (wire revision 70); None where
    the engine does not say it."""
    selector: "ExchangeSelector | None" = None
    """What :meth:`Client.edit_exchanges` reaches this line by (wire revision
    76); None on the product side, which no edit reaches, and where the engine
    does not say it."""
    spread: "Uncertainty | None" = None
    """How the amount may vary, as the source states it, in the numbers of
    ``amount`` (wire revision 139). None where the source states none, or where
    the engine does not say it."""
    cas: str | None = None
    """The flow's CAS number, or the text the database has in its place when
    that is not one (wire revision 145)."""

    is_biosphere: bool = False  # discriminator for callers using duck typing
    is_waste: bool = False

    @property
    def is_input(self) -> bool:
        """True for technosphere inputs (``role`` is ``INPUT`` or ``REFERENCE_INPUT``).

        Lets callers split exchanges into inputs vs. outputs without
        knowing the four-role taxonomy.
        """
        return _role_is_input(self.role)

    @property
    def is_reference(self) -> bool:
        """True for reference roles (``REFERENCE_PRODUCT`` / ``REFERENCE_INPUT``).

        The reference exchange is the one that defines the activity's
        functional unit, the basis the LCA result is normalised to.
        """
        return _role_is_reference(self.role)

    @classmethod
    def from_json(cls, ewu: dict) -> "TechnosphereExchange":
        inner = ewu["exchange"]
        return cls(
            flow_name=ewu["flowName"],
            amount=inner["amount"],
            unit=ewu["unitName"],
            role=TechRole(inner["role"]),
            target_activity_name=ewu.get("targetActivityName"),
            target_location=ewu.get("targetLocation"),
            target_process_id=ewu.get("targetProcessId"),
            comment=_exchange_comment(ewu, inner),
            formula=ExchangeFormula.from_json(inner.get("formula")),
            position=ewu.get("position"),
            selector=ExchangeSelector.from_json(ewu.get("selector")),
            spread=Uncertainty.from_json(inner.get("spread")),
            cas=ewu.get("cas"),
            supplier_claim=SupplierClaim.from_json(inner.get("supplierClaim")),
        )


class BioDirection(_StrEnum):
    """Direction of a biosphere exchange.

    ``RESOURCE``: extraction from the environment (input).
    ``EMISSION``: release to the environment (output).

    Lookup is case-insensitive (``BioDirection("emission")`` works): the
    engine reads the wire value that way, so the client should not be
    stricter than the server it speaks for.
    """

    RESOURCE = "Resource"
    EMISSION = "Emission"

    @classmethod
    def _missing_(cls, value: object) -> "BioDirection | None":
        if isinstance(value, str):
            for member in cls:
                if member.value.lower() == value.lower():
                    return member
        return None


def _direction_is_input(direction: BioDirection) -> bool:
    return direction is BioDirection.RESOURCE


@dataclass
class BiosphereExchange:
    """An exchange with the environment (resource extraction or emission).

    ``flow_id`` is what a line writes back when its words cannot address the
    flow on their own: a name several flows answer to, or one whose source
    recorded no compartment. Everything else restates as
    :meth:`BioExchange.from_name` takes it.
    """

    flow_name: str
    compartment: Compartment | None
    amount: float
    unit: str
    direction: BioDirection  # "Resource" = extraction, "Emission" = release
    flow_id: str
    comment: str | None = None
    formula: ExchangeFormula | None = None
    position: int | None = None
    """The line's position among the activity's exchanges, which names it in
    :attr:`LCIAResult.exchange_contributions` (wire revision 70); None where
    the engine does not say it."""
    selector: "ExchangeSelector | None" = None
    """What :meth:`Client.edit_exchanges` reaches this line by (wire revision
    76); None on the product side, which no edit reaches, and where the engine
    does not say it."""
    spread: "Uncertainty | None" = None
    """How the amount may vary, as the source states it, in the numbers of
    ``amount`` (wire revision 139). None where the source states none, or where
    the engine does not say it."""
    cas: str | None = None
    """The flow's CAS number, or the text the database has in its place when
    that is not one (wire revision 145)."""

    is_biosphere: bool = True  # discriminator for callers using duck typing
    is_waste: bool = False

    @property
    def is_input(self) -> bool:
        """True for resource extractions (``direction`` is ``RESOURCE``).

        Biosphere inputs are resource extractions; outputs are emissions
        to the environment.
        """
        return _direction_is_input(self.direction)

    @property
    def is_reference(self) -> bool:
        """Always False: biosphere exchanges cannot be reference flows.

        The reference flow defines the functional unit and is always a
        technosphere product (see :class:`TechnosphereExchange.is_reference`).
        """
        return False

    @classmethod
    def from_json(cls, ewu: dict) -> "BiosphereExchange":
        inner = ewu["exchange"]
        return cls(
            flow_name=ewu["flowName"],
            compartment=Compartment.from_json(ewu.get("compartment")),
            amount=inner["amount"],
            unit=ewu["unitName"],
            direction=BioDirection(inner["direction"]),
            flow_id=inner["flowId"],
            comment=_exchange_comment(ewu, inner),
            formula=ExchangeFormula.from_json(inner.get("formula")),
            position=ewu.get("position"),
            selector=ExchangeSelector.from_json(ewu.get("selector")),
            spread=Uncertainty.from_json(inner.get("spread")),
            cas=ewu.get("cas"),
        )


class WasteRole(_StrEnum):
    """What a waste line does within its activity.

    ``TREATS_WASTE``: an input, so this activity is the one treating it.
    ``SENT_TO_TREATMENT``: an output whose treatment was found.
    ``FINAL_WASTE_FLOW``: an output naming no treatment, so nothing treats it.
    ``TREATMENT_NOT_LOADED``: an output naming a treatment no loaded database
    ships, so its burden is missing rather than accounted for.

    The last two both arrive with no target, which is why the role is stated
    rather than worked out from the target fields.
    """

    TREATS_WASTE = "TreatsWaste"
    SENT_TO_TREATMENT = "SentToTreatment"
    FINAL_WASTE_FLOW = "FinalWasteFlow"
    TREATMENT_NOT_LOADED = "TreatmentNotLoaded"


@dataclass
class WasteExchange:
    """An exchange of a waste flow with a treatment activity.

    Shares the technosphere matrix with product flows but tracked as its own
    kind so callers can tell a "waste sent to landfill" output apart from a
    product input. A waste output no treatment is found for contributes zero
    impact, the same cut-off semantics as an orphan technosphere input;
    ``role`` says whether that is because nothing treats it or because the
    treatment it names was not loaded.
    """

    flow_name: str
    amount: float
    unit: str
    is_input: bool  # True = consumed by treatment process; False = generated (typical case)
    target_activity_name: str | None
    target_location: str | None
    target_process_id: str | None
    comment: str | None = None
    role: WasteRole | None = None  # None from an engine older than wire 10
    supplier_claim: SupplierClaim | None = None  # how the source named the treatment (wire 23)
    formula: ExchangeFormula | None = None
    position: int | None = None
    """The line's position among the activity's exchanges, which names it in
    :attr:`LCIAResult.exchange_contributions` (wire revision 70); None where
    the engine does not say it."""
    selector: "ExchangeSelector | None" = None
    """What :meth:`Client.edit_exchanges` reaches this line by (wire revision
    76); None on the product side, which no edit reaches, and where the engine
    does not say it."""
    spread: "Uncertainty | None" = None
    """How the amount may vary, as the source states it, in the numbers of
    ``amount`` (wire revision 139). None where the source states none, or where
    the engine does not say it."""
    cas: str | None = None
    """The flow's CAS number, or the text the database has in its place when
    that is not one (wire revision 145)."""

    is_biosphere: bool = False
    is_waste: bool = True

    @property
    def is_reference(self) -> bool:
        """Always False: waste flows never define an activity's functional unit.

        Treatment activities have a ``ReferenceInput`` instead, exposed
        via :class:`TechnosphereExchange`.
        """
        return False

    @classmethod
    def from_json(cls, ewu: dict) -> "WasteExchange":
        inner = ewu["exchange"]
        raw_role = ewu.get("wasteRole")
        return cls(
            flow_name=ewu["flowName"],
            amount=inner["amount"],
            unit=ewu["unitName"],
            is_input=inner["isInput"],
            target_activity_name=ewu.get("targetActivityName"),
            target_location=ewu.get("targetLocation"),
            target_process_id=ewu.get("targetProcessId"),
            comment=_exchange_comment(ewu, inner),
            formula=ExchangeFormula.from_json(inner.get("formula")),
            position=ewu.get("position"),
            selector=ExchangeSelector.from_json(ewu.get("selector")),
            spread=Uncertainty.from_json(inner.get("spread")),
            cas=ewu.get("cas"),
            role=WasteRole(raw_role) if raw_role else None,
            supplier_claim=SupplierClaim.from_json(inner.get("supplierClaim")),
        )


Exchange = Union[TechnosphereExchange, BiosphereExchange, WasteExchange]


def parse_exchange(ewu: dict) -> Exchange:
    """Parse an `ExchangeWithUnit` JSON dict (as returned by GET /activity).

    The inner `exchange` object is tagged with a `"tag"` discriminator
    (``"TechnosphereExchange"``, ``"BiosphereExchange"`` or
    ``"WasteExchange"``) and carries all variant-specific fields flat at the
    same level.
    """
    tag = ewu["exchange"].get("tag")
    if tag == "TechnosphereExchange":
        return TechnosphereExchange.from_json(ewu)
    if tag == "BiosphereExchange":
        return BiosphereExchange.from_json(ewu)
    if tag == "WasteExchange":
        return WasteExchange.from_json(ewu)
    raise ValueError(f"Unknown exchange variant tag: {tag!r}")


def parse_exchange_detail(ed: dict) -> Exchange:
    """Parse an ``ExchangeDetail`` JSON dict (returned by GET /activity/{pid}/inputs|outputs).

    The flow is a tagged sum: ``{"kind": "technosphere"|"biosphere"|"waste",
    "flow": <flow>}``. The flow's ``kind`` lines up with the exchange variant
    tag.
    """
    inner = ed["exchange"]
    flow_outer = ed.get("flow") or {}
    flow_kind = flow_outer.get("kind")
    flow_payload = flow_outer.get("flow") or {}
    unit = ed.get("exchangeUnitName", "")
    comment = _exchange_comment(ed, inner)
    tag = inner.get("tag")
    if tag == "TechnosphereExchange":
        if flow_kind not in (None, "technosphere"):
            raise ValueError(
                f"TechnosphereExchange carried flow kind {flow_kind!r}"
            )
        target = ed.get("targetActivity") or {}
        return TechnosphereExchange(
            flow_name=flow_payload.get("name", ""),
            amount=inner["amount"],
            unit=unit,
            role=TechRole(inner["role"]),
            target_activity_name=target.get("activityName"),
            target_location=target.get("location"),
            target_process_id=target.get("processId"),
            comment=comment,
            formula=ExchangeFormula.from_json(inner.get("formula")),
            supplier_claim=SupplierClaim.from_json(inner.get("supplierClaim")),
        )
    if tag == "BiosphereExchange":
        if flow_kind not in (None, "biosphere"):
            raise ValueError(
                f"BiosphereExchange carried flow kind {flow_kind!r}"
            )
        return BiosphereExchange(
            flow_name=flow_payload.get("name", ""),
            compartment=Compartment.from_json(flow_payload.get("compartment")),
            amount=inner["amount"],
            unit=unit,
            direction=BioDirection(inner["direction"]),
            flow_id=inner["flowId"],
            comment=comment,
            formula=ExchangeFormula.from_json(inner.get("formula")),
        )
    if tag == "WasteExchange":
        if flow_kind not in (None, "waste"):
            raise ValueError(
                f"WasteExchange carried flow kind {flow_kind!r}"
            )
        target = ed.get("targetActivity") or {}
        return WasteExchange(
            flow_name=flow_payload.get("name", ""),
            amount=inner["amount"],
            unit=unit,
            is_input=inner["isInput"],
            target_activity_name=target.get("activityName"),
            target_location=target.get("location"),
            target_process_id=target.get("processId"),
            comment=comment,
            formula=ExchangeFormula.from_json(inner.get("formula")),
            supplier_claim=SupplierClaim.from_json(inner.get("supplierClaim")),
        )
    raise ValueError(f"Unknown exchange variant tag: {tag!r}")


# ---------------------------------------------------------------------------
# Typed activity detail
# ---------------------------------------------------------------------------

@dataclass(frozen=True)
class DatasetDates:
    """The days a dataset says it was written on, each under its format's meaning.

    ``created`` is when the dataset was first written (EcoSpold 1 and 2),
    ``last_revised`` when it was last changed (EcoSpold 2, ILCD). ``stated``
    is a date the dataset gives without saying what it marks, which is what a
    SimaPro process's ``Date`` is. Each is ``None`` where the dataset states
    none, and all three against an engine older than wire revision 35.
    """

    created: date | None = None
    last_revised: date | None = None
    stated: date | None = None

    @classmethod
    def from_json(cls, d: dict | None) -> "DatasetDates":
        def day(key: str) -> date | None:
            value = (d or {}).get(key)
            return None if value is None else date.fromisoformat(value)

        return cls(created=day("created"), last_revised=day("lastRevised"), stated=day("stated"))


@dataclass(frozen=True)
class DocSection:
    """One section of the documentation a dataset carries about itself."""

    label: str
    text: str

    @classmethod
    def from_json(cls, d: dict) -> "DocSection":
        return cls(label=d["label"], text=d["text"])


@dataclass(frozen=True)
class Edition:
    """When a dataset says its data holds, and which version of it this is.

    ``reference_year`` is the year the data stands for, or the first of its
    period, ``valid_until`` the last year it holds for, ``version`` its
    version as ILCD writes one (``"01.00.000"``). Each is ``None`` where the
    dataset states none, and all three against an engine older than wire
    revision 143.
    """

    reference_year: int | None = None
    valid_until: int | None = None
    version: str | None = None

    @classmethod
    def from_json(cls, d: dict | None) -> "Edition":
        stated = d or {}
        return cls(
            reference_year=stated.get("referenceYear"),
            valid_until=stated.get("validUntil"),
            version=stated.get("version"),
        )


@dataclass
class ExchangeName:
    """An exchange named without its amount, as a database whose licence
    keeps its amounts lets it be read."""

    flow_name: str
    unit_name: str
    kind: str  # "technosphere" | "biosphere" | "waste"
    is_input: bool
    compartment: Compartment | None = None
    target_activity_name: str | None = None
    target_location: str | None = None
    target_process_id: str | None = None

    @classmethod
    def from_json(cls, d: dict) -> "ExchangeName":
        return cls(
            flow_name=d["flowName"],
            unit_name=d["unitName"],
            kind=d["kind"],
            is_input=d["isInput"],
            compartment=Compartment.from_json(d.get("compartment")),
            target_activity_name=d.get("targetActivityName"),
            target_location=d.get("targetLocation"),
            target_process_id=d.get("targetProcessId"),
        )


@dataclass
class WithheldExchanges:
    """The exchanges of an activity whose licence keeps their amounts, and why."""

    reason: str
    lines: list[ExchangeName]

    @classmethod
    def from_json(cls, d: dict) -> "WithheldExchanges":
        return cls(reason=d["reason"], lines=[ExchangeName.from_json(x) for x in d.get("lines", [])])


@dataclass(frozen=True)
class Uncertainty:
    """How a value may vary: the ``distribution`` and its own numbers.

    ``lognormal`` gives ``geometric_mean`` and ``geometric_sd`` (a draw is the
    geometric mean times the geometric standard deviation raised to a standard
    normal draw), ``normal`` gives ``mean`` and ``sd``, ``triangular`` gives
    ``minimum``, ``mode`` and ``maximum``, ``uniform`` gives ``minimum`` and
    ``maximum``. The numbers a distribution does not use are ``None``.
    """

    distribution: str
    geometric_mean: float | None = None
    geometric_sd: float | None = None
    mean: float | None = None
    sd: float | None = None
    minimum: float | None = None
    mode: float | None = None
    maximum: float | None = None

    @classmethod
    def from_json(cls, d: dict | None) -> "Uncertainty | None":
        if not d:
            return None
        return cls(
            distribution=d["distribution"],
            geometric_mean=d.get("geometricMean"),
            geometric_sd=d.get("geometricSd"),
            mean=d.get("mean"),
            sd=d.get("sd"),
            minimum=d.get("minimum"),
            mode=d.get("mode"),
            maximum=d.get("maximum"),
        )

    def to_wire(self) -> dict:
        return _drop_none(
            {
                "distribution": self.distribution,
                "geometricMean": self.geometric_mean,
                "geometricSd": self.geometric_sd,
                "mean": self.mean,
                "sd": self.sd,
                "minimum": self.minimum,
                "mode": self.mode,
                "maximum": self.maximum,
            }
        )


@dataclass(frozen=True)
class Parameter:
    """A name a dataset's formulas read.

    An input parameter has a ``value`` and, when the source gives one, an
    ``uncertainty``; a calculated one has a ``formula`` in Volca's language and
    the ``value`` it gives at the dataset's defaults, ``None`` when it gives
    none. ``unit`` is as the source spells it (wire revision 65).
    """

    name: str
    value: float | None
    formula: str | None = None
    unit: str | None = None
    description: str = ""
    uncertainty: Uncertainty | None = None

    @classmethod
    def from_json(cls, d: dict) -> "Parameter":
        return cls(
            name=d["name"],
            value=d.get("value"),
            formula=d.get("formula"),
            unit=d.get("unit"),
            description=d.get("description", ""),
            uncertainty=Uncertainty.from_json(d.get("uncertainty")),
        )


@dataclass
class WholeProcess(FromJson):
    """The process of several products, kept as it was written, that a process
    comes from or is itself.

    ``process_id`` reads it with :meth:`Client.get_activity`, its amounts for
    all its products together, and :meth:`Client.edit_exchanges` corrects its
    lines there; a score is asked of the process of one of its products.
    ``shared_by`` is what its amounts are shared by between them: ``"price"``,
    ``"wet mass"``, ``"dry mass"`` or ``"shares"``.
    """

    process_id: str
    shared_by: str


@dataclass
class RecipeVariant(FromJson):
    """One row of the table a recipe of a process model computes a process from:
    ``recipe`` is the name of its file without ``.toml``, ``variant`` the cell
    of the row in the column called like its table."""

    recipe: str
    variant: str


@dataclass
class ActivityDetail:
    """Typed wrapper around the JSON returned by GET /activity/{pid}.

    Use the .inputs / .outputs / .technosphere_inputs convenience properties
    instead of walking the raw exchanges list.

    Every amount here, ``product_amount`` and the amount of each exchange, is
    as declared by the dataset. A computed response (score, inventory, supply
    chain, aggregate) counts for one unit of the reference product instead, its
    ``functional_unit``, so an exchange amount is not comparable with one of
    those as it stands. The engine divides it by the size of what the process
    makes net of what it consumes of its own product, which is
    ``product_amount`` unless the process eats part of its own output, and
    keeps its sign; ``aggregate(scope="direct")`` gives the exchanges so
    divided.

    ``native_id`` is the identifier the source file gave the dataset block this
    process was read from - SimaPro's ``Process identifier``, the number an
    EcoSpold 1 dataset is published under - which is what a reader copies to
    find the dataset back in the file it came from. It is ``None`` where the
    format has none, where the format names a dataset by the UUID
    ``process_id`` already spells, and against an engine older than wire
    revision 22.

    ``dates`` holds the days the dataset says it was created, last revised,
    or written without saying which (see :class:`DatasetDates`).

    ``parameters`` are the names its formulas read that the process defines
    itself, ``database_parameters`` those it reads from its database and does
    not define (wire revision 65; empty from an older engine, and when the
    licence keeps the amounts to itself).
    """

    process_id: str
    activity_name: str
    location: str
    unit: str
    description: list[str]
    classifications: dict[str, str]
    product_name: str | None
    product_amount: float | None
    product_unit: str | None
    all_products: list[Activity]
    exchanges: list[Exchange]
    native_id: str | None = None
    dates: DatasetDates = field(default_factory=DatasetDates)
    withheld: "WithheldExchanges | None" = None
    """Set when the database's licence keeps the amounts of its exchanges to
    itself: ``exchanges`` is then empty, and this names them without their
    amounts (wire revision 44)."""
    parameters: list[Parameter] = field(default_factory=list)
    database_parameters: list[Parameter] = field(default_factory=list)
    documentation: list[DocSection] = field(default_factory=list)
    edition: Edition = field(default_factory=Edition)
    quality_rating: dict[str, str] = field(default_factory=dict)
    """The criteria of its data quality rating an expert rated, by name
    (``"inventoryValues.precision"``), each ``"2.5"`` or ``"not applicable"``;
    a criterion not rated is absent. Empty against an engine older than wire
    revision 153."""
    whole_process: WholeProcess | None = None
    """Set on a process of several products and on the process of each of them,
    ``None`` on any other and against an engine older than wire revision 167."""
    made_by: RecipeVariant | None = None
    """What the database's process model computes the process from: it is
    corrected in the files of the model. ``None`` on a process written or read
    from files, and against an engine older than wire revision 169."""
    written_here: bool | None = None
    """``True`` for a process written in Volca, ``False`` for one read from a file,
    which :meth:`Client.set_products` refuses; ``None`` against an engine older
    than wire revision 168, which does not say."""

    @classmethod
    def from_json(cls, d: dict) -> "ActivityDetail":
        # The /activity endpoint returns ActivityInfo: `activity` is the ActivityForAPI.
        pfa = d["activity"]
        return cls(
            process_id=pfa["processId"],
            activity_name=pfa["activityName"],
            location=pfa["location"],
            unit=pfa["unit"],
            description=pfa.get("description", []),
            classifications=pfa.get("classifications", {}),
            product_name=pfa.get("productName"),
            product_amount=pfa.get("productAmount"),
            product_unit=pfa.get("productUnit"),
            all_products=[Activity.from_json(a) for a in pfa.get("allProducts", [])],
            exchanges=[parse_exchange(e) for e in pfa.get("exchanges", [])],
            native_id=pfa.get("nativeId"),
            dates=DatasetDates.from_json(pfa.get("dates")),
            withheld=WithheldExchanges.from_json(pfa["withheld"]) if pfa.get("withheld") else None,
            parameters=[Parameter.from_json(x) for x in pfa.get("parameters", [])],
            database_parameters=[Parameter.from_json(x) for x in pfa.get("databaseParameters", [])],
            documentation=[DocSection.from_json(x) for x in pfa.get("documentation", [])],
            edition=Edition.from_json(pfa.get("edition")),
            quality_rating=dict(pfa.get("qualityRating") or {}),
            whole_process=WholeProcess.from_json(pfa["wholeProcess"]) if pfa.get("wholeProcess") else None,
            made_by=RecipeVariant.from_json(pfa["madeBy"]) if pfa.get("madeBy") else None,
            written_here=pfa.get("writtenHere"),
        )

    @property
    def inputs(self) -> list[Exchange]:
        """Every input exchange: technosphere inputs and biosphere resources.

        Equivalent to filtering :attr:`exchanges` by ``e.is_input``. Mixed
        kinds: callers needing only one variant should use
        :attr:`technosphere_inputs` or filter manually.
        """
        return [e for e in self.exchanges if e.is_input]

    @property
    def outputs(self) -> list[Exchange]:
        """Every output exchange: products and biosphere emissions.

        Includes the reference product, coproducts (in allocated
        activities), and all biosphere emissions.
        """
        return [e for e in self.exchanges if not e.is_input]

    @property
    def technosphere_inputs(self) -> list[TechnosphereExchange]:
        """Only the technosphere inputs (ingredients from other activities).

        Excludes biosphere inputs (resource extractions) and waste
        outputs. The common case when answering "what does this activity
        consume from upstream?".
        """
        return [
            e for e in self.exchanges
            if isinstance(e, TechnosphereExchange) and e.is_input
        ]

    @property
    def allocation_percent(self) -> float | None:
        """This process's own allocation share (0..100), or ``None``.

        A multi-output process splits the parent activity's burden across its
        co-products; every :attr:`all_products` entry carries its share. This
        returns the share of *this* process (the entry whose ``process_id``
        matches), and ``None`` for single-output processes.
        """
        return next(
            (p.allocation_percent for p in self.all_products
             if p.process_id == self.process_id),
            None,
        )

    @property
    def is_allocated(self) -> bool:
        """True iff the activity splits its burden across several co-products.

        Reads the structured ``allocation_percent`` the engine sets on each
        :attr:`all_products` entry (authoritative), not the description text,
        and ``block_products`` for a block its source divides line by line,
        whose products carry no percentage.
        """
        return sum(
            1 for p in self.all_products
            if p.allocation_percent is not None or (p.block_products or 0) > 1
        ) > 1


# ---------------------------------------------------------------------------
# Aggregation (for the /aggregate primitive)
# ---------------------------------------------------------------------------


class AggregateScope(_StrEnum):
    """What the ``/aggregate`` primitive groups over.

    ``DIRECT``: direct exchanges of the activity. ``SUPPLY_CHAIN``: the
    upstream activities reachable via cumulative flow. ``BIOSPHERE``: only
    biosphere flows in the supply chain. ``CONSUMPTION``: every scaled
    technosphere edge (who consumes what, in scaled units); the scope that
    answers "total X consumed upstream" without double counting, via
    ``filter_consumer_not``.
    """

    DIRECT = "direct"
    SUPPLY_CHAIN = "supply_chain"
    BIOSPHERE = "biosphere"
    CONSUMPTION = "consumption"


class AggregateOp(_StrEnum):
    """How values are reduced within a bucket.

    ``SUM_QUANTITY``: sum of quantities (default). ``COUNT``: number of
    matching entries. ``SHARE``: each bucket's percentage of the filtered
    total (0..100).
    """

    SUM_QUANTITY = "sum_quantity"
    COUNT = "count"
    SHARE = "share"


@dataclass
class AggregateGroup(FromJson):
    """One bucket inside an AggregateResult, its ``quantity_per_unit`` counted
    for one unit of the activity's reference product."""
    key: str
    quantity_per_unit: float
    count: int
    unit: str | None = None
    share: float | None = None


@dataclass
class AggregateResult:
    """Result of a Client.aggregate() call.

    ``filtered_total_per_unit`` is the sum across all items matching the
    filters (the top-level number). ``groups`` is the per-bucket breakdown when
    ``group_by`` was set; empty otherwise. Every scope counts for one unit of
    the activity's reference product, ``functional_unit``, so the exchanges of
    ``scope="direct"`` are the dataset's amounts divided by what the process
    makes net of what it consumes of its own product, as every other scope
    divides them.
    """
    scope: AggregateScope
    functional_unit: FunctionalUnit
    filtered_total_per_unit: float
    filtered_unit: str | None
    filtered_count: int
    groups: list[AggregateGroup] = field(default_factory=list)
    withheld_databases: list[WithheldProcesses] = field(default_factory=list)
    """Dependencies counted rather than summed, out of the total, the count
    and the groups."""
    cutoff_inputs: list[CutoffInput] = field(default_factory=list)
    """Inputs no loaded database supplies, counted as zero in this result; empty for the direct scope, which solves nothing
    (wire revision 58)."""
    withheld_cutoffs: list[WithheldCutoffs] = field(default_factory=list)
    """How many such inputs sit inside each database whose licence keeps
    its detail to itself, the one asked included."""

    @classmethod
    def from_json(cls, d: dict) -> "AggregateResult":
        return cls(
            scope=AggregateScope(d["scope"]),
            functional_unit=FunctionalUnit.from_json(d["functionalUnit"]),
            filtered_total_per_unit=d["filteredTotalPerUnit"],
            filtered_unit=d.get("filteredUnit"),
            filtered_count=d["filteredCount"],
            groups=[AggregateGroup.from_json(g) for g in d.get("groups", [])],
            withheld_databases=[WithheldProcesses.from_json(w) for w in d.get("withheldDatabases", [])],
            cutoff_inputs=[CutoffInput.from_json(c) for c in d.get("cutoffInputs", [])],
            withheld_cutoffs=[WithheldCutoffs.from_json(w) for w in d.get("withheldCutoffs", [])],
        )


# ---------------------------------------------------------------------------
# Substitution (input for /supply-chain, /inventory, /impacts)
# ---------------------------------------------------------------------------

@dataclass(frozen=True)
class Substitution:
    """Replace one supplier with another in the upstream supply chain.

    All fields are process_ids. ``consumer`` identifies which downstream
    consumer's input to rewrite, scoping the swap to one edge: the same
    upstream supplier can be replaced by different alternatives in different
    parts of the tree. Omit it (leave ``None``) to apply the swap globally,
    replacing the supplier on every consumer at once.

    Frozen so callers can put it in a set / dict key and re-use the same
    substitution across multiple calls without aliasing risk.
    """

    from_pid: str  # the supplier being replaced (wire: ``from``)
    to_pid: str  # the replacement supplier (wire: ``to``)
    consumer: str | None = None  # the consumer to scope to; None = global swap

    def to_wire(self) -> dict:
        """Serialise to the wire shape consumed by SubstitutionRequest."""
        d = {"from": self.from_pid, "to": self.to_pid}
        if self.consumer is not None:
            d["consumer"] = self.consumer
        return d


@dataclass(frozen=True)
class ParameterValue:
    """A value for one input parameter, for one request.

    ``name`` is a parameter as :meth:`Client.get_activity` lists it. Leave
    ``process`` out for one of the database's ``database_parameters``; give
    the process_id for one of its own ``parameters``. The amounts whose
    formulas read it are computed again for that request only: the loaded
    database does not change.
    """

    name: str
    value: float
    process: str | None = None

    def to_wire(self) -> dict:
        """Serialise to the wire shape consumed by SubstitutionRequest."""
        d: dict = {"name": self.name, "value": self.value}
        if self.process is not None:
            d["process"] = self.process
        return d


@dataclass(frozen=True)
class ParameterName:
    """An input parameter a reduced model leaves free.

    ``name`` and ``process`` as in :class:`ParameterValue`: leave ``process``
    out for one of the database's ``database_parameters``.
    """

    name: str
    process: str | None = None

    def to_wire(self) -> dict:
        d: dict = {"name": self.name}
        if self.process is not None:
            d["process"] = self.process
        return d


@dataclass(frozen=True)
class FormulaFunction:
    """A function or an operator of the formula language.

    ``name`` is written as it is in a formula: a function's name, or an
    operator's symbol. ``form`` is ``"function"``, ``"operator"`` (between two
    arguments) or ``"prefix"`` (before one); ``value`` is what ``example``
    gives.
    """

    name: str
    form: str
    usage: str
    meaning: str
    example: str
    value: float

    @classmethod
    def from_json(cls, d: dict) -> "FormulaFunction":
        return cls(name=d["name"], form=d["form"], usage=d["usage"], meaning=d["meaning"], example=d["example"], value=d["value"])


@dataclass(frozen=True)
class FormulaLanguage:
    """The language parameter and exchange formulas are written in.

    ``operators`` lists the operators by how tightly they bind, loosest
    first, each by its usage (``"-x"`` apart from ``"a - b"``); a function called by name binds tighter than all of them.
    ``rules`` says how numbers, names and arguments are written.
    """

    functions: list[FormulaFunction]
    operators: list[list[str]]
    rules: list[str]

    @classmethod
    def from_json(cls, d: dict) -> "FormulaLanguage":
        return cls(functions=[FormulaFunction.from_json(f) for f in d["functions"]], operators=d["operators"], rules=d["rules"])


@dataclass(frozen=True)
class FormulaCheck:
    """What a formula gives at the database's own values, or why it gives nothing.

    ``problem`` is set exactly when ``value`` is not. ``reads`` lists the
    names the formula reads, in lower case; ``warnings`` what looks wrong
    without stopping it, such as a parameter whose unit does not convert to
    the line's.
    """

    value: float | None
    reads: list[str]
    warnings: list[str]
    problem: str | None

    @classmethod
    def from_json(cls, d: dict) -> "FormulaCheck":
        return cls(value=d.get("value"), reads=d["reads"], warnings=d["warnings"], problem=d.get("problem"))


@dataclass(frozen=True)
class Scenario:
    """Parameter values of a database under a name.

    To score one, pass its ``parameters`` as the parameters of a scoring
    request. ``problem`` says why its values no longer apply, when an edit of
    the database has since made them stale (a parameter removed, say).
    ``shipped`` marks one that comes with the database itself (an openLCA
    package's parameter set), which can be neither replaced nor dropped.
    """

    name: str
    parameters: list[ParameterValue]
    problem: str | None = None
    shipped: bool = False

    @classmethod
    def from_json(cls, d: dict) -> "Scenario":
        return cls(
            name=d["name"],
            parameters=[ParameterValue(name=p["name"], value=p["value"], process=p.get("process")) for p in d["parameters"]],
            problem=d.get("problem"),
            shipped=d.get("shipped", False),
        )


@dataclass(frozen=True)
class FreeParameter:
    """A parameter of a :class:`ReducedModel`: its ``parameter.value`` is the default."""

    parameter: Parameter
    process: str | None = None


@dataclass
class ModelScores:
    """What a :class:`ReducedModel` gives at N sets of parameter values.

    ``scores`` is an array of N rows, one column per method of the model;
    ``scoring_sets`` gives, for each scoring set, each of its scores as an
    array of N values.
    """

    scores: Any
    scoring_sets: dict[str, dict[str, Any]]


@dataclass
class ReducedModel:
    """An activity's scores as a function of some of its parameters, from :meth:`Client.reduced_model`.

    :meth:`evaluate` computes them for many sets of values without asking the
    engine again, loops among the processes the parameters move included.
    ``methods`` are the collection's, in the order of every score;
    ``baseline`` the scores at the defaults, and ``functional_unit`` what every
    score of the model is for. ``processes``, ``suppliers`` and
    ``scoring_sets`` stay in the engine's own shape, with formulas as trees,
    for a program that evaluates them its own way.
    """

    process_id: str
    functional_unit: FunctionalUnit
    methods: list[dict]
    exclude_long_term: bool
    baseline: list[float]
    parameters: list[FreeParameter]
    processes: list[dict]
    suppliers: list[dict]
    scoring_sets: list[dict]
    scoring_errors: dict[str, str] = field(default_factory=dict)
    """Why each scoring set of the collection absent from ``scoring_sets``
    cannot be computed at the baseline scores (wire revision 159)."""

    @classmethod
    def from_json(cls, d: dict, process_id: str) -> "ReducedModel":
        return cls(
            process_id=process_id,
            functional_unit=FunctionalUnit.from_json(d["functionalUnit"]),
            methods=d["methods"],
            exclude_long_term=d["excludeLongTerm"],
            baseline=d["baseline"],
            parameters=[FreeParameter(Parameter.from_json(p["parameter"]), p.get("process")) for p in d["parameters"]],
            processes=d["processes"],
            suppliers=d["suppliers"],
            scoring_sets=d["scoringSets"],
            scoring_errors=d.get("scoringErrors", {}),
        )

    def evaluate(self, values: Any) -> ModelScores:
        """The scores at each set of values: one row per set, one column per parameter in ``parameters``' order.

        A flat array is one set, or, for a model of one parameter, one value per set.

        Needs numpy (``pip install 'pyvolca[model]'``). A set that gives a line
        no finite amount, or turns the activity's reference amount over, is
        refused with its position.
        """
        from ._reduced import method_scores, scoring_set_scores

        scores = method_scores(self, values)
        return ModelScores(scores, scoring_set_scores(self, scores))


# ---------------------------------------------------------------------------
# Method catalog & flow mapping
# ---------------------------------------------------------------------------

@dataclass
class Method(FromJson):
    """One LCIA method, returned by :meth:`Client.list_methods`.

    Pass ``id`` (or ``name``, which the client resolves against the loaded
    methods) wherever a ``method_id`` is asked for. ``collection`` is the
    parent method collection (e.g. ``"ef-31"``); the client reads it off the
    resolved method, so it is worth passing to :meth:`Client.get_impacts` /
    :meth:`Client.get_impacts_batch` only to pin one of several loaded.
    """

    id: str
    name: str
    category: str
    unit: str
    factor_count: int
    collection: str


@dataclass
class ClassificationSystem(FromJson):
    """One classification system declared by a database.

    ``values`` are the distinct entries in this system; ``activity_count`` is
    how many activities carry at least one classification under this system
    (helps callers pick a worthwhile filter dimension).
    """

    name: str
    values: list[str] = field(default_factory=list)
    activity_count: int = 0


@dataclass(frozen=True)
class PresetFilter:
    """One filter triple inside a :class:`Preset`."""

    system: str
    value: str
    mode: MatchMode = MatchMode.CONTAINS

    @classmethod
    def from_json(cls, d: dict) -> "PresetFilter":
        return cls(system=d["system"], value=d["value"], mode=MatchMode(d["mode"]))


@dataclass
class Preset:
    """A named classification preset declared in the engine config.

    Apply by passing ``preset=preset.name`` to filtering endpoints (the engine
    expands it server-side into the ``filters`` triples).
    """

    name: str
    label: str
    description: str | None
    filters: list[PresetFilter] = field(default_factory=list)

    @classmethod
    def from_json(cls, d: dict) -> "Preset":
        return cls(
            name=d["name"],
            label=d["label"],
            description=d.get("description"),
            filters=[PresetFilter.from_json(f) for f in d.get("filters", [])],
        )


@dataclass
class ServerVersion:
    """Server build metadata returned by :meth:`Client.get_version`.

    ``git_tag`` is None for untagged dev builds. ``build_target`` names the
    platform triple the binary was compiled for (e.g. ``"x86_64-linux"``).
    ``wire_version`` is the engine's advertised JSON wire-format revision, or
    None for engines that predate it (everything up to v0.7.x).
    ``data_version`` names the reference-data bundle the engine reads; None
    when it reads none, or for engines that predate the field. Two engines of
    one version giving two scores for one calculation differ here.
    """

    version: str
    git_hash: str
    git_tag: str | None
    build_target: str
    wire_version: int | None = None
    data_version: str | None = None

    @classmethod
    def from_json(cls, d: dict) -> "ServerVersion":
        return cls(
            version=d["version"],
            git_hash=d["gitHash"],
            git_tag=d.get("gitTag") or None,
            build_target=d["buildTarget"],
            # Plain .get (not "... or None"): wire 0 is a distinct value, not
            # "absent". Absent (old engine) → None; present → the int verbatim.
            wire_version=d.get("wireVersion"),
            data_version=d.get("dataVersion"),
        )


@dataclass
class FlowMappingEntry(FromJson):
    """One DB biosphere flow and the CF (if any) assigned to it.

    ``cf_value`` is ``None`` when this DB flow has no characterization factor
    in the method: that flow contributes 0 to the score for the method.
    ``match_strategy`` records how the mapping was resolved (``"uuid"``,
    ``"cas"``, ``"name"``, ``"pattern"``, ``"synonym"``, ``"proxy"``).
    """

    flow_id: str
    flow_name: str
    flow_category: str
    cf_value: float | None = None
    cf_flow_name: str | None = None
    match_strategy: str | None = None


@dataclass
class FlowMapping:
    """CF-coverage report for one method against the current database.

    ``matched_flows / total_flows`` is the coverage ratio: how many of the
    database's biosphere flows have a CF in this method. Mirrors the engine
    response of :meth:`Client.get_flow_mapping`.
    """

    method_name: str
    method_unit: str
    total_flows: int
    matched_flows: int
    flows: list[FlowMappingEntry] = field(default_factory=list)

    @property
    def coverage_pct(self) -> float:
        """Matched fraction expressed as 0..100. Returns 0 when total is 0."""
        return 100.0 * self.matched_flows / self.total_flows if self.total_flows else 0.0

    @classmethod
    def from_json(cls, d: dict) -> "FlowMapping":
        return cls(
            method_name=d["methodName"],
            method_unit=d["methodUnit"],
            total_flows=d["totalFlows"],
            matched_flows=d["matchedFlows"],
            flows=[FlowMappingEntry.from_json(f) for f in d.get("flows", [])],
        )


# ---------------------------------------------------------------------------
# Characterization, contributing flows / activities
# ---------------------------------------------------------------------------

@dataclass
class CharacterizationFactor(FromJson):
    """One characterization factor matched against a database biosphere flow.

    Returned in the ``factors`` list of :class:`CharacterizationResult`.
    ``match_strategy`` records how the CF was matched to the DB flow
    (``"uuid"``, ``"cas"``, ``"name"``, ``"pattern"``, ``"synonym"``, ``"proxy"``).
    """

    method_flow_name: str
    cf_value: float
    cf_unit: str
    direction: str  # "Input" | "Output"
    db_flow_name: str
    flow_id: str
    flow_unit: str
    category: str
    match_strategy: str
    compartment: str | None = None


@dataclass
class ExplainedStep:
    """One rung of the factor-matching cascade, and what it made of the flow."""

    rung: str
    result: str  # "hit" | "miss" | "not_applicable" | "ambiguous" | "declined"
    veto: str | None = None

    @classmethod
    def from_json(cls, d: dict) -> "ExplainedStep":
        return cls(rung=d["rung"], result=d["result"], veto=d.get("veto"))


@dataclass
class ExplainedFlow:
    """The flow an explanation is about, as the cascade sees it."""

    id: str
    name: str
    unit: str
    category: str
    compartment: str | None = None
    cas: str | None = None

    @classmethod
    def from_json(cls, d: dict) -> "ExplainedFlow":
        return cls(
            id=d["id"],
            name=d["name"],
            unit=d["unit"],
            category=d["category"],
            compartment=d.get("compartment"),
            cas=d.get("cas"),
        )


@dataclass
class ExplainedMatch:
    """The factor that was served, and where it came from."""

    rung: str
    cf_value: float
    cf_unit: str
    method_flow_name: str
    match_strategy: str
    method_cas: str | None = None
    unit_conversion: str | None = None
    refusal: str | None = None

    @classmethod
    def from_json(cls, d: dict) -> "ExplainedMatch":
        return cls(
            rung=d["rung"],
            cf_value=d["cfValue"],
            cf_unit=d["cfUnit"],
            method_flow_name=d["methodFlowName"],
            match_strategy=d["matchStrategy"],
            method_cas=d.get("methodCas"),
            unit_conversion=d.get("unitConversion"),
            refusal=d.get("refusal"),
        )


@dataclass
class ExplainCFResult:
    """Result of :meth:`Client.explain_cf`.

    ``explanation`` is written by the engine: show it as it is rather than
    rewording the codes. The structured fields are for comparing, filtering or
    linking. ``outcome`` is ``"characterized"``, ``"conversion_refused"`` (a
    factor was found but the flow's unit cannot be converted to its basis, so
    the flow scores nothing) or ``"no_factor"``. ``method_id`` is the UUID
    to ask about this method again; ``None`` against an engine older than
    wire revision 55.
    """

    method: str
    method_unit: str
    flow: ExplainedFlow
    outcome: str
    explanation: list[str] = field(default_factory=list)
    match: ExplainedMatch | None = None
    steps_tried: list[ExplainedStep] = field(default_factory=list)
    regional_factor_count: int = 0
    method_id: str | None = None

    @classmethod
    def from_json(cls, d: dict) -> "ExplainCFResult":
        raw_match = d.get("match")
        return cls(
            method=d["method"],
            method_unit=d["methodUnit"],
            flow=ExplainedFlow.from_json(d["flow"]),
            outcome=d["outcome"],
            explanation=list(d.get("explanation", [])),
            match=ExplainedMatch.from_json(raw_match) if raw_match else None,
            steps_tried=[ExplainedStep.from_json(s) for s in d.get("stepsTried", [])],
            regional_factor_count=d.get("regionalFactorCount", 0),
            method_id=d.get("methodId"),
        )


@dataclass
class CollectionFactors:
    """What one loaded method collection makes of one flow, in a
    :class:`FlowFactors`.

    ``factors`` explains, as :meth:`Client.explain_cf` does, each method
    whose factors reach the flow, applied or refused, or that charges it by
    the location of the emitting activity. ``no_factor`` only names the
    methods that give it no factor at all.
    """

    collection: str
    factors: list[ExplainCFResult] = field(default_factory=list)
    no_factor: list[Method] = field(default_factory=list)

    @classmethod
    def from_json(cls, d: dict) -> "CollectionFactors":
        return cls(
            collection=d["collection"],
            factors=[ExplainCFResult.from_json(f) for f in d.get("factors", [])],
            no_factor=[Method.from_json(m) for m in d.get("noFactor", [])],
        )


@dataclass
class FlowFactors:
    """Result of :meth:`Client.get_flow_factors`: every factor the loaded
    collections give one flow (wire revision 55). A large emission no method
    characterizes adds nothing to any score; this is where that shows."""

    flow: ExplainedFlow
    collections: list[CollectionFactors] = field(default_factory=list)

    @classmethod
    def from_json(cls, d: dict) -> "FlowFactors":
        return cls(
            flow=ExplainedFlow.from_json(d["flow"]),
            collections=[CollectionFactors.from_json(c) for c in d.get("collections", [])],
        )


@dataclass
class CharacterizationResult:
    """Result of :meth:`Client.get_characterization`.

    The engine truncates ``factors`` to ``shown`` rows (server-side ``limit``).
    ``matches`` is the unfiltered total: use :attr:`has_more` to detect when
    the slice is incomplete.
    """

    method: str
    unit: str
    matches: int  # total CFs matching the filter (before truncation)
    shown: int  # rows actually returned in `factors`
    factors: list[CharacterizationFactor] = field(default_factory=list)

    @property
    def has_more(self) -> bool:
        """True when the server truncated below ``matches``."""
        return self.shown < self.matches

    @classmethod
    def from_json(cls, d: dict) -> "CharacterizationResult":
        return cls(
            method=d["method"],
            unit=d["unit"],
            matches=d["matches"],
            shown=d["shown"],
            factors=[CharacterizationFactor.from_json(f) for f in d.get("factors", [])],
        )


@dataclass
class ActivityContribution(FromJson):
    """One upstream activity's contribution to an LCIA score.

    Returned in :class:`ContributingActivities.activities`. ``share_pct`` is
    the percentage of the total impact this activity contributes, negative for
    one that lowers it. ``absolute_share_pct`` is its absolute value over the
    sum of every activity's absolute value, withheld lines included, and
    ``cumulative_share_pct`` the same for it and every row before it (wire
    revision 125; 0 from an older engine).
    """

    process_id: str
    activity_name: str
    product_name: str
    location: str
    contribution: float
    share_pct: float
    absolute_share_pct: float = 0.0
    cumulative_share_pct: float = 0.0


@dataclass
class SubstanceContribution(FromJson):
    """The flows of one substance in one medium, gathered in one row.

    Emitted inside ``ContributingFlows.top_substances`` when the flows are
    asked ``by_substance`` (wire revision 126). ``name`` is its largest flow's
    spelling; flows whose names differ only by case or surrounding spaces
    are one substance. The shares read as on :class:`FlowContribution`.
    """

    name: str
    contribution: float
    share_pct: float
    absolute_share_pct: float
    cumulative_share_pct: float
    category: str  # medium only, "" when its flows record none
    compartments: list[str] = field(default_factory=list)
    flow_ids: list[str] = field(default_factory=list)


@dataclass
class ContributingFlows:
    """Top elementary flows driving an LCIA score.

    The last row's ``cumulative_share_pct`` says how much of the sum of
    absolute contributions the rows cover (wire revision 125).

    ``functional_unit`` is what ``total_score`` and every contribution are for.
    """

    method: str
    unit: str
    total_score: float
    functional_unit: FunctionalUnit
    top_flows: list[FlowContribution] = field(default_factory=list)
    withheld_databases: list[WithheldShare] = field(default_factory=list)
    cutoff_inputs: list[CutoffInput] = field(default_factory=list)
    """Inputs no loaded database supplies, counted as zero in this result
    (wire revision 58)."""
    withheld_cutoffs: list[WithheldCutoffs] = field(default_factory=list)
    """How many such inputs sit inside each database whose licence keeps
    its detail to itself, the one asked included."""
    basis: ScoreBasis | None = None
    """What the score these flows add up to rests on (wire revision 101);
    ``None`` from an older engine."""
    top_substances: list[SubstanceContribution] = field(default_factory=list)
    """The rows gathered by substance, asked with ``by_substance``, in place
    of ``top_flows``, which is then empty (wire revision 126)."""

    @classmethod
    def from_json(cls, d: dict) -> "ContributingFlows":
        return cls(
            method=d["method"],
            unit=d["unit"],
            total_score=d["totalScore"],
            functional_unit=FunctionalUnit.from_json(d["functionalUnit"]),
            top_flows=[FlowContribution.from_json(f) for f in d.get("topFlows", [])],
            withheld_databases=[WithheldShare.from_json(w) for w in d.get("withheldDatabases", [])],
            cutoff_inputs=[CutoffInput.from_json(c) for c in d.get("cutoffInputs", [])],
            withheld_cutoffs=[WithheldCutoffs.from_json(w) for w in d.get("withheldCutoffs", [])],
            basis=ScoreBasis.maybe(d.get("basis")),
            top_substances=[SubstanceContribution.from_json(s) for s in d.get("topSubstances", [])],
        )


@dataclass
class ContributingActivities:
    """Top upstream activities driving an LCIA score.

    Same engine-side limitation as :class:`ContributingFlows`: the server
    reports no total, so pyvolca cannot derive ``has_more``. Pass a generous
    ``limit`` and inspect ``share_pct`` if exhaustive coverage matters.

    ``functional_unit`` is what ``total_score`` and every contribution are for.
    """

    method: str
    unit: str
    total_score: float
    functional_unit: FunctionalUnit
    activities: list[ActivityContribution] = field(default_factory=list)
    withheld_databases: list[WithheldShare] = field(default_factory=list)
    cutoff_inputs: list[CutoffInput] = field(default_factory=list)
    """Inputs no loaded database supplies, counted as zero in this result
    (wire revision 58)."""
    withheld_cutoffs: list[WithheldCutoffs] = field(default_factory=list)
    """How many such inputs sit inside each database whose licence keeps
    its detail to itself, the one asked included."""
    basis: ScoreBasis | None = None
    """What the score these activities add up to rests on (wire revision
    101); ``None`` from an older engine."""

    @classmethod
    def from_json(cls, d: dict) -> "ContributingActivities":
        return cls(
            method=d["method"],
            unit=d["unit"],
            total_score=d["totalScore"],
            functional_unit=FunctionalUnit.from_json(d["functionalUnit"]),
            activities=[ActivityContribution.from_json(a) for a in d.get("activities", [])],
            withheld_databases=[WithheldShare.from_json(w) for w in d.get("withheldDatabases", [])],
            cutoff_inputs=[CutoffInput.from_json(c) for c in d.get("cutoffInputs", [])],
            withheld_cutoffs=[WithheldCutoffs.from_json(w) for w in d.get("withheldCutoffs", [])],
            basis=ScoreBasis.maybe(d.get("basis")),
        )


# ---------------------------------------------------------------------------
# Inventory
# ---------------------------------------------------------------------------

@dataclass
class InventoryFlow:
    """One row of an inventory: a biosphere flow scaled to the functional unit.

    ``is_emission`` distinguishes outputs (releases) from inputs (resource
    extraction). ``flow_id`` is the database UUID; ``compartment`` is the
    medium label (e.g. ``"air/urban air"``) when the source dataset declared
    one. ``category`` is the engine-normalised category used for grouping.
    ``location`` is the place the flow's lines are read at when they have one
    of their own: the place a line states, its process's included, else the
    one the flow's name ends in (``"Ammonia, FR"`` gives ``"FR"``). A process
    that lists its ammonia country by country gives one row per country.
    """

    flow_id: str
    flow_name: str
    quantity: float
    unit_name: str
    is_emission: bool
    category: str
    compartment: str | None = None
    location: str | None = None

    @classmethod
    def from_json(cls, d: dict) -> "InventoryFlow":
        flow = d.get("flow") or {}
        # The engine's BiosphereFlow.compartment is structured ({name, sub})
        # under stripLowerPrefix; flatten to a display string for ergonomic use.
        compartment_obj = flow.get("compartment")
        if isinstance(compartment_obj, dict):
            name = compartment_obj.get("name") or ""
            sub = compartment_obj.get("sub")
            compartment = f"{name}/{sub}" if (name and sub) else (name or None)
        else:
            compartment = None
        return cls(
            flow_id=flow.get("id", ""),
            flow_name=flow.get("name", ""),
            quantity=d["quantity"],
            unit_name=d["unitName"],
            is_emission=d["isEmission"],
            category=d.get("category", ""),
            compartment=compartment,
            location=d.get("location"),
        )


@dataclass
class InventoryStatistics:
    """Roll-up totals of an inventory result.

    ``emission_quantity`` and ``resource_quantity`` are sums by direction;
    ``total_quantity`` is the sum of absolute values. ``top_categories``
    lists ``(category_name, flow_count)`` pairs ordered by frequency.
    """

    total_quantity: float
    emission_quantity: float
    resource_quantity: float
    top_categories: list[tuple[str, int]] = field(default_factory=list)

    @classmethod
    def from_json(cls, d: dict) -> "InventoryStatistics":
        # Wire shape is [[name, count], ...]; convert to tuples for hashability.
        cats = [(c[0], c[1]) for c in d.get("topCategories", [])]
        return cls(
            total_quantity=d["totalQuantity"],
            emission_quantity=d["emissionQuantity"],
            resource_quantity=d["resourceQuantity"],
            top_categories=cats,
        )


@dataclass
class InventoryResult:
    """Life-cycle inventory of an activity: cumulative biosphere flows.

    Returned by :meth:`Client.get_inventory`. ``flows`` is the full
    inventory, or the flows ``flow=`` and ``limit=`` kept when given.
    ``statistics`` carries the per-direction roll-ups and the
    most-populated categories, over the full inventory.

    ``root`` is the activity the inventory was computed for, and
    ``functional_unit`` what every quantity of ``flows`` is for: one unit of
    its reference product. ``total_flows``, ``emission_flows``,
    ``resource_flows`` mirror the engine's metadata block.
    """

    root: Activity
    functional_unit: FunctionalUnit
    total_flows: int
    emission_flows: int
    resource_flows: int
    flows: list[InventoryFlow]
    statistics: InventoryStatistics
    matched_flows: int = 0
    """The flows ``flow=`` kept, before ``limit=``; ``total_flows`` without
    a name filter (wire revision 67)."""
    cutoff_inputs: list[CutoffInput] = field(default_factory=list)
    """Inputs no loaded database supplies, counted as zero in this result
    (wire revision 58)."""
    withheld_cutoffs: list[WithheldCutoffs] = field(default_factory=list)
    """How many such inputs sit inside each database whose licence keeps
    its detail to itself, the one asked included."""

    @classmethod
    def from_json(cls, d: dict) -> "InventoryResult":
        meta = d["metadata"]
        return cls(
            root=Activity.from_json(meta["rootActivity"]),
            functional_unit=FunctionalUnit.from_json(d["functionalUnit"]),
            total_flows=meta["totalFlows"],
            emission_flows=meta["emissionFlows"],
            resource_flows=meta["resourceFlows"],
            flows=[InventoryFlow.from_json(f) for f in d.get("flows", [])],
            statistics=InventoryStatistics.from_json(d["statistics"]),
            matched_flows=meta.get("matchedFlows", meta["totalFlows"]),
            cutoff_inputs=[CutoffInput.from_json(c) for c in d.get("cutoffInputs", [])],
            withheld_cutoffs=[WithheldCutoffs.from_json(w) for w in d.get("withheldCutoffs", [])],
        )


@dataclass
class FlowDetail:
    """Detail of one flow, returned by :meth:`Client.get_flow`.

    ``flow`` is the raw flow record: a tagged union (technosphere product,
    biosphere flow, waste flow, or unresolved) whose shape depends on its
    kind, kept as a dict rather than forced into one dataclass.
    ``usage_count`` is how many exchanges reference it.
    """

    flow: dict
    unit_name: str
    usage_count: int

    @classmethod
    def from_json(cls, d: dict) -> "FlowDetail":
        return cls(
            flow=d["flow"],
            unit_name=d["unitName"],
            usage_count=d["usageCount"],
        )


@dataclass
class MethodDetail(FromJson):
    """Detail of one LCIA method, returned by :meth:`Client.get_method`.

    ``factor_count`` is the number of characterization factors; ``methodology``
    and ``description`` are free-text metadata the source may or may not carry.
    """

    id: str
    name: str
    unit: str
    category: str
    factor_count: int
    description: "str | None" = None
    methodology: "str | None" = None


@dataclass
class MethodFactor(FromJson):
    """One characterization factor of a method (:meth:`Client.get_method_factors`).

    ``direction`` is the flow direction the factor applies to; ``value`` is the
    factor in the method's unit per the flow's unit. A method routinely holds
    several factors sharing one ``flow_name`` (the same substance emitted to
    air vs. water, or one regionalized factor per ``location``), so
    ``compartment``, ``location`` and ``unit`` are what tell them apart.
    Each is ``None`` when the source method does not carry that axis, or
    when the engine predates these fields.
    """

    flow_ref: str
    flow_name: str
    direction: str
    value: float
    unit: "str | None" = None
    compartment: "str | None" = None
    location: "str | None" = None
    #: Medium and location as a comparison reads them; None when the engine
    #: predates wire revision 34.
    reading: "FactorReading | None" = None

    @classmethod
    def from_json(cls, d: dict) -> "MethodFactor":
        raw = d.get("reading")
        return cls(
            flow_ref=d["flowRef"],
            flow_name=d["flowName"],
            direction=d["direction"],
            value=d["value"],
            unit=d.get("unit"),
            compartment=d.get("compartment"),
            location=d.get("location"),
            reading=FactorReading.from_json(raw) if raw else None,
        )


@dataclass
class ReadLocation:
    """A factor's location, and where it was read: ``"InField"`` when the file
    writes it in its location field, ``"InName"`` when at the end of the name
    (``Ammonia, FR``)."""

    code: str
    from_: str

    @classmethod
    def from_json(cls, d: dict) -> "ReadLocation":
        return cls(code=d["code"], from_=d["from"])


@dataclass
class FactorReading:
    """A factor's medium after the compartment table, and its location, read
    the way :meth:`Client.compare_method_collections` and
    :meth:`Client.profile_method_collection` read them. Either is None when
    the factor states none."""

    medium: "str | None" = None
    location: "ReadLocation | None" = None

    @classmethod
    def from_json(cls, d: dict) -> "FactorReading":
        raw = d.get("location")
        return cls(medium=d.get("medium"), location=ReadLocation.from_json(raw) if raw else None)


@dataclass
class UnmappedFlow(FromJson):
    """A method factor with no matching database flow (in :class:`MappingStatus`)."""

    flow_ref: str
    flow_name: str
    direction: str
    #: The compartment the method states, rendered as the factors route renders
    #: it ("air", "water/groundwater/long-term"); None when the row states none,
    #: or when the engine predates wire revision 13.
    compartment: str | None = None


@dataclass
class MappingStatus:
    """How a method's factors map onto a database's biosphere flows.

    Returned by :meth:`Client.get_mapping_status`. The ``mapped_by_*`` counts
    break the match cascade down by stage (UUID, then CAS, then name, then
    synonym); ``coverage`` is the matched percentage (0–100), and
    ``unmapped_flows`` lists the factors still without a database flow.

    Parsed by hand rather than via the snake-case mixin because the acronym
    runs (``mappedByUUID``, ``mappedByCAS``, ``dbBiosphereCount``) do not
    survive the generic camelCase→snake_case conversion.
    """

    method_id: str
    method_name: str
    total_factors: int
    mapped_by_uuid: int
    mapped_by_cas: int
    mapped_by_name: int
    mapped_by_synonym: int
    unmapped: int
    coverage: float
    db_biosphere_count: int
    unique_db_flows_matched: int
    unmapped_flows: list[UnmappedFlow]

    @classmethod
    def from_json(cls, d: dict) -> "MappingStatus":
        return cls(
            method_id=d["methodId"],
            method_name=d["methodName"],
            total_factors=d["totalFactors"],
            mapped_by_uuid=d["mappedByUUID"],
            mapped_by_cas=d["mappedByCAS"],
            mapped_by_name=d["mappedByName"],
            mapped_by_synonym=d["mappedBySynonym"],
            unmapped=d["unmapped"],
            coverage=d["coverage"],
            db_biosphere_count=d["dbBiosphereCount"],
            unique_db_flows_matched=d["uniqueDbFlowsMatched"],
            unmapped_flows=[UnmappedFlow.from_json(u) for u in d["unmappedFlows"]],
        )


@dataclass
class CollectionCoverage(FromJson):
    """How much of one database a whole method collection characterizes.

    Returned by :meth:`Client.get_collection_coverage`.
    ``characterized_flows`` counts distinct emission and resource flows that
    at least one of the collection's methods resolves a factor for, with the
    same lookup scoring uses, a figure no sum over the per-method
    :class:`MappingStatus` values can recover, since the methods overlap.
    """

    collection: str
    db_name: str
    total_flows: int
    characterized_flows: int


# ---------------------------------------------------------------------------
# Authoring: what you send when you write an activity
# ---------------------------------------------------------------------------
#
# These are the only input types in this module; everything above describes a
# response. They mirror what the engine accepts and validate what it can check
# locally, so an obviously malformed line fails before a round trip rather than
# after one.


@dataclass(frozen=True)
class TechInput:
    """One product an activity consumes, named by the process that supplies it.

    ``provider`` is a ``process_id`` (``activityUUID_productUUID``, or a bare
    activity UUID when that activity has a single product), the same address
    every read endpoint hands out. The flow follows from the supplier, so it is
    never stated separately. ``unit`` defaults to the supplier's own reference
    unit; another one is fine as long as it converts. ``spread`` is how the
    amount varies, in the numbers of the amount as stated.
    """

    provider: str
    amount: float
    unit: str | None = None
    comment: str | None = None
    spread: Uncertainty | None = None

    def to_wire(self) -> dict:
        return _drop_none(
            {
                "provider": self.provider,
                "amount": self.amount,
                "unit": self.unit,
                "comment": self.comment,
                "spread": self.spread.to_wire() if self.spread else None,
            }
        )


@dataclass(frozen=True)
class BioExchange:
    """One resource taken from the environment, or one emission released into it.

    Name the flow one way or the other, never both: ``flow`` is the identifier
    of a flow the database already has, which :meth:`Client.search_flows` and
    :attr:`BiosphereExchange.flow_id` both return, while ``name`` with
    ``compartment`` and ``unit`` names one in words. Use the two constructors
    rather than the fields, :meth:`from_id` and :meth:`from_name`, which is why
    passing both or neither raises here instead of at the server.

    A biosphere amount is never converted, so an exchange states its amount in
    the flow's own unit.
    """

    direction: BioDirection
    amount: float
    flow: str | None = None
    name: str | None = None
    compartment: str | None = None
    sub_compartment: str | None = None
    unit: str | None = None
    comment: str | None = None
    spread: Uncertainty | None = None

    def __post_init__(self) -> None:
        if (self.flow is None) == (self.name is None):
            raise ValueError(
                "a biosphere exchange names its flow by identifier (flow=...) "
                "or in words (name=..., compartment=..., unit=...), "
                "not both and not neither"
            )
        if self.name is not None and self.compartment is None:
            raise ValueError(
                f"biosphere flow {self.name!r} needs a compartment "
                "(air, water, soil, natural resource)"
            )
        if self.name is not None and self.unit is None:
            raise ValueError(
                f"biosphere flow {self.name!r} needs a unit "
                "(it is half of the flow's identity, so it cannot be defaulted)"
            )

    @classmethod
    def from_id(
        cls,
        flow: str,
        direction: BioDirection | str,
        amount: float,
        *,
        unit: str | None = None,
        comment: str | None = None,
        spread: Uncertainty | None = None,
    ) -> "BioExchange":
        """An exchange on a flow the database already declares, by its identifier.

        :meth:`Client.search_flows` is where identifiers come from.
        """
        return cls(
            direction=BioDirection(direction),
            amount=amount,
            flow=flow,
            unit=unit,
            comment=comment,
            spread=spread,
        )

    @classmethod
    def from_name(
        cls,
        name: str,
        compartment: str,
        direction: BioDirection | str,
        amount: float,
        unit: str,
        *,
        sub_compartment: str | None = None,
        comment: str | None = None,
        spread: Uncertainty | None = None,
    ) -> "BioExchange":
        """An exchange on the flow this name, compartment and unit address.

        That is the flow the database already declares under them when it has
        one, which is what keeps an exchange written from an inventory pointing
        at the curated flow rather than at a twin of it. ``sub_compartment`` is
        part of the address, not a decoration: a flow recorded in
        ``water/river`` is reached with ``sub_compartment="river"`` and not by
        ``water`` alone.

        A name nothing answers to brings a flow into the database, and the engine
        returns a warning alongside the write rather than refusing it.
        A name several flows answer to in the unit stated is refused, listing
        their identifiers, so the exchange can name the one it means; two flows
        of one name in two units are told apart by the unit itself.
        """
        return cls(
            direction=BioDirection(direction),
            amount=amount,
            name=name,
            compartment=compartment,
            sub_compartment=sub_compartment,
            unit=unit,
            comment=comment,
            spread=spread,
        )

    @classmethod
    def existing(
        cls,
        flow: str,
        direction: BioDirection | str,
        amount: float,
        *,
        unit: str | None = None,
        comment: str | None = None,
    ) -> "BioExchange":
        """Retired name of :meth:`from_id`. Still works, and says so."""
        warn_renamed("BioExchange.existing", "BioExchange.from_id")
        return cls.from_id(flow, direction, amount, unit=unit, comment=comment)

    @classmethod
    def introducing(
        cls,
        name: str,
        compartment: str,
        direction: BioDirection | str,
        amount: float,
        unit: str,
        *,
        sub_compartment: str | None = None,
        comment: str | None = None,
    ) -> "BioExchange":
        """Retired name of :meth:`from_name`. Still works, and says so.

        It was named for what it did when a name reached nothing: bring the
        flow into the database. It now reaches the flow the database already
        declares under that name, and only introduces one when nothing does.
        """
        warn_renamed("BioExchange.introducing", "BioExchange.from_name")
        return cls.from_name(
            name,
            compartment,
            direction,
            amount,
            unit,
            sub_compartment=sub_compartment,
            comment=comment,
        )

    def to_wire(self) -> dict:
        return _drop_none(
            {
                "flow": self.flow,
                "name": self.name,
                "compartment": self.compartment,
                "subCompartment": self.sub_compartment,
                "direction": self.direction.value,
                "amount": self.amount,
                "unit": self.unit,
                "comment": self.comment,
                "spread": self.spread.to_wire() if self.spread else None,
            }
        )


@dataclass(frozen=True)
class WasteOutput:
    """One residue an activity hands to a treatment process.

    ``provider`` names that treatment process, exactly as a :class:`TechInput`
    names its producer. ``spread`` is how the amount varies, in its own numbers.
    """

    provider: str
    amount: float
    unit: str | None = None
    comment: str | None = None
    spread: Uncertainty | None = None

    def to_wire(self) -> dict:
        return _drop_none(
            {
                "provider": self.provider,
                "amount": self.amount,
                "unit": self.unit,
                "comment": self.comment,
                "spread": self.spread.to_wire() if self.spread else None,
            }
        )


@dataclass(frozen=True)
class Price:
    """The price of a product: ``amount`` in the currency ``unit`` (``"EUR"``),
    for one ``per`` of the product, or for one of the unit it is counted in."""

    amount: float
    unit: str
    per: str | None = None

    def to_wire(self) -> dict:
        return _drop_none({"amount": self.amount, "unit": self.unit, "per": self.per})


@dataclass(frozen=True)
class Product:
    """One product of a process of several: the ``amount`` the whole inventory
    makes of it, and what the process can be shared by.

    ``wet_mass`` and ``dry_mass`` are those of one unit of the product, as
    ``(0.59, "kg")``. ``share`` is a percentage, and counts only in a process
    shared by ``"shares"``.
    """

    name: str
    amount: float
    unit: str
    price: Price | None = None
    wet_mass: tuple[float, str] | None = None
    dry_mass: tuple[float, str] | None = None
    share: float | None = None

    def to_wire(self) -> dict:
        return _drop_none(
            {
                "name": self.name,
                "amount": self.amount,
                "unit": self.unit,
                "price": self.price.to_wire() if self.price else None,
                "wetMass": _measured(self.wet_mass),
                "dryMass": _measured(self.dry_mass),
                "share": self.share,
            }
        )


def _measured(quantity: tuple[float, str] | None) -> dict | None:
    return None if quantity is None else {"amount": quantity[0], "unit": quantity[1]}


@dataclass(frozen=True)
class ActivityInput:
    """An activity as you write it: the body of :meth:`Client.create_activities`.

    The inventory is three lists rather than one, so a field that means
    something on a supplier link cannot be sent on an emission.

    You do not choose the ``process_id``. The engine mints it from the name,
    the location, and the name and unit of each product, which is what makes
    writing the same activity twice a correction of one row rather than two.

    What it makes is stated in one form or the other: ``product_name``,
    ``product_amount`` and ``product_unit`` for one product, or ``products``
    for all of them, with the lines for the whole process, never divided, and
    ``shared_by`` naming what the engine shares them by. Both forms, or
    neither, raise ``ValueError``.
    """

    name: str
    location: str
    product_name: str | None = None
    product_amount: float | None = None
    product_unit: str | None = None
    description: list[str] = field(default_factory=list)
    inputs: list[TechInput] = field(default_factory=list)
    biosphere: list[BioExchange] = field(default_factory=list)
    waste_outputs: list[WasteOutput] = field(default_factory=list)
    documentation: "Mapping[str, str | None]" = field(default_factory=dict)
    """Sections of documentation by heading: ``{"Technology": "..."}``."""
    classifications: "Mapping[str, str | None]" = field(default_factory=dict)
    """Values by classification system."""
    dates: "Mapping[str, date | str | None]" = field(default_factory=dict)
    """Days under ``created``, ``lastRevised`` or ``stated``."""
    edition: "Mapping[str, str | int | None]" = field(default_factory=dict)
    """``referenceYear``, ``validUntil`` and ``version`` (``"01.00.000"``).
    These four need wire revision 143; on a rewrite what they do not name
    stays, and ``None`` erases it."""
    quality_rating: "Mapping[str, str | float | None]" = field(default_factory=dict)
    """The criteria of its data quality rating, an expert's judgement:
    ``inventoryValues.precision``, ``inventoryValues.representativeness``,
    ``includedDatasets.precision``, ``includedDatasets.representativeness``,
    ``dataConnections.representativeness``, each rated ``"1.0"`` to ``"4.0"``
    by halves or ``"5.0"``, the last three ``"not applicable"`` too. Needs
    wire revision 153."""
    products: Sequence[Product] = ()
    """Every product it makes, in place of the three fields of one product.
    Needs wire revision 167."""
    shared_by: str | None = None
    """What a process of several products is shared by between them:
    ``"price"``, ``"wet mass"``, ``"dry mass"`` or ``"shares"``."""

    def __post_init__(self) -> None:
        one = [value is not None for value in (self.product_name, self.product_amount, self.product_unit)]
        if self.products and any(one):
            raise ValueError(
                f"ActivityInput({self.name!r}): products is given beside product_name, product_amount or product_unit: state one form or the other"
            )
        if not self.products and not all(one):
            raise ValueError(
                f"ActivityInput({self.name!r}): no product is given in full: state product_name, product_amount and product_unit, or products"
            )

    def to_wire(self) -> dict:
        makes = (
            {"products": [p.to_wire() for p in self.products]}
            if self.products
            else {"productName": self.product_name, "productAmount": self.product_amount, "productUnit": self.product_unit}
        )
        entries = {
            "documentation": _entries(self.documentation),
            "classifications": _entries(self.classifications),
            "dates": _entries(self.dates),
            "edition": _entries(self.edition),
            "qualityRating": _entries(self.quality_rating),
        }
        return {
            **{key: value for key, value in entries.items() if value},
            "name": self.name,
            "location": self.location,
            "description": list(self.description),
            **makes,
            **({} if self.shared_by is None else {"sharedBy": self.shared_by}),
            "inputs": [i.to_wire() for i in self.inputs],
            "biosphere": [b.to_wire() for b in self.biosphere],
            "wasteOutputs": [w.to_wire() for w in self.waste_outputs],
        }


@dataclass(frozen=True)
class ExchangeSelector:
    """Which lines of an inventory an edit is about.

    ``kind`` is ``"input"``, ``"waste"`` or ``"biosphere"``. The first two name
    their provider by process id, or, for a line that names no provider, its
    ``flow`` and the ``location`` it states (``""`` for none; ``None`` reaches
    every location); the third names its flow by identity. There is no kind
    for the reference product or a coproduct: changing those changes what the
    activity *is*, which is not what an inventory edit does.

    Each line of :meth:`Client.get_activity` carries the selector that reaches
    it as ``selector`` (wire revision 76), which is the one to send.

    A selector may name several lines, and then it applies to all of them;
    :meth:`Client.edit_exchanges` reports how many. Naming none is refused by
    the engine rather than passed off as done.
    """

    kind: str
    provider: str | None = None
    flow: str | None = None
    location: str | None = None

    def __post_init__(self) -> None:
        if self.kind not in ("input", "waste", "biosphere"):
            raise ValueError(
                f"unknown selector kind {self.kind!r} (expected input, waste or biosphere)"
            )
        if self.kind == "biosphere":
            if self.flow is None or self.provider is not None or self.location is not None:
                raise ValueError(
                    "a biosphere selector names its flow (flow=...), and nothing else"
                )
        elif (self.provider is None) == (self.flow is None) or (
            self.provider is not None and self.location is not None
        ):
            raise ValueError(
                f"a selector of kind {self.kind} names its provider (provider=...), "
                "or its flow (flow=...) and perhaps its location, and nothing else"
            )

    @property
    def by_flow(self) -> bool:
        """True for an input or a waste output named by its flow (wire revision 76)."""
        return self.kind != "biosphere" and self.flow is not None

    @classmethod
    def input_from(cls, provider: str) -> "ExchangeSelector":
        """A technosphere input, by the process id of what supplies it."""
        return cls(kind="input", provider=provider)

    @classmethod
    def input_of_flow(cls, flow: str, location: str | None = None) -> "ExchangeSelector":
        """A technosphere input naming no provider, by its flow and location."""
        return cls(kind="input", flow=flow, location=location)

    @classmethod
    def waste_to(cls, provider: str) -> "ExchangeSelector":
        """A waste output, by the process id of the treatment it goes to."""
        return cls(kind="waste", provider=provider)

    @classmethod
    def waste_of_flow(cls, flow: str, location: str | None = None) -> "ExchangeSelector":
        """A waste output naming no treatment, by its flow and location."""
        return cls(kind="waste", flow=flow, location=location)

    @classmethod
    def biosphere_flow(cls, flow: str) -> "ExchangeSelector":
        """A biosphere exchange, by flow id."""
        return cls(kind="biosphere", flow=flow)

    @classmethod
    def from_json(cls, d: dict | None) -> "ExchangeSelector | None":
        if d is None:
            return None
        return cls(kind=d["kind"], provider=d.get("provider"), flow=d.get("flow"), location=d.get("location"))

    def to_wire(self) -> dict:
        return _drop_none(
            {"kind": self.kind, "provider": self.provider, "flow": self.flow, "location": self.location}
        )


@dataclass(frozen=True)
class SetAmount:
    """The lines to restate, and what to restate them to.

    A line keeps its distribution, which then spreads the new amount by the
    same factors, unless ``spread`` gives another one, in the numbers of the
    new amount, or ``remove_spread`` takes it away.
    """

    select: ExchangeSelector
    amount: float
    spread: Uncertainty | None = None
    remove_spread: bool = False

    def __post_init__(self) -> None:
        if self.spread is not None and self.remove_spread:
            raise ValueError("an amount set gives a distribution or removes it, not both")

    def to_wire(self) -> dict:
        return _drop_none(
            {
                "select": self.select.to_wire(),
                "amount": self.amount,
                "spread": self.spread.to_wire() if self.spread else None,
                "removeSpread": True if self.remove_spread else None,
            }
        )


@dataclass(frozen=True)
class SetFormula:
    """The lines to give a formula in Volca's language, or ``None`` to drop
    it and keep the amount; a named line keeps its name either way."""

    select: ExchangeSelector
    formula: str | None

    def to_wire(self) -> dict:
        return {"select": self.select.to_wire(), "formula": self.formula}


@dataclass(frozen=True)
class SetSupplier:
    """The inputs to move to another supplier, linked or naming none yet, and
    that supplier's process id, in this database or a dependency. Each line
    keeps its amount, unit, formula, comment and pedigree."""

    select: ExchangeSelector
    provider: str

    def to_wire(self) -> dict:
        return {"select": self.select.to_wire(), "provider": self.provider}


@dataclass(frozen=True)
class SetComment:
    """The lines to give a comment, in place of the one they have, or ``None``
    to take it away. Refused when the lines have different comments."""

    select: ExchangeSelector
    comment: str | None

    def to_wire(self) -> dict:
        return {"select": self.select.to_wire(), "comment": self.comment}


@dataclass(frozen=True)
class SetPrice:
    """The price of a product output, named by its flow id: ``amount`` for one
    unit of the product, in ``currency`` as written (``"EUR2005"``). An
    ``amount`` of ``None`` removes the price."""

    product: str
    amount: float | None
    currency: str = ""

    def __post_init__(self) -> None:
        if self.amount is not None and not self.currency.strip():
            raise ValueError(f"SetPrice({self.product!r}): a price names its currency")

    def to_wire(self) -> dict:
        price = None if self.amount is None else {"amount": self.amount, "unit": self.currency}
        return {"product": self.product, "price": price}


@dataclass(frozen=True)
class SetDryMass:
    """The dry mass of one unit of a product output, named by its flow id:
    ``amount`` in ``unit``, a unit of mass (a kilogram of cheese at 59 % dry
    matter is ``SetDryMass(flow, 0.59)``). An ``amount`` of ``None`` removes it."""

    product: str
    amount: float | None
    unit: str = "kg"

    def __post_init__(self) -> None:
        if self.amount is not None and not self.amount > 0:
            raise ValueError(f"SetDryMass({self.product!r}): a dry mass is above zero, not {self.amount}")

    def to_wire(self) -> dict:
        dry_mass = None if self.amount is None else {"amount": self.amount, "unit": self.unit}
        return {"product": self.product, "dryMass": dry_mass}


@dataclass(frozen=True)
class SetWetMass:
    """The wet mass of one unit of a product output, named by its flow id:
    ``amount`` in ``unit``, a unit of mass. On a product in litres or cubic
    metres it is the product's density (a litre of wine at 0.92 is
    ``SetWetMass(flow, 0.92)``), and sharing by wet mass weighs it before the
    line's own amount. An ``amount`` of ``None`` removes it."""

    product: str
    amount: float | None
    unit: str = "kg"

    def __post_init__(self) -> None:
        if self.amount is not None and not self.amount > 0:
            raise ValueError(f"SetWetMass({self.product!r}): a wet mass is above zero, not {self.amount}")

    def to_wire(self) -> dict:
        wet_mass = None if self.amount is None else {"amount": self.amount, "unit": self.unit}
        return {"product": self.product, "wetMass": wet_mass}


@dataclass(frozen=True)
class SetParameter:
    """A parameter to add, of an activity or of a database, or to replace whole
    under the same spelling: a ``value`` (with an ``uncertainty`` if it varies), or a
    ``formula`` in Volca's language whose value the engine computes. A
    ``unit``, ``description`` or ``uncertainty`` left out is dropped."""

    name: str
    value: float | None = None
    formula: str | None = None
    unit: str | None = None
    description: str | None = None
    uncertainty: Uncertainty | None = None

    def to_wire(self) -> dict:
        return _drop_none(
            {
                "name": self.name,
                "value": self.value,
                "formula": self.formula,
                "unit": self.unit,
                "description": self.description,
                "uncertainty": self.uncertainty.to_wire() if self.uncertainty else None,
            }
        )


@dataclass(frozen=True)
class ActivityEdit:
    """One activity's edit for :meth:`Client.edit_activities`: the process it
    applies to, and the changes :meth:`Client.edit_exchanges` takes, under the
    same names and with the same meaning. The note is given once, for the
    whole change, so it is not here."""

    process_id: str
    remove: Sequence[ExchangeSelector] = ()
    set_amounts: Sequence[SetAmount] = ()
    add_inputs: Sequence[TechInput] = ()
    add_biosphere: Sequence[BioExchange] = ()
    add_waste_outputs: Sequence[WasteOutput] = ()
    name: str | None = None
    location: str | None = None
    description: list[str] | None = None
    set_parameters: Sequence[SetParameter] = ()
    set_formulas: Sequence[SetFormula] = ()
    set_prices: Sequence[SetPrice] = ()
    set_dry_masses: Sequence[SetDryMass] = ()
    set_wet_masses: Sequence[SetWetMass] = ()
    set_suppliers: Sequence[SetSupplier] = ()
    set_comments: Sequence[SetComment] = ()
    remove_parameters: Sequence[str] = ()
    set_documentation: "Mapping[str, str | None]" = field(default_factory=dict)
    set_classifications: "Mapping[str, str | None]" = field(default_factory=dict)
    set_dates: "Mapping[str, date | str | None]" = field(default_factory=dict)
    set_edition: "Mapping[str, str | int | None]" = field(default_factory=dict)
    set_quality_rating: "Mapping[str, str | float | None]" = field(default_factory=dict)

    def fields(self) -> dict:
        """The body of :meth:`Client.edit_exchanges` for this edit. The five
        lists of lines always travel, so the body keeps one shape; the rest
        travel only when stated, since an empty description clears it and a
        null price removes it."""
        texts = {
            key: value
            for key, value in (
                ("setName", self.name),
                ("setLocation", self.location),
                ("setDescription", self.description),
            )
            if value is not None
        }
        stated = {
            key: value
            for key, value in (
                ("setParameters", [p.to_wire() for p in self.set_parameters]),
                ("setFormulas", [f.to_wire() for f in self.set_formulas]),
                ("removeParameters", list(self.remove_parameters)),
                ("setPrices", [p.to_wire() for p in self.set_prices]),
                ("setDryMasses", [d.to_wire() for d in self.set_dry_masses]),
                ("setWetMasses", [w.to_wire() for w in self.set_wet_masses]),
                ("setSuppliers", [s.to_wire() for s in self.set_suppliers]),
                ("setComments", [c.to_wire() for c in self.set_comments]),
                ("setDocumentation", _entries(self.set_documentation)),
                ("setClassifications", _entries(self.set_classifications)),
                ("setDates", _entries(self.set_dates)),
                ("setEdition", _entries(self.set_edition)),
                ("setQualityRating", _entries(self.set_quality_rating)),
            )
            if value
        }
        return {
            "remove": [s.to_wire() for s in self.remove],
            "setAmounts": [s.to_wire() for s in self.set_amounts],
            "addInputs": [i.to_wire() for i in self.add_inputs],
            "addBiosphere": [b.to_wire() for b in self.add_biosphere],
            "addWasteOutputs": [w.to_wire() for w in self.add_waste_outputs],
            **texts,
            **stated,
        }

    def to_wire(self) -> dict:
        return {"processId": self.process_id, **self.fields()}


def _entries(values: "Mapping[str, object]") -> list[dict]:
    """What a process states about itself, as the engine reads it: ``None`` erases."""
    return [{"name": name, "value": None if value is None else str(value)} for name, value in values.items()]


def _drop_none(d: dict) -> dict:
    """Omit absent optional fields rather than sending explicit nulls."""
    return {k: v for k, v in d.items() if v is not None}


@dataclass(frozen=True)
class FactorMatch:
    """The characterization factors a selector reaches, as a configuration's
    ``[[methods.patches]]`` match writes them.

    Every field given must hold: ``category`` and ``flow_name`` exactly,
    ``flow_name_prefix`` as a prefix, ``cas`` as a CAS number whichever way it
    is padded, ``subcompartment_contains`` as a substring of the subcompartment,
    case aside. A selector naming nothing would reach every factor, which is
    almost certainly a mistake, so it is refused.
    """

    category: str | None = None
    flow_name: str | None = None
    flow_name_prefix: str | None = None
    cas: str | None = None
    subcompartment_contains: str | None = None

    def __post_init__(self) -> None:
        if all(v is None for v in (self.category, self.flow_name, self.flow_name_prefix, self.cas, self.subcompartment_contains)):
            raise ValueError("a selector names at least one of category, flow_name, flow_name_prefix, cas, subcompartment_contains")

    def to_wire(self) -> dict:
        return _drop_none(
            {
                "category": self.category,
                "flowName": self.flow_name,
                "flowNamePrefix": self.flow_name_prefix,
                "cas": self.cas,
                "subcompartmentContains": self.subcompartment_contains,
            }
        )


@dataclass(frozen=True)
class NewMethodFactor:
    """A characterization factor written whole, to add to a category.

    ``direction`` is ``"Input"`` (a resource) or ``"Output"`` (an emission);
    ``compartment`` is ``(medium, subcompartment, qualifier)``, empty strings
    for the parts a factor leaves open. :meth:`Client.search_method_flows`
    gives the flow id and compartment of a flow the collection already
    characterizes.
    """

    flow_id: str
    name: str
    direction: str
    value: float
    unit: str
    compartment: tuple[str, str, str] | None = None
    cas: str | None = None
    location: str | None = None

    def __post_init__(self) -> None:
        if self.direction not in ("Input", "Output"):
            raise ValueError(f"unknown direction {self.direction!r} (expected Input or Output)")

    def to_wire(self) -> dict:
        compartment = None
        if self.compartment is not None:
            medium, sub, qualifier = self.compartment
            compartment = {"medium": medium, "subcompartment": sub, "qualifier": qualifier}
        return _drop_none(
            {
                "flowId": self.flow_id,
                "name": self.name,
                "direction": self.direction,
                "value": self.value,
                "unit": self.unit,
                "compartment": compartment,
                "cas": self.cas,
                "location": self.location,
            }
        )


@dataclass(frozen=True)
class ScoringRow:
    """A row of a scoring set: the categories it groups, each by its
    ``method_id`` times a coefficient, under a label, with a normalization
    (a divisor) and a weight.

    A row with a weight joins the score that adds up the rows. A row groups
    at least one category.
    """

    label: str
    terms: dict[str, float]
    normalization: float | None = None
    weight: float | None = None
    unit: str | None = None

    def __post_init__(self) -> None:
        if not self.terms:
            raise ValueError(f"the row {self.label!r} groups no category")

    def to_wire(self) -> dict:
        return _drop_none(
            {
                "label": self.label,
                "terms": [{"methodId": m, "coefficient": c} for m, c in self.terms.items()],
                "normalization": self.normalization,
                "weight": self.weight,
                "unit": self.unit,
            }
        )


# -- Comparing two activities, or two versions of a database --

_LINE_KINDS = {"TechLine": "technosphere", "BioLine": "biosphere", "WasteLine": "waste"}
_LINE_CHANGES = {"LineAdded": "added", "LineRemoved": "removed", "LineChanged": "changed", "SupplierChanged": "supplier"}
_SUMMARY_FIELDS = {
    "ActivityNameChanged": "activity_name",
    "LocationChanged": "location",
    "ProductNameChanged": "product_name",
    "AllocationChanged": "allocation_percent",
    "DatesChanged": "dates",
    "DescriptionChanged": "description",
}
_UNCOMPARED_REASONS = {"MixedUnits": "mixed_units", "SeveralFlows": "several_flows"}


def _kind_and_role(role: dict) -> tuple[str, str]:
    """A line's kind (technosphere, biosphere, waste) and its role within that kind."""
    value = next(v for k, v in role.items() if k != "tag")
    return _LINE_KINDS[role["tag"]], value


@dataclass
class Quantity(FromJson):
    """The lines of one flow in one unit, as one side writes them, summed."""

    amount: float
    unit: str


@dataclass
class Supplier(FromJson):
    """The activity an input comes from, or a waste goes to, by name and location."""

    activity_name: str
    location: str


def _side(change: dict, key: str, cls: type) -> Any:
    """``before`` or ``after`` read as ``cls``, when the change is of that kind."""
    d = change.get(key)
    is_supplier = change["tag"] == "SupplierChanged"
    return cls.from_json(d) if d is not None and is_supplier == (cls is Supplier) else None


@dataclass
class ExchangeChange:
    """One line two activities disagree on.

    ``kind`` is ``"technosphere"``, ``"biosphere"`` or ``"waste"``, and ``role``
    what the line does within it: a :class:`TechRole` value, a
    :class:`BioDirection` value, or ``"WasteInput"`` / ``"WasteOutput"``. The
    role is part of a line, so a flow moving from input to coproduct is one
    line removed and one added.

    ``change`` is ``"added"``, ``"removed"``, ``"changed"`` or
    ``"supplier"``. ``before`` is None on an added line and ``after`` on a
    removed one. On ``"supplier"`` they are None, and ``supplier_before`` and
    ``supplier_after`` name the activity the one line of the flow comes from
    on each side. A flow drawn from several suppliers compares its total only. ``matched_on`` says
    how a changed line was found in the other activity: ``"SameFlow"`` (the
    same flow id), ``"SameFlowName"`` (the same name, compartment and role
    under another id) or ``"SameSupplier"`` (the product of the same process,
    under another name and id). The flow is named as the base activity has it, or as
    the other activity has it when the line was added.
    """

    flow_id: str
    flow_name: str
    compartment: Compartment | None
    kind: str
    role: str
    change: str
    before: Quantity | None
    after: Quantity | None
    matched_on: str | None = None
    supplier_before: Supplier | None = None
    supplier_after: Supplier | None = None

    @classmethod
    def from_json(cls, d: dict) -> "ExchangeChange":
        kind, role = _kind_and_role(d["role"])
        change = d["change"]
        return cls(
            flow_id=d["flowId"],
            flow_name=d["flowName"],
            compartment=Compartment.from_json(d.get("compartment")),
            kind=kind,
            role=role,
            change=_LINE_CHANGES[change["tag"]],
            before=_side(change, "before", Quantity),
            after=_side(change, "after", Quantity),
            matched_on=change.get("match"),
            supplier_before=_side(change, "before", Supplier),
            supplier_after=_side(change, "after", Supplier),
        )


@dataclass
class UncomparedLine:
    """A line the engine could not judge, and why.

    ``reason`` is ``"mixed_units"`` when one side writes the flow in several
    units, which no sum reads (``base_units`` and ``other_units`` list them,
    empty on the side that lacks the line), or ``"several_flows"`` when several
    distinct flows answer to one name on a side (``base_flows`` and
    ``other_flows`` list their ids).
    """

    flow_name: str
    compartment: Compartment | None
    kind: str
    role: str
    reason: str
    base_units: list[str] = field(default_factory=list)
    other_units: list[str] = field(default_factory=list)
    base_flows: list[str] = field(default_factory=list)
    other_flows: list[str] = field(default_factory=list)

    @classmethod
    def from_json(cls, d: dict) -> "UncomparedLine":
        kind, role = _kind_and_role(d["role"])
        reason = d["reason"]
        return cls(
            flow_name=d["flowName"],
            compartment=Compartment.from_json(d.get("compartment")),
            kind=kind,
            role=role,
            reason=_UNCOMPARED_REASONS[reason["tag"]],
            base_units=reason.get("baseUnits", []),
            other_units=reason.get("otherUnits", []),
            base_flows=reason.get("baseFlows", []),
            other_flows=reason.get("otherFlows", []),
        )


@dataclass
class SummaryChange:
    """A field of two activities that differs.

    ``field`` is ``"activity_name"``, ``"location"``, ``"product_name"``,
    ``"allocation_percent"``, ``"dates"``, whose ``before`` and ``after``
    are :class:`DatasetDates`, or ``"description"``, whose ``before`` and
    ``after`` are lists of paragraphs. The product's amount and unit are not among
    them: the reference line reports those, among the exchanges.
    """

    field: str
    before: str | float | DatasetDates | list[str] | None
    after: str | float | DatasetDates | list[str] | None

    @classmethod
    def from_json(cls, d: dict) -> "SummaryChange":
        field = _SUMMARY_FIELDS[d["tag"]]
        if field == "dates":
            return cls(field=field, before=DatasetDates.from_json(d["before"]), after=DatasetDates.from_json(d["after"]))
        return cls(field=field, before=d.get("before"), after=d.get("after"))


@dataclass
class ActivityComparison:
    """Two activities side by side, as :meth:`Client.compare_activities` returns them."""

    base: Activity
    other: Activity
    summary: list[SummaryChange]
    exchanges: list[ExchangeChange]
    uncompared: list[UncomparedLine]

    @property
    def identical(self) -> bool:
        """True when nothing differs and every line could be judged."""
        return not (self.summary or self.exchanges or self.uncompared)

    @classmethod
    def from_json(cls, d: dict) -> "ActivityComparison":
        return cls(
            base=Activity.from_json(d["base"]),
            other=Activity.from_json(d["other"]),
            summary=[SummaryChange.from_json(s) for s in d["summary"]],
            exchanges=[ExchangeChange.from_json(e) for e in d["exchanges"]],
            uncompared=[UncomparedLine.from_json(u) for u in d["uncompared"]],
        )


# -- Why two processes' scores differ --


@dataclass
class DifferenceMethod:
    """The impact category a :class:`ScoreDifference` is for."""

    method_id: str
    name: str
    unit: str

    @classmethod
    def from_json(cls, d: dict) -> "DifferenceMethod":
        return cls(method_id=d["id"], name=d["name"], unit=d["unit"])


@dataclass
class DifferenceEnd(FromJson):
    """A process whose lines are split, the root's or an opened one, and its score.

    ``score`` is per one unit of the base's reference product; ``unit`` is the
    process's own reference unit.
    """

    database: str
    process_id: str
    name: str
    unit: str
    score: float


@dataclass
class DifferenceOthers(FromJson):
    """The parts left out by the limit, ``count`` of them, summed in ``contribution``."""

    count: int
    contribution: float


@dataclass
class FlowLine:
    """A part's line, found by its flow: ``kind`` is ``"technosphere"``, ``"biosphere"`` or ``"waste"``, and ``role`` what the line does within it."""

    flow_name: str
    compartment: Compartment | None
    kind: str
    role: str


@dataclass
class SupplierLine:
    """A part's line, found by the supplier it names: a link to another database that answers no line."""

    supplier: str


@dataclass
class SideLine:
    """A whole side, kept apart because the licence of ``database`` withholds its lines."""

    database: str


DifferenceLine = Union[FlowLine, SupplierLine, SideLine]


def _difference_line(d: dict) -> DifferenceLine:
    if d["tag"] == "OnFlow":
        kind, role = _kind_and_role(d["role"])
        return FlowLine(flow_name=d["flowName"], compartment=Compartment.from_json(d.get("compartment")), kind=kind, role=role)
    if d["tag"] == "OnSupplier":
        return SupplierLine(supplier=d["supplier"])
    if d["tag"] == "OnSide":
        return SideLine(database=d["database"])
    raise ValueError(f"unknown line tag {d['tag']!r}")


_PART_KINDS = ("added", "removed", "split", "unsplit", "withheld")


@dataclass
class DifferenceOpening:
    """The two suppliers whose own gap a part's supplier part comes from.

    ``base`` and ``other`` are ``(database, process_id)``. ``pair`` is what
    ``open`` of :meth:`Client.explain_score_difference` takes, to split those
    two suppliers the same way; ``factor`` times the gap that answer gives is
    the part's ``supplier_part``.
    """

    base: tuple[str, str]
    other: tuple[str, str]
    factor: float

    @property
    def pair(self) -> tuple[tuple[str, str], tuple[str, str]]:
        """``(base, other)``, as ``open`` of :meth:`Client.explain_score_difference` takes it."""
        return (self.base, self.other)

    @classmethod
    def from_json(cls, d: dict) -> "DifferenceOpening":
        return cls(
            base=(d["base"]["database"], d["base"]["processId"]),
            other=(d["other"]["database"], d["other"]["processId"]),
            factor=d["factor"],
        )


@dataclass
class DifferencePart:
    """One line's share of the gap.

    ``kind`` is ``"split"`` (the line is on both sides, in one unit: the
    change of its amount is ``amount_part`` of the share, and the change of its
    supplier's score ``supplier_part``), ``"unsplit"`` (``reason`` says why
    not), ``"added"`` or ``"removed"`` (a line on one side only), or
    ``"withheld"`` (the lines of ``database``, kept by its licence, on one side
    or on both). ``contributions`` and ``amounts`` are the base's, then the
    other's, per one unit of the base's reference product; an amount is None
    on a side that lacks the line, writes it in several units, or withholds its
    lines. ``open`` is set on a split consumed product whose two suppliers
    differ.
    """

    line: DifferenceLine
    kind: str
    contributions: tuple[float, float]
    amounts: tuple[Quantity | None, Quantity | None]
    amount_part: float | None
    supplier_part: float | None
    reason: str | None
    open: DifferenceOpening | None
    database: str | None

    @property
    def delta(self) -> float:
        """The part's share of the gap: the other's contribution minus the base's."""
        base, other = self.contributions
        return other - base

    @classmethod
    def from_json(cls, d: dict) -> "DifferencePart":
        if d["kind"] not in _PART_KINDS:
            raise ValueError(f"unknown part kind {d['kind']!r}")
        contributions, amounts = d["contributions"], d["amounts"]
        amount_base, amount_other = (None if amounts.get(side) is None else Quantity.from_json(amounts[side]) for side in ("base", "other"))
        return cls(
            line=_difference_line(d["line"]),
            kind=d["kind"],
            contributions=(contributions["base"], contributions["other"]),
            amounts=(amount_base, amount_other),
            amount_part=d.get("amountPart"),
            supplier_part=d.get("supplierPart"),
            reason=d.get("reason"),
            open=None if d.get("open") is None else DifferenceOpening.from_json(d["open"]),
            database=d.get("database"),
        )


@dataclass
class ScoreDifference:
    """Why two processes' scores differ for one impact category, as :meth:`Client.explain_score_difference` returns it.

    The gap is ``other.score`` minus ``base.score``, the other's score put per
    one unit of the base's reference product (``scale`` is what it was
    multiplied by). It is split onto the lines the two processes pair: ``parts``
    lists the largest, up to the limit asked, and ``others`` sums the rest of
    them. ``sum`` adds every part, those in ``others`` included, and ``rest``
    is the gap that no part accounts for, ``gap - sum``. ``collection`` is the
    method collection the impact category was read from.
    """

    method: DifferenceMethod
    collection: str
    base: DifferenceEnd
    other: DifferenceEnd
    scale: float
    gap: float
    sum: float
    rest: float
    parts: list[DifferencePart]
    others: DifferenceOthers | None

    @classmethod
    def from_json(cls, d: dict) -> "ScoreDifference":
        return cls(
            method=DifferenceMethod.from_json(d["method"]),
            collection=d["collection"],
            base=DifferenceEnd.from_json(d["base"]),
            other=DifferenceEnd.from_json(d["other"]),
            scale=d["scale"],
            gap=d["gap"],
            sum=d["sum"],
            rest=d["rest"],
            parts=[DifferencePart.from_json(p) for p in d["parts"]],
            others=None if d.get("others") is None else DifferenceOthers.from_json(d["others"]),
        )


@dataclass
class ChangedActivity:
    """A pair of activities that differ, and the rung of the cascade that paired them.

    ``matched_on`` is ``"SameProcessId"``, ``"SameActivityId"`` (the same
    activity id, of an activity that makes one product on each side: a process
    renamed with its product), ``"SameNames"`` (the same activity
    and product names, case and a trailing geography aside, at the same
    location), ``"SameProduct"`` (the same reference product at the same
    location, from the same kind of activity) or ``"SameCutNames"`` (the same
    names cut at 80 characters with their geography, as SimaPro cuts them,
    for a name longer than that).
    """

    matched_on: str
    comparison: ActivityComparison

    @classmethod
    def from_json(cls, d: dict) -> "ChangedActivity":
        return cls(matched_on=d["match"], comparison=ActivityComparison.from_json(d["comparison"]))


@dataclass
class AmbiguousActivities:
    """Activities one key of a rung names on either side, too many to pair."""

    matched_on: str
    base: list[Activity]
    other: list[Activity]

    @classmethod
    def from_json(cls, d: dict) -> "AmbiguousActivities":
        return cls(
            matched_on=d["match"],
            base=[Activity.from_json(a) for a in d["base"]],
            other=[Activity.from_json(a) for a in d["other"]],
        )


@dataclass
class PairedActivities:
    """Two activities the cascade paired, one from each database, and the rung that paired them.

    ``matched_on`` reads as in :class:`ChangedActivity`.
    """

    matched_on: str
    base: Activity
    other: Activity

    @classmethod
    def from_json(cls, d: dict) -> "PairedActivities":
        return cls(matched_on=d["match"], base=Activity.from_json(d["base"]), other=Activity.from_json(d["other"]))


@dataclass
class DatabaseComparison:
    """Two databases side by side, as :meth:`Client.compare_databases` returns them.

    The ``*_count`` fields always cover the full lists, which a ``limit`` may
    have truncated. A pair whose only difference is the dates its datasets
    state is in ``redated``, not ``changed``; a pair that says the same thing
    on both sides is in ``unchanged``, which is ``None`` against an engine
    older than wire revision 86.
    """

    added_count: int
    removed_count: int
    changed_count: int
    redated_count: int
    ambiguous_count: int
    unchanged_count: int
    added: list[Activity]
    removed: list[Activity]
    changed: list[ChangedActivity]
    redated: list[ChangedActivity]
    ambiguous: list[AmbiguousActivities]
    unchanged: list[PairedActivities] | None

    @classmethod
    def from_json(cls, d: dict) -> "DatabaseComparison":
        return cls(
            added_count=d["addedCount"],
            removed_count=d["removedCount"],
            changed_count=d["changedCount"],
            # Absent from an engine older than wire revision 35: nothing redated.
            redated_count=d.get("redatedCount", 0),
            ambiguous_count=d["ambiguousCount"],
            unchanged_count=d["unchangedCount"],
            added=[Activity.from_json(a) for a in d["added"]],
            removed=[Activity.from_json(a) for a in d["removed"]],
            changed=[ChangedActivity.from_json(c) for c in d["changed"]],
            redated=[ChangedActivity.from_json(c) for c in d.get("redated", [])],
            ambiguous=[AmbiguousActivities.from_json(a) for a in d["ambiguous"]],
            unchanged=None if "unchanged" not in d else [PairedActivities.from_json(p) for p in d["unchanged"]],
        )

    def pairs(self) -> list[PairedActivities]:
        """Every pair the cascade made, changed, redated or not.

        Raises ``ValueError`` when a list is incomplete, so missing pairs never
        pass for the whole pairing: an engine older than wire revision 86, or a
        comparison asked for with a ``limit`` smaller than a list.
        """
        if self.unchanged is None:
            raise ValueError("this engine does not list unchanged pairs; it needs wire revision 86")
        lists = [(self.changed, self.changed_count), (self.redated, self.redated_count), (self.unchanged, self.unchanged_count)]
        if any(len(found) < count for found, count in lists):
            raise ValueError("a limit truncated the comparison; ask for it without one to get every pair")
        differing = [PairedActivities(c.matched_on, c.comparison.base, c.comparison.other) for c in self.changed + self.redated]
        return differing + self.unchanged


# ---------------------------------------------------------------------------
# What a database export asks beyond its format: the names its flows take,
# the processes it writes a second time as aggregated datasets, and the
# declarations an ILCD export writes on every dataset.


def _member(kind: Any, value: Any, where: str) -> Any:
    """``value`` as a member of ``kind``, from the member or its wire string."""
    try:
        return kind(value)
    except ValueError:
        valid = ", ".join(repr(m.value) for m in kind)
        raise ValueError(f"{where} must be one of {valid}; got {value!r}") from None


def _non_empty(items: Sequence[Any], where: str) -> tuple:
    """``items`` as a tuple, refused when it holds none: the engine reads the list as non-empty."""
    if isinstance(items, str) or not items:
        raise ValueError(f"{where} names at least one")
    return tuple(items)


@dataclass(frozen=True)
class FlowListTarget:
    """Name the export's flows after a list of flows the engine's
    configuration names, as :meth:`Client.list_flow_lists` lists them."""

    name: str

    def to_wire(self) -> dict:
        return {"flowList": self.name}


@dataclass(frozen=True)
class DatabaseTarget:
    """Name the export's flows after a loaded database's."""

    name: str

    def to_wire(self) -> dict:
        return {"database": self.name}


@dataclass(frozen=True)
class MethodCollectionTarget:
    """Name the export's flows after those a loaded method collection
    characterises (``"EF-3.1"`` for the flows of the Environmental Footprint).
    A method collection read from an ILCD package also offers its other
    emissions and resources, asked after every target the export names."""

    name: str

    def to_wire(self) -> dict:
        return {"methodCollection": self.name}


FlowsTarget = Union[FlowListTarget, DatabaseTarget, MethodCollectionTarget]
"""One target an export names its flows after."""


@dataclass(frozen=True)
class LifeCycleModels:
    """A life cycle model beside each aggregated dataset: every process of its
    chain, as many times as it takes part, at these parameter values, which
    the aggregated datasets are computed at too. None given: the defaults."""

    parameters: Sequence[ParameterValue] = ()

    def __post_init__(self) -> None:
        object.__setattr__(self, "parameters", tuple(self.parameters))

    def to_wire(self) -> dict:
        return {"parameters": [p.to_wire() for p in self.parameters]}


@dataclass(frozen=True)
class AggregateScores:
    """The scores of the aggregated datasets, under the methods of a loaded
    method collection; with ``models``, a life cycle model of each, and with
    ``unit_scores``, the scores of the flows each unit process writes itself,
    for its reference amount as written."""

    collection: str
    models: LifeCycleModels | None = None
    unit_scores: bool = False


@dataclass(frozen=True)
class Aggregates:
    """Processes an ILCD export writes a second time as aggregated datasets,
    each holding its whole chain's emissions and resources for one unit of its
    product. ``processes`` are process ids, as :meth:`Client.get_activity`
    takes them. Without ``scores`` the datasets state no score."""

    processes: Sequence[str]
    scores: AggregateScores | None = None

    def __post_init__(self) -> None:
        object.__setattr__(self, "processes", _non_empty(self.processes, "Aggregates.processes"))

    def to_wire(self) -> dict:
        wire: dict = {"processes": list(self.processes)}
        if self.scores is not None:
            wire["collection"] = self.scores.collection
            if self.scores.models is not None:
                wire["models"] = self.scores.models.to_wire()
            if self.scores.unit_scores:
                wire["unitScores"] = True
        return wire


class EFVersion(_StrEnum):
    """A version of the Environmental Footprint a dataset declares."""

    EF_2_0 = "2.0"
    EF_3_0 = "3.0"
    EF_3_1 = "3.1"
    EF_4_0 = "4.0"


EFVersionLike = Union[EFVersion, Literal["2.0", "3.0", "3.1", "4.0"]]


class EFRules(_StrEnum):
    """The rules a primary dataset of the Environmental Footprint follows."""

    PEF_METHOD = "pef-method"
    OEF_METHOD = "oef-method"
    PEFCR_REQUIREMENTS = "pefcr-requirements"
    OEFSR_REQUIREMENTS = "oefsr-requirements"


EFRulesLike = Union[EFRules, Literal["pef-method", "oef-method", "pefcr-requirements", "oefsr-requirements"]]


class ReviewIndependence(_StrEnum):
    """How independent of the dataset its review is."""

    ACCREDITED_THIRD_PARTY = "accredited-third-party"
    INDEPENDENT_EXTERNAL = "independent-external"
    INDEPENDENT_PANEL = "independent-panel"


ReviewIndependenceLike = Union[ReviewIndependence, Literal["accredited-third-party", "independent-external", "independent-panel"]]


class RatingLevel(_StrEnum):
    """The level a review gives one aspect of a dataset's quality."""

    VERY_GOOD = "very-good"
    GOOD = "good"
    FAIR = "fair"


RatingLevelLike = Union[RatingLevel, Literal["very-good", "good", "fair"]]


@dataclass(frozen=True)
class DatasetContact:
    """A person or organisation the declarations name: the owner, a reviewer."""

    name: str
    email: str | None = None

    def to_wire(self) -> dict:
        return _drop_none({"name": self.name, "email": self.email})


@dataclass(frozen=True)
class ReviewRating:
    """One aspect of a dataset's quality: a level, and a score from 1 (best) to 5."""

    level: RatingLevelLike
    score: float

    def __post_init__(self) -> None:
        object.__setattr__(self, "level", _member(RatingLevel, self.level, "ReviewRating.level"))

    def to_wire(self) -> dict:
        return {"level": str(self.level), "score": self.score}


@dataclass(frozen=True)
class ReviewQuality:
    """The five aspects of quality a review of a primary dataset rates."""

    technological: ReviewRating
    time: ReviewRating
    geographical: ReviewRating
    precision: ReviewRating
    overall: ReviewRating

    def to_wire(self) -> dict:
        return {f.name: getattr(self, f.name).to_wire() for f in dataclasses.fields(self)}


@dataclass(frozen=True)
class ReviewReport:
    """The complete report of a review, and where to read it."""

    title: str
    link: str | None = None

    def to_wire(self) -> dict:
        return _drop_none({"title": self.title, "link": self.link})


@dataclass(frozen=True)
class DatasetReview:
    """The review of a primary dataset."""

    independence: ReviewIndependenceLike
    reviewers: Sequence[DatasetContact]
    report: ReviewReport
    quality: ReviewQuality | None = None
    """The five ratings of the review, required before the Environmental
    Footprint 4.0 and refused under it, which rates each process on its own
    (its ``quality_rating``, wire revision 153)."""

    def __post_init__(self) -> None:
        object.__setattr__(self, "independence", _member(ReviewIndependence, self.independence, "DatasetReview.independence"))
        object.__setattr__(self, "reviewers", _non_empty(self.reviewers, "DatasetReview.reviewers"))

    def to_wire(self) -> dict:
        return {
            "independence": str(self.independence),
            "reviewers": [r.to_wire() for r in self.reviewers],
            "report": self.report.to_wire(),
            **({} if self.quality is None else {"quality": self.quality.to_wire()}),
        }


@dataclass(frozen=True)
class SupportingProfile:
    """A dataset that supports a study of the Environmental Footprint without
    being its primary data: no review asked."""

    ef: EFVersionLike

    def __post_init__(self) -> None:
        object.__setattr__(self, "ef", _member(EFVersion, self.ef, "SupportingProfile.ef"))

    def to_wire(self) -> dict:
        return {"supporting": {"ef": str(self.ef)}}


@dataclass(frozen=True)
class PrimaryProfile:
    """A primary dataset of the Environmental Footprint, reviewed under its rules."""

    ef: EFVersionLike
    rules: EFRulesLike
    review: DatasetReview

    def __post_init__(self) -> None:
        object.__setattr__(self, "ef", _member(EFVersion, self.ef, "PrimaryProfile.ef"))
        object.__setattr__(self, "rules", _member(EFRules, self.rules, "PrimaryProfile.rules"))

    def to_wire(self) -> dict:
        return {"primary": {"ef": str(self.ef), "rules": str(self.rules), "review": self.review.to_wire()}}


@dataclass(frozen=True)
class ComplianceDeclarations:
    """What an ILCD export writes on every process and aggregated dataset: its
    owner and the profile of the Environmental Footprint it meets, with the
    contacts and sources these cite. The engine checks the values (a reviewer
    named once, a link that is http or https, a score from 1 to 5) and says
    which one it refuses."""

    owner: DatasetContact
    profile: SupportingProfile | PrimaryProfile

    def to_wire(self) -> dict:
        return {"owner": self.owner.to_wire(), "profile": self.profile.to_wire()}
