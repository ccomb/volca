"""Compatibility policy: the single source of truth, both ways round.

Two promises live here. Towards the engine, pyvolca speaks a range of revisions
of the JSON wire format; the engine advertises its own revision as
``wireVersion`` on ``/api/v1/version``, and this module owns the comparison: the
oldest wire this client accepts, the newest it understands, the engine hint
shown when the check fails, and the check itself.

Towards the code that imports pyvolca, a published name is not free to move. A
name that changes under a working script costs its author an afternoon of edits
with nothing to point at, so a rename ships the new name and keeps the old one
working as an alias that says what replaced it. :func:`warn_renamed` writes that
sentence, and :data:`RENAMED_REMOVED_IN` says when the old name goes away.
Release 0.15 is the one exception: it renames four attributes without an alias
(``quantity`` on a supply chain entry and on an aggregate group,
``cumulative_quantity`` on a path step, ``filtered_total`` on an aggregate),
because an alias would hand a script written for the old numbers the new ones
under the old name, and it would run without complaint.

It is deliberately import-cheap (only the stdlib at runtime) so the release
preflight can read :data:`MIN_ENGINE_HINT` without pulling in ``requests`` or
the client, and so importing it can never cycle back through the client.
"""

from __future__ import annotations

import os
import warnings
from typing import TYPE_CHECKING

if TYPE_CHECKING:
    from .types import ServerVersion

REQUIRED_WIRE = 113
"""The oldest JSON wire-format revision this pyvolca accepts. Revision 113
renamed the fields whose numbers changed basis and this client reads only the
new names, so an older engine is refused as a whole when the client first talks
to it. The per-capability gates of ``Client._require_wire`` that name a lower
revision only matter to a client that opted out of that check with
``VOLCA_SKIP_COMPAT_CHECK``; they stay for that case."""

KNOWN_WIRE = 174
"""The newest wire revision this pyvolca understands (revision 174
says which databases variants were made from and under which licence, which
``DatabaseInfo.copied_from`` and ``DatabaseInfo.sharing_refusal`` read; revision 173
puts several processes of a database side by side, which
``compare_variants()`` asks for;
revision 172 lets
``propose_recipes()`` start from a process read from the files of its own
database;
revision 170 added the
trial of a change of a process model, which ``try_recipes()`` asks for, the
processes taken over by a model or kept out of it, which ``take_over`` and
``keep`` name, a file of a model given as what it says in place of its text,
every line of files that are not written, which ``get_recipe_sheet()`` reads,
the files of a model that makes processes already written, which
``propose_recipes()`` answers,
and the lines of the recipe a process is computed from, which
``get_recipe_lines()`` reads;
revision 169 added the
claim of a supplier that was found and recorded, which ``ClaimKind.RECORDED``
names, the ``recorded_in_several`` and ``supplier_lost`` reasons of a gap
report, the ``lostSuppliers`` count of ``get_setup()``, and what ``relink()``
says of the suppliers a process model recorded, and which recipe computes a
process, which ``ActivityDetail.made_by`` reads, and the model itself, which
``get_recipes()`` and ``write_recipes()`` read and write;
revision 168 says of a
process whether it was written in Volca or read from a file, which
``ActivityDetail.written_here`` reads;
revision 167 let
a process state every product it makes, which ``ActivityInput.products`` sends,
and be given others, which ``set_products()`` asks; it reads a process of
several products whole by the bare identifier of its activity, names it on the
process of each of its products, which ``ActivityDetail.whole_process`` reads,
and says in a list which process takes a waste in, or gives out minus the waste
it takes, which ``Activity.treats_waste`` reads;
revision 166 let a
database be created with its first processes, and lists the places the engine
knows, neither of which this client asks for;
revision 165 added
``flowUnit`` to the rows of ``search_method_flows()``, the exact name first, and
let ``create_database()`` take an empty ``depends``;
revision 164 added the
factors of flows no line holds yet, which this client does not ask for;
revision 163 added
``set_comments`` to ``edit_exchanges()``, the comment of a line already in a
process; revision 162 added
the ``memory`` of ``get_stats()``; revision 161 let
``package_database()`` leave out the names it is given; revision 160 gave every
uploaded database a package that carries its files, and added
``DatabaseInfo.package_its_files``; revision 159 added
the ``scoring_errors`` of a reduced model; revision 158 added
the ``scoring_errors`` of an activity's score; revision 157 let
``upload_method_collection()`` leave out ``flows_from`` with several databases;
revision 156 let
``upload_method_collection()`` take an openLCA package of several method
collections; revision 155 removed the
``X-Volca-Export-Warnings`` header of the exports, the ``package`` an export was
asked by name and three keys of a share divided by line, none of which this
client asks or reads from an engine that has their replacements; revision 154 let
``package_database(include_original=True)`` carry the files of the original a
package replays on, and added ``DatabaseInfo.package_original``; revision 153 added
the data quality rating of a process, ``ActivityDetail.quality_rating``, set
by ``quality_rating=`` and ``set_quality_rating=``, and a review that states
no quality under the Environmental Footprint 4.0; revision 152 let
``upload_database()`` take a package of :meth:`package_database`, and added
``DatabaseInfo.arrival``; revision 151 added the
``score-difference`` route, why two processes' scores differ, which
``explain_score_difference()`` asks; revision 150 gave a
probable miss the names its method writes the substance under, which
``ProbableMiss.written_as`` reads; revision 149 added
``package_database()``, the package another Volca makes a database again from,
and ``DatabaseInfo.package_refusal``; revision 148 named in
``modification`` the original whose data a database modifies; revision 147 let
``edit_flows()`` file a flow at a subcompartment; revision 146 added the
``resourcesWithoutSubcompartment`` check of the quality report, which this client hands
over as it reads it; revision 145 gave a flow
its CAS number, which ``edit_flows()`` sets and ``Flow.cas`` and the lines of
a process read; revision 144 added the
``"SameActivityId"`` rung of a database comparison and the ``"SameSupplier"``
match of a line, for a process renamed with its product; revision 143 let a
process written or edited state its documentation, classifications, dates and
edition, which ``ActivityInput``, ``edit_exchanges()`` and ``ActivityEdit``
send, and gave a process read its ``edition``; revision 142 listed
apart in an inventory the elementary lines that state a place of their own,
under that place, which ``InventoryFlow.location`` reads; revision 141 ran
Monte Carlo iterations over the distributions of exchanges, which
``run_monte_carlo()`` asks; revision 140 let a
line added or created state a ``spread``, and an amount set keep, replace or
remove the distribution of its lines, which ``TechInput``, ``BioExchange``,
``WasteOutput`` and ``SetAmount`` send; revision 139 gave an
exchange the ``spread`` its source states, how its amount may vary, which
``TechnosphereExchange``, ``BiosphereExchange`` and ``WasteExchange`` read;
revision 138 let an
ILCD database export write aggregated datasets with flows named after a
target, which ``aggregates`` with ``flows_like`` of ``export_database()`` asks; revision 137 let an
ILCD database export declare an owner and a profile of the Environmental
Footprint on every process, which ``declarations`` of ``export_database()`` asks; revision 136 let an
ILCD database export write processes a second time as aggregated datasets,
with a life cycle model of each, which ``aggregates`` of
``export_database()`` asks; revision 135 made a
database export its file with its metadata by default, which
``export_database()`` asks, the file alone through ``metadata=False``, and
wrote an export for a software, which its ``software`` asks;
revision 134 sent the
notes of an export with their levels in the ``X-Volca-Export-Report`` header,
which ``export_database()`` and ``export_method_collection()`` surface as
``ExportNoteWarning``; revision 133 let a
database export name several targets for its elementary flows, asked in order,
which a list given to ``flows_like`` asks; revision 132 listed the
software the configuration names on the ``software`` route, which
``list_software()`` reads; revision 131 let a
database export write its elementary flows under the names of a list of flows,
a database or a method collection, and listed the configured lists on the
``flow-lists`` route, which ``flows_like`` of ``export_database()`` and
``list_flow_lists()`` ask; revision 130 created an
empty method collection and imported an impact category into it from the text
of a method CSV, which ``create_method_collection()`` and
``import_method_category()`` ask; revision 129 created an
empty database of one's own, read from its journal, which
``create_database()`` asks; revision 128 split a
score between groups by substance on the engine's ``group-substances`` route,
which this client does not call yet; revision 127 let an
activity's impacts list fewer top contributing flows per category, which
``top_flows`` of ``get_impacts_batch`` asks; revision 126 gathered
the flows of one substance and one medium in the rows of
``ContributingFlows.top_substances``, which ``by_substance`` of
``get_contributing_flows`` asks; revision 125 cut a list
of contributions where its rows cover a percentage of the sum of absolute
contributions, which ``cover_percent`` of ``get_contributing_flows`` and
``get_contributing_activities`` asks, and gave each row its share of that sum;
revision 124 refused a
calculation whose chain reaches inputs only a database not loaded would supply,
which every method raises as :class:`~volca.client.ChainRefused`, and listed
such processes of a batch in ``BatchScores.refused``; revision 123 gave an
exchange's ``share`` a second shape, ``{"byLine": true}``, for a product its
source divides line by line, which no method of this client reads; revision 122 let a group
keep the emissions of a substance and added the flows of a group, which
``Group.flow``, ``group_flows`` and ``group_candidates(candidate_flow=...)``
read; revision 121 let a flow
search find by formula, registry synonym and CAS, which ``search_flows`` reads
unchanged, and answered the processes that emit an emission as its producers,
which ``get_flow_activities(role="producer")`` reads; revision 120 added the
groups made ready for a classification system and the groups a process could
start, which ``group_sets`` and ``group_candidates`` read; revision 119 split a
score between groups of processes, which ``group_contributions`` and
``group_members`` read, and added the starts-with classification mode, ``MatchMode.STARTS_WITH``;
revision 118 let the
engine's consumers route take parameter values and swaps, which no method of
this client reads yet; revision 117 let the
engine's path-to route take parameter values and swaps, and drew a chain's links
under a swap as the swap leaves them; revision 116 added the
consumers of one upstream process inside a root's upstream, which no method of
this client reads yet; revision 115 let
``get_path_to`` reach a supplier in a dependency database; revision 114 added the
exclusions of a search, the ``not-contains`` and ``not-exact`` classification
modes and the required ``spare`` and the dry run of a delete, which
``delete_activities`` sends and refuses to send to an older engine; revision 113 counted the
supply chain, the path to a supplier and every scope of an aggregate for one
unit of the reference product, as impacts and inventories already were, renamed
the fields holding them ``quantity_per_unit``, ``cumulative_quantity_per_unit``
and ``filtered_total_per_unit``, and replaced the text a score's
``functional_unit`` was by a :class:`~volca.types.FunctionalUnit` that every
computed response carries; revision 112 added the
``unsolvable`` processes of a batch, each with why, where the whole batch was
refused; revision 111 added
``via`` and ``source`` to a database's history and ``source`` to every write
that takes a ``note``; revision 110 removed
``characterized_share`` from the scoring tools and ``reads`` from a usage line,
neither of which this client reads; revision 109 added
``supply_missing_product()``, a missing product given a supplier wherever the
database asks for it; revision 108 added
``set_suppliers`` to ``edit_exchanges()``, an input moved to another supplier
keeping the rest of its line; revision 107 added
``edit_activities()``, several activities edited as one change; revision 106 added the
``pattern`` match strategy of a flow a wildcard line took; revision 105 added the
``weighs`` of a scoring set and the ``reading_notice`` of a batch scored
under one that weighs; revision 104 added the
public name ``by`` of the account that made each change of a database's or a
collection's history; revision 103 added
``available_method_collections()`` and ``install_method_collection()``, the
method collections an engine offers to download and the call that installs
and loads one; revision 102 added the
``basis`` of a score to its contributing flows and activities and to the
baseline of a sensitivity sweep; revision 101 added the
``flows_from`` of ``upload_method_collection()``, the EcoSpold 2 database whose
master data gives a workbook of factors its units and CAS numbers; revision 100 added the
``database`` each line of a database's history was made on, its own or the
parent a child is divided from; revision 99 added the
``basis`` of a score, what it rests on: the engine, the databases read and
how each differs from its release, the method collection, and what the
request substituted and set; revision 98 added the
``parameters`` of ``system_model()``, each method parameter a model sets with
the processes of the parent it moves; revision 97 added the
``probable_misses`` of a score, the flows it read no factor for although its
method writes their substance elsewhere in their medium; revision 96 added the
delivery-sheet row of one process of a child, read by the web interface and not
by this client; revision 95 added the
``usage`` of a licence and of the terms to accept, the counting of computations
the terms ask for their publisher; revision 94 added
``set_description()``, which describes an uploaded database or clears its
description; revision 93 added the rows of a reference table, read by the web
interface and not by this client; revision 92 added
``set_display_name()``, which renames an uploaded database; revision 91 added the
``substitutions`` of ``system_model()``, each coproduct a model credits against
a process of the parent rather than divides; revision 90 added
``DatabaseInfo.added``, the moment the engine made a database; revision 89 added the
``set_wet_masses`` of ``edit_exchanges()``, which states the wet mass of a
product output, its density when it is in litres or cubic metres; revision 88
added the ``"SameCutNames"`` rung of a database comparison; revision 87 added
the ``set_dry_masses`` of ``edit_exchanges()``, which states the dry mass of a
product output; revision 86 added the ``unchanged`` pairs of a database
comparison and ``DatabaseComparison.pairs()``; revision 85 made
``derive_database()`` make a parent or a child divided by a system model, and
added ``system_model()``; revision 84 added
the ``set_prices`` of ``edit_exchanges()``, which prices a product output;
revision 83 added
the ``"none"`` allocation key ``derive_database()`` accepts, which keeps a
block of several products whole; revision 82 added
the ``price`` among the ``properties`` of a technosphere exchange, and the
``"price"`` allocation key ``derive_database()`` accepts; revision 81 added
the download of a unit table, which ``download_units()`` and
``unit_table()`` read; revision 80 added
the reference amount and unit of each batch score, which
``ScoredActivity.product_amount`` and ``product_unit`` read, and of each
catalogue entry; revision 79 added
the reason a write gives in ``note=``, the history ``database_history()``
reads, and ``DatabaseInfo.modification``; revision 78 added
the terms of use a database asks its readers to accept, which
``terms_to_accept()`` lists and ``accept_terms()`` accepts; revision 77 added
the scenarios a database ships, which ``Scenario.shipped`` marks; revision 76 added
the ``selector`` of each exchange, and the selectors naming an input or a
waste output by its flow and location; revision 75 added
the scenarios of a database, which ``scenarios()``, ``save_scenario()``
and ``drop_scenario()`` list, save and drop; revision 74 added
the database's own parameters, which ``database_parameters()`` reads and
``edit_database_parameters()`` edits; revision 73 added
the formulas and parameters ``edit_exchanges()`` sets and removes; revision 72 added
the formula language, which ``formula_language()`` reads, and the formula
check, which ``check_formula()`` asks for; revision 71 added
the ``NAME_ALONE`` supplier claim; revision 70 added
what each line of an activity adds to its scores, which
``get_impacts_batch(exchange_contributions=True)`` asks for, and the
``position`` of each exchange; revision 69 added
the reduced-model route, which ``reduced_model()`` reads; revision 68 added
the ``parameter_sets`` of a batch score and the ``parameter_set`` of each
row; revision 67 added
the ``flow`` and ``limit`` of an inventory request and the
``matched_flows`` it counts; revision 66 added
the ``parameters`` a scoring, inventory or supply chain request sets the
database at; revision 65 added
the ``parameters`` and ``database_parameters`` of an activity, with the
uncertainty of an input parameter; revision 64 added the ``formula`` an
exchange carries; revision 63 added the ``waterBalance`` check of the quality
report, which this client hands over as it reads it; revision 62 added
the relink mapping a mapping page writes, read as it is: rows keyed by the
supplier process an input names, suppliers pinned by identity, a conversion
between units of different measures, and the ``alias_conflict`` and
``alias_declined`` reasons of a gap report; revision 61 added
the ``openlca`` export format, a database written as an openLCA package;
revision 60 added
``apply_changes``, which makes an activity say each change a comparison
wrote that it does not say yet; revision 59 added
the ``openlca-package`` database format, a format name pyvolca passes
through as it reads it; revision 58 added
the ``cutoff_inputs`` of a result, the unsupplied inputs its calculation
counted as zero; revision 57 added
``changes_present``, whether an activity already holds each change a
comparison wrote, and the description and supplier changes a comparison
reports; revision 56 added
the ``name``, ``location`` and ``description`` ``edit_exchanges`` restates;
revision 55 added
``get_flow_factors``, every factor the loaded collections give one flow, and
the ``method_id`` of an ``explain_cf`` answer; revision 54 added
the ``heldAs`` of a ``usage`` line; revision 53 added
the usage log, read with ``usage`` and forgotten with ``forget_usage``;
revision 52 added
``default_method_collection``, the collection offered first; revision 51 added
a failed load, copy or upload answered with an HTTP error, which this client
raises on either way; revision 50 added
uploading a package as one, the ``requiredReleases`` of a setup and
``accept_substitution``; revision 49 added
the ``package`` of ``export_database``; revision 48 added
the ``release`` of a database, which ``set_release`` declares, and the
``systemModels`` of its setup; revision 47 added
the edges a supply chain draws between databases, and its
``withheld_inputs``; revision 46 added
the ``withheld_databases`` a dependency's licence groups its part in;
revision 45 added
reading a collection's scoring sets as rows and changing them, and the
``scoring_rows`` of an activity's score; revision 44 added
what a database's licence withholds from an activity and a score;
revision 43 added
adding, renaming, changing the unit of and removing a copy's categories;
revision 42 added
copying a method collection, changing the factors of a copy, undoing a change
and reading its history, and the flows a collection characterizes; revision 41 added
the ``licence`` of a database's setup and of its entry in the list, which ``set_licence`` changes, and ``licences``; revision 40 added
the ``files`` a literature entry ships, read by ``document_file``; revision 39 added
``process`` on the activity search, the rows of the processes named, in the
order named; revision 38 added the
``catalogue`` of a database, every process page by page with a fingerprint of
the list; revision 37 added the
single score of a SimaPro method's normalization-weighting set in
``scoring_results``, and the ``units`` of a scoring set's variables; revision 36 added the
``documentation`` of a database's setup, the export its file is and the
system descriptions and literature references it holds; revision 35 added the
``dates`` an activity carries and the ``dates`` entry an activity comparison
reports when two datasets state different ones; revision 34 added the
``reading`` of each method factor, its medium and where its location was read;
revision 33 added
``profile_method_collection``, what each impact category of a loaded method
collection holds; revision 32 added the
``category`` a method collection comparison can be narrowed to; revision 31 added
``compare_method_collections``, the comparison of two loaded method
collections, factor by factor; revision 30 added the
``max_batch_activities`` and ``max_top_flows`` the hosting route reports;
revision 29 added the
``collection`` query parameter the method routes take, and the 409 they answer
for a method UUID several loaded collections carry; revision 28 added the
contributing flows and activities of a single score, under
``score/{set}/{score}``, answered in the shapes an indicator's are; revision 27 added the
``regional`` match kind a contributing flow can carry, naming a factor the
method states per location, where the field used to be absent and its absence
meant no factor reached the flow at all; revision 26 added the
``supplier_activity`` a gap entry and a missing supplier carry, the activity
their inputs named, and the ``locations`` a missing supplier carries, the
locations those inputs stated; revision 25 added
``compare_activities`` and ``compare_databases``, the comparison of two
activities and of two loaded databases; revision 24 added the
``reasons`` a supplier-gap entry carries, every reason its product was refused
a supplier under, where ``reason`` and ``detail`` name only the first of them,
and made the setup report's missing-supplier list name a product once per
reason; revision 23 added the
``supplier_claim`` an exchange carries, how its source designated its supplier
before linking answered, and the supplier ambiguities a database setup report
carries; revision 22 added the ``native_id`` an activity carries, the
identifier its source file gave the dataset block it was read from; revision 21
added the ``block`` an activity summary carries and the ``block_products``
beside it; revision 20 added the ``derive_database`` route and the
``allocation`` and ``source`` a database status carries; revision 19 lets a flow
search name several kinds at once, comma-separated, so the biosphere-and-waste
bucket the search counts report is listable in one call; revision 18 added
``properties`` on a technosphere exchange, the dry and wet mass its source
states of that line; revision 17 added
``count_search_matches``, how many processes, products and flows one query
matches; revision 16 added ``producer_count`` on a flow search result, the
number of activities that make it, and the ``role`` parameter asking a
flow's activities for one side of it only; revision 15 added
``mass_allocation_percent`` on a product of a multi-output block, the share it would
carry if the allocation key were its mass; revision 14 added the
``AvoidedProduct`` exchange role, the ``unallocated`` quality check and the
``share`` and ``classification`` fields of a technosphere exchange; revision
13 added the compartment an unmapped factor of the mapping report carries;
revision 12 added the node type a tree export reports where a link names a
row no loaded database holds; revision 11 added the
data bundle's version on the version route; revision 10 added the role
a waste line reports; revision 9 added the kind
a flow search reports and filters on; revision 8 added the two
quality reports as downloadable CSV; revision 7 added editing an activity's
exchanges; revision 6 added explain_cf and the match_kind field on flow
contributions; revision 5 added writing activities; revision 4 added the
quality-report routes). An engine advertising more is newer than this client
and may answer shapes it cannot decode."""

RENAMED_REMOVED_IN = "1.0"
"""The release that drops the names :func:`warn_renamed` warns about. A retired
name lives at least until then, and never disappears in the release that
introduces its replacement."""


def warn_renamed(old: str, new: str) -> None:
    """Warn that ``old`` is now ``new``, and say when ``old`` stops working.

    ``stacklevel=3`` reports the caller's own line rather than a line inside
    pyvolca, which is what makes the warning visible from a script at all: the
    interpreter shows a :class:`DeprecationWarning` only when it is raised from
    ``__main__``.
    """
    warnings.warn(
        f"{old}() is now {new}(), which takes the same arguments. "
        f"{old}() keeps working until pyvolca {RENAMED_REMOVED_IN} removes it.",
        DeprecationWarning,
        stacklevel=3,
    )


MIN_ENGINE_HINT = "0.19.0"
"""First engine release that advertises :data:`REQUIRED_WIRE`. Used only for the
error message and the release preflight; it is not, by itself, a runtime gate
(the engine's ``wireVersion`` is)."""


def check(sv: ServerVersion) -> None:
    """Raise :class:`VolcaError` if the engine's wire is too old; warn if newer.

    The opt-out is read here, not in the caller, so every entry point,
    the client's first operation and :meth:`volca.server.Server.start` alike,
    honours it. It is deliberately noisy: silencing the check is a foot-gun.
    """
    if os.environ.get("VOLCA_SKIP_COMPAT_CHECK"):
        warnings.warn(
            "VOLCA_SKIP_COMPAT_CHECK set, skipping the engine "
            "wire-compatibility check."
        )
        return

    w = sv.wire_version
    if w is None or w < REQUIRED_WIRE:
        from .client import VolcaError  # deferred: keep this module client-free

        spoken = "pre-1" if w is None else str(w)
        raise VolcaError(
            f"This engine (v{sv.version}) speaks an older wire than pyvolca "
            f"needs (wire {spoken} < {REQUIRED_WIRE}). Upgrade the engine to "
            f">= v{MIN_ENGINE_HINT}, or `pip install 'pyvolca<0.15'`."
        )
    if w > KNOWN_WIRE:
        warnings.warn(
            f"Engine v{sv.version} speaks wire {w}; this pyvolca knows up to "
            f"wire {KNOWN_WIRE}. Some responses may not decode; upgrade "
            "pyvolca."
        )
