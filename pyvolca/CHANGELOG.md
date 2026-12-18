# Changelog

All notable changes to **pyvolca** are documented here. Versions follow
[semver](https://semver.org/); breaking changes bump the minor while we're
in 0.x.

The next-release section is **drafted by [git-cliff](https://git-cliff.org/)**
from commits that touched `pyvolca/` since the last `pyvolca-v*` tag, then
hand-edited for narrative and breaking-change callouts (`cliff.toml` only
groups commits by Conventional Commits prefix, and it doesn't know which renames
are user-visible breaks). Workflow:

```bash
cd pyvolca
git cliff --unreleased                        # preview against current HEAD
git cliff --unreleased --tag pyvolca-v0.X.Y   # render as a released section
```

Then paste the rendered block at the top of this file and tighten wording.

## [0.17.0] - 2026-12-18

This release speaks wire revisions 113 to 155 and still needs engine 0.19.0.
Each capability below checks the revision it needs and names the engine release
that brings it when it is missing: 0.20.0 for exports under other flow names,
0.21.0 for the rest.

### Changed

- The client's exception is named `VolcaError`. A script that imports or
  catches `VoLCAError`, its name until now, still runs.
- `get_inventory()` gives one row per place for a flow whose lines state
  places of their own, and `InventoryFlow.location` names it: a process that
  lists its ammonia country by country gives one row per country, so a script
  that kept one row per flow has to sum them (wire revision 142).
- `export_database()` and `export_to_file()` with `metadata=False` give the
  file alone of a database written from an empty one. Only a database whose
  data modify an original's keeps its metadata, which
  `DatabaseInfo.keeps_its_changes_report` says (wire revision 148).

### Added

- `explain_score_difference()` says why two processes score differently in one
  impact category: the gap is split onto the lines they pair, each into what
  its amount changed and what its supplier changed (wire revision 151).
- `run_monte_carlo()` draws the exchanges that state a distribution and gives
  each process the mean, the median, the deviation and the 2.5 and 97.5
  percentiles of its scores, and how many of its exchanges were drawn (wire
  revision 141).
- An exchange read carries the distribution its source states, `spread` (wire
  revision 139). A line created or added takes one, and `SetAmount` keeps,
  replaces or removes it (wire revision 140).
- `edit_flows()` gives a flow its CAS number (wire revision 145) or files a
  resource at a subcompartment (wire revision 147). Exchanges read carry the
  `cas` of their flow.
- A process created or edited states its documentation, classifications, dates
  and edition (wire revision 143), and the data quality rating an expert gives
  it (wire revision 153). `ActivityDetail` reads `documentation`, `edition` and
  `quality_rating`.
- `package_database()` returns the package another Volca makes a database again
  from, with its history (wire revision 149), and with `include_original=True`
  the files it was made from (wire revision 154). `upload_database()` takes such
  a package, and `DatabaseInfo.arrival` says what stands here for each database
  it was written on (wire revision 152).
- `export_database()` and `export_to_file()` take `flows_like`, which writes
  the flows under the names of a list, a database or a method collection (wire
  revisions 131 and 133), and `software`, the software the file is for (wire
  revision 135). `list_flow_lists()` and `list_software()` list what the engine
  knows.
- An ILCD export takes `aggregates`, which writes chosen processes a second
  time as aggregated datasets (wire revisions 136 and 138), and `declarations`,
  the owner and the Environmental Footprint profile written on each dataset
  (wire revision 137).
- `ProbableMiss.written_as` gives the names a method writes a substance under
  when the flow has another one (wire revision 150).

## [0.16.0] - 2026-12-04

This release speaks wire revisions 113 to 135 and, like 0.15.0, needs engine
0.19.0. Each capability below checks the revision it needs and names engine
0.20.0 when it is missing.

### Changed

- `export_database()` and `export_to_file()` return a zip holding the file and
  its metadata: the file at the zip's root, `ro-crate-metadata.json` with its
  licence and the databases it was built on, `EXPORT-REPORT.json` with every
  note of the export, and `ro-crate-preview.html`. A script that wrote the
  bytes under the file's own name now writes a zip there: `metadata=False`
  returns the file alone. A modified database keeps its metadata, which carry
  its changes report, so `export_to_file(..., metadata=False)` on one raises
  `VolcaError` rather than write a zip under the file's name. An engine before
  wire revision 135 is asked for `ro-crate` by name, and its package keeps the
  file under `payload/`.
- Each note of an export comes as an `ExportNoteWarning` with its `level`
  (`"refused"`, `"unlinked"` or `"changed"`), its sentence, the items it names
  and their count, so a script can filter them with `warnings` (wire revision
  134; an older engine's notes still come line by line).
- A score whose chain reaches an input only a database not loaded would supply
  raises `ChainRefused`, a `VolcaError`, where the engine counted that input at
  zero. `score_activities()` lists such processes in `BatchScores.refused`,
  each a `RefusedActivity`, and scores the others (wire revision 124).
- `Server(binary=...)` given a path with a directory part runs that file and no
  other: a missing one makes `start()` raise `FileNotFoundError`, where it went
  on to start an engine of another build found in the shared install or on
  `PATH`. A bare name is looked up as before.
- `ActivityDetail.is_allocated` still says a block is allocated when its
  source divides it line by line, though its products carry no
  `allocation_percent` (wire revision 123).

### Added

- Groups split a score between parts of the supply chain:
  `group_contributions()` gives each score of a collection split between
  `Group`s plus the rest, `group_members()` and `group_flows()` the processes
  and the flows of one group, `group_candidates()` the groups a process or a
  flow could start, with their part, and `group_sets()` the sets made ready for
  a classification system the database carries. A group keeps processes by
  name, product or classification, or emissions and resources by substance
  (`FlowCriteria`, read as `SubstanceMatch` says); `Attribution` says whether
  its part is the chain below it or its own emissions (wire revisions 120 to
  122).
- A classification filter takes `MatchMode.STARTS_WITH`, so a code takes the
  codes under it: `"49"` takes `"4923:Freight transport by road"`, not
  `"1049: …"`.
- `get_contributing_flows()` and `get_contributing_activities()` take
  `cover_percent`, which cuts the rows where they cover that share of the
  category's absolute total (wire revision 125); `get_contributing_flows()`
  takes `by_substance=True`, which gathers the flows of one name and one medium
  in the rows of `top_substances`, each a `SubstanceContribution` (wire
  revision 126).
- `get_impacts_batch()` takes `top_flows`, how many top contributing flows each
  result lists, 0 for none (wire revision 127).
- `create_database(new_name, depends)` creates an empty database of one's own
  to write processes into (wire revision 129).
- `create_method_collection()` creates an empty method collection, and
  `import_method_category()` adds an impact category to it from a CSV table
  (wire revision 130).

### Deprecated

- `package="ro-crate"` on `export_database()` and `export_to_file()` asks for
  the default by name and warns with a `DeprecationWarning`; it goes in
  pyvolca 1.0.

## [0.15.0] - 2026-11-20

This release speaks wire revisions 113 to 118, and needs engine 0.19.0. An
older engine is refused when the client first talks to it. Use pyvolca 0.14.3
with an older engine.

### Changed

- The supply chain, the path to a supplier and every scope of an aggregate
  count for one unit of the product asked, as impacts and inventory already
  did. For a process whose declared amount is not 1 the numbers change: a
  process written for 10 kg of cheese used to answer for those 10 kg, except
  in the `biosphere` scope of an aggregate, which already counted for one
  unit. The `direct` scope divides as the others do, by what the process
  makes net of what it consumes of its own product: a process making 1 kg
  and eating 0.1 kg of it is counted for one of the 0.9 kg it delivers.
- Two helpers keep their names and return numbers on this new basis: the
  `left`, `right` and `delta` of each `ActivityDiffRow` from the deprecated
  `volca.compare_activities()`, and the electricity and heat of
  `agribalyse.get_direct_energy()`.
- The attributes holding these numbers are renamed:
  `SupplyChainEntry.quantity` and `AggregateGroup.quantity` become
  `quantity_per_unit`, `PathStep.cumulative_quantity` becomes
  `cumulative_quantity_per_unit`, and `AggregateResult.filtered_total`
  becomes `filtered_total_per_unit`. The old names are not kept as aliases,
  against the usual rule for a rename: an alias would give a script written
  for the old numbers the new ones under the old name, and it would run
  without complaint. It now stops on the missing attribute.
- Every computed result carries `functional_unit`, a `FunctionalUnit` with the
  `amount`, `unit` and `product` it counts for. It replaces the text that
  `LCIAResult.functional_unit` was, and sits on each result of a batch, on
  `SupplyChain`, `PathResult`, `AggregateResult`, `InventoryResult`,
  `ContributingFlows`, `ContributingActivities`, `SensitivityResult` and
  `ReducedModel`. A response that states another amount is refused with a
  `ValueError` rather than read as if it were for one unit.
- `agribalyse.decompose()` sets every amount against one unit of the process.
  Its coproducts, which it read from the activity as the dataset writes them,
  now come from the engine's `direct` aggregate, so they stay on the basis of
  the energies and masses the engine counts, which are now for one unit.
- `delete_activities()` needs `spare=True` or `spare=False`, and an engine
  speaking wire revision 114. With `spare=True` it keeps the selected
  processes the remaining ones still use. A script that called it without
  `spare` now stops on the missing argument rather than have the engine pick.

### Added

- `delete_activities()` takes `exclude_name` and `exclude_location`, which
  leave out what a name or a place finds, and `dry_run=True`, which answers
  what the delete would do and changes nothing.
- `aggregate()` takes `filter_exchange_type` (`"technosphere"`, `"biosphere"`
  or `"waste"`) to keep one kind of exchange in the `direct` scope, which the
  engine already offered.
- `get_path_to()` reaches a supplier of a dependency database, which engine
  0.19.0 finds where 0.18.0 answered that no upstream process matched.

## [0.14.3] - 2026-11-14

This release speaks wire revisions 2 to 112. Nothing pyvolca offers is removed
or changed in meaning, so a script written for 0.14.2 runs unchanged. Each
capability below checks the revision it needs and names engine 0.18.0 when it
is missing.

### Added

- Every write that takes a `note` also takes a `source`, where its figures
  come from: `{"document": ..., "page": 7, "passage": ...}`, page and passage
  optional. `database_history()` gives each change its `source` and its
  `via`, the surface it came through, `"mcp"` or `"http"` (wire revision 111).
- `score_activities()` lists in `BatchScores.unsolvable` the processes the
  solver has no answer for, each an `UnsolvableActivity` with the reason, and
  scores the others; an older engine refused the whole batch (wire revision
  112).

### Fixed

- `get_path_to()` reaches a supplier in a dependency database, on engine wire
  revision 115. It used to answer that no upstream process matched, though
  `get_supply_chain()` listed that supplier.
- `ensure_database()` loads a closed upload that was edited, relinked by a
  mapping or divided by a system model. Engine 0.18.0 answers 404 for the
  setup of such a database, which 0.14.2 raised on; an older engine answered
  with a setup that left that work out, and pyvolca returned the database
  without it.

## [0.14.2] - 2026-11-07

This release speaks wire revisions 2 to 110. Nothing pyvolca offers is removed
or changed in meaning, so a script written for 0.14.1 runs unchanged. Each
capability below checks the revision it needs and names engine 0.17.0 when it
is missing.

### Added

- `edit_activities()` edits several activities as one change, each described
  by an `ActivityEdit` with what `edit_exchanges()` takes. Every edit is
  judged before anything is written, one refused edit refuses them all, and
  the database is rebuilt once (wire revision 107).
- `edit_exchanges()` and `ActivityEdit` move an input to another supplier and
  keep the rest of its line (`set_suppliers=[SetSupplier(...)]`): amount,
  unit, formula, comment, pedigree and place stay. An input that named no
  supplier is linked the same way (wire revision 108).
- `supply_missing_product()` gives a missing product of the supplier-gap
  report a supplier, for every input that asks for it, as one change (wire
  revision 109).

### Changed

- The match strategy of a flow a wildcard method line took reads `pattern`,
  where it read `name` (wire revision 106), and an explanation step the engine
  refused reads `declined`. These are values the engine sends; pyvolca passes
  them through.
- The docstrings of `relink()` and of the factor explanations follow the
  engine: a relink row's `conversion` always applies and one that contradicts
  the unit table refuses the file, and a resource reads the line its name has
  at `unspecified`.
- `usage()` documents `counted`; engine 0.17.0 no longer sends `reads`, which
  pyvolca never read (wire revision 110).

## [0.14.1] - 2026-11-05

This release speaks wire revisions 2 to 105. Nothing is removed or changed in
meaning, so a script written for 0.14.0 runs unchanged. Each capability below
checks the revision it needs and names engine 0.16.1 when it is missing; a
field an older engine does not send reads `None` or empty.

### Added

- `compare_methods()` scores one database under two method collections and
  pairs their categories by name, then by words, then by impact category
  (`volca.compare_scores`: `pair_categories()`, `join()`, `MethodComparison`).
  `compare_database_scores()` scores two databases under one collection, pair
  by pair, each right score put per unit of the left activity's product
  (`DatabaseScoreComparison`).
- `compare_databases()` also lists the pairs that did not change, and
  `pairs()` gives every activity of one database with its counterpart in the
  other and how they were paired, `"SameCutNames"` included for names SimaPro
  cut at 80 characters (wire revisions 86, 88).
- A score says what it rests on, as `basis` (`ScoreBasis`): the engine, each
  database read and whether it is edited, reallocated or patched, the method
  collection and whether it differs from its files, and the substitutions and
  parameter values sent. The score of one activity, a batch, a comparison, the
  contributions and a sensitivity sweep carry it (wire revisions 99, 102).
- A batch scored under a scoring set that weighs categories by value choices
  says so in `reading_notice`: ISO 14044 does not allow such a score in a
  comparison disclosed to the public (wire revision 105).
- The score of one activity lists the flows it probably missed, as
  `probable_misses` (`ProbableMisses`, `ProbableMiss`): where the method writes
  the substance, and what the flow would add at most, in the score's unit and
  as a share (wire revision 97).
- `edit_exchanges()` states the dry or the wet mass of a product
  (`set_dry_masses=[SetDryMass(...)]`, `set_wet_masses=[SetWetMass(...)]`),
  which in litres is its density (wire revisions 87, 89).
- `set_display_name()` renames an uploaded database and `set_description()`
  changes or removes its description (wire revisions 92, 94).
- `DatabaseInfo.added` says when the engine made a database, a method
  collection or a reference table (wire revision 90).
- `system_model()` lists the coproducts a model substitutes rather than
  divides (`substitutions`) and the method parameters it sets (`parameters`),
  each with the processes it moves (wire revisions 91, 98).
- `terms_to_accept()` says, under `usage`, whether the terms let the publisher
  count the computations, alone or with each reader's organization (wire
  revision 95).
- `database_history()` says which database each change was made on, so a
  child lists its parent's changes first, and who made it, as `by`, when the
  server in front of the engine names an account (wire revisions 100, 104).
- `upload_method_collection(flows_from=...)` uploads a workbook of
  characterization factors, one per row, as one collection per method family,
  taking units and CAS numbers from an EcoSpold 2 database already uploaded
  (wire revision 101).
- `available_method_collections()` lists the method collections an engine
  offers, and `install_method_collection(name)` downloads one, checks it and
  loads it (wire revision 103).

## [0.14.0] - 2026-10-25

This release speaks wire revisions 2 to 85. Most capabilities below check the
revision they need and name the engine release to upgrade to when it is
missing; most need engine 0.16.0. Two read an older engine without refusing:
`terms_to_accept()` and `accept_terms()` find no terms before wire revision 78,
and `score_table()` leaves the reference amount and unit empty before
revision 80.

### Changed

- `derive_database()` makes a parent (`parent=True`) or a child of a parent
  divided by a system model (`system_model=`, the text of the TOML file or its
  path), and `system_model()` reads a child's model back. A property given as
  `allocation` (`"wet mass"`, `"price"`, ...) is refused, since the engine no
  longer reads a database from its files under one: derive a parent, then a
  child from it. `allocation="none"` still asks for a parent, with a
  `DeprecationWarning`, until pyvolca 1.0 (wire revision 85).
- `Server.start()` waits 1200 seconds of idleness before the engine stops,
  instead of 300.

### Added

- Parameters and formulas. An activity carries the `parameters` and
  `database_parameters` its formulas read, with the uncertainty of an input
  parameter, and each exchange the `formula` its amount follows.
  `edit_exchanges()` sets and removes parameters and formulas, and prices a
  product output (`set_prices`). `database_parameters()` and
  `edit_database_parameters()` read and edit a database's own parameters.
  `formula_language()` describes the language and `check_formula()` checks a
  formula where it would be written (wire revisions 64, 65, 72 to 74, 84).
- A technosphere exchange carries the `price` it states among its
  `properties` (wire revision 82).
- Each exchange of `get_activity()` carries its `selector` and `position`, and
  `edit_exchanges()` reaches an input or a waste output that names no supplier
  by its flow and location: `ExchangeSelector(kind, flow=..., location=...)`
  (wire revisions 70, 76).
- Scores, inventories and supply chains at other values of the parameters:
  `parameters=` on each of them, `parameter_sets=` on a batch score, and
  scenarios, the named sets of values a database keeps, through
  `scenarios()`, `save_scenario()` and `drop_scenario()` (wire revisions 66,
  68, 75, 77).
- `reduced_model()` gives an activity's scores as a function of some of its
  parameters, and the model it returns evaluates new values locally with
  `evaluate()`, without asking the engine again (wire revision 69).
- `get_impacts_batch(exchange_contributions=True)` says what each line of an
  activity adds to its scores (wire revision 70).
- `get_inventory(flow=..., limit=...)` filters an inventory by flow name and
  caps it, and counts the flows that matched (wire revision 67).
- `score_table()` scores many processes into one flat row each: the reference
  amount and unit, each method's score under the method's name, and each
  scoring set score in a column of its own. `exclude_long_term=` leaves
  long-term emissions out. `ScoredActivity.product_amount` and `product_unit`
  say what each batch score is per (wire revision 80).
- `quality_report()`, `computed_quality_report()` and their `_csv` forms read
  a database's quality reports.
- `Server(databases=..., methods=...)` starts an engine on databases and
  method collections named by path, with no TOML of one's own.
- `volca.compare_plot` puts two scores on one basis (`per_left_unit`) and
  draws how far they differ (`scatter_grid`).
- `download_units()` and `unit_table()` download a unit table, the built-in
  one included (wire revision 81).
- A write takes `note=`, the reason for the change, and `database_history()`
  reads every change with its reason; `DatabaseInfo.modification` says what a
  database holds that its source does not (wire revision 79).
- `terms_to_accept()` lists the terms of use a database asks its readers to
  accept, and `accept_terms()` accepts them (wire revision 78).

## [0.13.1] - 2026-10-13

### Fixed

- `Server.stop()` no longer raises when the engine takes more than five
  seconds to answer the shutdown request: it stops the process all the same,
  and kills it if it is still running ten seconds later. A script that stops
  its engine on the way out of a `with` block used to lose the results it had
  just computed.

## [0.13.0] - 2026-10-11

### Added

- A result that solved a chain where some inputs stayed unsupplied says which:
  `cutoff_inputs`, a list of `CutoffInput`, and `withheld_cutoffs`, a
  `WithheldCutoffs` counting those a licence keeps to itself, on the inventory,
  the scores, the contributions and the supply chain (wire revision 58).

- `export_database("openlca")` exports a database as an openLCA package (wire
  revision 61), and an openLCA JSON-LD zip uploads and loads like any other
  database (wire revision 59).

- `relink` reads a mapping file as a mapping page writes it: sources and
  targets named by product or by process identity, and a `conversion` between
  units of different measures (wire revision 62).

- A database's licence: `licences` lists the standard ones and `set_licence`
  sets the licence of an uploaded database (wire revision 41). What a licence
  keeps out of an answer arrives as `WithheldExchanges`, `WithheldProcesses`,
  `WithheldShare` and `WithheldInput` (wire revisions 44, 46 and 47).

- `document_file` downloads a file a literature reference ships with its
  database (wire revision 40), and `ActivityDetail.dates`, a `DatasetDates`,
  gives the dates a dataset states (wire revision 35).

- Compare and profile method collections: `compare_method_collections` lists
  the factors added, removed and changed between two loaded collections, and
  `profile_method_collection` says what each impact category holds (wire
  revisions 31 to 33). A factor of `get_method_factors` carries its `reading`,
  a `FactorReading` (wire revision 34).

- `get_score_contributing_flows` and `get_score_contributing_activities` break
  a single score down by flow and by process (wire revision 28).

- `get_method`, `get_method_factors`, `get_mapping_status`, `get_flow_mapping`,
  `get_characterization` and `explain_cf` take
  `collection=` to choose among loaded collections carrying the same method
  UUID (wire revision 29).

- The engine routes and fields of wire revisions 48 to 57 that this client
  did not read yet: `set_release` and the `release` of `DatabaseInfo` (48),
  `export_database(package="ro-crate")` (49), `accept_substitution` (50),
  `default_method_collection` (52), `usage` and `forget_usage` (53),
  `get_flow_factors` and the `method_id` of an `explain_cf` answer (55), and
  `changes_present` (57). Each needs the revision it names (engine 0.15.0).

- `apply_changes` makes an activity say each change it is given that it does
  not say yet, and answers what came of each (wire revision 60, engine
  0.15.0).

- A comparison reads a changed description (`field` is `"description"`) and
  an input drawn from another supplier (`change` is `"supplier"`, with
  `supplier_before` and `supplier_after`, two `Supplier`). An engine before
  wire revision 57 reports neither.

- `edit_exchanges` corrects an activity's texts: `name`, `location` and
  `description` (one string per paragraph) restate them under the process id
  the activity already has. They need wire revision 56 (engine 0.15.0).

- Change a method collection of your own: `copy_method_collection` copies a
  collection under a new name, `set_method_factor`, `remove_method_factor` and
  `add_method_factor` change one factor of the copy, `scale_method_factors` and
  `set_method_factors` change every factor a `FactorMatch` reaches, and
  `undo_method_edit` takes a change back by writing its inverse.
  `method_history` reads the journal of changes and `search_method_flows` the
  flows a collection characterizes, to name a new factor's flow. They need wire
  revision 42 (engine 0.15.0).
- Change a collection's impact categories: `add_method_category` adds one
  (with no factor yet), `rename_method_category` renames one (the scoring sets
  naming it follow), `set_method_category_unit` changes its unit and
  `remove_method_category` removes it with its factors. They need wire revision
  43 (engine 0.15.0).
- Change a collection's scoring sets: `scoring_sets` reads them as rows, and
  `create_scoring_set`, `remove_scoring_set`, `rename_scoring_set`,
  `set_scoring_set_unit`, `set_scoring_set_multiplier`, `add_scoring_row`,
  `change_scoring_row`, `remove_scoring_row`, `set_scoring_formula`,
  `set_score` and `remove_score` change them, a row written as a
  `ScoringRow`. `LCIABatchResult.scoring_rows` gives the value of every row.
  They need wire revision 45 (engine 0.15.0).

### Deprecated

- `LCIAResult.damage_category`, `normalized_score` and `weighted_score`, and
  `LCIABatchResult.single_score`, `single_score_unit`, `norm_weight_set_name`
  and `available_nw_sets`: a SimaPro method's single score now arrives in
  `scoring_results`. They go with engine 0.16.0.

### Fixed

- `load_database`, `unload_database` and `derive_database` raise on a failure, where they
  returned it as a result when the engine reported it with HTTP 200 (engines
  before wire revision 51; later ones answer an HTTP error).

## [0.12.1] - 2026-09-20

### Changed

- This build knows wire revisions 26 and 27, so it no longer warns that an
  engine running v0.14.0 speaks a format newer than it understands. Revision 26
  adds the activity a gap entry and a missing supplier name, and the locations
  a missing supplier's inputs stated; revision 27 adds the `regional` match
  kind a contributing flow can carry. Nothing else moves: the oldest revision
  this client accepts is still 2, and it still runs against any engine from
  v0.9.1 on.
- `ContributingFlow.cf_value` is documented as the factor the score applied.
  Under a method whose factors depend on where a flow occurs, one flow has as
  many factors as it has origins, and the row carries the effective one, its
  contribution divided by its quantity. The field used to be described as the
  raw factor, which for such a method named no single number.

## [0.12.0] - 2026-09-15

The minor is for a deprecation and for a client that had fallen eleven wire
revisions behind the engine. Nothing is removed.

### Added

- `Client.compare_activities` and `Client.compare_databases` ask the engine to
  compare two activities, or two loaded databases, down to the exchanges,
  instead of composing an answer from two `aggregate` calls on this side. They
  return `ActivityComparison` and `DatabaseComparison`, and bring
  `ChangedActivity`, `AmbiguousActivities`, `ExchangeChange`, `UncomparedLine`,
  `SummaryChange` and `Quantity` with them. Every pair says what it matched on,
  and a line written in several units on one side is named rather than summed.
- `Client.count_search_matches` answers in one call how many processes,
  products and flows a query matches, as `SearchCounts`.
- `Client.derive_database` asks a loaded database for a copy divided by another
  allocation key, without editing a configuration file.
- A technosphere or waste exchange carries its `supplier_claim`, a
  `SupplierClaim` naming how the source designated its supplier before linking
  answered: by the product row, by an activity identifier, by an activity name,
  or by the number a dataset is published under.
- An activity carries its `native_id`, the identifier its source file gave the
  block it was read from, and the `block` it came out of with the
  `block_products` that block declares.
- A database status carries the `allocation` key its blocks were divided by and
  the `source` it was derived from.
- A product of a multi-output block carries `mass_allocation_percent`, the
  share it would carry if the key were its mass, beside the share its source
  declared.
- A flow search result carries `producer_count`, how many activities make that
  flow, and a flow's activities can be asked for one side of it only.
- A flow search names several kinds at once.
- `tomli` is declared as a dependency on Python 3.10, where `tomllib` is not in
  the standard library yet. `import volca` failed there, although the package
  has always said it supports that version.

### Changed

- `KNOWN_WIRE` is 25 rather than 14, so an engine speaking any revision up to
  25 no longer draws a warning that it is newer than this client. Engine
  v0.13.0 is the first release advertising revision 25. `REQUIRED_WIRE` stays
  at 2: every capability added since is gated on the engine's advertised
  revision and refuses before sending, rather than reading an answer that is
  not there. Two of those revisions carry fields this client does not decode
  into fields of its own, and which a caller reads through `Client.call`: the
  dry and wet mass a technosphere exchange's source states (revision 18), and
  every reason a supplier gap's product was refused a supplier under
  (revision 24).
- The documentation of a score's basis says what the score is per. A reference
  product's `product_amount` is what the source says the block produces, which
  for a coproduct is rarely one, while a score is always per one
  `product_unit`; `functional_unit` states that basis. No field moved here: the
  engine is what stopped contradicting itself.
- The module-level `volca.compare_activities`, which merged two `aggregate`
  calls here and keyed a line on its flow id alone, now warns.
  `Client.compare_activities` replaces it, and the old name keeps working until
  pyvolca 1.0.

### Fixed

- Downloading a database on Windows no longer stops on the pointer the
  installer left behind. `install.ps1` makes the current-data pointer a
  junction, because a symlink there needs developer mode; Python reads a
  junction as a plain directory and `shutil.rmtree` refuses one, so replacing
  the pointer raised "Cannot call rmtree on a symbolic link" and said nothing
  about junctions. A junction is now recognised and unlinked, which removes the
  pointer and leaves the directory it pointed at alone. Checked on Windows
  Server 2022 from Python 3.10 through 3.14.
- The first line of the README named the two databases the engine was first
  used on. It now says what the engine reads: EcoSpold 1 and 2, SimaPro CSV,
  ILCD and Brightway Excel.

## [0.11.0] - 2026-09-02

The minor is for two additions a strict reader cannot ignore: the exchange
role gains a value, and a batch result gains a field.

### Added

- `TechRole.AVOIDED_PRODUCT`: a substitution, the product the activity
  displaces, credited to that product's producer. Code that matches the four
  previous roles exhaustively has a fifth case to answer.
- `BatchScores.unscorable`, the process ids that resolve but name an activity
  the engine refuses to score; the `unallocated` check of its quality report
  says why, which this build reads through `Client.call`. An older engine
  sends none and the field reads empty.
- `UnmappedFlow.compartment`, the compartment the method row states, so a
  vocabulary gap is visible without reading the engine log. It is None when
  the row states none, and when the engine predates wire revision 13.

### Changed

- This build knows wire revision 14, so it no longer warns that an engine
  running v0.12.0 speaks a format newer than it understands. Revision 13 adds
  the compartment an unmapped factor of the mapping report carries; revision
  14 adds the `AvoidedProduct` exchange role, the `unallocated` quality check,
  and the declared share and classification a technosphere exchange now
  carries on the wire, which this build passes through rather than decoding
  into fields of its own. The oldest revision this client accepts is still 2,
  and it still runs against any engine from v0.9.1 on.
- `COPRODUCT` now describes a product output the source left unallocated, and
  an activity still carrying one is refused a score. The value did not move;
  what it means did.
- The match strategy a mapping or a characterization factor reports lists
  `proxy` where it listed `fuzzy`. No matcher ever returned `fuzzy`, and the
  engine has removed it.

## [0.10.1] - 2026-08-28

### Changed

- This build knows wire revision 12, so it no longer warns that an engine
  running v0.11.0 speaks a format newer than it understands. Revision 12 adds
  the node type a tree export reports for a link that names a row no loaded
  database holds. Nothing else moves: the oldest revision this client accepts
  is still 2, and it still runs against any engine from v0.9.1 on.
- The documentation link points at `www.volca.run`, which is the host that
  answers. `volca.run` without the prefix does not, so the link shown on PyPI,
  the one in the README and the one in the package docstring all led nowhere.

## [0.10.0] - 2026-08-22

The minor is for one rename: `Decomposition.electricity_kwh` is now
`electricity_mj`. Everything else here is additive or keeps its old name
working.

### Changed

- **`Decomposition.electricity_kwh` is now `electricity_mj`**, and holds
  megajoules rather than kilowatt hours. The engine measures energy in
  megajoules from v0.10.0, so the electricity a decomposition reports is
  read back with `filter_unit="MJ"`. A script reading the old attribute
  raises `AttributeError` rather than returning a number in the wrong unit,
  which is the reason this is a rename and not a silent change of contents.
- `BioExchange.existing` and `BioExchange.named` are now
  `BioExchange.from_id` and `BioExchange.from_name`, named for the one thing
  that separates them: how the exchange designates its flow. `existing`,
  `named` and `introducing` keep working and warn, naming their replacement,
  until pyvolca 1.0.
- A method can be asked for by name as readily as by UUID, and the
  collection carrying it no longer has to be named: `get_impacts(pid, "Water
  use")` scores. `collection` lost its old default of `"methods"`, a name
  nothing ever loads, which is why that call used to fail whatever you
  passed; a whole-collection call runs against the only loaded collection.
  Nothing is guessed: an unknown method, a name two collections carry, or
  several collections loaded with none named raises before the request
  leaves, naming the candidates. Such a refusal carries no HTTP status, so
  read the exception itself rather than `status_code`.
- `search_flows` answers with every kind of flow and says which each one is.
  It used to be documented as returning biosphere flows, which was never
  true.

### Added

- `search_flows(kind=...)` keeps one kind of flow: `"technosphere"`,
  `"biosphere"` or `"waste"`. `Flow.kind` says which each result is. A value
  that is none of the three is refused before the request leaves rather than
  quietly ignored, which would have read as "no flow of that kind exists".
  Needs an engine >= v0.10.0.
- `WasteExchange.role` says what a waste line does, as a `WasteRole`:
  `TREATS_WASTE` for a line the activity treats, `SENT_TO_TREATMENT` for an
  output whose treatment was found, `FINAL_WASTE_FLOW` for one naming no
  treatment, and `TREATMENT_NOT_LOADED` for one naming a treatment no loaded
  database ships. The last two both used to arrive as a waste with no
  target, so a complete end-of-life flow and a missing dependency read
  alike. `None` against an engine older than v0.10.0, which does not say.
  Needs an engine >= v0.10.0 for a value.
- `ServerVersion.data_version` names the reference-data bundle the engine
  reads. Two engines of one version answering differently differ on this
  field. `None` when the engine ships no bundle, or is too old to say.
  Needs an engine >= v0.10.0.
- A database's two quality reports can be taken as CSV.
  Needs an engine >= v0.10.0.
- The PyPI listing links the changelog.

### Fixed

- A biosphere exchange naming its flow in words reaches the flow the
  database already declares under that name and compartment, instead of
  always creating one. Writing `Nitrogen, total` in water used to mint a
  second flow of that name, which no characterization method knows, so the
  emission scored as zero beside the curated one it was meant to be. A name
  nothing answers to still brings a flow into the database with the warning
  it always carried, and a name two flows answer to is refused with both
  identifiers. This is engine-side; the client change is that
  `BioExchange.from_name` is the documented way to reach it.
- A flow name found by a search is found again by a filter. Both sides now
  read a query the same way: every word, in any order, punctuation optional.

## [0.9.2] - 2026-08-04

### Added

- `Client.create_activities` and `Client.replace_activity` write activities
  into a database you uploaded or copied, reading the same document the HTTP
  API and the command line take. You never supply a process id: it is derived
  from the description, so writing the same description twice corrects one
  activity rather than making two. Needs an engine >= v0.9.5.
- `Client.edit_exchanges` adjusts what one activity consumes and emits
  without re-describing it: lines to remove, amounts to restate, lines to
  add, each named the way you already read it: an input by its provider, a
  waste output by its treatment, an emission by its flow. Everything the edit
  does not name stays as it is. Needs an engine >= v0.9.5.
- `Client.explain_cf` replays the factor lookup for one flow and returns the
  engine's own sentences: which rung of the cascade found the factor, which
  line of the method it came from, and how the amount was carried onto the
  factor's basis. Needs an engine >= v0.9.5.
- The PyPI listing carries keywords (`lca`, `life-cycle-assessment`,
  `life-cycle-inventory`, `lcia`, `environmental-data`) and the classifiers
  that place it: research audience, OS independent, and the Python versions it
  supports. Searching PyPI for "life cycle assessment" found nothing
  before this.

### Changed

- Flow search results carry a `compartment` field next to `category`, which
  has always held the medium alone, so same-named flows (Agribalyse carries
  seven `Deltamethrin`) can be told apart.

### Fixed

- The Documentation link on the PyPI page pointed at a page that does not
  exist and answered 404. It now points at <https://volca.run/docs/python/>,
  where the guide has been all along. The same dead address was in the
  package's own module docstring, so `help(volca)` sent people there too.

## [0.9.1] - 2026-08-01

### Added

- `get_impacts_batch(..., exclude_long_term=True)` drops long-term emissions
  before scoring, the switch `score_activities` already carried. The engine
  route has always accepted it and only this wrapper had no way to say so, so
  scoring a whole list and scoring one process could not be asked the same
  question.

### Changed

- `Server.start(idle_timeout=…)` counts real use rather than traffic. Against
  an engine >= v0.9.4, an API request or a matrix solve holds the server open,
  while an MCP client that merely stays connected does not, so an assistant left
  running overnight no longer keeps the process alive on its own.

## [0.9.0] - 2026-07-31

### Changed (breaking)

- `SupplyChainEntry` gains three **required** fields the engine has emitted
  since v0.6.0 and pyvolca silently dropped at decoding: `depth` (BFS
  shortest-path distance from the queried root, 0 = the root itself),
  `upstream_count` (direct consumers of the entry inside the chain), and
  `database_name` (which loaded database the entry lives in). Every engine
  this client accepts (wire revision >= 2, i.e. >= v0.9.1) emits them, so
  they are required without defaults: the type guarantees what the wire
  guarantees, like `ConsumerResult.depth` already did. **Breaking only for
  code that constructs `SupplyChainEntry` by hand** (mocks, fixtures): add
  the three fields. Code that reads decoded entries just gains data: a
  filtered `get_supply_chain` response is no longer flat, `depth` finally
  tells a packaging system from the stage that consumes it without a
  hand-rolled traversal.

### Added

- `export_method_collection(name, fmt=…)` exports a loaded method
  collection as SimaPro method CSV (`simapro`), columnar CSV (`csv`),
  openLCA JSON-LD (`openlca`), or an ILCD LCIA-method package (`ilcd`),
  returning the serialized bytes.
- `get_collection_coverage` reports how much of a database a whole method
  collection characterizes (typed `CollectionCoverage`), counting coverage
  the way scoring counts it.
- The client now understands wire revision 4 (engines >= v0.9.4, which
  advertise the quality-report routes); nothing changes against older
  engines.

## [0.8.2] - 2026-07-15

### Added

- `delete_activities(ids=[...])` deletes exactly the named processes, with no more
  deliberately unsatisfiable filter plus `extra`. Needs an engine speaking
  wire revision 3 (>= v0.9.3): an older one would silently drop the unknown
  key and read the request as an empty filter ("everything"), so pyvolca
  refuses to send it there instead of letting the engine guess. `keep` and
  `extra` compose with `ids`; the filter arguments do not.
- `Server(config=None)` starts the engine without any config file: built-in
  defaults, no databases (needs an engine >= v0.9.3). Scripts that only
  upload or convert no longer have to write an empty TOML. A config *path*
  that does not exist now fails loudly at `start()` instead of the engine
  dying behind the scenes. A typo must never silently become "all defaults".
- `Server.start()` fails fast with the exit code when the spawned engine dies
  before serving, instead of hanging until the readiness timeout, in both
  fixed-port and `port="auto"` modes.
- `Client.ensure_database(source, name=…)`: the one-call, idempotent form of
  the upload lifecycle. It matches by display name (default: the file's
  stem), uploads only when absent, finalizes the staged copy, loads if
  unloaded, and returns the slug. Run it at the top of a script and it
  converges on the same loaded database every time instead of re-uploading;
  the list → match → upload → finalize → load state machine that every
  script hand-rolled is now one line. A copy that is not ready to finalize
  raises with the concrete blocker (missing suppliers, no activities
  parsed), including an upload left staged by an earlier failed run, which
  goes through the same readiness gate instead of being loaded half-linked.
- `Client.resolve_activities(names)` resolves a batch of activity (or
  product) names to their matching activities with concurrent searches.
  The returned mapping is total (a name that doesn't resolve maps to an
  empty list instead of disappearing), and replaces the two patterns
  scripts kept hand-rolling: downloading the whole database to build a
  name→process_id dict, and per-name thread pools.
- `search_activities`, `search_flows`, `get_supply_chain`, and
  `get_consumers` take optional `sort=` / `order=` keyword arguments,
  forwarding to the engine's ordering support. Left unset, nothing changes.
- `MethodFactor` gains `compartment`, `location`, and `unit`: the axes
  that distinguish factors sharing one `flow_name` (the same substance
  emitted to air vs. water, or one regionalized factor per location).
  `None` when the source method has no such axis, or the engine predates
  these fields.
- `aggregate` gains a `consumption` scope (`AggregateScope.CONSUMPTION`)
  with `filter_consumer` / `filter_consumer_not`: total upstream demand
  for a flow (electricity, heat, grass…) without the double counting that
  summing cumulative production gives when a flow crosses several
  transformation steps.

### Changed

- pyvolca now understands wire revision 3 while still accepting wire-2
  engines (v0.9.1 / v0.9.2): everything works against them except the
  revision-gated `ids` selection, which fails with a clear message. An
  engine newer than wire 3 still triggers the upgrade warning.

## [0.8.1] - 2026-07-14

### Added

- `Server(port="auto")` asks the engine (v0.9.2 or newer) to bind an
  OS-assigned loopback port atomically and reads the bound port from
  `VOLCA_PORT=N`; managed servers no longer need to select a port with a
  reserve-then-release race.

### Fixed

- Binary database exports work again: 0.8.0 forgot to send the
  `Accept: application/octet-stream` header the engine's raw-bytes export
  requires, so every `export_database` call failed with HTTP 406. The client
  now sends it.

### Changed

- The runnable examples left this repository and now live at
  <https://www.volca.run/examples/>.

## [0.8.0] - 2026-07-14

### Added

- **Upload a database from Python.** `upload_database` streams an archive to a
  running engine, then `get_setup`, `set_data_path`, `finalize_database`, and
  `delete_database` drive it through the staged setup, so a notebook can now feed
  the engine and score against its own data without leaving Python.
- **Batch and sensitivity analysis** to match the MCP tools: `score_activities`
  scores many processes at once, `compute_sensitivity` varies an input and
  reports the swing. Both return typed results (`BatchScores`,
  `SensitivityResult`).
- **Method collections**: list, load, unload, delete, and upload the
  characterization-method sets the engine applies.
- **Reference data**: read and manage flow synonyms, compartment mappings, and
  units (selected by a validated `kind`), plus synonym groups and a CSV export.
- **Detail lookups**: `get_flow`, `get_flow_activities`, `get_method`,
  `get_method_factors`, `get_mapping_status`, and `get_stats` for inspecting a
  single flow, method, or the loaded databases.

The client now covers the engine's full HTTP surface, closing a gap where 25 of
roughly 60 endpoints were reachable.

## [0.7.2] - 2026-07-08

### Added

- `Client.search_activities` gains a `classification_match` argument
  (`MatchMode.CONTAINS` default, or `MatchMode.EXACT`). A classification filter
  can now require exact equality instead of substring: the match mode the
  engine and MCP already accept, finally reachable from the typed client.

## [0.7.1] - 2026-07-07

### Fixed

- `Server` no longer mistakes a directory named `volca` in the working tree for
  the engine binary. The lookup now checks for a *file*, so running a script
  from a source checkout (which has a `volca/` package directory) starts the
  downloaded binary instead of timing out on an unexecutable path.

## [0.7.0] - 2026-06-24

Co-product allocation shares are now visible from the typed client.

### Added

- `Activity.allocation_percent` / `Activity.allocation_formula`: a co-product's
  share of its parent activity's burden. They populate every
  `ActivityDetail.all_products` entry, so a multi-output process (e.g. a cheese
  that also yields whey, cream and permeate) shows how its impact is split across
  products. `None` for single-output processes.
- `ActivityDetail.allocation_percent`: the share of the process you fetched.

### Changed

- `ActivityDetail.is_allocated` now reads the structured shares on
  `all_products` instead of scraping the description text: more reliable, and it
  matches the factor the engine actually applied (the description's allocation
  comment is rounded and can drift, e.g. 52.62% in text vs 51.4% applied).
- `agribalyse.is_allocated` and `agribalyse.decompose` enumerate co-products
  from those structured shares the same way, keeping the description-text parse
  as a fallback for older Agribalyse databases without structured shares.

## [0.6.0] - 2026-06-21

Breaking: an activity's name fields are renamed for clarity. Needs the companion engine release (the wire keys changed too).

### Breaking changes

- `Activity.name` → `activity_name` and `Activity.product` → `product_name`, and the same on `ConsumerResult`, `SupplyChainEntry`, `PathStep`, and `ActivityDetail` (whose `reference_product` / `reference_product_amount` / `reference_product_unit` become `product_name` / `product_amount` / `product_unit`). A technosphere exchange's `target_activity` is now `target_activity_name`.
- Why: an activity can yield several products, so the *name* belongs to the activity (shared across its products) while the *product* is what tells them apart. The pair `name` / `product` invited mixing the two. A "process" is an `(activity, product)` pair, addressed by `process_id`; it has no name of its own (compose a label from `activity_name` + `product_name`).
- Migration: `.name` → `.activity_name`, `.product` → `.product_name`, `.reference_product` → `.product_name`, `.target_activity` → `.target_activity_name`.

## [0.5.1] - 2026-05-31

Two bug fixes for engine 0.7.0. No API change, just upgrade.

### Fixes

- Substitutions now reach the engine. The client was sending field names
  0.7.0 no longer recognised, so substitutions were silently ignored; it
  now sends the names the engine expects. (#108)
- Cross-database supply-chain edges now resolve. Each edge keeps its source
  and target database, so a process id that exists in more than one loaded
  database is routed to the right one. (#108)

## [0.5.0] - 2026-05-27

Three convergent themes: surface pagination truthfully (no silent
truncation), wire enums as enums, and type the high-traffic dicts. Every
public method now returns a typed dataclass, every paginated endpoint
exposes the envelope, and every enum-shaped string is an enum.

If you need a brand-new engine field that pyvolca doesn't model yet, use
the escape hatch ``c.call("operation_id", ...)``, which returns the raw JSON
dict.

### Breaking changes: pagination surfacing

- **`SupplyChain.has_more`** is a new derived property. When
  ``len(entries) < filtered_activities`` the server truncated the
  result; downstream LCA work on a truncated chain would be silently
  wrong. Callers should check this flag.
- **`get_characterization`** now returns a typed
  ``CharacterizationResult`` with ``matches`` / ``shown`` / ``has_more``
  derived. Previously returned a bare dict.
- **`SearchResults.from_raw`** is strict when a fetch callback is
  wired: missing wire keys (``total``, ``offset``, ``limit``,
  ``hasMore``) raise instead of silently defaulting to a truncated
  total. Test fixtures (``fetch=None``) keep permissive defaults.
- **`SearchResults.__iter__`** now raises ``RuntimeError`` when the
  server returns ``hasMore=True`` with no items. Previously it
  silently stopped, which let callers consume an incomplete result set
  without learning the engine's pagination contract was broken.

### Breaking changes: StrEnums (renamed string fields)

All stringly-typed enum-shaped fields are now ``str`` subclasses so
equality with the raw wire string still works, but typos fail at
construction.

- **`DatabaseStatus`**: ``DatabaseInfo.status`` is now
  ``DatabaseStatus.LOADED`` / ``UNLOADED`` / ``PARTIALLY_LINKED``.
- **`TechRole`** (was ``Literal``): ``TechnosphereExchange.role`` is
  now ``TechRole.INPUT`` / ``REFERENCE_PRODUCT`` / etc.
- **`BioDirection`** (was ``Literal``): ``BiosphereExchange.direction``
  is now ``BioDirection.RESOURCE`` / ``EMISSION``.
- **`AggregateScope`**: ``AggregateResult.scope`` and the
  ``aggregate(scope=)`` argument are now ``AggregateScope.DIRECT`` /
  ``SUPPLY_CHAIN`` / ``BIOSPHERE``. Raw strings still accepted on the
  argument for one-liners, but the return value is always the enum.
- **`AggregateOp`**: ``aggregate(aggregate=)`` is now
  ``AggregateOp.SUM_QUANTITY`` / ``COUNT`` / ``SHARE``.

### Breaking changes: typed list returns

Previously bare ``dict`` / ``list[dict]`` returns, now typed dataclasses.

- **`Client.list_methods`** → ``list[Method]`` (carries ``id``,
  ``name``, ``category``, ``unit``, ``factor_count``, ``collection``).
- **`Client.list_classifications`** → ``list[ClassificationSystem]``.
- **`Client.list_presets`** → ``list[Preset]`` with structured
  ``filters: list[PresetFilter]``.
- **`Client.get_version`** → ``ServerVersion``.
- **`Client.get_inventory`** → ``InventoryResult`` with ``root``,
  ``flows: list[InventoryFlow]``, ``statistics: InventoryStatistics``.
- **`Client.get_flow_mapping`** → ``FlowMapping`` with derived
  ``coverage_pct``.
- **`Client.get_contributing_flows`** → ``ContributingFlows``.
- **`Client.get_contributing_activities`** → ``ContributingActivities``.

Caveat: the engine does not report a total count for the contributing
endpoints, so pyvolca cannot derive ``has_more`` for them. Pass a
generous ``limit`` if exhaustive coverage matters.

### Breaking changes: typed substitutions

- **`Substitution`** is a new frozen dataclass replacing the
  ``{"from", "to", "consumer"}`` dict form. ``get_supply_chain``,
  ``get_inventory``, ``get_impacts``, and ``get_impacts_batch`` now
  accept ``list[Substitution]`` (preferred) or the legacy dict (for
  back-compat one-liners). The dict form validates the three required
  keys locally, so typos like ``"comsumer"`` raise before hitting the
  engine.

### Other notes

- **`Client.use(db_name)`** is now implemented via ``__dict__.copy()``
  so attributes added to ``__init__`` propagate automatically (no
  manual mirror to keep in sync).

## [0.4.0] - 2026-05-26

Engine wire format changed in three independent PRs since 0.3.1, and this
release realigns the client. **Any pyvolca ≤ 0.3.1 will raise `KeyError`
on most `get_activity` calls against a current engine.**

### Breaking changes

- **`TechnosphereExchange.is_input` / `is_reference` are now derived
  properties**, computed from the new `role: TechRole` field
  (`"ReferenceProduct" | "Coproduct" | "ReferenceInput" | "Input"`).
  Constructors take `role=` instead. (#73, #76)
- **`BiosphereExchange.is_input` is now a derived property**, computed
  from the new `direction: BioDirection` field
  (`"Resource" | "Emission"`). Constructors take `direction=` instead.
  The `flow_category` field is gone, and biosphere flows now carry a
  structured `compartment: Compartment | None` (medium + optional
  subcompartment). (#73, #76)
- **`TechnosphereExchange.flow_category` removed.** Product taxonomy
  lives on the producing activity's classifications, not on the exchange.
  (#73)
- **`ExchangeDetail.flow` is now a tagged sum**:
  `{"kind": "technosphere" | "biosphere" | "waste", "flow": <flow>}`.
  Hand-rolled callers that walked `ed["flow"]` flat must unwrap one level.
  (#76, #83)
- **`list_methods` returns `id` instead of `methodId`** on each method
  dict; the rename mirrors the engine's stripped JSON convention. (#73)
- **Download / install root moved** from `user_cache_dir("pyvolca")` to
  `user_data_dir("volca", appauthor=False)`, shared with the shell and
  PowerShell installers. Helpers `cached_binary` / `cached_data_dir` are
  renamed `installed_binary` / `installed_data_dir`. `$VOLCA_HOME`
  overrides the auto-detected root. (#21)

### Added

- **`WasteExchange`**: third top-level `Exchange` variant matching the
  engine's `WasteFlow`. Activities containing waste exchanges (typical in
  EcoSpold2, ILCD, and SimaPro `Final waste flows`) now parse without a
  `ValueError`. Carries `flow_name`, `amount`, `unit`, `is_input`,
  `target_activity`, `target_location`, `target_process_id`, `comment`,
  plus `is_waste = True` for duck-typing dispatch. Exported from
  `volca`. (#83)
- **`Compartment`** dataclass (frozen, hashable) and **`TechRole`** /
  `BioDirection` literal aliases exported from `volca`, so callers can
  match on roles / directions without redefining the type. (#73)
- **`installed_binary()` semver scan**: falls back to scanning
  `$VOLCA_HOME` for the highest `X.Y.Z` dir containing the binary when
  `latest.json` is absent. Lets `Server()` pick up engines installed via
  `install.sh` / `install.ps1`, which don't write a manifest. (#21)

### Changed

- Internal: `parse_exchange_detail` validates that the flow envelope's
  `kind` matches the inner `Exchange` tag and raises if they disagree,
  instead of silently dropping the discriminator. (#76)
- README rewritten to lead with the "hosted server vs local engine"
  choice and explain where artefacts are installed. (#21)

## [0.3.1] - 2026-04-29

### Added

- `download()` helper fetches the matching Volca engine binary + data
  bundle from GitHub Releases, verifies SHA-256, and extracts under the
  per-user cache. Idempotent + concurrency-safe (one fcntl/msvcrt lock
  per cache root). `Server()` picks up the cached binary automatically.
  (#7)

## [0.3.0] - 2026-04-24

### Added

- PyPI packaging metadata (`pyproject.toml`, classifiers, LICENSE,
  trusted publishing). (#3, #4)
- Dedicated CI workflow for the pyvolca package.

## [0.2.0] - earlier

### Added

- `VolcaError` with clear diagnostics for non-JSON responses.
- Typed dataclasses for the API surface (`Activity`, `ActivityDetail`,
  `SupplyChain`, `LCIAResult`, `LCIABatchResult`, …).
- `compare_activities` helper.
- Agribalyse decompose helpers.
- `Server` child-process wrapper.
