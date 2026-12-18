# Changelog

## [0.21.0] - 2026-12-18

### Added

- The CAS number of a flow can be corrected in a database, for every process
  that exchanges the flow (`POST /db/{db}/flows`, the assistant tool
  `edit_flows`, pyvolca's `Client.edit_flows`). The new number links the flow to
  the factors of methods that name the same substance otherwise, so scores may
  move. The change is kept in the database's history, with the number it
  replaced. A database whose journal holds such a change needs an engine of this
  release or later.
- The flow search and the lines of a process give the CAS number of each flow,
  or the text the database has in its place when that is not one (`cas`, wire
  revision 145).
- An openLCA package or a Brightway workbook now keeps the documentation of its processes, written and read: the sections, the dates, the years the data holds for and the version. In openLCA, a section with no field of its own goes in the description of the process, under its title, and the export says which. A Brightway workbook has a row for each section, named after it (`documentation: Technology`), and for each classification; a database too large for an Excel sheet with these rows is written without them, and the export says so.
- A line added to a process, or written in a new one, can state the distribution of its amount (`spread`), and an amount set keeps the distribution of the lines it sets, scaled to the new amount, replaces it (`spread`) or removes it (`removeSpread`). The database's history and its journal keep which, so a derived base replays it (wire revision 140; pyvolca's `TechInput`, `BioExchange`, `WasteOutput` and `SetAmount` send it).
- Each exchange keeps how its amount may vary, as its source states it, in
  EcoSpold 1, EcoSpold 2, SimaPro CSV and Brightway workbooks: a lognormal,
  normal, triangular or uniform distribution. It is kept relative to the
  amount, so it follows the amount when an allocation or a copy scales it, and
  an activity's exchanges show it in a new `spread` field, in the numbers of
  the amount, as a parameter's uncertainty (wire revision 139). A distribution
  that does not read leaves the amount fixed and is named in the loading
  warnings.
- An EcoSpold 2, EcoSpold 1, ILCD or SimaPro export now keeps all the documentation a process states. Each section goes in the field the format has for it, and one it has no field for goes in the comment of the process, under its own title; the export says which. EcoSpold 2 and EcoSpold 1 also write the years the data holds for, and EcoSpold 2 the version of the dataset. An EcoSpold 1 text holds 32000 characters at most: a section with no room left is named and left out whole.
- An ILCD database export can write chosen processes a second time as aggregated datasets: each holds the emissions and resources of its whole chain for one unit of its product, under a product flow of its own, and the scores of a method collection's methods when the request names one. A process whose chain buys from another database is left out, and the export's notes say so. Asked with `aggregates` in the export request (wire revision 136).
- An ILCD database export can declare, on every process and aggregated dataset, who owns the data and the Environmental Footprint profile it meets: a supporting dataset of one Environmental Footprint version, or a primary dataset with its version, the rules it follows and its review (kind of review, reviewers, report, and five quality ratings each given in words and as a score from 1 to 5). The package carries the contacts and sources these name, and the export's notes say the declarations come from the request. Asked with `declarations` in the export request (wire revision 137); refused for any other format.
- An ILCD export now says, for each process, the year its data stands for, the year it holds until, the technology it describes and what it includes, how its period was chosen, its version and its description, whenever the database read states them; and reading an ILCD package keeps them. An EcoSpold 1 or EcoSpold 2 database gives its years and its version this way, and a year or a version that does not read is left out, with one warning for the whole database saying how many datasets it concerns.
- ILCD and openLCA packages read and write the distribution each exchange states for its amount, and Brightway workbooks write it, as EcoSpold and SimaPro already did. A distribution that does not read keeps its line at a fixed amount, and the load says why. ILCD writes a lognormal's squared deviation, for an exchange or a parameter, rounded to the three decimals its field keeps, and leaves out what its fields cannot state (a normal, a triangle off the middle of its bounds, a squared deviation of 100 or more); the export notes name those processes, and those whose merged lines stated different distributions.
- An ILCD database export can name its emissions and resources after a target and write aggregated datasets at once: the aggregated inventories and the life cycle models name each flow as the unit processes do, two flows the target names alike summed into one. An aggregated dataset holding a flow that the database writes in units the renaming converts differently (kg in one process, g in another) is left out, and the export's notes say which. The scores stay those of the flows as the database names them. Asked with both `flowsLike` and `aggregates` in the export request (wire revision 138).
- Every process of an ILCD export now declares that it is written in the ILCD format 1.1, as the data network and the Environmental Footprint profile require, and the package carries the dataset describing that format.
- An ILCD database export can write, beside each aggregated dataset, its life cycle model in the eILCD form: every process of the chain, each as many times as it takes part in one unit of the product (a product the chain displaces, written as a negative input, counting negatively), connected by the lines one supplies to another, and set to the parameter values the request gives, which the aggregated datasets and their scores are computed at too. A model a reader would not rebuild the aggregated dataset from is left out, and the export's notes say why: the product used inside its own chain, both ends of a link written on one side, a flow taken twice by one process, or a value that moves an amount whose formula is written as its value. Asked with `models` in the export request's `aggregates`, which needs the method collection (wire revision 136).
- An ILCD export now writes each process's parameters, with their formulas, their values and the spreads ILCD can state (uniform, a triangle peaking halfway, lognormal), and each line computed from them refers to its parameter, so the amounts follow when a parameter changes in the tool that reads the package. ILCD has no parameter above a process's, so each process carries the database's parameters it reads. A line computed otherwise than as one parameter gets a parameter of its own. A name ILCD cannot hold (at most 15 letters, digits or underscores, a letter first) takes one it can, and a formula ILCD has no function for, or longer than 255 characters, is written as its value: the export says which.
- Reading an ILCD package keeps each process's parameters, and a line whose amount is one of them reads it. A parameter name a formula cannot hold, such as one with a dash, takes one it can. The load says what it leaves aside: a formula it cannot read, a name defined twice, a line referring to a parameter the process lacks or stating an amount its parameter does not give.
- An ILCD package's life cycle models are now read. Where a model says which
  process feeds an input, the input is linked to it, ahead of the reader's own
  choice by location and name; models that name different suppliers for one
  input leave it to that choice, and the load says so. A process taking one
  flow in at several locations is linked only where the model states which.
  Each model is kept as a product system, and the parameter values of its
  process instances become a scenario listed beside the database's, named
  after the model. An input fed by a product of another flow is linked when
  both flows share a unit, and then takes the supplier's flow, so a re-export
  writes it under that flow. A waste sent to treatment is not linked from a
  model yet: the load counts those connections.
- An ILCD export with aggregated datasets can also give each unit process its impact scores, asked with `unitScores` in the export request's `aggregates`, which needs the method collection (wire revision 136). They score the emissions and resources the process writes itself, for its reference amount as written, zero for a process that writes none; the scores of the whole chain stay in its aggregated dataset. A process that is not allocated states none, and the export's notes name it.
- An ILCD export of a database read with `allocation = "none"` now states the
  share of each product of a block kept whole, weighed as the EcoSpold 1 and
  openLCA exports weigh it: by the prices its products state, else by the
  shares they declare. Read back under `declared`, the block is divided as the
  source database would have been; under `none`, it is the block again, and a
  process buying one of its coproducts stays linked to it. A share with more
  digits than the schema's percentage holds is written rounded and kept whole
  in the engine's extension. A process whose share is already applied to its
  lines states none, so it is not divided a second time.
- A Monte Carlo run says how uncertain the scores of a list of processes are. Each iteration draws every exchange that states a distribution, in the database and in each database its chain reaches, then scores every category of a collection. Per process, the answer gives the deterministic score, the mean, the standard deviation, the median and the 2.5 and 97.5 percentiles, and, when asked, the score of each iteration. It also says how many of the entries the chain scales state a distribution, and which iterations were left out and why. A seed and the iteration numbers fix the draws, so a run asked in slices gives the draws of the run asked at once, and two runs with one seed compare iteration by iteration (`POST /db/{dbName}/monte-carlo/{collection}`, the MCP tool `run_monte_carlo`, pyvolca's `run_monte_carlo()`; wire revision 141).
- A database's package for another Volca can carry the files of the original
  its history replays on (`POST /db/{name}/package?original=true`, wire
  revision 154), as they were read and each by its digest: an engine that
  holds no database of the original's release makes one of them, beside the
  database, under a free name, and a database of the original's name there is
  not taken for it; the import's answer names it, and counts it against the
  plan's databases. An uploaded original travels without the files the engine
  keeps beside it; a link leading out of the original's files, or a file name
  a zip cannot hold, refuses the package. Each database's status names that original and says why its files
  cannot travel when they cannot (`packageOriginal`): not on this engine's
  disk, or corrected by its configuration. The arrival says when the original
  came in the package (`carried`).
- A database patch can give the lines it matches a distribution for Monte
  Carlo, as factors of their amount (`spread = { distribution = "lognormal",
  geometric-sd = 1.2 }`), or take theirs away (`distribution = "none"`),
  with or without changing their amount. A patch that changes only the
  amount keeps the line's distribution, which follows the new amount.
- A process written in a database, or edited there, can state its documentation sections (Technology, Time period, Published in, or any other heading), its classifications, its dates, and its reference year, last year of validity and version. Each is set or erased alone, the others staying as they are, and the database's history names each change. A process read gives its years and version (`edition`). A database whose journal holds such a change needs an engine of this release or later (wire revision 143; pyvolca's `ActivityInput`, `edit_exchanges` and `ActivityEdit` send them).
- Applying the changes of another version of a process can now set its dates.
- A process carries the data quality rating an expert gives it, criterion by
  criterion: the precision and the representativeness of its inventory values
  and of the datasets it includes, and the representativeness of its data
  connections, each from 1.0 to 4.0 by halves or 5.0, the last three "not
  applicable" too for a process linked to no other dataset. It is set with
  `setQualityRating` on a process, or `qualityRating` when one is written
  (`set_quality_rating` in the assistant tools and in pyvolca), and read back as
  `qualityRating` (`ActivityDetail.quality_rating`, wire revision 153). An ILCD
  export writes a complete rating in the data quality rating extension of the
  format, and the ILCD reader reads it back; a rating left incomplete, or a
  format with no place for it, is said in the export's notes. A primary profile
  of the Environmental Footprint 4.0 states no quality in its review, whose
  ratings the export writes "Not applicable"; a process rated 5.0 is written
  with its rating, and the notes warn that an EF checker may refuse it.
- A resource that states no subcompartment can be filed at the one where the
  same database files it, for every process that exchanges it
  (`setSubcompartment` at `POST /db/{db}/flows`, `set_subcompartment` of the
  assistant tool `edit_flows` and of pyvolca's `Client.edit_flows`). Its
  exchanges go to the flow of the same name, medium and unit filed there, which
  reads the factors an impact category writes only at that subcompartment, so
  scores may move. The change is kept in the database's history. A database
  whose journal holds such a change needs an engine of this release or later
  (wire revision 147).
- Say why two processes' scores differ: for one impact category, the gap split
  onto their lines, each line's part split into what its amount and what its
  supplier changed, and a supplier's part opened as the same split between the
  two suppliers. Through the API (`GET
  /db/{db}/activity/{process}/score-difference`), the MCP tool
  `explain_score_difference` and pyvolca's `Client.explain_score_difference`
  (wire revision 151).
- The quality report names a resource that states no subcompartment while the
  same database files it at one: "Coal, hard" with no subcompartment beside
  "Coal, hard" "in ground". An impact category that writes the resource only
  there gives those lines no factor, and the engine does not guess the
  subcompartment for them (`resourcesWithoutSubcompartment`, wire revision 146).
- A flow that reads no factor although the method writes its substance under a
  synonym, where the flow reads, is now named: in the log when a database and a
  method collection are loaded, and among the `probableMisses` of a score, with
  what it would add to it. Each miss also carries `writtenAs`, the names the
  method gives the substance (`ProbableMiss.written_as` in pyvolca, wire
  revision 150).
- A database's package for another Volca, uploaded to another engine, makes
  the database again with its history. Each database it was written on is
  found by its release, else by its name; when the engine lacks one, the
  upload is refused and names each database to upload first. The database is
  registered, not loaded: loading it replays its history, and it links only to
  the databases found. The page of the database says which database stands
  for each one asked, including a release other than the one it was written
  on (`arrival` in its status, wire revision 152). The package now names each
  database by the name it had where it was packaged.
- A database written or changed in Volca has a package for another Volca, `POST /db/{name}/package` (wire revision 149), which makes it again with its history: its journal of changes, `journal.jsonl`, byte for byte as the engine wrote it, its changes report, and the relink mapping it is loaded with, if any. It holds no data written in a format: a software reads the export, Volca reads this. Its description says what the journal replays on, nothing for a database written from an empty one, or the files of the original, named with its release, its system model, the division of its multi-output processes and the digest of the patches applied to them, and the engine that packaged it. Saved scenarios do not travel in it, and its first page and description say so when the database holds some. It names no main entity, so an engine that reads packages of data refuses it rather than take the journal for data. A database that records no change, or one divided by a system model, has none: each database says why as `packageRefusal`. The journal keeps each change's author account as the server in front sent it. An export for a software no longer carries the journal.
- An ILCD export of a database read without allocation now writes the
  aggregated dataset and the life cycle model of a process whose chain runs
  through a block of several products kept whole, where it refused them. The
  chain is computed with the block divided by the shares its file states, so
  a reader dividing the package the same way finds the same inventory. The
  model holds the whole block, once for each of its products the chain buys,
  as many times as the chain runs it. The block declares that its shares are
  assigned explicitly, and every line its products share states each
  product's share, since a reader dividing a block line by line otherwise
  gives a line with no share whole to every product.
- The EcoSpold 1, EcoSpold 2 and SimaPro exports write the distribution each exchange states for its amount, so another tool can run its own Monte Carlo on an exported database. Where the format has no place for it (a SimaPro product row, a SimaPro triangle peaking off its amount) the line is written at a fixed amount, and the export notes say so; EcoSpold 1 lines of one flow merged into one keep the distribution they share, and state none when they differ.

### Changed

- A database no longer loads while a database it depends on is not loaded, or a release it requires has no database loaded here: its lines would have linked to another database holding the same process, or to none, and its scores changed without a word. The refusal names each one missing and what to do: load it, upload it, or accept another release in its place.
- A calculation whose chain runs a process the allocation gate refused (a
  block of several products kept whole, or one missing a share) is refused,
  naming that process and why. Such a process has no column, so the result
  left it and its upstream out without a word: a process buying milk from a
  dairy kept whole, or its cream, was scored without the dairy. The chain of
  a database taken from is checked too. Agribalyse 3.2 read under
  `declared` refuses no process.
- A database another one depends on can no longer be deleted: the other would no longer load. Take it out of their dependencies, or delete them, first.
- A method that states, for a factor, a CAS number that is not one (a `0`, a
  wrong check digit) keeps that text, for the collection to show and export,
  but the text no longer joins the factor to a flow stating the same one. A
  patch of the configuration, or a change asked through the API, whose `cas`
  selector is not a CAS number is refused with the reason, instead of matching
  nothing; a blank one is refused too, instead of reaching every factor the
  other fields select. A table of substances refuses one as a key, naming its
  line.
- A flow whose source states a CAS number that is not one (a `0`, a wrong check
  digit) keeps that text, for the quality report and the search to show, but
  the text no longer acts as a number: it matches no factor, no export writes
  it, and it gives way to a valid number another dataset states for the same
  flow. Every export now says which such texts it leaves out. Caches rebuild at
  the first load.
- A flow that a method category's own ILCD package defines now reads only the factors that name it by its identifier. Where the category writes none, the flow counts nothing there, as the package's author published, instead of borrowing another flow's factor through its name, a synonym or its CAS number. A database whose flows come from that package now scores what the package's publisher computes, to within rounding. A database with its own flow identifiers is not affected, and neither is a category read from a factor table, a CSV, an openLCA package or added by hand. `explain-cf` says when this rule declined a factor.
- A method that writes the place in the name of its factors, as a SimaPro
  method does ("Ammonia" at 3.02, "Ammonia, FR" at 0.857), now gives an
  "ammonia" line that states FR, or a place within FR, the French factor,
  whatever its process's place. It took 3.02 before, as it still does on a
  line that states no place, even in a process at FR: a database whose lines
  leave their place to their process scores as before. A line that states a
  place the method names no factor at, for a substance it names places for,
  reads the factor without a place, and the log counts those lines. A line
  that states its own process's place now stands apart in an inventory, with
  its `location`, and an aggregated ILCD dataset writes that place on its
  line; summed over those rows, an inventory can differ from before in its
  last digits.
- A flow whose name ends in a place, such as "Ammonia, FR", is now read in
  that place on every line that states no place of its own, or the globe,
  whichever process emits it: in an inventory it is the same row as an
  "ammonia" line stating FR. Under a method that locates its factors, such a
  flow took France's factor when the method's line reached it by name, but
  its process's place when it reached it by its CAS number; both ways now
  give France's. A place the method does not locate is read at the wider
  places the geographies table gives it, nearest first, on both ways: a flow
  named after a North American grid region reads the United States. A name
  ends in a place only when its last part is a code of the geographies table,
  or one whose part before a hyphen is ("ES-CN").
- An export renamed after another list of flows keeps the place a flow's name
  ends in. "Ammonia, FR" is looked for as "Ammonia" when nothing but its CAS
  number reaches a target under its whole name, and the renamed lines that
  state no place, or the globe, now state FR, where scoring read them. A
  target named after another place is no longer taken ("Ammonia, DE"). The
  flow keeps its name when that place cannot be written: in a format that
  writes no place on an elementary line (EcoSpold 1 and 2, SimaPro), for
  `GLO`, or when a line of it states another place. It used to be renamed
  by its CAS number and lose its place. The renaming report gains a
  `name_place` column.
- A CAS number is read the same way wherever it is checked: valid, invalid or
  absent. The quality report and the EcoSpold 1 export accept the spellings of
  a correct number that sources use (a zero-padded registry, blanks,
  typographic dashes), and the export writes it in its canonical form. A `0` is an error of the source, not a missing number: the quality
  report flags it, and the export leaves it out and says so.
- The quality report says why a CAS number is invalid: the shape it should
  have, or the check digit its other digits call for.
- The `process-from-document` skill now writes what the document says about each process into its documentation: the technology, the years the data were collected, the place they come from, and the document's own reference (authors, year, title, table and page), with the first and last year of the period the data stand for. A section the document says nothing about is left out, and the answer names it.
- An ILCD export that declares an Environmental Footprint profile writes a line's location only when the Environmental Footprint takes it as the region of a flow (its regionalisation list, which has neither RER nor GLO). The engine writes there the location of a line's supplier, which the profile refused on almost every line. A note names the processes concerned.
- The ILCD export no longer refuses a database whose processes carry final wastes, as databases read from SimaPro do: it writes each as an elementary flow filed under "Final waste flows", with its subcompartment beneath, as openLCA writes the final wastes of a SimaPro database. An ILCD method export writes a characterization factor on a final waste the same way. A final waste whose identifier is also a waste flow is still refused anywhere but given out by an LCI result.
- The ILCD reader places the elementary flows openLCA files under a SimaPro section then the subcompartment ("Emissions to air" / "high. pop.", "Resources" / "in ground", "Final waste flows" / "unspecified"), which used to load with the subcompartment taken for the medium and no characterization factor. Every reader now takes "Final waste flows" as the name of the final waste medium: a Brightway table or a method that names it so places the flow as a final waste, and identifies it as one, where it used to leave it without a compartment.
- An ILCD export writes a line's comment of more than 500 characters cut to the 500 the format allows, ending with an ellipsis, and keeps the whole text in the line's extension slot, where the engine reads it back. Other tools show the cut comment. A note names the processes concerned. The files now pass the schema on these lines.
- An ILCD export with life cycle models now writes a model for a process whose own chain uses its product: the process takes part once, its reference flow free, and a second instance of it makes what the chain uses. In such an export, the lines a process takes of one product from one supplier are written as one line, their amounts and formulas added, since a model's connection could not tell them apart; a note names the processes. The process a model is made for makes, in its first instance, the one unit its aggregated dataset states. Two lines of one flow from different places no longer refuse a model, the connection naming the place.
- Rewriting a process (`replace_activity`) keeps the documentation, classifications, dates and years it had, which a rewrite used to erase without a word.
- An export renamed after a method collection read from an ILCD package now also takes the package's emissions and resources no impact category characterises, asked after every target the export names. A flow every target passes on can be renamed into one of them; a flow renamed before keeps its target, and the renaming report names that list in `target_list`.
- The name is now written Volca, no longer VoLCA, whose capitals read as
  initials to spell out. It changes in every message and page, and in what an
  export signs: the banner of a SimaPro CSV file, the `generator` and the
  contact person of an EcoSpold 1 dataset. Files exported under the former
  name are read as before. In pyvolca the error is `VolcaError`; `VoLCAError`
  still names the same class, so a script that catches it needs no change.
- A database written in Volca from an empty one no longer calls itself modified from itself: its `CHANGES.md` and its package say it was written in Volca, cite no original and name no publisher it is not endorsed by. Its export alone (`"metadata": false`) is no longer refused, since it modifies no one's data; a copy of it still names it as its original. A database's `modification` names that original as `original` (wire revision 148).
- Loading a database from its cache no longer walks every value it has just
  read a second time. A large database reloads about 0.1 s faster.
- The search for suppliers in other databases, which runs on every load from
  the cache, reads each process's lines once and skips its elementary flows.
  A large database reloads about 0.08 s faster, with no more memory.
- Loading a database from its cache no longer builds its supplier index a
  second time when it checks its links to the other databases loaded. A large
  database reloads about 0.2 s faster, as fast as in 0.19 again.

### Removed

- The `X-Volca-Export-Warnings` header of the exports, deprecated in 0.20.0:
  read `X-Volca-Export-Report`, which gives each note with its level. Wire
  revision 155.
- Asking for an export's package by name, `"package": "ro-crate"` (API) or
  `--package ro-crate` (command line), deprecated in 0.20.0: an export comes
  with its metadata unless it asks otherwise, so leave it out. A request that
  still names it is refused. pyvolca's `package` argument keeps working. Wire
  revision 155.
- The `percent`, `formula` and `by` of a `share` marked `"byLine": true`, which
  said 100 % and nothing else: read `byLine` first. Wire revision 155.

### Fixed

- Extensive non-irrigated arable land no longer reads the factor of intensive
  arable land. A German synonym written for both intensities joined them into
  one class, and the matching then kept the larger of the two factors. The
  registry no longer bridges that synonym: it names neither intensity, and each
  flow reaches its factor by its own name. Built-in data version 22.
- A flow written into a database in the first seconds after it was created or loaded now reads its factor at once. It used to read none through a synonym or the region its name ends in until the database was loaded again: `Water, river, TR` took the world factor of water use instead of Turkey's, and `Energy, from peat` counted nothing in fossil resource use.
- A score reads the flows of the database it is asked of before those of the
  other loaded databases. A flow two databases declare was read as the first
  one in alphabetical order describes it, its CAS number included.
- The dependencies the engine keeps for a database, those picked on its setup
  page and those found by linking, now live in `uploads/dependencies.toml`,
  beside the uploaded databases they speak of. A host that keeps only the
  uploads between two starts used to lose them. An engine that finds only the
  file an earlier release wrote at the top of the data directory reads it, and
  moves it at its first change.
- The Docker image builds from source again: it now takes the dependency choices of the engine's own build, so it no longer asks for the BZip2 headers that the zip library wants unless told not to.
- Under the JRC EF 3.1 method, the land use EcoSpold 1 sources write is no
  longer left out for urban and traffic areas, mosaic agriculture, natural,
  tropical and normally managed forest, organic crops and pastures, and
  diverse-intensive arable land. Each name now reaches the factor the adapted
  EF 3.1 method gives it. An organic wheat grain scored -1004 points of land
  use, counting the conversion from pasture but neither the arable land nor
  its occupation; it now scores 101 points, where the adapted method, which
  has no country factors, gives 42. Built-in data version 21.
- An EcoSpold 1 file written by Volca and read back no longer gives its processes documentation nobody wrote: the period and the source Volca makes up because the format wants one, and the name of the place it writes as a code.
- An EcoSpold 2 export writes the comment of a process inside its activity, where other software looks for it.
- Land converted from urban/industrial fallow now reads its factor under the
  JRC EF 3.1 method. The registry bridged the name of the conversion to that
  land, "Transformation, to urban/industrial fallow (non-use)", but not the
  one from it, which then scored nothing: a field cleared from degraded land
  in China counted the arrival of agriculture (+683 points per m²) without the
  departure from fallow, which the method credits. Built-in data version 24.
- An export that names its elementary flows after a method collection read from ILCD now gives each flow the unit of the flow itself, not the unit of the indicator that charges it, so it renames them: an Environmental Footprint package used this way renamed eleven flows of a background database of some twelve thousand processes, and now renames more than sixteen hundred.
- An avoided product is written to ILCD as an input of the opposite amount, as
  the EcoSpold exports write it. Written as an output, it read back as a
  coproduct with no share, and the process was refused.
- An export now counts the coproducts of a block kept whole among the makers
  of their product, as the reader does: an input buying that product from
  another process is written with the place that tells the two apart, rather
  than read back from the block.
- An ILCD export moving a line into its flow's unit moves its price and
  masses with it, which are stated per unit of the line. A price per gram on
  a line rewritten in kilograms weighed its product a thousand times too
  little.
- Reloading a database from its cache, which had become slower in 0.20.0, is
  quicker again: the inputs of each process are found without rebuilding
  every one of its elementary flow lines. On a large database, most of the
  slowdown is gone.
- `get_characterization` and the coverage report no longer show a factor the score never applies. A line was listed for every flow bearing its name, whatever its compartment: `Water, river` stating no subcompartment was shown the "in water" factors of river water, and `Energy, from peat` filed as biotic the factor of peat in ground, while both scored 0. The MCP tool and the REST route now list the same pairs.
- A database directory is now loaded as the format it is shown as. A folder of EcoSpold 1 files with an unrelated CSV beside it was loaded as SimaPro CSV, and a SimaPro export with an unrelated XML file beside it was shown with no format; an EcoSpold 1 file written in Latin-1 is also recognised.
- When the configured geographies file cannot be read, a database now links
  to the same suppliers at load and at every later relink, so its scores no
  longer change after a relink. Every linking step now runs with no location
  hierarchy, as the warning says, where loading used to bring the built-in one
  back.
- An openLCA export of an EcoSpold 1 database that came from openLCA now writes its own products as openLCA identifies them, on each process and on every line one of its processes supplies. Its processes already carried openLCA's identifiers, so the package names what the database openLCA holds names: imported beside it, it merges rather than doubles its products, and a database built on it links to either. The EcoSpold 1 reader keeps whether a process's file states it an infrastructure process, as a classification, since openLCA's identifier hashes it, and the identifier of a process tells whether openLCA hashed its location as the file wrote it or as its code.
- An openLCA export of a database built on an EcoSpold 1 database that came from openLCA now names each product it buys from it as openLCA does, so imported beside that database in openLCA, its lines link to their providers. openLCA identifies such a product by its category, subcategory, name, unit, location and infrastructure flag, and the supplier's own identifier says how openLCA spelled them. The export notes name the suppliers whose spelling is assumed, those that keep the engine's identifier, and say that a line buying a treatment stays a bought product.
- An openLCA export now writes its units under the identifiers every openLCA database holds them by, rather than in unit groups of its own. Imported beside a database that already holds the flows it buys, such as a background database, its lines now read in a unit of those flows, where almost none did. A unit openLCA names otherwise (`p` as `Item(s)`) or lacks is said in the export notes. The units come from the openLCA reference data, licensed CC BY-SA 4.0 and credited in `NOTICE`. Built-in data version 23.
- A database made again from a package for another Volca is shown by the name
  typed at its upload, not by the identifier made of it.
- Comparing two databases recognizes a process that kept its identifier and changed names. In an EcoSpold 1 or SimaPro database the identifier of a product is made from its name, so a process renamed with its product was listed as removed and added, and each process buying it as losing one input and gaining another. Now a process whose activity makes one product is listed once, as changed, with its old and new names, and the processes of its database that buy it are not listed for it. The new values `SameActivityId` (how two processes were paired) and `SameSupplier` (how a line was found again) say so (wire revision 144).
- A flow or synonym cache that cannot be used or saved is now named in the log with the reason, where it was set aside without a word: a cache that cannot be written, for instance, made every start reread the files and nothing said why.
- A method that locates its factors, such as the EF 3.1 package of the JRC for
  water use, land use, acidification and terrestrial eutrophication, now reads
  an elementary exchange at the place its line states, not at its process's.
  A process at `EU+EFTA+UK` that lists its emissions country by country was
  scored as if every country were the process's region: on the JRC's own
  representative products, water use came out 55 % above the published
  result, land use 14 % below, and both now match it. Such a line stands apart
  in an inventory, whose flows carry a new `location` field (wire revision
  142), and an aggregated ILCD dataset writes it on its line. An EcoSpold 1
  elementary exchange that states no place no longer takes its process's
  place as if stated, so a process moved elsewhere takes its emissions with
  it.
- A SimaPro CSV export whose header lines were cut away, so that it starts on its first `Process` block, is shown as SimaPro CSV, where it was shown with no format, and still loads now that the same check decides both.
- A distribution a source states for another amount than its line's is now
  read through its own centre: a part of a line split among several
  suppliers keeps the distribution of the whole line, and an amount a
  formula recomputes keeps the distribution of the value first written. A
  lognormal keeps its geometric deviation, a normal the ratio of its
  deviation to its mean, a triangle's bounds are divided by its mean and a
  uniform's by its middle. Such lines used to keep a fixed amount
  (lognormal, normal), or to be drawn around the wrong value (triangular,
  uniform), up to thousands of times their amount. A distribution an
  author states for another amount is refused, bounds included.
- Loading or unloading a set of flow synonyms now reaches the databases
  already loaded: a process of one of them can supply a link the set makes,
  without reloading it.
- A flow named with its region reads the factor its method writes under a
  synonym even when the database holds no flow of that name without a region.
  Turbined water named only `Water, turbine use, unspecified natural origin, RER`
  (or any other region) read no factor of the JRC's EF 3.1 package, while the
  water released read its own: the water use of hydropower and nuclear
  electricity came out strongly negative.

## [0.20.0] - 2026-12-04

### Added

- The contributing processes and flows of an impact category can stop at a
  share instead of a number of rows: `cover_percent=80` lists them, largest
  first in absolute value, until they cover more than 80 % of the sum of
  absolute contributions, which is how the PEF method picks the most relevant
  ones. Every row of a list of contributions also gives that share and the
  running total, beside the signed share it already had. The lines of a
  database whose licence keeps its detail count in that sum (wire revision
  125; `cover_percent` in pyvolca's `get_contributing_flows` and
  `get_contributing_activities`).
- A third skill is built in: `process-from-document` turns a life cycle
  assessment report, a research paper or a picture of an inventory table
  into processes of a database. It writes every level of the chain the
  document gives, from upstream to downstream, links each input to a
  supplier (a named proxy when none is closer), names the document as the
  source in each process's description, and creates an empty database of
  one's own to write into when the person names none, or names one that
  takes no writing.
- A group can keep the emissions of a substance: "all the nitrous oxide",
  "the methane", or "the nitrous oxide of the fields" when a group names both
  processes and a substance. The substance is read as that substance (by the
  flow's name, a synonym, a chemical formula or a CAS: `methane` takes fossil
  and biogenic methane, never dichlorodifluoromethane), or, when asked, as any
  flow whose name contains the text; a compartment (air, water, soil,
  resource) narrows it or stands alone. Such groups split each process's own
  emissions, one emission going to the first group that takes it, so the
  groups and the rest still add up to the score. The whole-chain reading
  refuses them, and a request that names no reading reads them this way.
- The flows of one group, or of the rest, heaviest first, by a POST to the
  `group-flows` route and the `get_group_flows` tool.
- The groups a flow could start, by `candidate_flow` on the
  `group-candidates` route and the `get_group_candidates` tool: the
  substance in its compartment, then in any, then by its CAS. Wire revision
  122.
- An EcoSpold 1 dataset of several products is divided by its allocation
  keys. When every product takes one fraction of every line it shares, that
  fraction is the product's share, and a reading that keeps the block whole
  keeps it to price the products. When the fractions differ from line to
  line, each line is divided by its own fraction. A line no key gives a
  product counts 0 for it, and the load says so. A key that names no line,
  a line twice, or no product leaves the block whole, and the load says why.
- A dataset that names no reference product but lists allocated products
  takes the first of them that makes something as its reference, and the
  load says which.
- An input that buys a coproduct of a block kept whole, by the block's
  dataset number, is linked to that block.
- A database whose inputs are supplied by another loaded database now exports
  as EcoSpold 1. Each such input is written under its supplier's activity
  name, place and unit, so a reader holding that database beside the file
  links it there. The export refuses an input whose supplier states no place,
  makes another product under the same activity name and place, carries the
  name of a dataset of the file, or makes its product in a unit the input
  does not convert to.
- The EcoSpold 1 export writes a block of several products kept whole as one
  dataset with its allocation keys: one per product, at its share scaled to
  100 %, weighed by the prices the products state and failing that by the
  shares they declare, which the export says it replaces. Read back, the
  block divides by those shares, and its buyers are linked to it again. A
  block nothing weighs is written without keys, and the export says why; an
  input buying one of its coproducts is refused.
- A coproduct of a block kept whole has a number of its own in that block,
  which its buyers quote: a dataset buying two products of one block states
  two numbers, and two blocks making one product are told apart. Reading
  EcoSpold 1, such a number links the input to the process making the
  product, the block kept whole or the piece cut from it.
- One flow stated on several lines of a dataset and bought from one supplier
  is exported as one line of their total, and the export says so.
- A database can be exported with its emissions and resources written under the names
  another piece of software knows: those of a list of flows the configuration
  names, of a loaded database, or of a loaded method collection. Each flow
  takes the name of the one flow of that list it is the same substance as, in
  the same place or in a place that contains its own. When several qualify at
  its own place, the one spelt as the flow is taken, if only one is, then the one whose place is
  spelt as the flow's, if only one is; a flow
  that has none, or several otherwise, keeps its own name. A quantity is converted into the unit of
  the flow it takes, through the density scoring uses when the two units
  measure different things (water written in kg, for a flow in m3). The report on every flow
  (`FLOW-RENAMING.csv`: the name it took or why it kept its own) comes with
  the export, in the `ro-crate` package or in a zip holding the two. On the
  command line: `database export DB --flows-like flow-list:NAME`
  (or `database:NAME`, `method-collection:NAME`). A configuration names its
  lists in `[[flow-lists]]` entries (`name`, `path` to the master data file of
  the flows or to an openLCA JSON-LD package of them, `description`). Wire revision 131: `flowsLike` on
  `POST /api/v1/db/{name}/export` (`{"flowList": name}`, `{"database": name}`
  or `{"methodCollection": name}`), and `GET /api/v1/flow-lists`, which lists
  the configured lists by name and description.
- Both exports send the `X-Volca-Export-Report` header: each note of the export
  with its level (`refused`, a reader that checks the format may refuse the
  whole file; `unlinked`, flows the reading software will not link; `changed`,
  the file says less or differently than the source), its sentence, the first
  ten items it concerns and how many it concerns in all. Refusals come first;
  every note gets its sentence before any gets its items, and notes are left
  out, and counted, only when even their sentences no longer fit. The CLI
  reads it, and pyvolca surfaces each note as an `ExportNoteWarning` carrying
  its level. Wire revision 134.
- An ILCD or openLCA export names the activities of several products it splits
  in one note, the first ten and how many, rather than one note each.
- A flow search finds a substance however the database names it. Typed whole,
  a chemical formula finds the flows of that molecule (`N2O` finds a
  database's `Dinitrogen monoxide`), a name the synonym registry gives the
  same substance finds it too (`nitrous oxide`), and so does its CAS number,
  padded or not (`10024-97-2`, `010024-97-2`). A formula reaches every flow of
  the molecule: `CO2` finds fossil, biogenic and land-use carbon dioxide
  alike. The flows that are the substance come first, ahead of the names that
  only hold the text (`N2O` is also in the names of `LiMn2O4` battery
  products). Only the whole query is read these ways: `N2O emission` finds
  by its words alone, as before. The engine carries a short list of formulas,
  used when no `chem-synonyms` file is configured, or when the configured
  file is missing, which startup reports; the suggester of missing factors
  reads it too. Built-in data version 17.
- An assistant over MCP gets `get_flow_activities`: the processes on one side
  of a flow, counted, the first fifty listed. Wire revision 121.
- A compartment table can write a third kind of row, `within`: the first place
  is part of the second, as a lake is surface water. Scoring reads it as an
  `if_absent` row, so no score changes. The built-in table now writes five of
  its six `if_absent` rows this way (lake, forestry and industrial soil, and
  the two long-term places); groundwater, which only borrows surface water's
  factor, stays `if_absent`. Built-in data version 19.
- The contributing flows of an impact category can be gathered by substance:
  `by_substance=true` adds up the flows of one name and one medium, so fossil
  carbon dioxide to urban air, rural air and the stratosphere make one row,
  with the identifiers of its flows and their sub-compartments. The shares and
  `cover_percent` then read the rows gathered. Names are compared with their
  case folded, so two databases that spell a substance differently keep two
  rows (wire revision 126; `by_substance` in pyvolca's
  `get_contributing_flows`, the rows in `top_substances`).
- A score can be split between groups of processes, such as transport,
  electricity or fertilisers, wherever they sit in the supply chain. Each
  group is a name and a filter on the process name, the product, the location
  or a classification; a process goes to the first group it answers, and the
  activity asked about goes to none. Two readings are offered: by default a
  group counts the whole chain below the first of its processes met, and
  `own` counts only its processes' own emissions. Every impact category comes
  at once, and the groups, the rest and the databases whose detail is withheld
  add up to the score. A second request lists the processes of one group, or
  of the rest, heaviest first. Both are `POST` routes, `groups` and
  `group-members`, and an assistant over MCP gets them as
  `get_group_contributions` and `get_group_members`.
- A classification filter can be written `starts-with`, or `not-starts-with`,
  so that a code and everything below it are found together: `starts-with 49`
  finds `4923:Freight transport by road` and not `1049: …`. Search,
  deletion by selection and classification presets read it too. Wire revision 119.
- Groups come made ready for the classification systems a database carries:
  transport, electricity, heat and fuels, fertilisers, pesticides,
  agricultural machinery, infrastructure and waste by CPC code, and
  transport, energy and waste treatment by SimaPro category type. The
  `group-sets` route lists the sets a database's processes can answer, the
  first being the one to open with.
- From one process of a split, the engine proposes the groups it could start,
  narrowest first: its product, then each level of its classifications, such
  as `CPC 6511`, `CPC 651`, `CPC 65`, or `Transport\Road`, then `Transport`.
  Each comes with its part of the score once added at the end of the groups,
  how many processes it takes and the products of the heaviest; a group that
  takes nothing, or the same processes as a broader one, is left out. It is a
  `POST` to the `group-candidates` route, and an assistant over MCP gets both
  as `list_group_sets` and `get_group_candidates`. Wire revision 120.
- The `web_url` of `get_group_substances` opens the groups page on its Sankey
  diagram.
- A score split between groups can be split again by substance, every group
  at once, by a POST to the `group-substances` route and the
  `get_group_substances` tool: which groups emit the nitrous oxide, which the
  fossil carbon dioxide. The eight substances weighing most over every group
  are named, one substance being one name in one medium whatever its
  sub-compartments; each group and the rest give each of them a part, and
  every other substance together. A group's substances add up to its part,
  and the groups, the rest and the databases whose licence keeps their detail
  add up to the score, as on the `groups` route. Wire revision 128.
- The Groups page writes and reads groups that keep a substance: a line
  unfolds to its heaviest substances as well as its processes, and "Group
  like this" next to a substance of the rest offers the groups it could start.
  The groups tools now link to the page for such a split too, in own
  emissions.
- An assistant that splits a score between groups over MCP, with
  `get_group_contributions` or `get_group_members`, now gets a `web_url` too.
  It opens the web app's Groups page on the same split: the list of groups
  and the reading are in its address. There is none when long-term emissions
  are left out, since the page counts them and would show other totals.
- An empty database of one's own can be created, to write processes into when
  no database at hand takes writes: an assistant does it with the MCP tool
  `create_database`, a program with `POST /api/v1/db/{newName}/create` and the
  body `{"depends": [...]}`, or pyvolca's `create_database()`. It holds no file:
  its processes are the ones written into it, kept in its journal and back
  after a restart, and their suppliers come from the loaded databases it
  depends on, at least one. It counts against the hosting quota as a copy
  does, and is deleted like any other database of one's own (wire revision
  129).
- An assistant can now create processes in a database of your own, with the
  `create_activities` tool, as HTTP and the command line already could. It
  can leave out the amount of a line it does not know: you type it in a form,
  as when it adds a line to an existing process, and the history marks that
  line "typed by the user".
- An assistant whose client shows forms now asks you to accept a database's
  terms of use in a form: the terms in full and an accept button. The tool you
  asked for runs once you accept. The assistant can no longer accept them for you, not
  even through `accept_terms`. Other assistants show the terms in the
  conversation, as before.
- The MCP server now serves skills to assistants that read them (MCP
  revision 2026-07-28, skills extension): instructions an assistant loads
  when a question calls for them. Two are built in: `carbon-footprint`, the
  climate change score of a product with its fossil, biogenic and land use
  parts, and `pef-hotspots`, the most relevant impact categories, processes,
  and emissions and resources of a product under the PEF 80 % rule. A
  configuration adds its own with `[[skills]]`, or replaces a built-in one
  by giving its name.
- A fourth skill is built in: `method-from-publication` builds an impact
  assessment method from its publication (a report or a paper in PDF). It
  keeps the impact categories the publication lists, copies every factor
  as its tables print it, has the engine apply each multiplier (a
  reference factor, the share of an element in a compound, a correction
  the publication applies to some flows), writes one category at a time
  into a method collection of one's own, and checks each against the
  flows of the database, saying which factors reach none.
- A method collection can be built from a published report, one impact
  category at a time. An assistant creates an empty method collection of its
  own with the MCP tool `create_method_collection` (over HTTP,
  `POST /api/v1/method-collections/{newName}/create`), then imports each
  impact category with `edit_method_categories`, whose new op `import` reads
  one category and its factors from the method CSV text of the `csv` field. A
  text that cannot be read as written is refused, each defect named with the
  lines it is on, and nothing is recorded; a flow unit the engine's unit
  table does not know is such a defect, where scoring would have counted it
  as the base unit, and so is one it spells otherwise (`KG` for `kg`). The
  collection is kept in its journal alone:
  the list of method collections gives it the path `"journal"` and the format
  `"Journal"`. After a restart it is not loaded; the new MCP tool
  `load_method_collection` loads it again. pyvolca creates the collection with
  `create_method_collection()` and imports a category with
  `import_method_category()` (wire revision 130).
- An export can name its emissions and resources after several targets, asked
  in order: `flowsLike` takes an array, and `--flows-like` can be given more
  than once. A flow takes the first target that gives it exactly one candidate
  it can be written in; two candidates in one target keep its name. The report
  on every flow says which target renamed it (`target_list`, by its kind and
  name) and which it passed over and why (`passed_over`). A target never takes
  an identifier an earlier one gave another flow, and a unit two targets name
  alike is written once. Wire revision 133: an engine of an
  earlier revision still reads a request naming one target.
- An activity's impacts, and the `score_activity` tool, take `top_flows`: how many top contributing flows each impact category lists, 5 when left out as before (or the instance's `max_top_flows` when lower), 0 for none; `max_top_flows` now bounds them as it bounds a batch. Without them the answer is a fraction of the size, small enough for an assistant to read whole when it takes the flows from `get_contributing_flows` (wire revision 127; `top_flows` in pyvolca's `get_impacts_batch`).
- The `score_activity` tool says what each impact category weighs in each weighted score, signed and in absolute value with a running total, so a reader keeps the categories that make 80 % of a single score without computing it, and names each line its `exchange_contributions` split by, so no second call is needed to read them.
- A database can be exported under the names of SimaPro's substance list: a
  `[[flow-lists]]` entry may name the CSV SimaPro exports, or a zip holding it.
  Each emission and resource keeps its own subcompartment, written as SimaPro
  writes it, and one SimaPro has no word for keeps its source name. Built-in data version 20.
- A configuration can name the software an export is written for, in
  `[[software]]` entries: its `name`, the `formats` it reads (by the keyword an
  export names them by, the first being the one proposed), the `flow-list` it
  links its emissions and resources to, and a `description`. The configuration
  is refused at load for a format the engine does not write or listed twice, an
  empty list of formats, a flow list no `[[flow-lists]]` entry names, or two
  entries of one name. Wire revision 132: `GET /api/v1/software` lists them in
  the order written.
- An assistant adding a line to a process can leave its amount out when it
  does not know it. If its client shows forms, you type the amount there and
  the edit goes through; the history then marks that line "typed by the
  user", so a figure you gave stands apart from one the assistant proposed.
  The assistant is told which amounts you typed, so it does not take them for
  figures it made up.
  Other assistants are told which amounts are missing and to ask you for
  them. Lines added over HTTP still need their amount.
- An assistant changing the amount of a line that exists can leave the new
  amount out when it does not know it, for instance a figure you measured.
  You type it in the same form as for an added line, which shows what the
  line holds now; the history marks the change "typed by the user". Other
  assistants are told which amounts are missing and to ask you for them.

### Changed

- A calculation that adds up a process's supply chain is refused when the
  chain reaches an input that only a database not loaded would supply: a
  product no loaded database makes under that name, unit or location, a link
  to a database not loaded or to a process it no longer holds, or, in a
  database that declares a dependency, a process nobody ships. Scores,
  contributions, groups, sensitivity, reduced models, inventories and the
  supply-chain, biosphere and consumption aggregates answer 422 with a
  sentence that starts "Refused: the chain of" and names the largest of those
  inputs; the supply chain, the graph and the direct aggregate still answer
  and name them all. Loading the database that supplies them lifts the
  refusal. Before, such inputs counted as zero.
- The inputs a publisher left unsupplied on purpose (a dataset its release
  did not ship, a link a curator declined, a waste without a treatment) still
  count as zero, and every answer still names them.
- A batch of scores lists the refused processes in `refused`, beside
  `unsolvable`, and scores the others. The computed quality report counts
  them with the processes that have no score.
- A database is listed as partially linked only when some input it asks for
  would refuse a calculation, so the list and the refusals agree.
- The `compute_sensitivity` tool scores through the databases the chain
  reaches, as the sensitivity route does, instead of the root's database
  alone.
- Wire revision 124; pyvolca raises `ChainRefused` and lists a batch's
  refused processes in `BatchScores.refused`.
- A database's dependencies are now a choice the engine keeps. Added or
  removed on the setup page, or set by a mapping relink, they hold at every
  later load, after a restart too, whatever else is loaded. A database that
  names none links, as before, to every database loaded beside it, and the
  engine keeps the ones it draws an amount from: an input of zero, which
  EcoSpold 2 datasets keep, makes no database a dependency. They are kept in
  `dependencies.toml`, in the data directory.
- `depends` in the configuration now names the databases a database links to,
  and no other: a supplier found in another loaded database is no longer
  linked.
- A database's matrix cache is no longer thrown away because it has inputs
  unresolved while other databases are loaded: it is linked again within its
  dependencies, without reading its source files.
- A database export is now a zip holding the file and its metadata: the file at
  the zip's root, its licence and the databases it was built on in
  `ro-crate-metadata.json`, every note of the export in `EXPORT-REPORT.json`, and
  a page to read first, `ro-crate-preview.html`. The download is named after the
  database, the day and the software it is for (`mydb.2026-12-01.brightway.zip`),
  and memory no longer grows with the package. The file alone takes
  `"metadata": false` (API), `--without-metadata` (command line) or
  `metadata=False` (pyvolca). An engine at wire revision 134 or earlier does not
  read these packages.
- When an export comes with its metadata, its headers say what is wrong, one
  sentence per note without the items it concerns, then, when a note names any,
  send the reader to `EXPORT-REPORT.json` in the zip. The command line and
  pyvolca end the notes with that line. The file alone keeps the first ten items
  of each note in the headers, since nothing else in the answer names them.
- A database whose dependency declares no release is now packaged rather than
  refused: the description names that dependency without a version. An engine
  reading such a package checks none of its links, links it to every database
  loaded as it would the file alone, and says so once on upload.
- The method CSV has an optional `location` column, after `substance;compartment` like `cas` and `unit`. A factor written for one location keeps it in its own column, and a regionalized collection exported to CSV and read back now gives located factors, where it gave factors named `Water, FR`: the scores of such a re-import can move. A file with a `location` column is refused by an engine older than this one ("unknown key column"); a collection without located factors is written exactly as before.
- In an EcoSpold 2 database, a process now carries the classifications of its
  reference product, such as its CPC and HS codes, on top of its own ISIC
  class; the product's wins on a system both name. Filters by classification
  find processes by CPC code, the list of a database's classifications grows,
  the catalogue and its fingerprint change once, and an ILCD export writes
  these classes too. The waste marker an EcoSpold 2 product row carries is
  not a classification and is left out. A database cache made by an older
  engine is rebuilt once. The engine's built-in data is at version 16.
- Over MCP, a `limit` written as text on `get_contributing_flows` and
  `get_contributing_activities` is refused instead of being taken as absent.
- A SimaPro export now names every product as SimaPro names the processes it exports: the product, its place in braces, the activity making it between bars, and a letter for a unit process or a system, "Wheat grain {FR}| wheat production | U". Before, only a product several activities of the file made, or one bought from another database, said where it came from, and a product made once was written by its name alone. A row buying a product names its maker the same way, so the two still link. An input the database left without a supplier stays without one: it keeps the product's name, which no longer meets the maker's row, and the export says so, where before a re-import linked it to the maker. A product whose maker states no place keeps its name alone. Read back, a product comes back under its designation, and a second export writes the same file.
- An exchange's `share` now says `"byLine": true` for a product its source
  divides line by line, beside the `{"percent", "formula", "by"}` object of a
  declared share (wire revision 123). The process of such a product has a
  null `allocationPercent` and no `massAllocationPercent`, since it has no
  share to compare a mass with. pyvolca's `ActivityDetail.is_allocated` still
  says such a block is allocated.
- An assistant no longer has to choose a method collection to score with. When several are loaded and the call names none, `score_activity`, `score_activities`, `get_impacts`, `get_contributing_flows`, `get_contributing_activities`, the score contributing tools, `compute_sensitivity`, `compare_impacts`, `get_group_members` and `get_group_flows` take the collection the configuration marks `default = true`, and the `basis` of the answer names it; they refused before. A tool asked for a scoring set chooses among the collections that hold it. The tools whose answer names no collection (an impact category's factors, mappings and explanations, and `get_group_candidates`) still refuse and list the collections.
- The last process of a database created empty can be deleted: the database
  goes back to holding none, as when it was created, and loads so after a
  restart. A database read from files still refuses a delete that would leave
  it with no process.
- The MCP server now speaks the 2026-07-28 revision of the protocol, which
  recent assistants try first: they open with `server/discover` instead of
  falling back to the older handshake. Clients that
  still open with `initialize` are answered as before, as 2025-03-26.
- A database exported under the flow names of another tool now takes one of
  two flows the list holds under the same name at the same place, when the
  list also holds the factors of a method and only one of them is
  characterised, or both carry the same factors, so that the choice changes no
  score that method gives. A candidate reached by its CAS number alone is never
  chosen this way. The renaming report says so, and names the flows passed
  over. An openLCA
  package used as a flow list lends the factors of the impact categories it
  holds.
- The pef-hotspots skill reads what the engine now computes: the share of each impact category in the single score, the processes and the substances that cover 80 % of an impact category, and the names of the lines. It asks the score without its top flows, which keeps the answer small enough for an assistant to read whole, and takes the plain EF collection (often named EF-3.1) rather than a variant adapted for a particular tool.
- The MCP server's instructions name its skills, so an assistant whose client
  lists them loads the one that fits the question before calling tools. Both
  built-in skills say that a packaging, an ingredient or a by-product is not
  the product asked, and to search again with another spelling; and both
  take the Environmental Footprint collection itself when the person names
  none.
- The skills leave the method collection to the engine, which now takes the instance's default, so a small model no longer picks a variant adapted for a particular tool. pef-hotspots scores once and reads the PEF single score from that answer, without listing the scoring sets first, and asks for the absolute shares of the substances as it does for the processes. The server's instructions name the skills before what the tools do, so a client that cuts long instructions still reads them.

### Deprecated

- The `X-Volca-Export-Warnings` header of the exports, the same notes as lines
  of text without their levels, leaves in 0.21.0; read
  `X-Volca-Export-Report`.
- Asking for the package by name, `"package": "ro-crate"` (API),
  `--package ro-crate` (command line) or `package="ro-crate"` (pyvolca), still
  reads as the default it now is, and leaves in 0.21.0.
- A `share` marked `"byLine": true` still carries `"percent": 100` with null
  `formula` and `by`, the shape an older client reads. Those three keys go
  from such a share in 0.21.0, one release later than first announced, so that
  a client has a release in which to read `byLine` first.

### Fixed

- An EcoSpold 1 export now follows the format's schema, so Brightway's
  importer, which refuses a whole file the schema refuses, reads it. Every
  dataset carries the metadata the schema requires, and cites the database's
  release as its source; a CAS number that is not one (such as `0`) is left
  out; an input a dataset buys from itself gets a number of its own; and a
  place whose name is longer than the schema's seven characters is written by
  a code read back as the place ("Europe without Switzerland" as `RER-CH`).
  What the schema still refuses, such as another long place name, is named
  in the export's warnings.
- Brightway linked no line of an EcoSpold 1 export to the dataset making its
  product: it matches a line by name, category, unit and place, and the
  export wrote no category on product and input lines. They now carry the
  category of the activity making the product, as the format's source files
  do.
- Some datasets take in a flow that belongs to air, water or soil, such as
  waste heat. A SimaPro export wrote that line among the resources, and a
  re-import read it as a natural resource, another flow, so inventories
  changed. It is now written under its medium's emissions, with the same
  amount, and the inventory comes back the same. A Brightway export refused a
  database holding such a line; it now writes it the same way. Both exports
  list these lines in their warnings, as the openLCA export already did.
- EcoSpold 1 export writes a coproduct in output group 2, the format's group
  for an allocated product, instead of group 1, which means an avoided
  product. Reading still takes a product in group 1, 3, an unknown group or
  no group as a coproduct, and now says so.
- A single EcoSpold 1 file holding one dataset of several products gives its
  processes the same identifiers whether it is loaded alone or from its
  directory.
- Brightway could not read a database exported as EcoSpold 1: it stopped on
  the first dataset, which lacked the technology, the period of validity, the
  dataset information and the person who entered the data. Each dataset now
  carries them. Its period of validity is the year it was created, or the
  year of the export for a dataset stating no creation date, and its text
  says which.
- Inside an exported EcoSpold 1 file, Brightway linked none of the inputs to
  the datasets of the same file: an input said the product's name, and
  Brightway looks it up by the dataset's name, which is its activity's.
  EcoSpold 1 gives a dataset one name, so the product, and every input buying
  it, is now written under the name of the activity making it, and the export
  warns how many products were renamed so. The datasets of an activity making
  several products at one place are named after their product and that
  activity, such as "biogas, from treatment of biowaste", which tells them
  apart from each other and from another activity making the same product at
  that place. The export warns of any name still written for two datasets at
  one place, which a reader would take for one.
- An EcoSpold 1 file that buys from another loaded database now links those inputs when that database names its activities apart from their products, as one read from EcoSpold 2 does. The engine read the name such an input carries as a product's, while EcoSpold 1 names a dataset, that is an activity: an EcoSpold 1 export of a database buying from another read back with every such input cut off, and the export warned about it. It now looks for the activity first, then for a product of that name, and the warning is gone.
- A dataset listing its other products at zero no longer leaves formulas reading their names undefined. Allocation leaves such rows out, and their names went with them: a formula reading one could not be computed, and an export wrote it as it was, which another tool read back at zero or refused. Each such name now stays as a parameter at zero, so those formulas compute and export as before. A database loaded from a cache written earlier is read again.
- An export of more than 65 535 files, or holding a file past 4 GB, failed
  part way, since its zip took the classic format, which counts no further.
  It is now written in ZIP64, which every current reader opens, and the
  engine reads such a package back on upload. A smaller export keeps the
  classic format, which older readers open too. An EcoSpold 1 export,
  written as it is read so that its size is known only at the end, takes
  ZIP64 whenever it is zipped, its package included.
- Uploading a package no longer holds its export in memory: the export is
  written where it is read from, its digest checked as it passes.
- A package names its export after the database in plain letters and
  digits, so a database whose name holds a colon or a slash, or is the name
  of a device Windows reserves such as `aux`, makes a package that reads
  back.
- An upload whose zip end record places its directory past the end of the
  file is refused before it is opened, rather than read into memory at the
  size it claims.
- A Brightway workbook needing more rows than the 1 048 576 a sheet holds is
  refused with a message rather than written cut.
- A flow named without its unit, such as "Gas, natural, in ground" in cubic
  metres, scored 0 in a method that writes one line per unit ("Gas,
  natural/kg" and "Gas, natural/m3"): it was given the kilogram line, which a
  volume cannot be converted to. It now reads the per-unit line its own unit
  converts to, when the line it was given is one it cannot be converted to.
  A line it can be converted to keeps serving it, and two per-unit lines
  that would give it different factors still give nothing rather than a
  guess: `explain-cf` calls that step ambiguous.
- A characterization factor added to a method collection of one's own with
  its medium alone (`{"medium": "air"}`) is taken: a sub-compartment or a
  qualifier left out, or null, is the empty one, as in a category imported
  from a CSV. It was refused until both were sent as empty strings, with a
  message naming the missing key and not what to send.
- Asked for the producers of an emission, the flow's activities answered
  none: they read the processes whose product the flow is, and nothing has an
  emission as its product. They now answer the processes that emit it.
- The synonym registry tied nitrous oxide to `Stickstoffdioxid`, which is the
  German name of nitrogen dioxide. It now ties it to `Distickstoffmonoxid`, and
  `Stickstoffdioxid` to nitrogen dioxide.
- 1,1,2-trifluoroethane (HFC-143) is no longer read as 1,1,1-trifluoroethane
  (HFC-143a): they are two molecules, and the factors a method gives the second
  do not hold for the first. Built-in data version 19.
- A Brightway workbook writes an emission or resource of unspecified subcompartment
  under its compartment alone ("air"), the way Brightway holds it, so its
  importer links the flow instead of leaving it out.
- An ILCD database places its land use flows under natural resource, in land, as the other formats do. Filed under categories of their own, which name no medium, they had no place: they came back re-filed from a SimaPro export, and an openLCA export warned about them.
- An ILCD treatment whose reference is a waste flow keeps that flow as its reference. Read as a waste before, it left the treatment with no reference, so an end-of-life dataset gave no inventory and its EcoSpold 1 export lost datasets.
- The waste an ILCD LCI result gives out is read as an elementary flow of medium Waste, as a SimaPro final waste flow is, rather than dropped from the inventory. The ILCD export writes such a flow back as a waste flow of an LCI result, where it used to refuse the whole database.
- An ILCD waste input is bought only from a process giving that waste out as its reference, never from another process taking it in.
- The openLCA export writes a waste flow a process gives out as its reference, and no line sends as a waste, as that process's product, where it used to refuse the database. A flow elementary on one line and a product or waste on another is refused under that reason, rather than as a flow the database does not describe.
- Under a method that locates its factors, such as the EF 3.1 package of the
  JRC, a flow that names its country (`Ammonia, FR`) took the world-average
  factor (3.02 mol H+ eq/kg in Acidification) while the same emission written
  `Ammonia` by a French activity took the French one (0.857). It now takes its
  country's factor in every medium.
- Water and land flows named with their country already took their
  country's factor, but only at one subcompartment of the method's lines. A
  water release such as `Water, FR` filed at another place read the world
  average instead (−42.95 m3-world eq. where France's line is −6.98), and so
  did a land transformation such as `Transformation, from annual crop, FR`.
  Each line is now read at its own place.
- A dependency removed on a database's setup page no longer comes back. The
  database was read again from its source files whenever its cache still had
  inputs unresolved and another database was loaded, and linked to every
  database loaded, the removed one included; after a restart the choice was
  lost altogether.
- `score_activity` with `scoring_sets` kept, in `scoringRows`, the rows of every scoring set; it now keeps only those of the sets asked for.
- A block whose source divides each line between its products on its own
  terms (EcoSpold 1 keys giving lines different fractions, openLCA causal
  allocation) no longer pretends each product takes 100 % of it. Read whole,
  it gets no price made up from those 100 %, so a division by price refuses
  it and says why instead of splitting it 50/50 by accident; the quality
  report no longer finds its shares summing to 200 %; an export to openLCA
  writes no allocation factor for it, and says so.
- Such a block, kept whole, is refused by the SimaPro export and the
  allocation check with a reason that says how to divide it: load the files
  again under the declared key, or divide by a physical property.
- A SimaPro export now writes an inventory indicator of waste with no subcompartment under Final waste flows. It wrote "waste" beside it, and a re-import read it as waste in waste, a place the compartment table knows nothing of, where the table reads an indicator of waste as waste itself: such flows changed place in every inventory read back.
- A SimaPro export now names the maker of a product whenever SimaPro would take it for another product of the file. SimaPro tells a product by its name, case aside, so two products the source tells apart by their identifier, "thing" made in Germany and "Thing" made in Italy, came back as one, and a row buying the Italian one read back bought from whichever came first. Products of one name made in different units, as EcoSpold 1 names a dataset after its product ("irrigating" per hectare and per cubic metre), are now written with their unit in their name ("irrigating, per ha"), where a re-import refused the file.
- A SimaPro export now writes each elementary flow's place in SimaPro's
  words, read through the compartment table: a flow the database places in
  "urban air close to ground" or "high population density", or that an export
  renamed after a method collection, is written in "high. pop.", which SimaPro
  links. A place SimaPro has no word for keeps the database's, and the export
  says which places those are.
- A SimaPro name ending in a slash and a word, as some databases write their places ("Rice, at farm/UN-SEASIA U"), takes that word for a place only when the geographies table knows it. Any word of capitals, digits and dashes passed: "B-S" of the cement type "CEM II/B-S" was read as a place, so a SimaPro export refused the cement it could not name, and names cut at SimaPro's 80 characters lost a fragment taken for a place. Places written after a slash that the table knows read as before.
- A name in a SimaPro file that ends in a no-break space, as some flows of
  large databases do, or in some accented letters such as `à`
  ("Produzione di qualità"), is read as written. The reader cut half of that
  character and left an invalid one, so the flow or process came back under
  another name, and a SimaPro export of such a database read back with flows
  moved. The list of SimaPro substance names keeps that character too, as the
  other readers now do.
- A SimaPro export of a database read from EcoSpold 2 now says which treatment each waste goes to when the database treats that waste in several ways. It wrote the waste's name alone, and a re-import sent it to whichever treatment of that name came first, often the market for that waste, which then treated itself: inventories read back moved by orders of magnitude as treatments left their supply chains. The waste row and the treatment's product row now both name the treatment's activity and place, as an input names its supplier.
- A process written or edited in a unit the database has no row for, but that
  the unit table knows, is accepted: a product stated per tonne in a database
  that records only kilograms used to be refused with "this database records no
  unit "t" nor one equal to it". The database gains a row for that unit, the
  same one each time the history is replayed, and a later line in another
  spelling of the same unit ("tonne" after "t") takes that row rather than a
  second one. An amount to a supplier in another database is still stated in
  that supplier's unit.
- A database written into, then given a dependency that names one of its
  units another way, still loads: a process written per "t" kept that
  identity in the history, and once a dependency brought a "tonne" row the
  replay minted another one and stopped. A process now keeps the identity it
  was written under whenever a spelling of the same unit gives it, and a
  process restated in another spelling of its unit ("kilogram" over "kg") is
  taken for the one already there. An emission written by name keeps
  following the unit row's spelling: one written in "t", then edited by its
  identifier, still stops the replay once a dependency names the tonne
  another way.

### Security

- The MCP server refuses a request sent by a page of another site, which a
  browser could otherwise post to an engine running on the reader's own
  machine and have it call tools that change a database.

## [0.19.0] - 2026-11-20

### Added

- A search for activities can leave activities out. In a search address,
  `exclude-name` and `exclude-location`, each of which may be repeated, remove
  the activities a name or a place finds, and a classification filter can be
  written `not-contains` or `not-exact`, which removes what it matches where
  the other modes keep it. The supply chain and the consumers read the two
  negative modes too, but not `exclude-name` nor `exclude-location`.
  An assistant over MCP gets the same from `search_activities`, through
  `exclude_name`, `exclude_location` and a list of classification filters that
  each give a system, a value and a mode; a search made only of exclusions
  needs no name. A place excluded removes every place that answers for it.
- Deleting activities by selection can leave activities out the same way, with
  `excludeName` and `excludeLocation` in the request, `--exclude-name` and
  `--exclude-location` on the command line, and `exclude_name` and
  `exclude_location` in pyvolca, and it can say what it would do before doing
  it. With `dryRun`, `--dry-run` or `dry_run=True` the engine answers the same
  counts and the same refusals as the real call, and changes nothing.
- A delete can keep the activities the remaining ones still use. With
  `spare` true, every selected activity that one of the remaining activities
  buys from, however far up its supply chain, is kept, so that no remaining
  activity loses a supplier and has its line handed to another database. The
  response says how many were kept in `spared`.
- The path to a supplier can name it by `target-id`, the process id the
  supply chain lists, beside `target`, part of its name. A name can belong to
  several processes, often to one in each database; an id names one. Wire
  revision 115.
- The `supply-chain/consumers` route says, for one upstream process of a
  root, which processes of that root's upstream consume it, how much of its
  quantity each one accounts for, and the lines it is bought on, with their
  comments. Read at the same `min-quantity` as the upstream list, it lists the
  consumers the row counts. What the consumers under that minimum, or in a
  database whose licence keeps its amounts, account for is given as
  unexplained. Wire revision 116.
- The path to a supplier can be asked under parameter values and swaps, by a
  POST to the path-to route with the same body as the supply-chain POST. Its
  steps then follow the swapped chain: the new supplier can be the target, and
  every quantity is the one the swapped supply chain lists. The MCP
  `get_path_to` tool takes the same `substitutions` and `parameters` as
  `get_supply_chain`. Wire revision 117.
- The consumers of an upstream process can be asked under parameter values
  and swaps, by a POST to the `supply-chain/consumers` route with the same
  body as the supply-chain POST. They are then the consumers the swapped
  supply chain links it to: the new supplier lists the processes a swap put it
  under, and the swapped-out one no longer lists them. The lines shown stay
  the database's own: what a swap moved onto a supplier is in the consumer's
  part but on no line, so a link made by a swap shows no line, and a consumer
  that already bought the new supplier shows a part larger than its lines.
  Wire revision 118.

### Changed

- Copying a database answers the copy's status, as finalizing an upload does, so a client learns the name the copy was registered under: a copy asked as "My draft" is `my-draft`.
- The supply chain, the path to a supplier and every scope of an aggregate now
  count for one unit of the product asked, as the impacts and the inventory
  already did. Their numbers change for any process whose declared amount is
  not 1: a process written for 10 kg of cheese now reports a tenth of what it
  did in its supply chain, in the path to a supplier, and in every scope of an
  aggregate but `biosphere`, which already counted for one unit. The `direct`
  scope of an aggregate divides as the others do, by what the process makes
  net of what it consumes of its own product: a process making 1 kg and
  eating 0.1 kg of it is counted for one of the 0.9 kg it delivers. The fields
  holding these numbers are renamed (`quantity` becomes `quantityPerUnit`,
  `cumulativeQuantity` becomes `cumulativeQuantityPerUnit`, `filteredTotal`
  becomes `filteredTotalPerUnit`), so a client written for the old numbers
  stops instead of reading new ones under old names. The amount an activity
  declares for its own product is unchanged (`productAmount`), and so are the
  amounts of its exchanges.
- Every computed response carries `functionalUnit`, the amount, unit and
  product it counts for, where the scores carried a text such as "1 kg". Wire
  revision 113.
- A database whose processes each list thousands of elementary flows, as a
  package of aggregated inventories does, takes less memory once loaded: the
  index of the processes using each flow is ten times smaller. Database caches
  are rebuilt once on the first load after the upgrade.
- Such a database also takes far less memory to hold and to load. Its
  biosphere lines that carry no comment, no data quality score and no formula,
  which is nearly all of them, are kept in columns where each was an object of
  its own. A package of 4,600 aggregated processes and 29 million lines takes
  1.7 GB once loaded where it took 5.5. Its first load needs 14 GB of the
  machine's memory where it needed 25, and it reloads from its cache in
  4 seconds where it took 31. Nothing changes in what the engine answers or
  exports.
- The first load of an ILCD package builds each process as soon as its file is
  read, where it first read every file and kept them all. The same package now
  loads the first time in 6 GB of the machine's memory where it needed 14, and
  in under 4 minutes where it took nearly 6.
- A method given as an archive is read from its files once. What they come to
  is kept in a file inside the directory the archive is extracted to, and
  later starts read that file: the Environmental Footprint 3.1 package of the
  JRC took 8 seconds of every start, and takes a quarter of a second. An engine
  started on a new data directory also worked out the method's candidate
  synonyms again, 7 seconds more; they now come from the same file. With that
  method and one database, the engine answers 2 seconds after it starts where
  it took 9, or 16 on a new data directory. Each new version of the engine
  reads its methods from their files once more, and `--no-cache` reads them at
  every start.
- The descriptions of the tools use one word for each notion: process,
  consumer, supplier, amount, upstream, emissions and resources, impact
  category, method collection and swap. They used several for the same thing,
  such as activity and process, or method and impact category. No tool,
  parameter or field is renamed.
- The request that deletes activities by selection must now
  say `spare`, true or false, with no default: the two answers delete
  different things, and a client that left it out would otherwise get one of
  them without choosing. Each classification entry in it carries `mode`, one
  of `contains`, `exact`, `not-contains` and `not-exact`, in place of `exact`,
  and the request refuses a field it does not know. The response counts what
  was kept in `spared`. Search addresses, the supply chain, the consumers and
  `search_activities` read the same four mode words, and a word that is none
  of them is now refused with the four named, where it used to read as
  `contains`, so a typo can no longer turn an exclusion into its opposite. On
  a search address, `classification-mode=equals` now means `exact`, where it
  used to mean `contains`. A blank exclusion, which would remove every
  activity, is dropped from a search, and refused in a delete with a message
  naming the field, because dropping it there would delete more than was
  asked. Wire revision 114.
- A delete refuses an exclusion that removes no process from the database,
  such as a misspelt name or a place the database never writes: honoured, it
  would leave out nothing, and the delete would take what it was meant to
  keep. A dry run refuses it the same way.
- A classification preset in the configuration reads its `mode` with the same
  words, case-blind. It used to read any word but `exact` as `contains`; a
  word it does not know, or a negative mode, now stops the load, since a
  preset keeps what it names.
- `volca database delete-activities` needs exactly one of `--spare-suppliers`
  and `--cut-suppliers`, and `delete_activities` in pyvolca needs `spare=`,
  both refusing an engine older than wire revision 114 before sending
  anything, since an older engine would not read the choice and a delete meant
  to spare would cut. pyvolca takes a `mode` in each classification entry, and
  still reads the older `exact` flag when no mode is given.
- Asked to score activities against a collection the engine has not loaded,
  `score_activities` names the collections that are loaded, as
  `score_activity` and `list_scoring_sets` already did, where it answered that
  the collection had no scoring sets. Given no scoring set where the
  collection has several, or a name that is none of them, it writes out each
  argument that would work, such as `"scoring_sets":["PEF"]`, and says that a
  scoring set is neither an impact category nor a collection.

### Fixed

- With two swaps or more, the amounts are right when a later swap reaches a process an earlier swap changed. Each swap was computed against the database as loaded, so the demand it added there went to the supplier the earlier swap had taken out (which kept a share of the chain) instead of to its replacement. Every amount, score and inventory under several swaps could be off.
- Two swaps of the same supplier at the same consumer are refused, with a message naming both, instead of removing the coefficient twice and answering a negative amount. A swap at every consumer meets any other swap of its supplier. The web interface never sent this.
- A swap that would make the system singular once the earlier swaps hold is refused, with a message naming it, even when the full set of swaps would not be singular. This is rare, and depends on the order the swaps are listed in.
- Adding a dependency to a database is refused when it would close a loop, with a message naming the databases that already lead back, and so is a database depending on itself. This holds for `add-dependency` and for a mapping relink, which pins the dependency it retargets, and it counts the dependencies an edit not yet finalized has set. The configuration file already refused such a loop, but these routes did not check it. Through a loop, a computation at given parameter values read part of the chain at the database's default values.
- Finalizing an uploaded database that needs more memory than the engine may
  use now says so, and says the engine is stopping. It used to answer
  "Server exception: KilledByThreadManager (Just heap overflow)".
- The Docker image stops as soon as it is asked to. `docker stop` used to wait
  its ten seconds out and then kill the engine, and a machine shutting down
  with the container running waited for it up to a minute and a half: the
  engine ran as the container's first process, to which a stop request is
  never delivered. Stopping now takes a third of a second.
- The path to a supplier now reaches a supplier of a dependency database. A
  chicken of a food database built on another one could list its soy beans
  among its suppliers, yet asking for the path to them answered "No upstream
  node matching". The path never runs through a database whose licence keeps
  its amounts: a supplier reached only through one is answered with that
  database's name.
- Under a swap of a supplier of the database asked, the supply chain drew its links from the database as loaded: the new supplier had no link to the processes now buying it, the old one kept its link, and the depths and consumer counts of the new supplier and of everything above it were wrong. The links, depths and consumer counts now follow the swap, on the supply-chain POST and in the MCP `get_supply_chain` tool with substitutions.
- The upstream list showed a process of a dependency database twice when it
  reached that database by two routes, each line with part of the quantity.
  It now shows it once, with the whole quantity, and the minimum quantity and
  the maximum depth are read on that whole quantity.
- The total of upstream processes counted such a process twice.
- The consumer count of an upstream row now counts processes, not lines: a
  process buying on two lines counts once. It also counts the consumers in
  another database, so a supplier bought only from another database no longer
  shows 0.
- The graph of the upstream processes no longer receives the same link twice
  when a process buys from another on two lines, or when a dependency
  database is reached by two routes.

## [0.18.0] - 2026-11-14

### Added

- The history of a database now says what a change came through and where its
  figures come from. An edit made by an assistant over MCP is marked as such,
  whoever signed it, and every write that takes a reason also takes a source:
  a document, and the page and the passage when given. Both appear in the
  history and in the changes report an export carries, and a replay ignores
  them. A change made over HTTP is not thereby the work of a person: a script
  driven by an assistant comes through HTTP too. Wire revision 111.
- Scores of a few activities can be read per one unit of the reader's
  choosing, so that activities counted in different units compare.
  `POST /api/v1/db/{name}/score-units` takes that unit and the activities, and
  answers for each what its scores are multiplied by: a score per tonne times
  0.001 reads per kilogram. An activity measured in another quantity, litres
  against kilograms, is set apart with the reason, and the answer lists the
  other units the chosen one could be swapped for. The scores themselves come
  from the batch impacts as before.

### Fixed

- `score_activities` asked for a method collection the engine has not loaded
  now says so and lists the loaded ones, as `score_activity` does. It used to
  answer that the collection had no scoring sets, which sent an assistant
  looking for a set instead of a collection. Given no scoring set where the
  collection has several, or a name that is not one of them, it now writes
  each `scoring_sets` argument that would work, and says that a scoring set is
  neither an indicator nor a collection: an assistant told only the names
  passed an indicator's name instead, and every one of its calls failed.
- A score asked right after a database is loaded no longer repeats the
  engine's own preparation of the methods. Loading a database starts matching
  each method's factors to its flows; a score arriving meanwhile used to match
  again the method under way, and to read the whole collection once per
  method to learn where it writes its factors. It now waits for the first and
  reads the collection once. On a large database with EF 3.1, on a machine
  with many cores, that request takes half the time and a third to a half of
  the processor time.
- Scoring many activities in a row stops less often to tidy its memory. A
  batch solved all its activities before it scored the first, so every
  solution stayed in memory for the whole request, and the engine paused for
  two seconds or more every few requests to sort through everything it holds.
  Each processor core now solves and scores one activity before it takes the
  next, and the cores still work side by side. On a
  large database scored 256 activities per request, those pauses come three
  to four times less often and the peak of memory is 0.4 to 0.7 GB lower; where
  the pauses were half the time, the whole run takes half as long. The scores
  are the same to the last digit.
- Scoring an activity no longer reads the emissions of every process of its
  database. The engine read all of them for each activity scored, and kept
  only those of the processes the activity draws on. It now reads those alone.
  On a database of 23,000 processes holding ten million emission values,
  scoring 10,000 activities takes 17 seconds where it took 91. The scores are
  the same to the last digit; on a database changed since it was loaded, the
  last digit of a score can move, as the changed values are now summed in
  their process's place and no longer after all the others.
- A search for activities whose name is empty, or only spaces, now lists every
  activity, as a search that gives no name does. It listed none, which an
  assistant calling `search_activities` with `"name": ""` read as an empty
  database.
- A reader who accepted a database's terms of use in the browser is no longer
  asked for them again by an MCP call made on their behalf. An MCP request
  that carries the `volca_terms` cookie now counts the terms it names as
  accepted, the way an HTTP request already did; a cookie naming an older text
  of the terms still counts for nothing.
- An archive that cannot be unpacked now says why. When `unzip` or 7-Zip ran
  and stopped, on a full disk or a damaged archive, the engine still asked to
  install an extraction tool, and the reader went looking for one they had.
  It now gives what the first tool said, with its exit code, or why it could
  not be run; the advice to install one stands only when none is installed.
  A tar.gz or tar.xz archive is reported the same way.
- An uploaded database that was edited or relinked no longer comes back as
  its bare files when its matrix cache has to be built again, as after an
  upgrade that changes the cache. Two things an author had done lived in the
  cache alone and went missing without a word. The edits: read again from its
  files, the database was cached before its journal was replayed, so a replay
  that was refused or cut short left a cache of the bare files that every
  later load took as up to date. The cache of an edited database is now
  written only once its journal has been replayed. The dependency chosen by a
  mapping relink: with the cache gone the mapping found no database to link
  to. It is now recorded in the database's `meta.toml`, and a database
  relinked before this fix has it recorded the next time it loads, as long as
  its cache still reads.
- An upload whose files sit at the root of its archive loads again from them
  after a mapping relink. The mapping is kept beside them as `relink.csv`,
  which was taken for the database itself: an EcoSpold 1 upload was refused as
  a SimaPro export holding no activity, and a SimaPro upload was read from
  whichever of the two files the directory listed first.
- The setup of a closed upload that was edited, relinked by a mapping or
  divided by a system model (`GET /api/v1/db/{name}/setup`) answers 404 "not
  loaded" instead of preparing the database from its files, which left that
  work out: load the database, and its setup is there. pyvolca's
  `ensure_database` went through that door for every closed upload, and now
  loads the database when the setup answers so. An earlier pyvolca raises on
  that answer where it used to return the database without its work: update
  it, or call `load_database`. Changing the data path of such a database
  (`POST /api/v1/db/{name}/set-data-path`) is refused the same way while it is
  closed, before anything is written.
- A copy of a database relinked by a mapping links as its source does when it
  is closed and loaded again, and an edit that names a supplier in a
  dependency is replayed against the dependencies the database stands on, the
  ones it was accepted with.
- An EcoSpold 1 export now writes, on each input linked to a dataset of the
  file, the location of that dataset. Inputs written through the API, and
  every input of a database read from EcoSpold 2, state no location, so a
  dataset taken out of the file and loaded beside the database it came from
  linked to whichever maker of that name came first: an input of Italian tap
  water came back as the Dutch one, and moved the water use score by 45 %. An
  input whose stated location differs from its linked dataset's now carries
  the linked dataset's, the one its score was computed with.
- A demand whose supply chain reaches a process that no amount can satisfy is
  refused, with 422 and a sentence that names the database and the process.
  Two processes that each take all of what the other makes are the plain
  case: nothing is left of either to meet a demand. Such a database used to
  answer with finite numbers that meant nothing, without a word. A demand
  that does not reach these processes is answered as before, and a database
  that holds some says how many when it is first solved. A request that
  scores several activities at once refuses only those: each comes back in
  its `unsolvable` list with the sentence, and the others are scored. The
  computed quality report of such a database lists them under a check of
  their own, `unsolvable`, and judges the rest. At parameter values that
  make a loop of this kind, the activities that reach it are refused in the
  same way, and the others answered. Wire revision 112.

### Changed

- The engine solves a database with a solver of its own, written in the
  engine's language, in place of the Fortran library it called. A database is
  ready to answer several times sooner after it loads or is edited, an answer
  comes several times sooner too, and the solver holds a fraction of the
  memory. Requests on one database no longer wait for one another: the solver
  took one at a time, and now answers as many as there are processor cores.
  Scores move in their last digits only.
- Building the engine no longer takes a Fortran compiler nor a linear algebra
  library: a C compiler and the Haskell toolchain are enough. The Windows
  download no longer holds the runtime libraries that sat beside `volca.exe`.
- The C libraries the binary is linked with are credited, which they never
  were: GMP and Zstandard everywhere, musl, libffi, ncurses and zlib on Linux,
  zlib and the MinGW-w64 runtime on Windows. `/api/v1/licenses` lists those of
  its own platform, and the download and the image carry their license texts
  in a `licenses/` folder, beside `NOTICE` and the inventory.
- The download and the image carry the license files of every Haskell library
  linked into the engine, in `licenses/haskell/`, one folder per library. They
  named only the direct dependencies, without their texts.
- The MCP tools and their parameters describe themselves in fewer words, every
  fact kept: a client loads all of them into its model's context before the
  first question, and now spends about a fifth less of it on them. The OpenAPI
  document carries the same shorter texts.

## [0.17.0] - 2026-11-07

### Added

- A database read from its source files, because it has no cache yet or the
  cache was written by another version of the engine, now says so in its log
  right as the parsing starts: `### FIRST LOAD OF THIS DATABASE ###`, then
  `This may take a while`. The wait of a minute or more that follows an update
  was silent until now, and looked like a stuck engine.
- A missing product can be given a supplier in one step, for every activity
  that lacks it: `POST /db/{dbName}/missing-suppliers/supply` (the assistant
  tool `supply_missing_product`, pyvolca's `Client.supply_missing_product`)
  names the product as the supplier-gap report lists it, and the activity
  chosen to supply it. Each input that asks for it and that nothing answers
  moves to that supplier and keeps its amount, formula and comment, as one
  change written to the history activity by activity. One line the supplier
  cannot take refuses the whole change. Wire revision 109.
- An input can be moved to another supplier and keep the rest of its line:
  `setSuppliers` in an edit of an activity's exchanges (the assistant tool's
  `set_suppliers`, pyvolca's `SetSupplier`) names the line and the new
  supplier's process id, in the database or a dependency. The amount, unit,
  formula and its name, comment, pedigree and place in the inventory stay as
  they were, where removing the line and adding another dropped all but the
  amount. An input that named no supplier is linked the same way. A waste
  output or a flow of nature is refused, and so is a supplier counted in a
  unit of another kind than the line. Wire revision 108.
- Several activities can be edited in one request, as one change: the
  request `POST /db/{dbName}/activities/exchanges`, the assistant tool
  `edit_activities` and pyvolca's `Client.edit_activities` take one edit per
  activity, each with what an edit of one activity takes, and one note for
  all. Every edit is judged before anything is written, and one refused edit
  refuses them all. The database is rebuilt, relinked and saved once instead
  of once per activity: one rebuild takes about 13 s on a database of twenty
  thousand activities. Wire revision 107.

### Fixed

- A Brightway workbook may hold two products of one name counted in measures
  that do not convert, a board sold by the kilogram and by the square metre.
  The reader keeps them as two products, each input bought from the maker of
  its measure, instead of refusing the whole file. The export to a workbook
  no longer refuses such a database either, except where the two makers also
  share their activity name and location, or share a location where one is
  named like its product: a workbook names a maker by those alone, so a
  re-import could not tell which one an input buys from.
- A supplier change found by comparing two versions of an activity, once
  applied, keeps the input's formula, comment, pedigree and place, where it
  removed the line and added a new one at the end.
- An archive whose entries are themselves archives loads as one database:
  each archive inside is unpacked where it sat, so a publisher's zip of one
  zip per process gives one database rather than refusing as holding no
  data file. A file two inner archives both hold, with different content,
  is kept under each archive's name rather than overwritten. Archives nested
  more than three deep, or more than 256 of them, are refused. An inner
  archive that will not extract is left packed, and the reading says so.
- A directory of EcoSpold 1 files holding several datasets each loads every
  dataset. It loaded the first of each file and dropped the rest without a
  word, while a lone such file loaded them all.
- An EcoSpold 1 dataset that names its product but carries no inventory at
  all is read as a process making that product from nothing, so it scores
  zero, and the reading says so. It was skipped, so the processes of the
  same file that draw on it found no supplier and the database could not be
  loaded. Some exports ship such placeholders for inputs modelled
  elsewhere; each process now loads on its own, and the placeholder can be
  relinked to the process it stands for. A
  dataset that names no product either is still refused.
- A wildcard line of a method (`Energy, *`, `Water*`) counts the flows of
  the database whose name starts with its prefix, and no others. It also
  took every flow the registry gives as another name of one it found:
  `Energy, *` finds BAFU's `Energy, from uranium`, which the registry ties to
  `Uranium`, and so on for coal, oil and peat. On BAFU 2026, a category
  written `Energy, *` alone to count the energy taken from nature in MJ held
  19 flows, five of them fuels in kg; it now holds the 14 in MJ. On BAFU 2026,
  the plain indicators count the same flows as before, since their fuels have lines of
  their own. A line that names a substance still reaches its other spellings.
  How a factor met a flow now reads `pattern` for a flow a wildcard line
  took, where it read `name`, and the MCP tools give that value in the same
  words as the web routes. Wire revision 106.
- The "Primary energy" indicator of the plain indicators counts crude oil,
  hard and brown coal, natural gas, coal mine gas, peat and uranium. It only
  counted the energy flows already given in MJ (biomass, hydro, wind, solar,
  geothermal), so it measured renewable energy under a name that promised
  all of it: for one dye in a database of 26 000 processes, it gave 6.3 MJ where the
  natural gas alone comes to 45.9. The fuels, given in kg or m3, are turned
  into MJ with the calorific value the engine ships, which now has coal mine
  gas at 36 MJ/m3, the value EF 3.1 gives it, and reads hard coal under
  the name SimaPro gives it (data version 15).
- A Brightway workbook writes each line the way Brightway links it, so a
  database exported this way comes into Brightway with every line linked.
  A production row and a line bought from the same file carry the name and
  location of the activity they belong to or buy from, no longer the
  product's name. A line bought from a product of the same file is written in
  the unit that product is made in, converting the amount and its formula: a
  database where one activity counts a product in kilowatt-hours and another
  counts a product of the same name in megajoules can now be exported, where
  it used to be refused. A line bought from another database is written in
  the unit its supplier makes the product in, in every export format.
- A waste output naming the treatment of another database that should take
  it is linked to that treatment when the treatment is written as a product,
  as an EcoSpold 1 or SimaPro database writes every treatment. The waste was
  cut off and scored nothing, while the setup page said every link was
  resolved. Such a treatment now treats it as it would an input written to
  it. A waste output naming a treatment no loaded database holds is listed
  among the missing products and counts against completeness, like an input
  naming a missing supplier.
- A Brightway workbook export carries the name of the database it exports.
  Every workbook used to be called "exported-database", and so did each of
  its rows naming one of its own products, so two exports imported side by
  side in Brightway collided.
- A database relinked with a mapping keeps the links that mapping made. They
  used to drop without a word at the next relink, which an edit, the reload
  of a dependency and a restart all run: one process added to a copy of a
  database of 70 000 such links left it with 1 500, and every score that
  went through the others counted nothing for them. The mapping now stays in
  force until another mapping relink replaces it. A database with a home
  (uploaded, or a copy) keeps it there as `relink.csv`, read again at every
  load, and a copy takes its source's. A kept mapping that no longer reads
  under the unit table is reported, and the database loads without it.
- In the supply chain of a process whose reference amount is not 1, the
  entries reached in a database it depends on were stated for one unit of
  the process, while the others were stated for its reference amount. All of
  them are now stated for the reference amount. The same holds for the
  consumption rows of an aggregation (`scope=consumption`).
- Loading an EcoSpold 2 database from its files is fast again. Since 0.16.0
  kept the formulas of its exchanges, a database of 26 000 processes took
  24 s instead of 17 s; it now takes 19 s. Each formula is read once instead
  of four times, and worked out by the threads that read the files rather
  than by one thread afterwards.
- Noise is scored. EcoSpold 1 and SimaPro files put it under "non material
  emissions", which no medium answered to: the flows loaded with no
  compartment and every noise score was 0. They now have the medium
  `immaterial emission`, the one openLCA methods file their noise factors
  under, so Ecological Scarcity's Noise category reads them. A SimaPro
  export writes them in its own "Non material emissions" section.
- A method collection holding noise factors, or factors on the economic,
  waste or social media, exports as columnar CSV. The export refused them,
  since the CSV reader named only some of the media.
- An ILCD export writes a line in the unit of its flow. An ILCD exchange has
  no unit of its own, so a line asking 0.0157 kWh of a product made in MJ was
  reread as 0.0157 MJ, 3.6 times too little. The amount is now converted, and
  a unit that does not convert to its flow's is refused.
- Xylene emitted to water is scored by Ecological Scarcity 2021 as openLCA
  publishes it, which names it "Xylenes, unspecified" where EcoSpold 1
  databases write "Xylene". POP into water, of which xylene is the largest
  part, read about half the published score (data version 15).
- "Radioactive species, unspecified" is no longer read as "Radioactive
  species, other beta emitters". Nothing said the two were one substance,
  and a method that gives only the second a factor charged it to the first:
  Ecological Scarcity 2021 scored radioactive substances into air about 3 %
  above what openLCA publishes, and agrees once the two are kept apart
  (data version 15).
- A natural resource that a method writes only at `unspecified` now counts
  when a database files it elsewhere in the same medium. Ecological Scarcity
  2021 as published for openLCA writes "Water, unspecified natural origin"
  and "Occupation, tropical rain forest" at `unspecified` alone; a database
  that files them "in water" and on "land" scored them nothing, so a tropical
  wood lost all of its land use and evaporated water came out about 12 %
  below the published scores. A line the method writes at the resource's own
  place still comes first, and emissions are unchanged. `explain-cf` names
  the new step `resource_unspecified`.
- A region-suffixed flow such as "Water, river, RER" no longer borrows its
  base substance's factor in a category that leaves it out, when the same
  method collection writes it in another. Ecological Scarcity 2021 writes
  that flow in its net water balance and not in evaporated water, and
  counted it there at 99 all the same: a polystyrene foam scored 147 times
  the published value, and three evaporated-water scores in ten were 1 % or
  more above it. `explain-cf` reports the step as `declined`, with a
  sentence saying why.

### Changed

- A relink mapping's `conversion` now always applies, also between units of
  one measure. A supplier that counts urea "as N" takes 2.17 kg of urea for
  1 kg: the row `2.17, kg, kg` used to be ignored, so the relinked database
  asked 2.17 times too much of it. Two names of one size are one unit too:
  `0.599, megajoule, MJ` applies. A conversion between two units of one
  measure and different sizes must agree with the unit table: `0.2778` from MJ to kWh, where one
  kWh is 3.6 MJ, refuses the file with the factor the table gives, where it
  used to be dropped without a word. Agreeing means to six significant
  figures, so `3.6` and `3.600001` both pass. Leave such a conversion out; the
  table converts those units by itself. A unit no table knows, written the
  same way on both sides (`2.17, kg N, kg N`), takes the conversion too.

### Removed

- The `characterized_share` of `get_impacts` (with `include_diagnostics`) and
  of `compare_impacts`, deprecated in 0.16.0: it added up quantities of every
  unit together. Read `probable_misses` instead. Wire revision 110.
- The `reads` of a usage line, which listed the releases of `counted` without
  what their publishers see. Read `counted`. Wire revision 110.

## [0.16.1] - 2026-11-05

### Added

- A database that buys from the databases it depends on exports to ILCD.
  Each such input is written under its supplier's product and the place
  that supplier states, which is what a reader loading the package beside
  that database finds it by. The export still refuses an input whose
  supplier states no place, one whose database makes that product at that
  place in two activities (both are named), one whose product a process of
  the package also makes (a reader would link the input to that process), and
  a link to a process that neither the package nor a loaded dependency holds.
- Each change made to a database, a method collection or the scenarios of a
  database is signed with the account that made it, when the server in front
  of the engine names one: the history of a database and of a collection
  gives its public name (`by`), and the changes report of an export says
  "By: @name" under each change. The journal keeps the account and the name
  it signed with that day. The desktop, and a server run on its own, sign
  nothing, and the lines written before are left unsigned. Wire revision 104.
- An engine offers method collections to download and load in one step.
  `GET /method-collections/available` lists them, each with its publisher,
  version, licence, size and whether the engine already knows a collection of
  that name; `POST /method-collections/available/{name}/install` downloads
  one, keeps it only when its size and SHA-256 are the ones the engine
  expects, stores it as an upload of that name and loads it. The catalogue
  ships in `data/method-catalog.toml`: Environmental Footprint 3.1 and the
  expert, midpoint and footprint versions of IMPACT World+ 2.2.1. A
  read-only engine refuses the install, the plan's upload limit applies to
  it, a collection already known is not downloaded again (409), a server
  that cannot be reached answers 502 and a file other than the one expected
  answers 422. pyvolca: `available_method_collections()` and
  `install_method_collection(name)`. Wire revision 103 (data version 13).
- A score says what it rests on, once per answer: the engine's version and
  commit; each database it read, the one asked first, with its release (for
  a copy, the one it was copied from), the database whose files it reads,
  and whether it is edited (a child divided from an edited parent is),
  allocated otherwise or patched by its configuration; the method collection,
  the one it was first copied from, and whether its factors or categories
  differ from its files (the scoring sets a copy starts with are not a
  difference); and the substitutions and parameter values the request sent.
  A number quoted with it says whether it can be set beside another: two
  scores of one product, one on a copy edited since, no longer show the same
  basis. The score of one activity, of one method, each side of
  `compare_impacts` and a batch carry it as `basis`; the databases of a
  substituted score are the ones its chain reached, those of a batch the
  dependencies. Wire revision 99.
- The flows and the activities a score breaks down into, by impact category
  or by single score, and the baseline of a sensitivity sweep say what their
  score rests on, as `basis`, so a share quoted alone keeps it. Wire
  revision 102.
- A scoring set says whether its scores rest on value choices, as `weighs`:
  a score takes a category otherwise than once (its weight, its coefficient
  or that of the row it reads), adds up normalized categories, or is no
  sum. A normalized category scored alone, or damages in one unit added at
  one, does not. A ranking under a set that
  weighs, `score_activities` and a batch score, says once that ISO 14044
  does not allow such a score in a comparison disclosed to the public, as
  `reading_notice`; it is still given. Weights of one over categories in
  different units are not caught. Wire revision 105.
- A method collection can be uploaded as a workbook that lists one
  characterization factor per row, under the labels `Method, Category,
  Indicator, Name, Compartment, Subcompartment, CF`, with an `Indicators`
  sheet giving each indicator its unit. It is the form in which methods are
  published beside an EcoSpold 2 release. Each method family of the workbook
  becomes a collection of its own, named after the upload and the family,
  and saved as a columnar CSV; the workbook itself is not kept. The table
  names a flow by name and compartment only, so the unit each factor is
  written per, and the flow's CAS number, come from the master data
  (`MasterData/ElementaryExchanges.xml`) of an EcoSpold 2 database already
  uploaded: the only one there is, or the one named by `flows_from` on
  `POST /method-collections/upload`. The answer lists the collections made,
  with their number of factors, and the factors left out because the master
  data has no flow of that name and compartment. A collection uploaded as a
  columnar CSV now says so in its format, where it said nothing before
  (wire revision 101).
- A system model can set parameters of the parent's processes, under
  `[[method_parameters]]`: a name, a value and a reason. Every process of the
  parent that declares that input parameter takes the value in the child, and
  its amounts follow, before any block is divided. It is how a child makes a
  method choice its parent wrote as data: Agribalyse writes the recycling
  formula of the Product Environmental Footprint into its packaging
  processes, and `A = 1` takes every recycling credit away from them. A
  parameter that moves no process, or that a process computes by a formula,
  is refused, naming the process. The model's page lists the processes each
  parameter moves, and the delivery sheet names the parameters in the rule
  of each process they moved (wire revision 98).
- The package of a database divided by a system model (`package: ro-crate`)
  is its delivery sheet. It holds the model file as its author wrote it, and
  `allocation.csv`, one row per process that comes from a block of the
  parent: the parent's process it was cut from, its share and the rule that
  gave it (the default key, an exception and its reason, a substitution and
  its reason). The same row, for one process, is at
  `GET /db/{db}/activity/{processId}/division`, which answers null for a
  process the model leaves as it was (wire revision 96). It names the parent by the
  SHA-256 digests of its source files, of the patches applied to them and of
  its journal of changes, and the division as an action of the engine, with
  its version, on the parent and the model, as the Process Run Crate profile
  describes one. The package of any other database carries its own digests,
  so a child's package and its parent's can be matched. The digest of a
  directory of sources is the one
  `find . -type f -printf '%P\n' | LC_ALL=C sort | xargs -d '\n' sha256sum | sha256sum`
  prints there.
- A batch of activities can be scored under one method of a collection, at
  `POST /db/{db}/impacts/{collection}/{methodId}`, with the same body and
  answer as the whole collection. Characterization costs per method, so one
  category of a large database comes back several times faster. The answer
  carries no single score, since one category alone cannot make one.
- `GET /db/{db}/score-pairs?other_database={other}` pairs the activities of
  two databases as the comparison of databases does, without comparing their
  lines, and gives for each pair what a score of the other activity is
  multiplied by to be per unit of this one's product: 3.6 when this one
  makes kilowatt hours and the other megajoules. A pair whose products are
  measured in different quantities, or in a unit no loaded table knows, is
  set apart with its reason rather than given a factor.
- A score names the flows it probably missed: those it read no factor for
  although its method writes the same substance elsewhere in their medium.
  A flow reads the factor of its own subcompartment, of its whole medium, or
  of the one an `if_absent` row sends it to, never a neighbour's: ammonia
  emitted indoors scores nothing under a method that writes ammonia only for
  urban and non-urban air. Each miss says where the method writes the
  substance and what the flow would add at the largest of those factors, in
  the score's unit and as a share of the score; the ten biggest able to move
  the score by a thousandth are shown, and how many more there are. A place
  the method's collection writes for other substances is the method's choice,
  not a miss: water returned to the sea, which gives back no fresh water, is
  not listed. The score of one activity carries them, over HTTP and in
  `get_impacts`, `score_activity` and each side of `compare_impacts`; a batch
  of activities does not look for them. A licence keeping the amounts of a
  database's exchanges keeps the misses too, since each carries one. Wire
  revision 97.

- An edit of an activity can state the dry mass of its products: each is
  named by its flow and given the dry mass of one unit of it, in a unit of
  mass, or its dry mass is removed. This is what a dry mass exception of a
  system model divides by, for a source that keeps the dry matter of its
  products in parameters rather than beside each product. A dry mass of zero
  or less, or in a unit that is not a mass, is refused at the edit. The change
  is kept in the database's history, and an EcoSpold 2 export carries the dry
  mass on the product. Wire revision 87.
- An edit of an activity can state the wet mass of one unit of its products the
  same way. On a product sold in litres or cubic metres this is its density:
  a wet mass key weighs a litre of wine stated at 0.92 kg as 0.92 kg, where
  before it could not weigh the litre at all and left the whole process
  undivided. A wet mass stated on a product is weighed before the product's
  own amount. Wire revision 89.
- A database, a method collection or a reference table says when the engine
  made it: on upload, copy or derivation, to the second and in UTC
  (`added`, as `2026-10-28T13:30:59Z`, in the lists of databases, method
  collections and reference data, and `DatabaseInfo.added` in pyvolca). A
  list can be ordered by it. What the configuration declares, what is built
  into the engine, and what was uploaded before this release carry none:
  the moment is not guessed from the age of a file, which every edit renews.
  Wire revision 90.
- A system model can substitute a coproduct rather than divide it. A line
  under `[[substitutions]]` names the coproduct of a process, the process of
  the parent it displaces, how much of that process's product one unit of the
  coproduct displaces, and why. In the child, the products left carry the
  whole process, credited with what the coproduct displaces, and a process
  that bought the coproduct buys the displaced product instead. For example,
  the 18 m3 of biogas of a slurry digester, substituted by natural gas at
  23.3 MJ per m3, leave the digestate the whole digester, less 419 MJ of
  natural gas. A substitution that would leave a process no product to carry
  it, or credit a process the child does not hold, is refused when the child
  is derived. The system model of a child lists its substitutions with the
  names of the processes they take. Wire revision 91.
- An uploaded database can be renamed, at `PUT /db/{db}/display-name` with
  the new name as a JSON string, or `set_display_name()` in pyvolca. Only the
  name it is shown under changes: the name it is addressed by stays, so its
  links and the databases depending on it keep working. A blank name is
  refused, and so is a database the configuration file declares, whose name
  is written there. Wire revision 92.
- A reference table can be read row by row, as its CSV says it, loaded or not:
  `GET /flow-synonyms/{name}/rows`, `/units/{name}/rows` and
  `/compartment-mappings/{name}/rows` give the header and every row, all
  as wide as the widest of them (a missing last cell, like the optional `kind`
  of a compartment row, comes back empty). This is what lets the web interface
  open a unit table or a compartment mapping and search it. A compartment
  mapping also downloads as its CSV
  (`GET /compartment-mappings/{name}/download`), as units and synonyms
  already did. Wire revision 93.
- An uploaded database's description can be changed or removed, at
  `PUT /db/{db}/description` with the new text as a JSON string, or `null` to
  remove it, or `set_description()` in pyvolca. The spaces around it are
  dropped, and a blank one counts as none, at the upload too. A database the
  configuration file declares keeps the description written there. Wire
  revision 94. A carriage return in a setting written to an upload's meta.toml
  (its name, description or licence text) is now escaped, so the file stays
  valid TOML.

- Comparing two databases now also lists the activities that say the same
  thing in both, each with the activity it was paired with and how the pair
  was found, so a script can follow every activity of one database to its
  counterpart in the other, not only those that changed. Wire revision 86.

### Changed

- A parent database exports to an openLCA package. Each process of several
  products it keeps whole is written whole, with an economic allocation
  factor per product: the shares the `price` key gives, so prices an expert
  set in the parent are in the package once every product of the block has
  one. Until then, as when a price in euros stands beside prices deduced from
  shares, the process is written with the shares its products declare, and
  the export names it with the reason. openLCA divides the process by them. Read back, the package gives the
  inventories of the child divided by price. Before, the export was refused.
  A process that makes one product twice is refused, since openLCA keys a
  factor by its product.

- The usage log counts a computation only when the terms of use of the
  database it read ask for it. Before, every database that declared its
  release was counted, without its readers being told. An own licence now
  carries the clause `usage`: `"anonymous"` counts the computations for the
  publisher, and `"organizations"` also gives each reader's organization and
  email domain. The clause needs `accept = true`, because readers accept it
  with the text. The terms a reader is asked to accept carry it too, through
  REST and MCP alike. Terms that count nothing keep the fingerprint they had,
  so acceptances already given stay valid. A clause that is added or changed
  is asked again. A usage line now lists its `counted` releases, each with
  its `disclosure`. `reads` still lists the same releases alone, until 0.17.
  Wire revision 95.

### Fixed

- An openLCA package of schema version 4 or 5, which is what openLCA 2 writes
  today, loads as a database. It used to be refused for its version alone:
  version 4 changed only the fields of an EPD and version 5 only added the
  analysis groups of a product system, neither of which the reader uses, so
  their documents read as version 3's.
- `./build.sh` links on a glibc Linux without a distribution MUMPS. There
  `build-mumps.sh` builds MUMPS from source as static archives, which, unlike a
  distribution's shared library, do not bring the BLAS, LAPACK and gfortran
  runtime they call, so the executable failed to link with undefined `dgemm_`
  and `_gfortran_*` symbols. The link now names OpenBLAS and libgfortran when
  only those archives are found, as the static builds already did.
- A passenger transport counted in `p*km`, the spelling openLCA gives the
  person-kilometre, or in `p.km` or `p⋅km`, reads its unit, as `t.km` and
  `t⋅km` already did for freight. The unit table held `pkm` and `person*km`
  only, so such a quantity converted to nothing else. Data version 14.
- An ILCD export is valid against the ILCD 1.1 schemas. Every dataset said
  no format version, a process gave its location in a form the schema does
  not have and before its reference flow, a line had no mean amount, wrote
  its location after its amount and its comment in the wrong namespace, a
  CAS number was not padded to six digits (`000124-38-9`), and a process type
  went in a field that does not exist. Tools that check the schema refused
  these packages. The type of dataset is now written as
  `typeOfDataSet`, and read from there, which is where ILCD packages made
  elsewhere give it; a type from another format, which none of ILCD's five
  values names, is left out. Packages written before still read the same.
- A SimaPro method file whose every line is padded with separators
  (`Impact category;;;;;`) loads with its categories, its name, its damage
  categories and its normalization and weighting. It used to load empty and
  report success. A method file that yields no impact category is now
  refused with a sentence that says so, and a collection whose files partly
  fail to parse names each failing file and its reason, not only their
  number.
- A child divided from an edited parent says so. Its data carry every change
  made on the parent, yet its history was empty, the list of databases said
  it was not edited, and the changes report of its package named the system
  model alone. Now its history lists the parent's changes first, each line
  saying the database it was made on (`database`); it reads as edited; and
  its changes report gives the parent's changes under their own heading. A
  copy of a child carries the parent's changes and its own copied ones, not
  those made on the child since. Wire revision 100.
- A single EcoSpold 2 file (`.spold`) loads as a database. Sent as is, it used
  to be taken for EcoSpold 1 and refused; given as the path of a database, it
  was refused as an unsupported file; and in a folder, a name of one part
  (`lyocell.spold`), or of more parts whose last two are not identifiers, was
  refused. Such a file now names itself by the activity id and the reference
  product it states, and the load says so. Every other name is read as before,
  a name of two parts included even when they are words, so no database
  already loaded changes its identifiers.
- The waste an EcoSpold 2 database sends to a treatment of a database it
  depends on, such as ecoinvent, is now treated there and counted in its
  scores, which rise accordingly. The treatment is found as any input's
  supplier is: by the identity the file names, or by name and unit when that
  identity is in no dependency, and the activity's inputs show it. Before, such
  waste was left with no treatment and no burden. An activity's inputs now call
  such a waste line, within its own database too, a waste sent to treatment
  (`SentToTreatment`), or `TreatmentNotLoaded` when its treatment is found
  nowhere, where they called it `TreatsWaste`.
- An input that names a supplier activity found in no database, but whose
  product a dependency supplies, now shows that supplier among the activity's
  inputs. It was already linked to it and counted in the scores, but the
  inputs showed no supplier, and the interface then labelled the line with the
  activity's own database.
- When a key divides none of a database's blocks, the refusal counts the
  blocks of several products it could have divided, not every process of the
  database.
- Comparing a database with its SimaPro CSV export paired none of its
  activities: SimaPro writes " U" or " S" after a product's geography, so no
  product name matched. That mark is now set aside with the geography, when
  pairing activities by name and lines by flow name.
- Comparing a database with its SimaPro CSV export left alone every activity
  whose name, with its geography, is longer than 80 characters: SimaPro cuts
  the name there. A last rung, 'SameCutNames', pairs what the others left by
  their names cut the same way. Two long names alike over their first 80
  characters are then one name: several of them on one side are reported
  ambiguous. Two names both longer than 80 characters never pair there, since
  SimaPro writes none. Wire revision 88.
- A parent answers by itself an input that buys a coproduct of one of its
  blocks kept whole, such as the bran of a wheat milling. Before, such an
  input counted as unresolved, so the parent could not be opened again after
  a restart. When the database it was read from was loaded, the input was
  filled from that database's declared shares instead, and the parent called
  itself complete. The input is now linked to the block under the
  coproduct's own key, which is the piece its child cuts. Caches are rebuilt
  once.
- Sea water and brine took the factor of fresh water in water use when the
  method wrote its CAS numbers with leading zeros (007732-18-5) and the
  database gave its sea water a CAS number. A factor matched by CAS is lent
  to every flow of that substance only where the method gives the substance
  one value; the check that the values agree read the CAS as written, while
  the lending read it without the zeros, so the check never applied. Both
  now read it the same way. A database exported to SimaPro CSV, which gives
  sea water the CAS of water, scored 35 to 64 times higher in water use than
  the same database read from EcoSpold 1; the two now agree.

### Deprecated

- The `characterized_share` of `get_impacts` (with `include_diagnostics`) and
  of `compare_impacts` adds up the quantities of every flow whatever their
  unit, so a kilowatt-hour of nuclear electricity reads close to nothing
  characterized in climate change, its becquerels of radon outweighing its
  kilograms of carbon dioxide. It is removed in 0.17.0: read
  `probable_misses` instead.

## [0.16.0] - 2026-10-25

### Added

- A database divided by price, dry mass or wet mass is now a child of a
  parent, divided by a system model: a small TOML file that names the
  property for every process of several products, and the exceptions, each
  with its own property, the reason for it, and the processes it takes, by
  category or by identifier. The file is kept beside the child as written,
  and a new page of the engine gives it back with, for each exception, the
  processes it takes. Each product of a child says which property divided it,
  so a cheese dairy divided by mass in a child priced everywhere else is not
  shown as priced. A model that names a key the engine does not read, an
  exception without a reason, one that takes no process or divides none of
  those it takes, and a process two exceptions take, are each refused with
  what is wrong. Wire revision 85.

- A database derived from a parent is divided from the parent as it stands,
  its edits included, rather than from the files: a price changed on the
  parent changes the shares of the derived database, at once for a new
  derivation and at the next load for an existing one. An input that
  consumed a coproduct, which found no supplier in the parent, is linked to
  the process that now produces it.

- An edit of an activity can price its products: each is named by its flow
  and given an amount in a currency, or its price is removed. The change is
  kept in the database's history with its reason, and replayed when the
  database is loaded again. It is the one edit that reaches the reference
  product or a coproduct, and only for its price. A negative price is
  refused, and pricing a product beside others whose prices were deduced
  from their shares warns that each of them needs a price. Wire revision 84.

- A database can be read as a parent: under the `none` allocation key, a
  process of several products is kept whole, with its inventory as the
  source states it, and each product's declared share becomes a price
  deduced from it. A child divided from the parent by price then
  divides it back into the declared shares. A process kept whole has no
  column of its own, and the warning says why instead of asking for a
  missing share. Deriving a parent from a source with no process of several
  products is refused, the result being the same database. Wire revision 83.

- The openLCA export refuses a process a parent database keeps whole,
  which openLCA would read with the whole inventory on every product, and
  asks for a child of it instead.

- A product line can carry a price, and a database can be divided by what
  each product brings in: the `price` allocation key gives each product of
  a multi-output process the share of its quantity times its price. The
  EcoSpold 2 reader keeps the `price` property it used to drop, and the
  EcoSpold 2 writer now writes the dry mass, wet mass and price of each
  line, which an export used to lose without a word. A line can also carry
  a price marked as deduced from a declared share rather than stated in
  money; it is written under a property name of its own so no other tool
  takes it for a currency, and the key refuses to compare it with a stated
  one. Nothing deduces such a price yet. The key also refuses a product with no price, prices in two
  currencies, a product that brings in less than nothing, and a process
  whose products all sell for nothing. Wire revision 82.

- A unit table downloads as the CSV the engine reads
  (`GET /units/{name}/download`), the built-in "Default units" included,
  as a synonym table already could. A script converting kg to g or m3 to l
  no longer keeps its own copy of the factors. pyvolca reads it with
  `download_units()`, and `unit_table()` returns each unit's measure and
  factor. Wire revision 81.

- Each row of a batch score through the REST route, and each entry of a
  database's catalogue, now gives the amount the source declares for the
  activity's reference product (`productAmount`), and a batch row its unit
  (`productUnit`). The sign tells a wastewater market written with -1 m3
  from a treatment written with +1 m3, whose lines a relink mapping from
  one to the other must turn; the unit tells a process per kg from one per
  m3. The score stays per one unit of what the activity does whatever the
  amount: both of those score the treatment of one m3, and a coproduct
  declared at 0.07 kg is still scored per kg. Both are absent for an activity without a
  reference product. A client had to look these up one activity at a
  time. pyvolca reads them as `ScoredActivity.product_amount` and
  `product_unit`. Wire revision 80.

- A relink mapping row can say that its target counts the demand the other
  way than the supplier the line was written for, in a new `direction`
  column (`opposite`, or `same`, the default). A Brightway workbook written
  for an EcoSpold 2 background sends 0.018 m3 of wastewater as an input of -0.018 m3 to a
  wastewater market whose reference is -1 m3. Relinked to a treatment whose
  reference is +1 m3, the line stayed -0.018: the treatment ran backwards
  and scored a credit, so ecotoxicity and marine eutrophication came out
  negative. With `opposite` on the row the line becomes a demand of +0.018.
  An export writes the line turned, its formula dropped and said. Only a
  database whose lines are read as written (EcoSpold 2, openLCA, Brightway)
  is turned by it: a SimaPro, ILCD or EcoSpold 1 line already takes its
  supplier's sign, so there the column changes nothing, and one mapping
  serves a source of either kind.

- A change made to a database of one's own can say why, in a note: every
  write (activities written, rewritten or deleted, exchanges edited,
  database parameters changed, changes applied from a comparison) takes an
  optional `note`. The engine keeps it in the database's journal, with the
  amounts and parameter values each change replaced. `GET
  /db/{db}/history`, the `get_database_history` tool and pyvolca's
  `database_history()` read that history back in words, oldest first.
  A database's status now says whether its data differ from its original
  files (`modification`: edited, or divided otherwise). Such a database is
  exported only as an RO-Crate package, which carries `CHANGES.md`, the
  report of every change and its reason, cites the original it was made
  from, and says that its publisher did not make these changes. A plain
  export of it is refused with a 400 saying so; pyvolca asks for the
  package itself. Beside the report, that package carries the database's
  licence in plain text, in `LICENCE.txt`; an unchanged database's package
  holds its export alone, as before. Wire revision 79.

- Loading a method now warns when one of its impact categories gives a
  flow two different factors at the same place. A database flow matched by
  its name can get only one of them, and the engine used to keep the larger
  without a word. An openLCA package of EF 3.1 holds two "Chromium III"
  lines for air, low population density, one of them carrying the
  Chromium VI factor, almost thirteen times the other.

- A method collection can be read from an openLCA method package, the
  archive that holds many methods side by side. `package-method` names the
  one to read; its impact categories become the collection and its
  normalisation and weighting sets become single scores. A package with
  several methods and no `package-method` is refused with the list of the
  methods it holds. A factor takes the CAS number from the package's flow
  file, since openLCA writes it there and not on the factor: without it, a
  database that names a refrigerant otherwise than the package scored its
  ozone depletion nearly two thousand times too low.

- A publisher can ask the readers of a database to accept its terms of use
  before reading it: `accept = true` beside `licence_text`, in the engine's
  configuration and in an upload's metadata. Until a reader accepts them,
  every request reading that database, or a database built on it, is
  refused with the terms and how to accept them. A browser or a script
  accepts by sending the fingerprint of the text in the `volca_terms`
  cookie; an assistant, by calling the `accept_terms` tool once the user
  has agreed. New terms have a new fingerprint, so they are asked again.
  Standard licences never ask it. pyvolca has `terms_to_accept()` and
  `accept_terms()`. Wire revision 78.

- The database quality report now checks the water balance of each
  activity: water released to rivers and soil should not exceed, by far, the
  water the activity withdraws or buys. A published greenhouse tomato
  releases 3.26 m3 of water per kg while taking in 0.019 m3, a unit slip
  (kilograms written as cubic metres). Water-use methods credit
  water released, so that one line gave the tomato a negative PEF score.
  Water evaporated to air is left out, since rain-fed crops evaporate rain
  that nobody declares as an input. Wire revision 63.

- Scoring-set formulas read more: comparisons (`a > 2` gives 1 or 0),
  `if(condition; then; else)`, `min`, `max`, `sum` and `average` of any
  number of values, and every function the engine reads in SimaPro,
  EcoSpold 2 and openLCA formulas (`log10`, `round`, `trunc` and the
  others), by their names in any case. A formula that read before gives the
  same value.

- Each exchange line of an activity has a `formula` field: the formula its
  amount follows, and the name other formulas read that amount by. EcoSpold 2
  datasets, SimaPro files and openLCA packages fill it, written in Volca's formula language,
  when the formula gives the amount the dataset states; a formula that gives
  another number, or that reads a link to an outside spreadsheet, is left
  out, as the quality report already counts for EcoSpold 2. A unit conversion in a formula
  is read with the factors the package ships in its master data. A SimaPro
  line recorded in another unit than the engine's (grams for kilograms) has
  the conversion written into its formula: `Qm * 0.001`. An openLCA line
  gets the same, and its sign where the engine counts it the other way (ore
  returned to the ground is a resource taken in a negative amount). It is
  `null` for the other formats for now. Wire revision 64.

- A SimaPro file's database and project parameters are kept once, for the
  whole database, instead of being copied into each of its processes. Loading
  a file warns when a project parameter replaces a database parameter of the
  same name. Two spellings of one parameter name that differ only in case
  are one parameter: the project's `DbIn` now replaces the database's
  `dbin`, where an amount reading `dbin` could get the database's value.
  An openLCA package's global parameters are kept the same way.

- A parameter keeps the unit its source states and what the source says it
  stands for: an EcoSpold 2 parameter its English name, comment and unit, a
  SimaPro parameter its comment, an openLCA parameter its description.

- An input parameter keeps the uncertainty its source gives it: lognormal,
  normal, triangular or uniform, with its numbers. A calculated parameter
  has none of its own, since its spread follows from what it reads.

- An activity shows the parameters its formulas read: `parameters` for those
  the process defines, `databaseParameters` for those of its database it
  reads, directly or through the database's own formulas, and does not
  define again. Each has its name, value, formula when it
  is calculated, unit, description and, for an input, its uncertainty
  (`{"distribution": "lognormal", "geometricMean": 20.53, "geometricSd":
  1.07}`). A database whose licence keeps exchange amounts to itself shows
  neither, since the values give the amounts away. pyvolca reads them, and
  the `formula` of each exchange. Wire revision 65.

- A Brightway workbook keeps its parameters and its formulas. Its project
  and database parameters are the database's, a database parameter
  replacing the project parameter of its name; the parameters of an
  activity's group are the activity's, and a section naming no group is the
  activity's alone. Each keeps its unit, description and uncertainty (a
  lognormal whose `loc` is not the logarithm of its amount, or a
  distribution the engine has no shape for, is left out with a warning). A
  parameter whose formula Python cannot read here keeps its stated amount,
  and loading names a formula that gives no value. An exchange formula, written in Python
  (`max(mass * 2 - 1, 0) ** 2`, `a if mass > 1 else b`), gives the line its
  amount: a line written `0` with a formula used to count for nothing. Where
  the amount column says another non-zero number, loading warns and takes
  the formula's value. A formula reading a name nothing defines, or
  dividing by zero, is left aside, with a warning, and the amount column is
  read.

- Scores, inventories and supply chains can be asked for at other values of
  a database's input parameters, without reloading it: the request body
  takes `parameters`, a list of `{name, value}` for a parameter of the
  database and `{process, name, value}` for one of a process's own, next to
  the substitutions it already took. The amounts whose formulas read those
  values are computed again for that request, a process's own value of a
  name winning over its database's in every formula the process reads, and
  a value set on one product of a multi-product process holds for all its
  products. An input supplied by another database follows its new amount,
  so a process buying French electricity by one formula and German by
  another can be switched from one to the other. Values that move
  emissions or inputs reuse the loaded database's factorisation, corrected
  by the columns that moved: a value that moves a supplier's amount answers
  in 0.13 s on the largest database measured, against 2 s for factorising
  again. A value that would make the technosphere singular is refused, and
  one that moves very many processes at once factorises again for that
  request. A value is refused,
  with its name, when nothing of that name can be set (unknown, or
  calculated by a formula), when a formula would divide by zero, or when a
  SimaPro allocation share written as a formula would move with it. The
  assistant's `get_impacts`, `get_inventory`, `get_supply_chain` and
  `score_activity` take the same `parameters`, and pyvolca's
  `ParameterValue`. An activity's `databaseParameters` now also lists the
  database parameters its allocation shares read. Wire revision 66.

- Batch scoring (`POST /db/{db}/impacts/{collection}`) takes
  `parameterSets`, a list of value lists written as `parameters` is: every
  process of the batch is scored at each set, one set after the other, and
  each row carries `parameterSet`, the position of its set (`null` without
  sets). A set that cannot be computed refuses the request, the error naming
  its position, and a hosting limit on the activities of one request counts
  a process once per set. On the largest database measured, 1 000 values of
  a parameter that moves a supplier's amount are scored in 52 s, against
  0.13 s for each request sent alone. The assistant's `score_activities`
  takes `parameter_sets`, and pyvolca's `score_activities` too. Wire
  revision 68.

- `POST /db/{db}/activity/{pid}/reduced-model/{collection}` gives the scores
  of an activity as a function of the parameters it names, for a program to
  compute them at many values without asking the engine again (Monte Carlo,
  sensitivity indices). The answer holds the scores at the database's own
  values; the processes these parameters move, each with its exchanges as
  formula trees (`["*", 2, "yield"]`), their stored amounts and the factors
  of its emissions; the scores of one more unit of each supplier, and the
  scaling it gives the moving processes; and the scoring sets as formulas
  over the category totals. Rebuilding the moving columns and solving a
  system of their size gives the engine's scores exactly, loops included.
  It is refused when a parameter moves an allocation share, or moves more
  than 500 processes. On the largest database measured, a model of 104
  moving processes and 413 suppliers answers in 2.3 s and weighs 1.8 MB.
  The assistant has it as `get_reduced_model`, and pyvolca as
  `reduced_model`, whose `evaluate` computes the scores at many sets with
  numpy. Wire revision 69.

- The scores of an activity take `exchange-contributions=true`, which splits
  each score by the activity's own lines, so a recipe can be grouped into
  stages (ingredients, transport, packaging) by whoever knows them. A loaf
  of bread using 0.8 kg of flour that scores 0.5 per kg, 0.2 kWh of
  electricity that scores 0.1 per kWh, and emitting 0.05 kg of carbon
  dioxide gets three lines of 0.40, 0.02 and 0.05, which add up to its
  0.47. Each line is named by its `position` among the activity's
  exchanges, which `get_activity` now gives for each exchange. Asked with
  substitutions it is refused; asked with parameter values it splits the
  score at those values. Scoring sets are not split, and the lines stay
  empty when the database's licence keeps its detail or its inventory to
  itself. The assistant has it as `exchange_contributions` on
  `score_activity`, and pyvolca as
  `get_impacts_batch(exchange_contributions=True)`. Wire revision 70.

- `GET /formula-language` describes the language parameter and exchange
  formulas are written in: each function and operator with its usage, its
  meaning and an example with its value (`sqrt(16)` gives 4), the operators
  by how tightly they bind, and the rules for numbers, names and arguments.
  It is read from the table the engine reads formulas with, so the two
  cannot differ, and `volca dump-formula-language` prints it.
  `POST /db/{db}/formula-check` gives what a formula would give where it is
  written, at the database's own values: in a bread whose `yield` is 0.8,
  `1 / yield` gives 1.25 and reads `yield`. A name that has no value is
  named, a cycle is called a cycle, and a formula written on a line takes
  that line's place, so a name reading the line back is a cycle too. On a
  line, a formula that is one parameter, or a number times one, whose unit
  does not convert to the line's is warned: a distance in metres on a line
  in kilograms. It is refused when the database's licence keeps its
  inventory to itself, since the value reads its amounts. The assistant has
  them as `get_formula_language` and `check_formula`, and pyvolca as
  `formula_language()` and `check_formula()`. Wire revision 72.

- An edit of an activity's exchanges can set an activity's parameters, give
  a line a formula or drop it, and remove a parameter: `setParameters`,
  `setFormulas` and `removeParameters`. Once the edit is in, each line whose
  formula no longer gives its amount takes the formula's value, and the
  answer lists it under `restated`: in a bread whose flour is `1 / yield`
  (1.25 kg at a yield of 0.8), setting the yield to 0.5 moves the flour to
  2 kg, and a smoke line reading the flour line by its name moves with it.
  Setting a named line to another amount moves the lines that read it too,
  where they used to keep their old amounts. A parameter set on one product
  of a block is set on every product of it. A removal is refused while a
  formula still reads the name, a cycle is refused as a cycle, and so is a
  second spelling of a name, or the name of a line. An edit that would move
  an allocation share is refused, since the amounts were split by the old
  one. The assistant's `edit_exchanges` takes the same, and pyvolca's
  `edit_exchanges(set_parameters=, set_formulas=, remove_parameters=)`.
  Wire revision 73.

- A database's own parameters, the ones every process reads unless it
  defines its own, can be read and edited: `GET /db/{db}/parameters` lists
  them, and `POST /db/{db}/parameters` sets and removes them
  (`setParameters`, `removeParameters`). Every process that reads an edited
  parameter, directly or through a calculated one, is restated as an edit of
  that process would restate it, and the answer names the processes that
  moved: with `salt_g = salt_kg * 1000` and a line `salt_g / 100`, setting
  `salt_kg` from 0.01 to 0.02 moves that line from 0.1 to 0.2, and
  `salt_g` shows 20. A removal is refused while a formula still reads the
  name, naming what reads it, and so is an edit that leaves a process or a
  calculated parameter without a value. Reading them needs the licence to
  read the inventory. The assistant has `get_database_parameters` and
  `edit_database_parameters`, and pyvolca `database_parameters()` and
  `edit_database_parameters()`. Wire revision 74.

- Scenarios: parameter values saved on a database under a name, such as
  "high salt" for `salt_kg` at 0.02. `GET /db/{db}/scenarios` lists them,
  `PUT /db/{db}/scenarios/{name}` saves one (`{"parameters": [{"name":
  "salt_kg", "value": 0.02}]}`), replacing what that name held, and
  `DELETE` drops it. To score one, a client sends its values as the
  parameters of a scoring request. A save is refused when a scoring request
  would refuse the values, and on a database the engine reads from its
  configuration, where it would be lost at the next restart. A scenario an
  edit of the database has since made unusable is listed with the problem.
  Scenarios go along with a copy of their database. The assistant has
  `list_scenarios`, `save_scenario` and `drop_scenario`, and pyvolca
  `scenarios()`, `save_scenario()` and `drop_scenario()`. Wire revision 75.

- A SimaPro export writes the parameters and formulas of the database: its
  own parameters in the file's database parameter tables, each process's in
  its block, and each line's formula in its amount cell, so the file read
  back moves with its parameters as the database does. A database parameter
  `yield` at 0.8, spread uniformly from 0.6 to 0.9, is written
  `yield;0.8;Uniform;0;0.6;0.9;No;`, and a flour line `1 / yield` keeps that
  formula. A formula is written only when SimaPro reads it back as the same
  formula; otherwise its value is written and the export's warnings name it
  (`round` is one: SimaPro rounds half to even). A line another formula reads
  by its name becomes a parameter of that name. The warnings also count the
  parameters stating a unit, which SimaPro has no column for. The EcoSpold 1
  and ILCD exports, which write no parameter, now say which processes have
  formulas written as their values, and every export says how many saved
  scenarios it leaves out.

- An openLCA export writes the parameters and formulas too: the database's
  as global parameters, each process's as its own, and each line's formula as
  its amount formula, times the unit conversion and sign its amount is written
  with. A formula openLCA would read otherwise is written as its value and
  named in the warnings, as for SimaPro. openLCA computes a global formula
  with the global values only, where the engine uses the process's own: a
  process that redefines a name a database formula it reads depends on gets
  that formula as its own parameter, so both compute the same amount. A
  process split by a share formula is written at the share's value, and the
  warnings say so.

- Every inventory line can be edited, including one supplied from another
  database or by its product. Each exchange of an activity carries the
  `selector` an edit reaches it by, taken from what the line itself states:
  its supplier when it names one, otherwise its flow and its location. A
  bread that buys electricity by two lines naming no supplier, one in France
  and one in Germany, gets `{"kind": "input", "flow": "…", "location": "FR"}`
  and the same with `"DE"`, so each can be changed alone, and the edit still
  replays when the database supplying the electricity is not loaded.
  Comparing two activities and applying the changes now lands on those lines
  too. pyvolca has `ExchangeSelector.input_of_flow`, `waste_of_flow` and the
  `selector` of each exchange. A journal holding an edit by flow is not read
  by an older engine. Wire revision 76.

- An openLCA package's parameter sets are read as scenarios of the database.
  A product system "PV system" with a set "Long life" (`lifetime` at 35) is
  listed as the scenario "PV system: Long life", marked `shipped`, beside the
  scenarios saved on the database, and on a database read from the
  configuration too. A shipped scenario can be neither replaced nor dropped:
  it comes back with the package at every load. Two sets that end up with the
  same name are both left out, and so is a value set on an impact category's
  parameter, which the engine does not read; loading the package says which.
  pyvolca has `Scenario.shipped`. Wire revision 77.

- An openLCA export writes the package's product systems back, with their
  parameter sets, and the scenarios saved on the database go with them. The
  product system "PV system" keeps its identifier, its reference process and
  how much of it, and lists the processes its suppliers reach, linked as the
  exported processes name their suppliers. A scenario saved as "PV system:
  Hot climate" becomes that system's set "Hot climate", in place of a set of
  that name; one saved under another name goes, under that name, on the
  first system whose name no other system has and that has no set of that
  name. Read back, each scenario is listed once. The export says which
  product systems it leaves out (their reference process is no longer in the
  database), which values name a process gone, which saved scenarios have a
  problem or no system to go on, and which would read back as none (another
  system of the same name has a set of that name). A cached openLCA package
  is read again once.

- An EcoSpold 2 export writes each dataset's model: its parameters, with
  their unit, spread and comment, and each line's formula and the name other
  formulas read it by. EcoSpold 2 has no parameter for the whole database, so
  each dataset carries a copy of those it reads, at the value they take
  there: a database parameter `loss = 1 - yield * waste_rate` (0.2 at
  `yield = 0.8`, `waste_rate = 1`), read by a process with its own
  `waste_rate = 0.5`, is written in that dataset as 0.6. Read back, the engine
  computes the same amounts at any value of the parameters. A formula
  EcoSpold 2 cannot write (one calling `round`) is written as its value, and
  the export names it, as it counts the database's parameters no process
  reads. A parameter whose name in the file is its variable's no longer reads
  that name as its description.

- A Brightway workbook export writes the parameters and formulas too: the
  database's in a `Database parameters` section, each process's in a
  `Parameters` section of its activity, and each line's formula in a
  `formula` column, written in Python as Brightway reads them
  (`2 if a > 1 else 3`, `x ** 2`). Brightway reads the workbook back and
  computes every formula to the amount the engine gives. Brightway computes
  the database's parameters once, where the engine computes them with a
  process's own names: a database formula reaching a name the process
  defines is copied into that process's section. A parameter whose name
  Brightway reserves (`power`, `sum`, `yield`) is left out and the formulas
  reading it are written as their values, as are formulas Python computes
  otherwise (`round` rounds a half to even, `and` gives one of its operands);
  the export names them. It also names the processes with formulas and no
  parameter of their own, which Brightway keeps without recomputing, and the
  lognormal spreads it cannot write (one centred elsewhere than the
  parameter's amount). Every export writes each name a formula reads as its
  parameter spells it: Brightway tells `Yield` from `yield`.

### Changed

- A database is no longer read from its files under a property: the
  `allocation` of a database entry and of an uploaded database accepts only
  `declared` and `none`, and refuses the others with what to do instead.
  Asking for a derived database now says whether it is a parent, read from
  the files with each process of several products kept whole, or a child of
  a parent, with the text of its system model; the request no longer takes
  an allocation key. A derived database kept by an older version under a
  property is refused at load, named, and must be derived again from a
  parent. In pyvolca, `derive_database` takes `parent=True` or
  `system_model=` (the text or the path of the file), and `system_model()`
  reads a child's model back. `allocation="none"` still asks for a parent,
  with a warning, until pyvolca 1.0; a property there is refused.

### Fixed

- A configuration file with one entry missing a field it needs, such as a
  database without its name, is now refused with the field named. The engine
  used to read the whole list of that entry as absent and start with no
  database, without a word.

- Deriving a database under a property key that divides none of its blocks
  now names the first three blocks it could not divide and the reason, such
  as a missing dry mass or prices in two currencies, instead of only
  counting them.

- An EcoSpold 2 input that names no supplying activity is now linked to the
  process of its own database that makes the product it buys, when only one
  process makes it. A product several processes make is still left for a
  dependency, the line carrying no geography to choose by. A parent exported in EcoSpold 2 and read back under a key used to
  leave every input that bought a coproduct without a supplier, which
  scored the processes downstream as if that input were free.

- An EcoSpold 2 file holding a process with several products now comes
  back with every product when it is read under a key that divides it. Each
  product's process used to claim the one name the file carries, and only
  the last was kept.

- Sea water and brine withdrawals no longer count in EF 3.1 water use read
  from the JRC distribution. That method names its fresh water resource
  plain "water", a name no flow carries, so the engine matched it by its
  CAS number and then lent its scarcity factor to every resource sharing
  that number, ocean water and brine among them. The adapted method leaves
  both out, as AWARE does. "water" now reads as fresh water of unspecified
  origin, and "sea water" and "brine" as substances of their own
  (data version 12).

- A written activity sending waste to a treatment of another database can
  now be exported. The engine filed the waste among the products, where
  every reader of a waste line fails to find it: the export refused the
  database for "a flow absent from the registry", and the activity page
  showed the line as an unresolved flow. The score was right. A database
  written before this fix keeps the misfiled flow until it is written again.

- Emissions of mecoprop-P count in the EF 3.1 human toxicity categories. The
  adapted method gives the enantiomer an ecotoxicity factor of its own but no
  human toxicity factor, so its human toxicity scored zero. It now reads the
  factor of mecoprop, the racemic mixture, as S-metolachlor already reads
  metolachlor's, and keeps its own ecotoxicity factor (data version 11).
- A SimaPro, ILCD or EcoSpold 1 database sending waste to a treatment of an
  EcoSpold 2 or openLCA dependency, such as an ecoinvent treatment, now
  charges that waste. These formats write a treatment as taking in +1 kg of
  waste, so they send 3 kg to it as an input of +3 kg; an ecoinvent
  treatment is written as giving out -1 kg, and the input of +3 kg was read
  as 3 kg taken back from it, a credit instead of a burden. Each database
  now says which way it writes its treatments, and an input crossing to the
  other way takes the treatment's sign. A database saved in the cache before
  this is read again from its files once. An export writes such a line the
  way its format reads it, so that it charges the same waste once read back:
  the -3 kg an EcoSpold 2 database sends to an ecoinvent treatment is
  written +3 kg in SimaPro, and the other way round. Its formula, which no
  longer gives the written value, is dropped, and the export says so.
- A SimaPro export names the treatment each waste goes to in a dependency,
  as it names the supplier of an input: by the waste alone it was read back
  sent to whichever treatment of that waste came first, a market for
  wastewater instead of its treatment, or an incineration without energy
  recovery instead of one with it. A Brightway export, which refused such a
  waste, now writes it as a row naming the treatment, signed as the
  treatment's reference: -3 kg to a treatment giving out -1 kg, +3 kg to one
  taking in +1 kg. A formula on that row turns with its amount.
- Finalizing a database relinked with a mapping, before it was finalized,
  keeps the links the mapping made, and so does adding or removing one of
  its dependencies in between. Both relinked the database without the
  mapping: every input only the mapping could link came back unlinked, and
  a script had to relink a second time. The mapping is still held in memory
  only: once the engine restarts, or the dependency is loaded again, the
  links it made are gone.
- A container started again no longer rebuilds the synonym candidates of its
  methods. They were saved in the working directory of the container, which
  is gone when it stops, while databases and methods go to `VOLCA_DATA_DIR`;
  they now go there too, as do the reference tables sent through the API
  (flow synonyms, compartment mappings, units, energy densities), which the
  next start looked for in the wrong place. A start that already holds a
  candidate also no longer extracts its synonym pairs before noticing it need
  not. A start that finds its caches on disk, with the EF 3.1 method loaded,
  went from 22 to 13 seconds on a desktop machine.
- A database exported as SimaPro CSV or as a Brightway workbook keeps the
  CAS number of each substance. Both writers dropped it, so a method that
  recognizes a substance by its CAS no longer scored it after re-import: a
  cotton farm's pesticide, acetamiprid, vanished from its freshwater
  ecotoxicity, which came back 77 % off. SimaPro now writes the substance
  list it writes itself at the end of a file, one name and CAS per line;
  Brightway gets a "CAS number" column. Since SimaPro binds a CAS to a
  name, a name carrying two different CAS numbers gets none, with a
  warning, and a CAS stated on only some flows of one name reaches them
  all, with a warning too.

- A SimaPro activity whose name holds a slash keeps its whole name. The
  reader looks for a place after a slash, as in « Maize grain, at farm/US U »,
  and took any capitalised word for one: « Spinning to yarn, Elastane
  (Spandex/Lycra), 120 dtex » was read as « Spinning to yarn, Elastane
  (Spandex » at « Lycra), », and nine yarns of different counts came back
  under one name. A place is now one word of letters, digits and dashes that
  ends the name, alone or before a one-letter flag.
- A database exported as SimaPro CSV or as a Brightway workbook comes back
  buying each input from the same supplier. An input bought from a database
  it depends on was written as the bare product, so the re-import bought a
  global or a production process in place of the market at the place the
  engine had linked; and when several activities of the file make one
  product (fourteen cotton farms all making seed cotton), every buyer came
  back on the first of them. Uploaded again on the same background, a
  cotton database scored up to 700 times off on toxicity. Both formats now
  name the supplier's activity and location on the row, as their own
  readers expect. An ILCD export, which can name a product and a location
  but never the process making it, refuses an input bought from a
  dependency and two makers of one product at one place; EcoSpold 2 and
  openLCA, which point at the supplier itself, export it exactly.
- A SimaPro waste treatment whose waste type is one word (`Wood`, `Water`,
  `PE`) keeps its exchanges. The row of a `Waste treatment` section has no
  allocation field, but the reader took any field that reads as a formula for
  one, and a single word reads as a parameter name worth 0: the whole
  treatment, its emissions and its inputs, was scored at 0 %. In that section
  only a plain number is now read as an allocation.
- A database relinked onto another background exports under the products it
  is linked to. An input written « market group for electricity, medium
  voltage » and linked by a relink mapping to « Electricity, medium voltage,
  at grid » was exported under its first name, and read back beside the new
  background it linked to nothing. Every format now writes the supplier's
  product, and EcoSpold 2 and openLCA point at the supplier itself; a line
  whose mapping converted between two measures is written in the supplier's
  unit, its amount converted. Eight textile process steps relinked this way,
  exported as SimaPro or Brightway and uploaded again beside the new
  background alone, give the same score on every activity.
- A method read from openLCA impact categories characterizes emissions. openLCA
  files a factor under "Emission to air", in the singular, which the engine did
  not read as air, so every emission factor was dropped and only resources
  scored. Its words for where an emission goes ("high population density",
  "low population density", "ground water") now reach the flows other formats
  file under "high. pop.", "low. pop." and "groundwater": a database in
  EcoSpold 1 scored under openLCA's EF 3.1 got a quarter of its climate change
  and now agrees with the published figures to 1 % on most categories (data
  version 11).
- Water use read from an openLCA impact category subtracts the water a process
  gives back. openLCA writes every water factor positive and gives the
  category a direction: a flow on the other side counts against it. The engine
  added the water returned to the water taken, and scored a hydropower plant
  that takes and returns the same river water some 3 700 times too high.
- Emissions of aluminium, cobalt, lithium, selenium and vanadium count in the
  EF 3.1 toxicity categories, which characterize only their ions, as cadmium,
  lead and zinc already did (data version 11).
- An activity written into an uploaded SimaPro database can buy from the
  database it depends on in that supplier's unit. A SimaPro import records
  only the base unit of each dimension, so a line of 0.28 kWh of electricity
  from ecoinvent was refused, the database knowing no kWh. The database now
  takes a unit it does not know from the database it depends on, and keeps
  its own wherever it has one. The same holds when its edits are replayed
  after a restart.
- A process split from a block of several products keeps every formula
  true. A line named in the block, read by other formulas, was scaled by the
  product's share, and the formulas reading it were scaled again: with a
  share of 60 %, `0.5 * flour_kg` over 1.25 kg of flour gave 0.225 where the
  line holds 0.375, and any other value of the parameters moved it wrongly.
  Such a name is now a calculated parameter of each process, its formula as
  the source wrote it.
- A Brightway workbook loads linked as Brightway exports it. The export
  writes no product and no database on its lines, only the name of the
  supplier activity: a line naming no activity of the workbook now asks the
  database it depends on for that activity, where it asked for a product of
  that name, which no product has. A workbook of 288 lines, most of them
  bought from the database it depends on, left 224 unlinked and now links
  them all. An activity copied from an EcoSpold 2 import keeps an
  `activity` field, which was read as the start of another activity and cut
  the copy in two; it is now read as a field. A line naming an activity of
  the workbook that writes no production line links to it. An activity's
  product takes the name its reference product field gives, where it took
  the activity's own name, and an exported workbook written back by Volca
  reads back linked. An activity making "wire drawing, steel" and buying the
  activity of that name from the database it depends on no longer buys from
  itself: a model of 25 activities scored 2.3 % too high for it. Python formulas
  read `Piecewise`, `&` and `|`, so a quantity given by ranges of a
  parameter keeps its formula. pyvolca has the new kind of supplier claim
  as `ClaimKind.NAME_ALONE`. Wire revision 71.

- A set of parameter values is no longer refused as making the technosphere
  singular when it is not. The test compared each step of the elimination
  with the largest number of the system, so a set moving a process counted in
  hundredths of a unit and another counted in thousands of units was refused,
  though the changed system was as regular as the loaded one. Each step is now
  compared with the row it came from, so the unit one process is counted in no
  longer decides whether another one's step looks small.

- A line whose supplier is in another database is read in its own unit. An
  activity buying 2000 g of a product another database sells per kilogram
  asked that database for 2000 kg, a thousand times too much, since the
  link read the line's number in the unit of the product rather than in
  the unit the line is written in. Lines whose supplier is in the same
  database were already converted. The same holds for a waste sent to a
  treatment in another database. A line written in a unit that measures
  something else than its product (seconds for kilograms) is no longer
  linked, and is listed among the inputs left out.

- An activity search of several words keeps only the names holding every
  word, or a close spelling of it, as a search sorted by name already did.
  Ranked by relevance, it kept any name holding one of them: "soft wheat"
  in France came back with 749 activities, wheat flours, pastas and
  tortillas among them, and now with the 19 that are soft wheat.

- An activity search forgives a typo in a short word, and two letters
  swapped: "soft wheet", "sotf wheat", "suger" or "tap watr" found nothing
  and now find what was meant. Among words as close to the typo, the one
  most names hold comes first ("braed" lists bread before brandy). A word
  the database holds is taken as typed when shorter than six letters, and
  reaches only spellings one letter away when longer (trellis, treillis),
  so a search for a word the names hold gives a few fewer of the names
  that only hold a neighbour of it.

- The inventory of an activity over HTTP takes `flow` and `limit`, as the
  MCP tool already did: `flow` keeps the flows whose name answers it, read
  the way a flow search reads it, and `limit` keeps that many of them,
  largest in absolute quantity first. The statistics still cover the whole
  inventory, and `matchedFlows` counts the flows the name kept. pyvolca's
  `get_inventory(flow=..., limit=...)` was refused by the client itself,
  since the route declared neither. Wire revision 67.

- In a SimaPro file, a parameter a process defines now replaces a database or
  project parameter of the same name, whatever kind each one is. A process
  input `x = 5` used to give way to a project formula `x = 2*y`, because
  every input was settled before every formula; amounts reading `x` now get
  5. A project input likewise replaces a database formula of its name.

- Calculated parameters in SimaPro files and openLCA packages are given
  their values in the order they read each other. A calculated parameter
  bearing the same name as another value now reaches every formula that
  reads it, whatever order the file lists them in. Loading an openLCA
  package says why a calculated parameter has no value: a name nothing
  defines, or parameters that need each other's values.

- SimaPro formulas are now read in SimaPro's own language. An amount written
  `log(100)` was read as 4.6, the natural logarithm, where SimaPro reads 2,
  the decimal one. Amounts using `iff`, a comparison, `and` or `or`, `min` or
  `max` of more than two values, `round`, `sqr` or any other SimaPro
  function were refused, and the loader fell back on a guessed amount with a
  warning: `iff(a>1,1,2)` with `a` at 3 now gives 1. Scoring-set formulas are
  unchanged.

- Loading a SimaPro file no longer warns that it sizes units differently
  from the engine's table when its unit block only rounds the constants (a
  mile of 1609.35 m for 1609.344) or takes the calorie at 15 °C (4.1855 J for
  4.184). That changes no amount by more than a thousandth, and the engine's
  table was used anyway. The warning now speaks only when a file's unit is a
  percent or more away from the engine's, such as a short ton written `ton`.

- The `get_activity` tool now says how to read an activity's description and
  source alone. An Agribalyse crop holds hundreds of exchanges (a bread wheat
  at farm gate, 272 of them, mostly pesticide emissions), and its full answer
  ran to 168,000 characters, more than an agent can read in one reply, so an
  agent asked for the source of a figure could not find it. Exchange type
  `technosphere` with `is_input` false keeps the metadata and the products
  the activity makes, 6,600 characters for that wheat.

- The three climate change sub-categories of EF 3.1 (fossil, biogenic, land
  use) add up to the climate change total again, in the ILCD package as in
  the adapted SimaPro CSV method. On a bread wheat at farm gate, the land use
  row of the ILCD package read -1.38 kg CO2-eq where it is 0.09: the carbon a
  crop takes from the air, and its ecoinvent 2 correction, are now read as
  biogenic carbon dioxide, which counts zero, instead of borrowing the land
  use change factor through their CAS number. Peat oxidation now counts with
  fossil emissions, as the adapted method files it, rather than with land
  transformation: under the adapted method the fossil row read 0.477 where
  it is 0.392, because it also counted land transformation. Totals do not
  move, except the plain `Fossil CO2` indicator, which now counts the carbon
  dioxide from peat oxidation (data version 11).

## [0.15.0] - 2026-10-11

### Added

- An extracted energy carrier whose name states its content (`Coal, brown,
  8 MJ per kg`, `Oil, crude, 42.6 MJ per kg`) is characterized under a method
  that prices its family by the mass or the volume and no unit of energy, as
  ecoinvent's own EF 3.1 and Ecological Scarcity 2021 files do. The family's
  factor over the family's energy content gives the price of one megajoule
  (a factor per tonne or per `m3` converted first into the kg or `Sm3` that
  content is given per), and the flow pays it for the content its name
  states: under Ecological Scarcity 2021, a kilo of `Coal, brown, 8 MJ per
  kg` counts 68 points, where it counted none. A name that states no
  family (`Coal, 29.3 MJ per kg`) still gets no factor, since which coal it
  is would be a guess. The five synonym rows
  that declared such coals the same flow as hard or brown coal are gone,
  since no synonym can carry the scale between them (data version 10).

- A relink mapping (`POST /api/v1/db/{db}/relink` with `mappingCsv`,
  `relink` in pyvolca, `db relink` on the command line) is read as a mapping
  page writes it, so one file serves people and the engine alike. A source
  and a target are named by product (`source_product`, `target_product`,
  the old `source` and `target` still read) or by process
  (`source_id`, `target_id`, as `activityUUID_productUUID`). A row keyed on
  `source_id` applies to an input that names that supplier by identity, as
  an EcoSpold 2 input does: such an input states no location, so no row
  keyed on name and place ever reached it. A `target_id` links that very
  activity, where several share the product and the place. `conversion`,
  with `source_unit` and `target_unit`, gives how many source units one
  target unit holds, and links units that measure different things: with
  `1200`, `kg` and `p`, an input of 2400 kg asks the supplier for 2 p.
  Units of one measure keep converting by the unit table, the column
  unused. Columns the engine does not know are ignored. A row with a source
  and no target declines the link, where it used to fail the file: the input
  stays unlinked, reported in the gap report as `alias_declined`. An input
  the file does not name meets the usual matching. A row keyed on the
  process an input names speaks before that process, even where a dependency
  still ships it. Rows that give one source different targets no
  longer fail the file either: each input under that source stays unlinked,
  reported in the gap report as `alias_conflict` with the targets (two
  processes of one product followed by their identity), and the rest of the
  file applies. A row that applies to an input naming its
  supplier by identity and fails is now reported too. Wire revision 62.

- A database exports as an openLCA package (`--format openlca` on the
  command line, `"format": "openlca"` on `POST /api/v1/db/{db}/export`,
  `export_database("openlca")` in pyvolca): a zip that openLCA imports and
  that Volca reads back into the same inventories. Each product becomes its
  own process; a waste treatment is written as openLCA writes one, its waste
  taken in, and the lines sent to it keep the amount treated. Locations get
  the identifier openLCA gives the same code, so they merge with those of the
  database the package is imported into; codes differing only by case become
  one location, under the code used most. A line in another unit than its
  flow is converted to the flow's unit. The export is refused, line by line,
  where the package would carry a number wrong: a unit that does not convert
  to its flow's, a waste sent to a treatment the database does not have. The
  warnings say what the package says differently: products of one process
  split apart, an unallocated coproduct, inputs with no supplier that openLCA
  will link to a producer, formulas written as their values, elementary lines
  written on the side of their compartment, and merged location codes. Wire
  revision 61.

- `POST /api/v1/db/{db}/activity/{pid}/apply-changes` makes an activity say
  each change it is given that it does not say yet, the changes written as a
  comparison writes them, and answers for each: `applied`, `present`,
  `different` or `line-gone` (as `changes-present` judges them), or
  `not-applicable` with the reason no edit can make it. A change applies only
  where the activity still says what it replaced, so a value changed otherwise
  is never overwritten; one that cannot apply does not hold back the others.
  A name, location or description is restated; an amount is set on the one
  line of its flow, in that line's unit; a removed line is removed; an added
  line is drawn from the one activity of the database that makes its product;
  a line moved to another supplier is drawn from the activity of that name
  and location. A product name, an allocation and dates are not applicable,
  nor is a line whose supplier lives in another database. The edits land in
  one write, refused as a direct edit of the activity would be. In pyvolca,
  `Client.apply_changes`. Wire revision 60.

- A database whose products are not all supplied is now computed instead of
  refused with HTTP 422. An input that no loaded database supplies counts as
  zero, and every result that solves an activity says which of these inputs
  its chain met: `cutoffInputs` lists each one with its database, product,
  the supplier it names (when it names one by name), location, unit, the amount the chain asks per unit of the activity, how many
  processes ask for it, and why no supplier was found. `withheldCutoffs`
  counts the ones inside a database whose licence keeps its detail to itself,
  the one asked included, without naming them. This covers the inventory, the scores of one method and of a
  whole collection, sensitivity (for the baseline), contributing flows and
  activities (by method and by score), the supply chain and the aggregation
  (empty for the `direct` scope, which solves nothing). An MCP tool whose
  answer met any opens with a `cutoff_notice` sentence naming the largest
  ones; `score_activities` adds a `cutoffs` column counting them per row,
  with the lists under `cutoff_inputs_by_process_id` and
  `withheld_cutoffs_by_process_id`,
  and `score_activity` gives the list once rather than per method. In
  pyvolca, `cutoff_inputs` and `withheld_cutoffs` on the result classes, and
  the `CutoffInput` and `WithheldCutoffs` types. Wire revision 58.

- A comparison of two activities, or of two databases, reports a description
  that changed (`DescriptionChanged`, one string per paragraph) and an input
  drawn from another supplier (`SupplierChanged`, each supplier named by its
  activity name and location; a supplier only renamed is not reported on the
  activities that buy from it). A supplier is compared when each side holds a
  single line of the flow; a flow drawn from several suppliers still compares
  its total only.

- `POST /api/v1/db/{db}/activity/{pid}/changes-present` says whether an
  activity already holds each change it is given, the changes written as a
  comparison writes them: `present` (it says what the change made it say, or
  no longer holds a removed line), `absent` (it still says what the change
  replaced), `different`, or `line-gone` (the line is not there to judge, or
  several answer to its name). It is how a change made against one version is
  looked for in a later one, and it is not counted in the usage log. Wire
  revision 57.

- An openLCA JSON-LD database (schema version 2 or 3, a zip with `openlca.json`
  at its root, as an LCA Collaboration Server exports it) loads as a
  database, from the configuration or as an upload. Amounts are converted
  to each flow's reference unit, computed from their formulas in openLCA's
  formula language, allocated by each process's own method (physical,
  economic or causal), and inputs are linked as openLCA links them with its
  default settings. What the load cannot read yet (uncertainty, data
  quality, social aspects, costs) is counted, and what it chose for the
  user (a tie between producers, a product with no allocation factor) is
  named. Its format is `openLCA package` (slug `openlca-package`); a single
  openLCA impact category document keeps its name. Wire revision 59.
- An imported activity's name, location and description can be corrected in
  place: an exchange edit (`POST /api/v1/db/{db}/activity/{pid}/exchanges`,
  the MCP tool `edit_exchanges`, `database edit-exchanges`) accepts
  `setName`, `setLocation` and `setDescription` (one string per paragraph, an
  empty list clears it), on every product of the activity. The activity keeps
  the process id its source gave it, so a corrected copy still pairs with its
  source in a comparison. An activity
  written on the engine is refused a new name or location, which make its
  identity: rewrite it instead. The answer names the texts it rewrote in
  `textsSet`. Wire revision 56.

- Which impact categories count a flow, and with what factor, across every
  loaded method collection in one request:
  `GET /api/v1/db/{db}/flow/{flowId}/factors` (and the MCP tool
  `get_flow_factors`). Each collection lists the methods whose factors reach
  the flow, explained as `explain-cf` explains them (those that charge it by
  the location of the emitting activity included), and names the methods
  that give it no factor at all. A large emission no method characterizes
  adds nothing to any score; this is where that shows. `?collection=` asks
  one collection alone. An `explain-cf` answer now carries the `methodId` it
  explains. Wire revision 55.

- A usage log, for whoever runs an engine to know what it was used for:
  with `usage_log = true` under `[server]`, each computation on a process
  (reading it, its inventory, its scores, its contributions, a comparison)
  keeps a line naming the releases it read and the reader its request named
  in a `Volca-Reader` header. Only databases with a declared release leave
  lines. A collector reads them with `GET /api/v1/usage?after=` and forgets
  what it kept with `DELETE /api/v1/usage`. Wire revision 53.

- Each usage line says what its database calls the process, beside the
  identifier: `heldAs` carries its `activityName`, `productName` and
  `location`, so whoever reads the counts can tell the processes apart without
  the database at hand. It is null when the database no longer holds the
  process. Wire revision 54.

- The MCP tool `list_methods` names the collection each method belongs to,
  and its number of factors, as the `/api/v1/methods` route does. A method
  loaded in several collections showed several times under the same id with
  nothing to tell the lines apart, and `get_impacts` then refused it as
  ambiguous, asking for a collection the list never showed. Wire revision 51.

- A method collection can be the one a reader is offered first:
  `default = true` on its `[[methods]]` entry, on one entry at most (two
  stop the load, naming both, and so does one with `active = false`). The list of method collections names it as
  `default`; a copy of it is not. Wire revision 52.
- A package can be uploaded as it is: the engine reads its description,
  checks the export it carries against the digest given there (a mismatch
  refuses the upload), and loads that export with the licence the description
  states. The releases it was built on become the database's required
  releases, kept in its `meta.toml` (version 8, one `[[requires]]` block
  each). A database that requires releases links only to databases declared
  as one of them, loaded before it is staged, and its setup reports each one
  in `requiredReleases` as satisfied, missing (naming the databases of the
  same name at another version) or substituted. A reader accepts another
  database in place of a missing release with
  `POST /api/v1/db/{name}/accept-substitution`; adding a dependency its
  requirements do not admit is refused. Wire revision 50.
- A database can be exported as a package: `"package": "ro-crate"` on
  `POST /api/v1/db/{name}/export` (`--package ro-crate` on `database export`)
  returns a zip holding the export, unchanged, under `payload/`, beside an
  RO-Crate 1.2 `ro-crate-metadata.json`. It describes the licence the database
  is served under, the SHA-256 of the export, and the release of every
  database it links to, so a reader's engine can tell whether it holds the
  same data. A dependency with no release declared refuses the package with a
  400 that names it. Wire revision 49.
- A database can say which published database it is: its name, its version
  and, when the publisher ships several, its system model
  (`release = { name = "ecoinvent", version = "3.12", system_model = "..." }`
  on a configured database). An uploaded database's owner declares it with
  `PUT /api/v1/db/{name}/release`, or clears it with `null`, and it is kept in
  its `meta.toml` (version 7). A copy, or a database derived under another
  allocation key, starts with none. The status of a database in the list and
  its setup carry it as `release`, and the setup lists the system models its
  activities state, each once, for the owner to confirm. Only the system
  model is read from the files: an EcoSpold 2 file's `majorRelease` and
  `minorRelease` name the release of the format, the same on every version
  of a database. Wire revision 48.
- A method collection can be changed: copy it under a new name, then set,
  remove or add a factor of the copy, or scale or set every factor a selector
  reaches, the selector a configuration patch writes. Each change is a line of
  a journal kept beside the copy's files, which are never rewritten, and the
  copy is rebuilt from the files and the journal on every load. A change is
  undone by writing its inverse, so the history keeps every step and an undo
  can itself be undone. A collection the configuration declares is copied with
  what the configuration added to it, written as the journal's first lines. A
  collection whose files a copy reads cannot be deleted while the copy exists
  (a copy of a copy reads the first source's files), and a read-only engine
  refuses every change. The flows a collection characterizes can be searched,
  to name the flow of a new factor; a compared factor carries its flow's
  identifier and a compared category its own, so a difference found can be
  changed at once. A listed collection names the one it is a copy of, and a
  copy answers with the collection it made, under the name it is known by.
  Wire revision 42.
- A database states the licence it is published under, one of three things:
  a standard licence named by its SPDX identifier (`licence = "CC-BY-4.0"`;
  CC0, CC BY, CC BY-SA, CC BY-NC, ODbL and the Licence Ouverte), whose
  permissions follow from its text and are not adjusted; an own licence, its
  text with the permissions it refuses and whether it requires attribution
  (`licence_text`, `refuses = ["download", ...]`, `attribution`); or none.
  A licence settles six permissions (`inventory`, `scores`, `download`,
  `results`, `resell`, `paid-applications`), and the engine says for each
  whether it enforces it: downloading, for now, which a refusing database
  answers on its export and the files of its literature with a 403, and so
  does every copy of it or database derived from it, served under their
  source's licence. The others are shown as the reader's commitment. An
  uploaded database's owner sets its licence with
  `PUT /api/v1/db/{name}/licence` (`set_licence` in pyvolca), and it is kept
  in its `meta.toml` (version 5). `GET /api/v1/licences` lists the standard
  ones (`licences()` in pyvolca). The setup of a database and its status in
  the list carry it as `licence`. A database that says nothing has no
  licence and refuses nothing, as before. Wire revision 41.
- The engine enforces two more permissions of a database's licence, for
  every reader, its owner included. Refusing `inventory` refuses the
  operations that answer with exchange amounts (the inventory, the supply
  chain, the consumers, the tree, the graph, the inputs and outputs, the
  path to a supplier, the aggregation, comparing processes or databases) with
  a 403, or a tool error
  over MCP; an activity still names its exchanges, without their amounts, as
  `withheld` (all but the reference line, which its product names), and a
  batch of scores leaves out its unlinked waste. Refusing
  `scores` refuses what weighs in a score (contributing flows and processes,
  sensitivity, comparing impacts), and a score keeps its total and its
  categories, its contributors left out with a sentence in `withheld`. Each
  level rebuilds the one above it, from the files to the inventory to the
  contributions, so an own licence refusing `scores` must refuse `inventory`
  and `download` too, and one refusing `inventory` must refuse `download`;
  one that does not is refused with what it is missing. Wire revision 44.
- The impact categories of a method collection of one's own can be added,
  renamed, given another unit and removed, each a journal line undone like the
  others. A rename carries along the scoring sets and the unregionalized
  categories naming the category, so they keep scoring it; a name already in
  use is refused, and so is removing a category a scoring set weighs, naming
  the set. A change to a collection answers with the category its line names,
  which is how an addition gives the category it made. Wire revision 43.
- The scoring sets of a method collection of one's own can be changed: a set
  is created from rows, renamed, given another unit or display multiplier,
  and removed; a row, which groups categories each times a coefficient with
  a normalization and a weight, is added, changed and removed; a computed
  variable's formula and a score are written. Each gesture is one journal
  line, undone at once. A row with a weight joins the score that adds up the
  rows (the `Single score` a new set starts with), and a score written
  otherwise is left as it is. A formula naming nothing the set holds, two
  variables reading one another, a normalization of zero, and a row removed
  while a score reads it otherwise are refused, in a sentence. A set a
  SimaPro file translates can be changed and removed like any other.
  `GET /api/v1/method-collections/{name}/scoring-sets` reads a collection's
  sets as these rows, with the scores that add them up and every name a
  formula can read (a row a file counts as zero, writing a normalization of
  0, has the normalization `"Infinity"`); `list_scoring_sets` gives the
  same `rows` and
  `sum_of_rows`; `POST` on that route and `edit_scoring_sets` change them.
  An activity's score carries `scoringRows`, the value of every row, a row
  no score reads among them. Wire revision 45.
- A database's licence holds where another database reaches it as a
  dependency. One refusing `scores` comes back as one line under
  `withheldDatabases`, its part of the score and why, wherever a score is
  broken down (the top flows of a score, contributing flows and processes,
  of a category and of a single score, comparing impacts); the database
  asked stays detailed, and its rows and those lines add up to the score.
  One refusing `inventory` keeps its exchanges out of the diagnostics of a
  score and of the flow mapping, refuses the inventory of the database asked and its aggregated
  biosphere with a 403 or a tool error naming it, and leaves the supply
  chain and the aggregation by supply chain or consumption, which count its
  processes in one line under `withheldDatabases`. Wire revision 46.
- A database states the terms it is served under: the licence it is
  published under, in words, and whether it may be downloaded, as `licence`
  and `downloads = "allowed" | "refused"` on its configuration entry. An
  uploaded database's owner sets them with `PUT /api/v1/db/{name}/terms`
  (`set_terms` in pyvolca), and they are kept in its `meta.toml` (version 5).
  A refused database answers its export and the files of its literature with
  a 403 naming its licence, and so does every copy of it or database derived
  from it, which are served under their source's terms. The setup of a
  database and its status in the list carry them as `terms`. A database that
  says nothing allows downloads, as before. Wire revision 41.
- The activity search, over HTTP and as the `search_activities` tool, takes
  the processes a caller already chose, as `process` (given once per process
  over HTTP, a list for the tool): it answers their rows in the order given,
  through the same place, product, `exact` and classification filters, so a
  list ranked elsewhere can be shown and narrowed like a search. The name and
  the sort are not read then. A process
  the database does not hold is left out; an identifier that is malformed,
  or names an activity without saying which of its products, is refused.
  Wire revision 39.
- A database says what it knows about itself, in the `documentation` of its
  setup: the export its file is (the tool and version that wrote it, the
  version of the file format, the day, time and project it was exported
  from) and the system descriptions its datasets name, each with its
  modelling choices (cut-off rules, energy and transport models, allocation),
  and the literature references it holds, each with its link and description.
  Only a SimaPro export carries any of it. A SimaPro process also serves the
  documentation it states about itself: time period, technology, the
  allocation and cut-off choices, who entered and generated it, how its data
  were collected, treated and verified, its literature references and the
  system description it names. A field SimaPro leaves at `Unspecified` is
  left out, and a quoted comment is read without its quotes. A header date
  or time that does not read, and a CSV format version other than 9.0.0, are
  named in the load's log. A SimaPro export names Volca in its banner rather
  than a SimaPro version it was not written by, which SimaPro imports all
  the same; it states the format version it follows, writes the system
  descriptions and literature references back, with the system description
  name each process gives its own, and writes
  the documentation fields SimaPro keeps as free text. Wire revision 36. Databases are read again from their source
  on first load, since their cache predates the field.
- An EcoSpold 1 database lists in its `documentation` the sources its
  datasets cite, once each, under `literature`: the title of each, and the
  whole reference. Databases are read again from their source on first load.
  A source a converter titled "Created for EcoSpold 1 compatibility", leaving
  its fields empty and the reference in its text, is named and cited from that
  text, there and in the activity's own sources; one with no text is left out.
- An ILCD package lists in its `documentation`, under `literature`, the
  sources its `sources/` directory holds: the name, class, citation and
  description of each, and the files it points to, named. Pictures, data set
  formats and compliance systems are left out, since every dataset of a
  package cites the same ones. A process serves the sources it cites as its
  own documentation, one section per role (data sources, LCA method, data
  handling, review report, LCA report, flow diagram, and the dataset it was
  converted from or republishes). A closing tag written with a space before
  its bracket is read as closing; it used to be read as opening the element
  again. Databases are read again from their source on first load.
- A literature entry lists under `files` the files the database ships with
  it, by their path inside the package, and `GET /api/v1/db/{name}/files/{path}`
  serves each as an attachment (`document_file` in pyvolca). Only a path the
  documentation lists is served. Only an ILCD package ships any: a file a
  source points at inside the package; a web address, or a path leading out
  of the package, is a `Link` section instead. Wire revision 40. Databases are
  read again from their source on first load.
- An activity carries the dates its dataset states, in `dates`: `created`,
  `lastRevised` and `stated`. EcoSpold 2 records a creation and a last edit,
  EcoSpold 1 a creation, ILCD the day the dataset was last saved. A SimaPro
  process records one `Date` without saying what it marks, so it is read as
  `stated` rather than passed off as either of the others; it is read in the
  short date format and with the date separator the file's header declares,
  and the 30/12/1899 SimaPro writes for a date never entered is read as no
  date, counted once in the load's log. A date that does not read is named
  in the log and left out. Each export writes back the dates its format has
  a place for, so a database exported and read again keeps them; a SimaPro
  export writes the stated date, or failing that the last revision, then the
  creation. `compare_activities`, and every changed activity of
  `compare_databases`, reports `DatesChanged` when the two datasets state
  different dates, which answers whether one is a later version of the
  other. A pair of `compare_databases` that differs by its dates alone is
  listed under `redated` rather than `changed`, so a release that restamps
  every dataset does not bury the few that say something new. pyvolca reads them as `ActivityDetail.dates`, a `DatasetDates`.
  Wire revision 35. Databases are read again from their source on first
  load, since their cache predates the field.
- A database can be read whole, page by page, as a catalogue: for each
  process its name, product, location, unit and classification, and where
  its unit sits in the unit table, or that the table
  cannot read it. Every page carries a fingerprint of the whole catalogue,
  also available on its own, so a client keeping a copy can tell when the
  database changed. `GET /api/v1/db/{name}/catalogue` and
  `GET /api/v1/db/{name}/catalogue/fingerprint`. Wire revision 38.

- An instance shared by many callers can bound what one scoring request asks
  for. Scoring every activity of a large database in one request holds all
  the cores for about a minute, and every other caller waits behind it.
  `max_batch_activities` under `[hosting]` caps how many activities a batch
  score covers, which also turns away the computed quality report on a
  database larger than that, since it scores every activity; `max_top_flows`
  caps the top contributing flows a batch asks for per activity, which
  multiply the work without lengthening the request. Both apply to the REST
  batch and to the `score_activities` and
  `get_computed_quality_report` assistant tools alike, and a refused request
  gets a 403 or a tool error that says the limit and what it asked for.
  Absent, they set no limit. `GET /api/v1/hosting` reports both, `null` when
  unset, so a client can size a request before it is refused. Wire
  revision 30.
- Two loaded method collections compare factor by factor:
  `method-collections/{collection}/compare?other_collection=...` and the
  `compare_method_collections` assistant tool list, for each pair of impact
  categories, the characterization factors added, removed and changed, with
  both values and their ratio once read per one unit. Categories pair on
  their name, then on their impact category, and a caller settles the ones
  that do not with `pairs=base=other`. Factors pair at one direction,
  compartment and location, by flow identifier, then name, then synonym
  class, then CAS number. A pair made on a name or a class whose CAS numbers
  disagree, when either number names another factor left over, reads two
  ways, so its factors and those others are reported ambiguous together;
  a factor that states no location but ends its name with a code of the
  geography table (`Ammonia, FR`) is read at that location, which is how a
  file that writes the region in the name meets one that writes it apart;
  an occupation or a transformation of land is read in the land
  subcompartment of natural resources, and as taken from nature, however a
  file files it, so a land flow written in two formats is compared;
  the compartment table's fallback rows are not followed, so a precise
  subcompartment never passes for an unspecified one. Wire revision 31.
- A comparison of two method collections can be narrowed to one pair of
  categories with `category=NAME`, the name of its base category: only that
  pair is compared, a fraction of the time comparing them all takes, and the
  unpaired and ambiguous categories are still listed. A name no pair starts
  from, or that two pairs start from, is refused with a sentence. Wire
  revision 32.
- `method-collections/{collection}/profile` and the
  `profile_method_collection` assistant tool say what each impact category of
  a loaded collection holds without listing its factors: how many each medium
  holds, how many are written for one location and for how many locations,
  how many carry the location in their name, the zeros, the pattern rows, and
  the duplicates a comparison could not pair. Wire revision 33.
- Each factor of `method/{methodId}/factors` carries its `reading`: the
  medium after the compartment table, and the location with where it was
  read, the file's location field (`InField`) or the end of the name
  (`InName`, as in `Ammonia, FR`). It is read the way a comparison and a
  profile read it, so a factor list filtered on it counts the same factors
  as the profile. Wire revision 34.
- `max_concurrent_scoring` under `[hosting]` bounds how many scoring requests
  compute at once, and the others wait their turn. A few dozen large batch
  scores sent together used to exhaust the heap and stop the process for
  every caller; waiting costs them nothing, since the solver takes one
  request at a time anyway.
- The command line and the REPL walk the supply chain from a process:
  `tree` shows it upstream as a tree, `supply-chain` lists the processes
  upstream and `consumers` those downstream, both filtered by name, location,
  product and depth, and `path-to PROCESS_ID NAME` shows the shortest
  upstream path to a process whose name matches. They were reachable through
  the API only.
- The command line and the REPL break a score down:
  `contributing-flows` and `contributing-activities` list the flows and the
  upstream processes that make up one method's score, and `explain-cf` says
  how a database flow met, or missed, that method's factor. The method is
  named the way `impacts --method` names it, by UUID or name, and
  `--collection` picks among collections that carry the same one.
- Contributing flows and contributing activities for a single score. A
  scoring set weighs every indicator into one number, and until now nothing
  said where that number came from: the contributions were only available one
  indicator at a time. `contributing-flows/{collection}/score/{set}/{score}`
  and its `contributing-activities` twin answer with the same rows as for an
  indicator, in the score's unit, and every activity's parts add up to the
  score the batch reports. A flow's factor is read as its part over its
  quantity, since the indicators may apply theirs in different units. A score
  whose formula is not a weighted sum of its indicators (a product of two, a
  constant term) has no such parts and is refused with a 422 that says so.
  A single score's flow rows carry no `matchKind`, since there is no one way
  its factor was found. Wire revision 28. The assistant tools
  `get_score_contributing_flows` and `get_score_contributing_activities`
  give the same answer, and pyvolca calls them through
  `Client.get_score_contributing_flows` and
  `Client.get_score_contributing_activities`.

### Changed

- A SimaPro CSV load names each process block written without its `Process`
  line, which it reads as a process all the same.

- The third-party licences now live in one file, `THIRD_PARTY_LICENSES.md`,
  which every download carries in place of `THIRD-PARTY-LICENSES.md`. The
  downloads thereby gain the licences of the Haskell libraries built into the
  program. `NOTICE` and `/api/v1/licenses` name OpenBLAS and the GCC runtime,
  which the program carries, instead of BLAS and LAPACK from the system,
  which it stopped relying on when its downloads became self-contained.

- A name search ranks first the processes whose names hold the most of the
  query, a rare word counting for more than a common one and a word as typed
  for more than a near spelling of it, and only then by score. A short name
  holding only a near spelling of a word no longer comes before every name
  holding the word itself: "glass" used to list "Glasswort" before any glass
  packaging, "bread" "Breadfruit" before any bread, and "electricity
  production, wind" "filament winding".

- The MCP tool `search_activities` now tells an assistant to search in the
  words of the database's names, usually English, and to translate the user's
  words first: its description used to list French words (« yaourt », « verre »)
  that an assistant then searched as typed and found nothing.

- The server compresses its JSON and text answers for a client that accepts
  gzip. A comparison of two method collections, one of the largest answers,
  shrinks about twelvefold. Event streams are sent as they are.

- A comparison of two method collections follows an `if_absent` row of the
  compartment table between two collections that each write one of its two
  places and never the other. An ILCD package writes the long-term emissions
  to air at `unspecified (long-term)`, a SimaPro method file at `low. pop.,
  long-term`, and neither has the other's: their factors were all listed as
  removed and added, and now pair, each side shown at its compartment as
  written. A collection that writes both places keeps them apart.

- `flow-mapping --matched` lists the database flows a factor reaches, one line
  per flow with that factor and how it matched, where it listed the method's
  factors. `--unmatched` is removed, since the summary already lists the
  factors that found no flow.

- A SimaPro method's damage categories and normalization-weighting sets are
  read as scoring sets, one per normalization-weighting set, each with a
  `Single score`: the sum SimaPro computes, which the engine never gave
  before. It arrives in `scoringResults`, beside the scoring sets the
  configuration declares. A configured scoring set is now added to the ones
  read from the file rather than replacing them, and one named like them
  stops the load. An export to SimaPro writes a scoring set back as damage
  categories and a normalization-weighting set when the format can hold it,
  and names the one it leaves out. A set that weighs without normalizing
  scores the way SimaPro does with normalization switched off, and two sets
  of one name read from the method files stop the load. `list_scoring_sets`
  gives the `units` of each variable. Wire revision 37.

- A request that loads, unloads, deletes, copies, derives, finalizes or
  uploads a database, a method collection or reference data answers its
  failure with an HTTP error, the sentence as the body: 400 when it cannot be
  done (a name that exists nowhere, a file that does not read), 403 when the
  hosting quota refuses it, 413 when an upload is larger than the plan
  allows, 500 when the server failed. It answered 200 with
  `"success": false` or `"tag": "LoadFailed"` in the body, which a client
  reading the status alone took for a success. Wire revision 51.

### Deprecated

- `success` on the answer to a load, unload, delete, copy, finalize or
  upload, and `"tag": "LoadSucceeded"` on the answer to a database load or
  derive, are always a success now that a failure is an HTTP error, and will
  be removed in 0.16.0.

- `damageCategory`, `normalizedScore` and `weightedScore` on a result, and
  `normWeightSetName`, `availableNWsets`, `singleScore` and `singleScoreUnit`
  on a batch, are read from the first scoring set read from the file and
  will be removed in 0.16.0.

### Fixed

- An EcoSpold 2 formula is read in the format's own formula language, so the
  quality report's formula check no longer calls most of ecoinvent's
  relations unevaluable: function names in any case (`ABS`, `Average`), `IF`
  with a comparison or a bare number as its condition, `POWER`, `AVERAGE`,
  `SUM`, `MIN` and `MAX` over any number of arguments, a postfix `%`, and a
  decimal comma between two digits. `LOG` is decimal unless given a base,
  where it was natural. On ecoinvent 3.12 the relations refused fall from
  8,127 to 642, nearly all `UnitConversion` and `LiveLink`, which reach
  outside the formula. Scoring-set formulas keep their functions unchanged.

- The Windows engine starts on a machine without MSYS2: it carries zlib
  inside it instead of asking for a `zlib1.dll` the zip did not ship.

- Deleting an uploaded database whose data sits in a subdirectory of its
  upload no longer leaves that upload's directory behind, empty, which kept
  a database from being uploaded again under the same name.

- A database refusing `inventory` also refuses its gap report and its quality
  report (as CSV too), whose gaps and findings quote exchange amounts,
  and a comparison naming it as the other side, of two processes or two
  databases. Only the first database a comparison named was asked. The
  computed quality report stays open: it quotes each process's category
  scores, which a score shows anyway.
- A what-if substitution that sends a process to a supplier in a linked
  database divides its amount by the process's reference amount, as every
  other link to a linked database is. A process that had no link of its own to
  a linked database was divided by 1, so one whose reference amount is 1000 kg
  asked its new supplier for a thousand times too much, in its score as in its
  supply chain.
- A process of a linked database takes its depth in a supply chain from where
  the chain buys it: one more than the process buying it, and one more again
  for each step inside that database. Every process of a linked database came
  out at the same depth, so a graph drawn by depth put a supplier's own
  suppliers beside it, and `max_depth` cut a linked database by its own steps
  only.
- A supply chain asked with its edges draws the ones that cross from one
  database to another: a process buying from a linked database is joined to
  the supplier it buys from, with the amount per unit converted to that
  supplier's unit, where it was drawn with no input from there at all. A
  contribution tree read from those edges put the whole share of a linked
  supplier in the buyer's own emissions. Where the supplier's database keeps
  the amounts of its exchanges, the edge stays out and the buyer is named
  under `withheldInputs`, with the database it buys from. Wire revision 47.
- `list_scoring_sets` writes the normalization of a variable a SimaPro file
  divides by 0 as `"Infinity"`, the divisor that counts it as zero, where it
  wrote `null`, which reads as no normalization at all.
- A flow whose method writes two values at one place reads the same value
  whatever the order of the lines. A SimaPro CSV method can write one flow
  twice at one compartment with two values (two flows of an ILCD package,
  once written out). Matched by identifier, as a SimaPro database is, the
  flow read whichever line came last in the file; matched by name, the line
  that matched more closely, then the larger. Both now read the same one.
  The log names each place where a flow meets several values, whether the
  method writes it twice or synonyms lead two of its names to that flow,
  with every value written there and the one read.
- A regional flow reads its region's factor when the method writes that
  region only under another name of the same substance. The adapted EF 3.1
  method writes fresh water `Water, fresh` without a region, at the world
  average of 42.95, and every region under `Water, unspecified natural
  origin`: a flow `Water, fresh, AU` scored 42.95 where Australia is 72.1. A
  factor written `name, region` now also reaches each synonym of the name at
  that region, and the registry reads `Water, fresh` as water of unspecified
  natural origin, on the resource side only. Data version 10.

- Every location a database writes has a place in the geography table, and
  the six continental codes read as the continents they are: `RER` is
  Europe, `RAF` Africa, `RAS` Asia, `RLA` Latin America and the Caribbean,
  `RNA` Northern America and `RME` the Middle East, where the table called
  each the "Rest of" it. The table adds the codes it lacked (Gibraltar,
  Serbia and Montenegro, French Guiana, Mayotte and a few islands), the
  spellings other databases give codes it holds (a grid written `SGCC`,
  `FRCC` or `SPP` without its country prefix, the IAI areas numbered 1 to 8
  or renamed, `RU (Asia)`, Europe without Russia and Turkey), and the regions
  of the oldest datasets (`OCE` the ocean, `APAC`, `CPA`, `EEU`, `ERCOT`).
  A process placed at one of these had no wider place to fall back to, so a
  regionalized factor missing there was not looked for in its region, and a
  geography filter on its region did not find it. Data version 9.

- A process counted in pieces reads its unit when an ILCD package writes it
  `Item(s)`, the name the EF packages give the reference unit of their item
  group. The unit table did not hold that spelling, so such a quantity
  converted to nothing else. Data version 8.

- The method routes (the method's detail and factors, its mapping, flow
  mapping and characterization, and explain-cf) answered, for a method UUID
  two loaded collections carry, with the factors of whichever collection
  loaded first, and said nothing. They now take a `collection` query
  parameter, and without one refuse such a UUID with a 409 that names the
  collections, as the assistant tools already did. Wire revision 29.
  pyvolca's `get_method`, `get_method_factors`, `get_mapping_status`,
  `get_flow_mapping`, `get_characterization` and `explain_cf` take
  `collection=` to choose.

- Land use, minerals and water of an EcoSpold 1 database written with
  ecoinvent 2 names are characterized. Such a database still writes
  `Transformation, from unknown`, `Transformation, to arable, organic`,
  `Transformation, from pasture and meadow`, `Aluminium, resource correction`,
  a silver ore by its grade, or `Water, unspecified, Europe`, and the adapted
  EF 3.1 method knows none of them: each reached no factor, so the same
  database read from its SimaPro CSV export scored differently. The registry
  bridges each to the name SimaPro gives it on import, the ores and
  corrections on the resource side only. On a database of that kind, land
  use now lands within 1 % of the published results for most processes,
  where fewer than one in five did (data version 6).
- Fenpropimorph and Abamectin are characterized under their common names.
  The EF 3.1 methods write them `cis-4-[3-(p-tert-butylphenyl)-2-methylpropyl]-2,6-dimethylmorpholine`
  and `Avermectin B1`, and an inventory that wrote the common name without a
  CAS number reached no ecotoxicity or toxicity factor for either (data
  version 7).
- `flow-mapping --matched` and `--uncharacterized` are answered by a server.
  Whenever a server answered the command, both were ignored and every call
  printed the same summary.
- `impacts --method` takes a method's name, or a collection's name to score
  every method in it, as well as a method UUID. It took a UUID only, found by
  listing the methods first, and answered "Method not found" to anything
  else, including when the server could not be reached. A name is compared
  without regard to case; one that several methods or collections carry is
  refused with the candidates listed, and `--collection NAME` picks one.
- The REPL reads quotes, so `activities --name "tomato juice"` searches for
  the name `tomato juice`. It split every line on blanks, which handed the
  parser `"tomato` and `juice"` as two arguments and turned the command down.
  A quote left open is now refused with a message rather than run.
- `--format table`, the REPL's default, shows the whole answer. It printed
  only the one list a response held, so `impacts` showed its contributors but
  not the score, `inventory` lost its totals, `database load` printed nothing,
  and `activity` fell back to JSON. Plain fields now come first beside their
  names, then each list as a table and each nested object under its name. An
  identifier or a path is never cut to fit a column: it was cut at 60
  characters, and a process identifier is longer than that. A column empty in
  every row is left out, and a nested object spreads into dotted columns
  instead of a cell of JSON.
- A command that fails in the REPL no longer ends the session. An identifier
  mistyped, or a database that is not loaded, printed its error and then
  closed the REPL, taking the history and the chosen database with it. The
  error is printed and the prompt comes back.
- A line the REPL cannot read says what is wrong with it: the missing
  argument or the unknown option, and the usage of the command. It used to
  answer "Unknown command" to all of them, including a known command with an
  argument left out.
- The `web_url` links of four MCP tools opened the web UI's home page instead
  of the answer. `get_contributing_flows` and `get_contributing_activities`
  pointed at pages the web UI does not have; they now open the matching tab of
  the Impacts page, on the indicator asked about. `explain_cf` now opens the
  method's characterization page filtered on the flow, and
  `compute_sensitivity` the activity's sensitivity page, on the indicator
  asked about.

- Quitting the REPL no longer stops a server someone else started. The REPL
  asks the server to shut down after ten idle seconds when it exits, so that a
  server it launched itself does not outlive the session while staying warm for
  a quick reconnect. It asked that of every server it had been talking to,
  including one started by hand in another terminal for a web page or a series
  of commands: that server went down ten seconds after an unrelated REPL was
  closed. A session now leaves the countdown it found: the ten seconds on a
  server it started itself, whatever an earlier session or an `--idle-timeout`
  left running on any other, and nothing at all on a server that had nothing
  counting down. Cancelling a timeout over the API answers with the one it took
  away, which is what lets a client put it back.

- The two CSV files `debug-matrices` writes now quote a field that holds a
  comma. An activity name with a comma in it, which most databases have in
  quantity, shifted every field after it onto the next column: the file still
  parsed, into the wrong columns, so a name was read as several fields and the
  contribution column came back empty or absent. Both files are read by
  spreadsheet or script, so a file that parses wrongly is worse than one that
  refuses to parse at all.

## [0.14.0] - 2026-09-20

### Added

- `[[databases.patches]]`: declarative adjustments to the amounts a database
  states, the inventory-side sibling of `[[methods.patches]]`. A patch selects
  exchanges by the process consuming them (`activity-name-contains`,
  `product-name-contains`, `location`) and by the flow exchanged (`flow-name`,
  `flow-name-contains`), then either scales the amount (`scale`) or replaces it
  (`set-value`). It reaches the inputs, the emissions, the waste sent to
  treatment and the avoided products of a process, never the rows saying what
  that process makes: those define the unit every other amount is stated per,
  so rescaling one would restate the whole process rather than adjust a line of
  it. A `set-value` is stated in the unit the engine records the row in (the
  SimaPro and Brightway Excel readers record a row written in grams in
  kilograms), and applies to each process a multi-output block was divided
  into. A selector part left
  blank is refused, since it would match every name. A patch that matches no
  exchange logs a warning, as a method patch does. A database derived or copied
  from a patched one reads the same files, and takes its source's patches.

  This is for reading a source file against a reference whose own modelling
  excludes something the file states. Expressing that exclusion in the
  configuration keeps the load pure and reproducible, and says in the log how
  many rows each patch touched, where a script rewriting the source file says
  nothing. The patch list is part of what a database records having been built
  with, so a matrix cache written under another list is rebuilt instead of
  being read back with the amounts of the old one.

### Changed

- A flow reads a characterization factor written at another subcompartment
  only where the data says so. It used to take whatever the engine judged
  close: the method's unspecified line, its long-term default, a value the
  substance happened to carry in a single subcompartment, or whatever the CAS
  bridge found anywhere in the medium, minus two vetoes for the sea and for
  long-term groundwater. Under a method taken from a complete matrix, which
  gives nothing for chromium VI in long-term groundwater or for carbon dioxide
  emitted at ground level in its aircraft category, that lent factors the
  matrix does not contain. A flow now reads a factor at three places and
  nowhere else, in this order: its own subcompartment, the line its substance
  writes for the whole medium (what `(unspecified)` means in the SimaPro CSV
  format), and the place an `if_absent` row of the compartment mapping sends
  it to. In an ILCD package, a JSON-LD package or this engine's CSV format,
  `unspecified` names one subcompartment like any other. README, "How a flow
  meets a factor's subcompartment", says it for method and database authors.

  The compartment mapping takes an optional seventh column, `kind`: `same`
  (the default) for one place written two ways, `if_absent` for a
  correspondence between two vocabularies that holds only under a method whose
  collection never writes the first place. The built-in table gains five such
  rows, from the published EcoSpold 2 mapping of the EF 3.1 flow list: forest
  and industrial soil read non-agricultural soil, groundwater reads fresh
  water, and long-term groundwater and long-term non-urban air read the
  long-term unspecified line. A sixth sends the SimaPro lake to surface water,
  and the ILCD resource categories ("Renewable material resources from
  water", …) are now spelt as the place they name (`in water`, `in ground`,
  `in air`, `biotic`), which only a factor borrowed across subcompartments
  used to reach. `ground-` is now spelt `groundwater`, and the
  ILCD non-agricultural soil keeps its own name: both used to be merged into a
  neighbour for every method, so that under a method from the EcoSpold 2
  matrix a groundwater release of 1,1,1-trichloroethane took the surface-water
  factor of 1 700 instead of its own 0 (data version 5).

  `explain-cf` names the new step `if_absent`; `long_term_default` and
  `subcompartment_blind` no longer occur, and no step is `vetoed`. The `veto`
  field of a step stays, always empty, and goes in 0.15.

- A method line is matched to the database flow that reads it, by the same
  three places, and to none when no flow does. It used to fall back on the
  flow filed under no subcompartment, then on any flow of the medium, so the
  mapping counted as matched a line no flow reads, and a line carrying factors
  per location gave them to a flow that did not read it. Between flows that
  read it alike, the line goes to the one bearing its name, so `Waste water`
  and `Waste water/m3` each stay on the flow written in their unit whatever
  the index order. A line carrying factors per location now reaches every flow
  of the same name and medium that reads it, not only the one it was matched
  to: a database drawing on another has two water releases at unspecified, and
  only one used to get the country factors. A line whose name ends in `*` and
  that is written at `unspecified` now selects the flows filed there, a flow
  stating no subcompartment included, where it used to select every
  subcompartment of the medium. The `mapping` command reads the `if_absent`
  rows in force for the method's collection, as the server does.

- Loading a database says which pass is speaking. A database is first linked to
  itself, then to its dependencies, and the first pass used to call everything
  it had not answered a missing supplier, at warning level, listing products the
  dependency supplies a second later. A workbook that ends up linked whole
  therefore scrolled past forty lines reading `Steel production: 26 missing
  suppliers`. That pass now reports at information level, as inputs left for a
  dependency, and an input is called a missing supplier in the one place where
  that is known: after the pass over the dependencies.

- That pass now runs for every database, where it used to be skipped for one
  configured with no dependency and for every SimaPro CSV a configuration names.
  Both were told they were 100% complete however many inputs nothing answered,
  their gap report was empty, and a CSV export given a dependency was never
  linked to it. They now report what no activity can supply, like every other
  database.

- The `plain-indicators` method is built into the engine, like the reference
  tables. It used to load only when a configuration named its file, so an
  engine whose configuration did not name it started without it, and so did
  one whose configuration named it by a relative path that led nowhere from
  where that configuration sat. It is now loaded beside whatever methods a
  configuration lists. A
  `[[methods]]` entry named `plain-indicators` replaces it with a file when it
  has a `path`, and without one switches it off (`active = false`) or gives it
  scoring sets and patches. Any other entry without a `path` is refused at
  startup. The collection lists its path as `built-in` and its format as
  `Columnar CSV`.

### Fixed

- A database is complete when its demands are answered, not when it made as many
  links as it has demands. The setup page counted the links a dependency pass
  made, and a link made for an input of zero or for waste sent to treatment is
  not the answer to a demand: a database with as many of those as it had
  unanswered demands reported itself complete and ready, while an impact
  computation on it answered 422. Several links made at one input count as the
  one demand they answer too.

- An input of zero that no dependency supplies is no longer counted as an unmet
  demand. An EcoSpold 2 file that lists inputs at zero with no supplier named
  loaded ready, but read back from its matrix cache it listed thousands of
  missing suppliers and refused every impact computation: the pass over the
  dependencies, which a cached load always runs, counted those inputs where a
  first load had skipped them. They are still linked when a dependency answers
  them, so an author who gives one an amount finds the link in place.

- An EcoSpold 2 flow filed under the medium `social`, which a consequential
  system model uses for residual wood and the venting of a gas, keeps its
  compartment. It was read with none and reported as an unknown medium, so a
  matrix export listed it without a compartment. `social` is now one of the
  media a compartment can name, on the wire as everywhere else. A matrix cache
  written before this is rebuilt. An export to SimaPro CSV of such a database
  is now refused and names the flow, as it is for a flow filed under
  `economic`: the flow used to go out, without a word, among the emissions to
  air.

- Two subcompartments are now spelt one way whichever format names them, so a
  flow reaches the factor a method writes for its subcompartment instead of the
  unspecified one. High altitude was `lower stratosphere + upper troposphere`
  in EcoSpold 2 and `lower stratosphere and upper troposphere` for an ILCD
  package and for SimaPro's `stratosphere + troposphere`; long-term emissions
  to non-urban air were `low population density, long-term` in EcoSpold 2 and
  a spelling nothing else used for SimaPro's `low. pop., long-term`.
  `data/compartments.csv` now translates each to the EcoSpold 2 spelling
  (data version 5).

  Scored against an EcoSpold 2 database, a SimaPro implementation of EF 3.1
  used to give a long-term metal emission the factor for air in general, where
  it writes an explicit zero: Swiss high-voltage electricity came out at twice
  the non-cancer human toxicity of the ILCD package of the same method, and
  now matches it. The other way round, an aircraft emission of fossil carbon
  dioxide filed under `stratosphere + troposphere`, as SimaPro and some
  EcoSpold 1 databases file it, takes the high-altitude factor an EcoSpold 2
  method writes for it (3,100 instead of 1,000 in Ecological Scarcity 2021).

- An EcoSpold 2 export names the supplier each input asked for, even where
  the supplying dataset is not in the file. The writer emitted
  `activityLinkId` only when the load had resolved the link, so a model
  exported on its own, with its suppliers deleted, came out with inputs naming
  a product and nothing else. Read back beside the database those suppliers
  live in, such an input is matched on the product name and the unit, which
  for a product made by dozens of activities is a guess: one foreground of
  twenty-eight activities scored 15 % under its original because an input of
  medium-voltage electricity landed on a sludge treatment that coproduces
  some. The identity the source stated is kept through the load whether or not
  it resolved, so it is now what the writer emits, and that same foreground,
  exported and read back beside its background, links every input by identity
  with no candidate to choose between and reproduces every indicator of the
  original.

- An ILCD package describes the flows its processes exchange, and no others.
  The writer wrote a flow dataset for every flow in the database's tables,
  which are a vocabulary rather than a list of what is used: a model of
  twenty-eight processes carved out of a large database still carries the
  tens of thousands of flow definitions that database was loaded with, and the
  archive carried them too. Worse, the export guard judged that whole
  vocabulary, so a compartment no process here mentions refused an export
  those processes had nothing to do with. Both now read the flows the
  exported processes actually exchange.

- A SimaPro export designates what an input buys from outside the file, rather
  than naming the product alone. The format has no column for the geography or
  the supplying activity: the convention puts both in the row's one name,
  `product {GLO}| activity | Cut-off, U`, and the writer wrote the bare
  product, which is the one thing that does not say which of the activities
  making that product the row bought from. A model of twenty-eight processes
  written to this format and read back beside the database it was cut from
  scored 28 % under the one it came from. A row whose maker travels in the same
  file keeps its bare name, the two rows naming each other by the product as
  they always have, and a product name that already designates is left as its
  source wrote it.

- An input designated the way a SimaPro export designates one finds its
  supplier in another database. Such a row states three things in the one name
  it has, `product {GLO}| activity | Cut-off, U`, and the linker read the whole
  string as a product name. No database but the file it came from holds a name
  of that shape, so those inputs matched nothing at all, where the bare product
  name would have matched: a file naming `Urea {RER}| market for urea |` had
  its urea left unanswered beside a database supplying urea. A demand whose
  name matches nowhere is now asked again for what the designation states, the
  product plus the activity and the geography it names, which are the two
  things that tell twenty-seven activities making one product apart. A name
  that already matched still matches, and a refusal that had candidates, an
  incompatible unit or a geography the policy turns down, is still the answer.

- The contributing-activities endpoint and its tool publish the total the
  impact routes publish. They read a walk of their own that resolves one world
  factor per flow, which is the wrong reading for a category whose factors
  depend on where the flow occurs, so the same process and the same category
  came out at two different numbers depending on which page asked. On one
  process: water use 3.52e10 m3-world equivalents against 2.51e10, land use
  6.72e11 against 7.40e11, acidification and terrestrial eutrophication off by
  a third and an eighth of a percent. The contribution of one activity to such
  a score is a term of the score itself, so it is now read from there and the
  two agree by construction. The walk that re-descended the dependency graph to
  compute them is gone: the solution already holds what it went looking for.

- The contributing-flows endpoint and the assistant's impact and
  contributing-flows tools publish the total the impact routes publish. They
  read it from the merged inventory with one world factor per flow, which is
  the wrong reading for a category whose factors depend on where the flow
  occurs, so the same process and the same category came out at two different
  numbers depending on which one was asked. On a process scoring water use, the
  endpoint said 3.52e10 m3-world equivalents where the impact route said
  2.51e10, and land use 6.72e11 against 7.40e11; the rows carried three distinct
  factors where the score had applied fifteen. A category whose factors are the
  same everywhere is unaffected, in the total and in the rows.

- `exclude_long_term` reaches a category whose factors depend on where a flow
  occurs. The flag drops the delayed long-term emissions from an inventory, and
  such a category is not scored from an inventory: it is scored from the
  activity columns, where a flow cannot be taken out one at a time. It kept
  counting them, and said nothing. Those columns now carry a second sum, the
  one those emissions were left out of, and the flow list published under the
  score leaves out the same rows. A category whose factors are the same
  everywhere is unaffected, as are requests that keep the delayed emissions,
  which is the default.

- Whether a category is scored from each activity's location is asked of every
  database the answer is summed over, not of the root alone. A database's
  lookup tables say whether the method's located factors reached the flows
  *that* database holds, which is the whole answer only for as long as the
  root's flow closure keeps reaching its dependencies'. A root that emits
  nothing itself and consumes a dependency that emits a located flow would
  otherwise be read as a method with no located factors at all, and that
  kilogram scored with a world factor it has none of. This holds for a
  collection scored in one pass as well as for a single category, so the flow
  list published under a score cannot be read one way and the score the other.

- The flows an impact category lists as its biggest contributors are read the
  way its score is. A category whose factors depend on where a flow occurs is
  scored from each activity's own location, but the list beside that score was
  read from the total inventory, which has forgotten where any of it was
  emitted, with one world factor per flow. On a process scoring 2.51e10
  m3-world equivalents of water use, the shares published under it added up to
  140 % and every row showed the same factor; land use published 91 %. The
  rows now carry what the score applied to that flow and add up to it. A flow
  emitted in thirty countries has thirty factors, so its row carries the
  effective one, its contribution over its quantity. Nothing changes for a
  category whose factors are the same everywhere, and no score moves.

- A contributing flow says when its factor came from a method's regional table
  (`match_kind` = `regional`, wire revision 27). A flow a method characterizes
  only where it occurs is absent from the cascade the other kinds name, so its
  row carried no kind at all, which that field documents as meaning no factor
  reached the flow.

- An EcoSpold 2 file written for one product of an activity that makes
  several, and listing the activity's other products as references at zero,
  loads as that product's process. Every product used to stay a reference:
  the process was refused a score, and a consumer was converted into the unit
  of whichever product the file listed first. A gas bought in cubic metres
  from a producer listing its petroleum first stopped the whole load on a
  conversion from `m3` to `kg`, and an electricity bought in kilowatt hours
  from one listing its heat first would have been converted by 3.6 without a
  word. The process's unit is that product's too, where it used to be the
  unit of whichever product the file listed last.
- A process whose reference product carries a negative amount, the way an
  EcoSpold 2 activity records the waste it treats, is scored in the direction
  it is written: treating a kilogram of waste now adds its emissions instead of
  subtracting them. The matrix column is normalized by that negative reference,
  so one unit of the column stood for a kilogram of waste produced, the reverse
  of what the activity does, and the inventory, the score of every impact
  category and the flow contributions all came back with their sign turned
  over, while the functional unit beside them read "1.00 kg of" the waste. The
  functional unit now takes the sign its reference product states, so the
  answer, the inputs it draws and every process upstream read the way the
  activity was written. The supply chain, the path to a process and the
  aggregated consumption rows read the same as before, their quantity being a
  scaling times the amount the reference product states, now taken as a
  magnitude since the direction is carried by the functional unit. A process
  whose reference product is positive is untouched, a treatment that records
  its waste as a positive input was already right, and the matrices themselves
  do not change: a producer sending its waste away was already charged for the
  treatment and still is.

- Deleting activities keeps, on every line that bought from them, the location
  it bought at. The link to the supplier was the whole of what said where a
  line bought, so clearing it and nothing else left a row asking for a product
  with no geography at all, which another database reading that row answers
  with whichever activity of whichever country its ranking puts first. The line
  now takes the location its deleted supplier supplied from, unless it states
  one of its own, which is what its source said and is left alone. Exporting a
  foreground model on its own is where this shows, the background being deleted
  to get there: a cotton model whose gin bought Indian medium voltage
  electricity came back buying from a sewage sludge treatment that coproduces
  some, and scored 15 % under the model it was exported from on climate change,
  where it now scores 5 % under. A format with nowhere to write an exchange
  location, EcoSpold 2, is unaffected: it names the supplying dataset outright,
  and that identity is what its writer now states.

- The unit table spells its units the way the SI writes them, and holds the
  multiples a source commonly writes. The litre gains `L` beside `l`, and
  `kg/L` beside `kg/l`: the SI accepts both symbols, the capital having been
  added so that a reader cannot take it for the digit 1. Every product of SI
  units the table holds, from `t⋅km` to `m²⋅a` and `kW⋅h`, gains the spelling
  that joins its factors with the dot operator (U+22C5), and `dm³` and `kg/m³`
  join `m³` and `cm³`. `µg`, `ng`, `kt`, `µm`, `dm²`, `mm²`, `cl`, `hl`, `GWh`
  and `TWh` are added, the litre ones under both symbols, and the Greek mu is
  read as the micro sign with a note. A source writing `L` was read as `l` with
  a note saying the table spells the unit otherwise, a source writing any of
  the others had its unit reported as unknown, and a client reading the shipped
  `units.csv` as written found none of them. `ton kilometer` and
  `square meter-year` are added too: they are how a Brightway workbook writes a
  background database's `metric ton*km` and `m2*year`, and while unknown they
  left every transport input written so without a supplier, so the workbook
  could not be finalized. Still reported as unknown: the
  middle dot (U+00B7), which looks like the dot operator; a product of units
  outside the SI such as `person⋅km`; and the megatonne and the petajoule, left
  out because a table holding `Mt` would read the `MT` a source writes for a
  metric tonne as a megatonne, and one holding `PJ` would read a picojoule as a
  petajoule. Authoring matches a unit by its factor as well as by its spelling,
  so an activity written in `L` still reaches a database that records `l`, and
  one written in `kilogram` now reaches a database that records `kg`; when two
  of the database's units qualify, the refusal names both. Data version 5.
- The missing suppliers of a database setup, and the entries of its gap report,
  name the activity the inputs asked for (`supplierActivity`) as well as the
  product. A workbook row buying `lime, packed` from
  `market for lime, packed` was listed as `lime, packed` alone, which left the
  reader to guess which dataset of the dependency was missing. The setup list
  names a product once per activity and reason, for the ten products most
  demanded, and lists on that row the locations the inputs stated
  (`locations`). Its `location` field was never filled and is dropped in 0.15.0.
  An input naming its supplier by identifier names neither an activity nor a
  location. Wire revision 26. A cache built before this stores the refused
  inputs under their product name alone, so every cache rebuilds itself from
  its source on the next load.
- A Brightway Excel workbook that makes a product under the same name as one it
  buys from another database loads. A row whose `database` column names
  another database than the workbook's own (the one its `Database` section and
  its production rows name) asks for a product made there, and is now read as
  a flow of its own. It used to share the flow of the workbook's product spelt
  the same way, so a workbook weighing its own coke in kilograms and buying
  coke from a background database in megajoules was refused whole, as a flow
  written in two units no conversion relates. Such a database is refused for
  a Brightway Excel export, naming both products and their units: the writer
  does not keep the database a product came from, so the file would name the
  two alike and be refused on the way back. A cache built before this keeps
  the two as one flow, so every cache rebuilds itself from its source on the
  next load.
- An input is linked to a supplier offering its product where the input says it
  buys it. A product name carries no geography, so one name covers every
  geography the product is made in, and a format that writes the geography into
  the product name states the two independently: a row reading
  `Land use change, annual crop (…)/MG U` names both the product and the
  country it buys it in. Only the name was read. One published export holds
  thirty-one activities of that one product name, and the row was answered by
  whichever the ranking put first, a country clearing forest where the one asked
  for converts existing cropland: a factor of eleven on the climate change of
  what consumes it. A global average buying its product from three countries
  was answered by itself for all three, consumed its whole output, and scored
  zero in every category. Of that export's 17 705 technosphere rows, 8 601 state
  a geography and 4 012 of those name a product several activities produce. A
  row stating a geography no activity of the database offers is now left for
  the cross-database linker, which weighs geographies where this index cannot,
  rather than answered with an activity of another one. A row stating none is
  answered as before. A Brightway Excel workbook, which states the geography in
  a column of its own, is narrowed the same way. A cache built before this keeps
  the links made on the name alone, so every cache rebuilds itself from its
  source on the next load.
- An EcoSpold 1 database that names its non-methane volatile organic
  compounds `NMVOC, non-methane volatile organic compounds, unspecified
  origin` now has that flow characterized. The methods write the same
  substance without the origin suffix, and the flow registry paired the
  suffixed name with a caption from the table it was copied from instead of
  with that spelling, so the flow reached no factor and nothing said so.
  On one such database, photochemical ozone formation, whose reference
  substance it is, came out 28 % low on the median process and forty times
  low where that flow dominates; every other category that characterizes it
  was short as well. Data version 5.
- Older SimaPro sources that write an emission without its charge (`Strontium`,
  `Barium`, `Beryllium`, `Cesium`, `Silver`, `Thallium`, `Manganese`,
  `Molybdenum`) or under an older name of the substance (`AOX, Adsorbable
  Organic Halogen as Cl`, `Ethene` and its chlorinated forms, `Methyl pentane`,
  `Prothioconazol`, `Diclofop`) now have those flows characterized by
  collections that write `Strontium (II)`, `Ethylene`, `Prothioconazole` and
  so on, as the adapted EF 3.1 collection does. These rows carry no CAS
  number, so only the flow registry could join them, and each counted zero
  without a word. On one such export of 21 456 processes, freshwater
  ecotoxicity from inorganics under the adapted collection now agrees with the
  reference EF 3.1 package within 5 % for 90 % of the processes instead of
  45 %, and photochemical ozone formation moves by more than 5 % for 584 of
  them, under both collections, now that ethene is ethylene. A collection that
  writes the bare element name itself, as the reference package does, keeps
  its own factor.
  `Ethene, chloro-` was paired with `PVC`, its polymer; it now joins vinyl
  chloride. Data version 5.
- An antimony emission written without its valence is characterized by the
  adapted EF 3.1 collection, through its `Antimony, ion`, the form it gives
  antimony of unstated valence (EF 3.1 takes the average of the trivalent and
  pentavalent factors). Such a flow carries the amounts an EcoSpold 2
  release of the same data records as `Antimony ion`, and it reached no
  toxicity factor at all. The antimony ore names (`Stibnite`, `antimony
  sulfide`) now bridge to antimony only as a resource, so an emission bearing
  them does not take the ion's factors. Data version 5.
- The flow registry now gives the right reason for reading a chromium
  emission written without its valence as trivalent. It claimed that EF 3.1
  does so, when EF 3.1 gives chromium of unstated valence the hexavalent
  factors. The reason is the data: older SimaPro exports write trivalent
  chromium as bare `Chromium`, the amounts an EcoSpold 2 release records as
  `Chromium III` and later exports write `Chromium (III)`. No score changes.
  Data version 5.
- An ILCD method package now gives an emission to agricultural soil,
  industrial soil or a river its own subcompartment factor. The package files
  them under `Emissions to agricultural soil`, `Emissions to non-agricultural
  soil` and `Emissions to fresh water`; SimaPro writes `agricultural`,
  `industrial` and `river`, EcoSpold 2 `agricultural`, `industrial` and
  `surface water`. The compartment table joined only the last, so the others
  took the unspecified-soil or unspecified-water factor, for silver on
  agricultural soil half the right one. The SimaPro implementation of the
  EF 3.1 package and an EcoSpold 2 release's own both read these
  subcompartments this way. Scored with the reference EF 3.1 package, an
  EcoSpold 2 release now matches its own published human non-cancer toxicity
  from inorganics within 5 % for 87 % of its processes instead of 64 %; with
  the SimaPro implementation, 85 % instead of 18 %. An emission to a lake
  keeps the unspecified-water factor, as in the SimaPro implementation.
  Data version 5.
- A synonym that elementary flows of different names share no longer carries
  a characterization factor to any of them. An EcoSpold 2 flow list gives
  trivalent and hexavalent chromium the same synonyms, `Chromium` and
  `Chromium ion`, which are the names a method gives chromium of unstated
  valence and characterizes as hexavalent: trivalent chromium was charged the
  hexavalent factors. It gives `Carbon dioxide` to the fossil, non-fossil and
  soil carbon flows alike, and the flow registry reads a bare
  `Carbon dioxide` as the fossil one: biogenic carbon dioxide was charged as
  fossil in both climate change indicators. A flow is still found under its
  own name, and under a synonym no flow of another name lists, judged over a
  database and the databases it depends on together. Loading a database lists
  the synonyms it leaves out and the flows that share each. Against the
  EF v3.1 results an EcoSpold 2 release publishes, with the reference EF 3.1
  package, activities within 5 % go from 13 % to 78 % on cancer toxicity from
  inorganics and from 57 % to 88 % on fossil climate change.

## [0.13.0] - 2026-09-15

### Added

- The engine compares two activities, and two loaded databases, down to the
  exchanges: `compare_activities` and `compare_databases`, on
  `/db/{dbName}/activity/{processId}/compare` and `/db/{dbName}/compare`. A
  client comparing two versions used to list both, fetch every shared activity
  twice and apply rules of its own, and each client wrote them a little
  differently. Activities now pair on their process id, then on their names at
  the same location, then on their reference product at the same location from
  the same kind of activity, and each pair says which: a release that
  regenerates its identifiers, or renames an activity around a product that
  kept its identifier, still compares activity by activity. A key several
  activities answer to is named rather than paired. Lines pair on the flow
  identifier and role, then on the flow name, compartment and role; a flow
  written in several units on one side is named rather than summed. Wire
  revision 25. pyvolca reads both as `Client.compare_activities` and
  `Client.compare_databases`; `volca.compare_activities`, which merged two
  `aggregate` calls on the client and keyed a line on its flow id alone, warns
  and keeps working until pyvolca 1.0.
- pyvolca reads what the last four wire revisions added, and stops warning that
  the engine is newer than it is. A technosphere or waste exchange carries its
  `supplier_claim`, how the source designated its supplier before linking
  answered: by the product row, by an activity identifier, by an activity name,
  or by the number a dataset is published under. An activity detail carries its
  `native_id`, the identifier its source file gave the block it was read from.
  A database listing carries the `allocation` key its blocks were divided by
  and the `source` it was derived from. The setup report's supplier
  ambiguities are documented where a reader looks for them.

- An activity now reports the identifier its source file gave it, beside its
  location: SimaPro's `Process identifier`, which on Agribalyse reads
  `AGRIBALU000000003103728`, and the number an EcoSpold 1 dataset is published
  under. It is what a reader copies to find the dataset back in the file it
  came from. EcoSpold 2 and ILCD name a dataset by a UUID, which is already the
  first half of every process id, so they report nothing new here. Wire
  revision 22.
- Searching a process by the identifier its source file gave it now lands on
  that dataset alone: type a SimaPro `Process identifier` into the search and
  you get the block it names, every product of it, and nothing that merely
  resembles it. Half an identifier names no dataset and searches as it always
  did, because the codes of one database share their prefix and answering half
  the database to somebody who named one dataset would be no answer at all.
- Searching a process by the identifier its source file gave it now brings that
  dataset to the top: type a SimaPro `Process identifier` into the search, whole
  or just the part that tells it apart, and the block it names comes first, all
  of its products, ahead of the ordinary results rather than instead of them.
  Nobody types one whole, so four characters are enough: on the SimaPro export
  of ecoinvent 3.9.1, all 21 456 identifiers are 23 characters of which the
  first 18 are identical, and the last five are already unique. A fragment
  shorter than four characters is read as a word, since below that nothing ever
  singles out a dataset.
- A database can now be asked for another allocation key without editing the
  configuration file: `POST /api/v1/db/{name}/derive/{newName}?allocation=wet
  mass`, the `derive_database` tool, and `Client.derive_database` in pyvolca.
  Until now naming a key meant writing a second `[[databases]]` entry and
  restarting, which nobody hosting an engine can do and which cost the person
  running one their own file. The source is untouched and both stay loadable,
  so the two allocations of one study can be compared side by side.

  This is a load, not a copy: the key decides the inventory of every process a
  load produces, so the sources are read again. Seconds to minutes on a large
  database, against the milliseconds a copy takes, and it answers with what a
  load answers with.

  A key that divides no block of the source is refused, naming both numbers:
  such a load is that database under a second name, costing a second database
  in memory and a second matrix cache on disk. So is the key the source
  already reads under, before the load rather than after it: that duplicate is
  the one no count of divided blocks can see, since dividing the same blocks a
  second time divides them just as well. An unreadable key is refused with the
  list of keys there are, never read as `declared` -- in a `meta.toml` either,
  where it now leaves the database out of the listing and says so, rather than
  handing back declared shares under a name promising otherwise.

  A database's recorded source is the same before and after a restart: a copy
  named none in memory and its own source's name once read back.

  The key a database was divided under, and the source whose files it reads,
  now travel with its status, so a column of shares can say whether the source
  stated them or a property recomputed them. Wire revision 20.
- An activity summary now names the source block the process came out of, and
  says how many products that block holds. A listing showing the five
  coproducts of one dairy block had no way to gather them: the process id
  names the product, not the block it was written in. The block name is for
  comparing
  and never for reading, and the count is what lets a page say it is showing
  only part of a block rather than the whole of it. Wire revision 21.
- A flow search can name several kinds at once: `kind=biosphere,waste` keeps
  what is exchanged with nature or discarded and nothing else, in one listing.
  `search-counts` already answers that pair as a single number, and there was
  no way to list it: a search box putting a count beside a tab had to show a
  count and a table that disagreed. One name it cannot read refuses the whole
  parameter, the way one unreadable name always did. Wire revision 19; a
  single kind is written exactly as before.
- A database can be divided on the mass of its products instead of on the
  shares its source declares. A database entry names the key it is read
  under: `allocation = "declared"` (the default, unchanged), `"dry mass"` or
  `"wet mass"`. The Abondance cheese block, whose source divides it on dry
  matter, gives 51 % to the cheese under its own key and 12 % under its wet
  mass: the two are different questions, and the key says which one is being
  answered.

  A line the source states a property for is believed. Where it states none, a
  line already written in a mass unit is its own wet mass, which is what makes
  the key computable on the formats that carry no property table at all
  (SimaPro, ILCD, EcoSpold 1). A dry mass is never read from an amount:
  nothing in a wet kilogram says how much of it is water. A block the key
  cannot weigh is not divided at all and has no column in the matrix, the same
  refusal a block stating no share gets: asking for a key a database cannot
  provide costs those blocks rather than inventing numbers for them.

  A process with a single product output is left as its source wrote it. There
  is nothing there to divide, and its declared share is the only statement in
  existence about the outputs the file does not carry.

  A product its source declares at 0 % stays at 0 %, and the key divides what
  is left among the others. That zero is a modelling decision, usually a
  residue its author took out of the block, and recomputing it into a share
  would undo the decision without saying so.

  The key belongs to the load, so the same source under two keys is two
  databases: configure the same path twice, under two names, to compare them
  side by side. A cache records the key it was built under and is not served
  to a load asking for another.
- A technosphere exchange now reports the physical properties its source
  states of that line, the dry and wet mass (`properties`). EcoSpold 2 writes
  them per unit of the line, so a board of 1 m3 declaring 614.4 kg of dry
  matter per m3 is reported as 614.4 kg; a property stated in something that
  is not a mass keeps its own unit rather than being read as kilograms, and a
  property this engine has no field for is dropped rather than guessed at.
  This is the material an allocation key other than the one the source
  declares is computed from. Wire revision 18.

  Every database cache is rebuilt once on the first load after this release:
  the cached exchanges say less than the loader now reads.
- A flow search result now reports how many activities make the flow
  (`producerCount`), which is the number of ways the database offers to
  produce it: one on most of a French agricultural database, up to a few
  thousand on a large industrial one. It is absent on a flow no activity can
  produce, rather than zero, which would be the different statement that
  nothing makes it.
- The activities of a flow can be asked for one side of it: `?role=producer`
  lists the activities that make it, `?role=consumer` those that use it. The
  route answered both at once before, which is two questions in one list.
  Asking with no `role` still answers both. Wire revision 16.
- An ILCD dataset that states an allocation key is now read with it. The
  format carries a fraction per product output, which the parser dropped, so
  a multi-output ILCD dataset had no shares to split on and was refused as
  unallocated. Only the fraction a product allocates to itself is read: the
  format also allows a matrix allocating one exchange to another product, and
  a dataset written that way is still refused rather than split on a number
  that meant something else.
- A new route and MCP tool answer how many processes, products and flows one
  query matches, in a single call (`db/{dbName}/search-counts?q=`,
  `count_search_matches`). The three are disjoint and together cover the
  database, so the counts partition what a query found: a term matching 2
  processes and 300 flows is a substance name, not a product. A search box
  that labels three tabs with counts no longer costs three searches per
  keystroke. A blank query is refused rather than answered with three zeros,
  which would read as "this database has nothing", and so is one made only of
  punctuation, which reaches the matchers as no words at all. The counts take
  the same `sort` and `exact` the listing will use, because those decide which
  matcher runs and therefore how many rows there are. Wire revision 17.
- The products of a multi-output block now each report what their share
  would be if the allocation key were their mass (`massAllocationPercent`), beside
  the share the source declared. Nothing is split and nothing is scored
  differently: it is a second column to read against the first, and the
  impact per kilo under one key over the other is the quotient of the two
  numbers. The Abondance cheese block of a French agricultural database
  declares 51.4 % to the cheese where its mass is 11.7 % of the block, so
  a kilo of that cheese carries 4.4 times more under the declared key than
  under the mass. Amounts are converted to kilograms before being summed,
  and a block whose products are not all stated in a mass reports nothing
  rather than a number read off mismatched units. Wire revision 15.

### Changed

- A solve no longer runs OpenBLAS on a thread per core. The dense blocks a
  sparse solve hands it are too small to share out, so those threads spent the
  solve waiting for work while holding about ten cores busy. Scoring 2,000
  processes of a 28,594-activity database in one batch request takes 13.5 s
  instead of 17 to 18 s, on 23 s of processor time instead of 190 to 220 s. The
  factorisation log line says how many threads OpenBLAS runs on, or that the
  BLAS linked is another one.
- A batch request builds its entries on every core. Once a chunk was solved,
  its entries were built one process after the other on a single core: 2,000
  processes of a 28,594-activity database spent about 9 s after their solve,
  and now spend about 2 s, for 6.8 s in all instead of 13.5 s (OpenBLAS on one
  thread on both sides). A client no longer has to split a batch into
  concurrent requests to use the machine.
- A product no dependency supplies now says every reason it was refused, and how
  many demands each reason refused. It used to say one, chosen by the order the
  linking runs happened to merge in, beside the total of all of them: a product
  asked for by two activities in a unit nothing ships it in and by three more at
  a location the geography policy rejects read as five activities blocked by the
  unit. The load log writes the reasons on one line, each with its share; the
  setup report's missing-supplier list names such a product once per reason,
  biggest first; and a gap entry carries them all in a new `reasons` field. Its
  `reason` and `detail` stay so a client written before that field still
  decodes, and are dropped in 0.14.0. What those two answer moves all the same:
  `reason` named whichever cause the linking runs merged first and now names the
  most demanded one, and `detail` is left out where the refusals under one cause
  disagree on it, having carried one of them before. Wire revision 24. Two demands refused
  at two different locations are one reason counted twice, not two reasons, so
  a product demanded all over the map stays one line per cause; which locations
  were asked for is what the unresolved-location list already answers. The
  linking stats travel in the database cache, so every cache rebuilds itself
  from its source on the next load.
- A unit written with a capital prefix is no longer read as its lower-case
  twin. The shipped unit table held `mg` and not `Mg`, `ml` and not `ML`, `MJ`
  and not `mJ`, `MWh` and not `mWh`, `mm` and not `Mm`. A source writing the
  half the table lacked found the half it had, the single candidate looked
  settled, and the amount was read against it: a megagram came through as a
  milligram and a megalitre as a millilitre, a factor of a billion and of a
  thousand billion, with nothing but a note saying the table spells the unit
  differently. Each of those spellings now has a row of its own, so both halves
  of a pair are read as written, and a database whose own unit list tells a
  megagram from a milligram loads where it used to be refused. The millilitre
  also gains the `mL` spelling the standard allows, so it is not read as the
  megalitre. The other side of the same change: a spelling that
  discards the case of a pair now lands on two rows with nothing to decide
  between them, so the load stops and names them rather than guess. Those are
  `MG`, `mG`, `MM`, `mM`, `Ml`, `mj`, `Mj`, `mwh` and `MWH`. Correct the
  spelling in the source, or give the unit you mean a row in a `[[units]]` file
  of your own. Data version 4. A cache records the unit table it was built
  with, so every cache rebuilds itself from its source on the next load.
- A guest night is no longer read as a plain count. It is one guest for one
  night, a count over a time, and the shipped unit table filed it beside
  `piece`, `item` and `TEU` at the reference unit's own factor. Every spelling
  of a count therefore converted into it at 1.0, reading one shipping container
  or one piece as one night of one guest, and an exchange stated in either
  would link to a product stated in the other. What a unit is described as is
  the whole of what decides that, so nothing downstream could notice. It is now
  described as a count over a time, the way `kgy` is described as a mass over a
  time, and it is the reference unit of that description since the table holds
  no other spelling of one. A reference product stated in guest nights is
  therefore recorded under `guestnight` where it used to be recorded under `p`,
  which moves that product flow's identifier and the activity's process id.
  `TEU` stays a count, of shipping containers, which is what a count is for.
  Data version 4. A cache records the unit table it was built with, so every
  cache rebuilds itself from its source on the next load.
- A water scarcity indicator's unit is no longer read as a volume.
  `m3-world equivalents` is what such an indicator states its result in, a
  cubic metre of water weighted by how scarce water is where it was taken, and
  the shipped unit table filed it as a plain cubic metre at the reference
  unit's own factor. It therefore converted into every other volume: an
  exchange stated in it would link to a product in litres, and an amount
  recorded in it came back named `m3`. It is now described as a result
  expressed per a volume, a description nothing else in the table carries, so
  nothing converts into it and nothing links against it. What a factor written
  in it does is unchanged, because it is still read as written per cubic metre:
  a water flow in litres reaches it, a flow in kilograms reaches it through the
  density of water, and a flow in kilograms with no density is refused as
  before. Data version 4. A cache records the unit table it was built with, so
  every cache rebuilds itself from its source on the next load.
- Area and volume are read as powers of length rather than as quantities of
  their own. A square metre is a length squared and a cubic metre a length
  cubed, but a unit table could write both conventions, so a density written
  `mass/volume` and one written `mass/length/length/length` described the same
  quantity and would never have converted into one another, with nothing able
  to notice they should. Both spellings now land on one description, and `area`
  and `volume` stay names you may write in your own `[[units]]` table. No unit
  the engine ships changes what it converts into and no amount moves. A cache
  records the unit table it was built with, so every cache rebuilds itself from
  its source on the next load; a host that ships a cache with no source archive
  beside it needs that archive rebuilt, since there is nothing there to rebuild
  from.
- A SimaPro file's own unit table is now read. The file carries one at the end,
  a row per unit giving what it is called, what it is expressed in and how many
  of that it makes, and it is the table its amounts were written against. What
  it adds is the spellings no shipped table can enumerate: one published list
  states 191 units, of which more than a hundred were unknown here, `tn.sh` for
  a short ton, `cm2a`, `gal*`, `Mtn`. Those are now sized by the file rather
  than left unconvertible. The shipped table still wins wherever it has a row,
  since its constants are exact where a published list rounds them, and a
  disagreement is reported instead of followed.
- A megagram is read beside the milligram. One published list states both `Mg`
  and `mg`, and both `MBq` and `mBq`; the table shipped here has a row for only
  one of each pair, and now takes the other from the file that states it. A
  file that spells one unit twice for two sizes has said nothing readable, so
  neither is placed and the pair is named.
- The case a unit is written in decides what it means. Every unit name was read
  in lower case, so `mJ` and `MJ` were the same word: a millijoule and a
  megajoule, a billion apart. A unit is now read against the spelling the unit
  table holds. The exact spelling is taken in silence; a spelling that differs
  from exactly one entry only by case is taken too, and the load says which
  entry it was read as, so `KWH` still loads and reports that it is written
  `kWh`; and a spelling that could equally be two entries stops the load and
  names both, because nothing in the data says which is meant and a guess would
  be off by whatever separates them. An unknown unit still warns and lets the
  load continue, as before. A unit table that spells one unit twice is refused
  at startup rather than keeping one row and dropping the other in silence.
  And a database that tells apart two units the table has a single row for
  stops the load naming both, which is how a published unit group writing `Mg`
  beside `mg` is caught: each on its own reads as the one row the table holds,
  and only the pair says a megagram was about to be carried through as a
  milligram.
- A geography filter now names a place. Asking `search_activities`,
  `get_consumers` or `get_supply_chain` for a location matched that text
  anywhere inside one, and location codes overlap: `DE` sits inside `NORDEL`,
  `SE` inside `US-SERC`,
  `CH` inside `RER w/o CH+DE`, a region defined by excluding Switzerland. So a
  question about Germany was answered with the Nordic grid and one about
  Switzerland with the region that leaves it out, and nothing in the answer
  said so. A location now answers when it is the geography asked for or one
  written under it, `US` for `US-WECC` and `Europe` for `Europe without
  Switzerland`, which leaves a filter typed one letter at a time working and
  leaves no way for a code to match inside an unrelated one. `exact=true` is
  unchanged and still means the location itself. The same filter narrows a
  delete, so this decides what a delete removes as well as what a search
  returns.
- A geography filter now names a place, and reads which places are inside it
  from the location table rather than from how a code is spelled. Asking
  `search_activities`, `get_consumers` or `get_supply_chain` for a location
  compared the two as text, and location codes overlap: `NO` opens `NORDEL`
  and `Northern Cyprus`, `GL` opens `GLO`, `RO` opens `RoW`, `CA` opens
  `Canary Islands`. So a question about Norway was answered with the Nordic
  grid, one about Greenland with every global dataset, and nothing in the
  answer said so. Across the geographies one recent EcoSpold 2 release
  declares, forty pairs answered that way. Containment now comes from the
  shipped location table, which says that `US-WECC` is inside `US` and that
  `FR` is inside `RER`, so a filter also answers for places it never could
  before: `RER` finds French datasets, `NAFTA` the eighty-four states and
  provinces it covers. `GLO` and `RoW` are places, not containers, so asking
  for either returns the datasets written that way rather than the whole
  database. A location the table does not list answers for itself alone.
  `exact=true` is unchanged and still means the location itself. The same
  filter narrows a delete, so this decides what a delete removes as well as
  what a search returns.
- An exchange that resolved to no supplier now reports `activityLinkId` as
  null. It used to report the all-zero UUID, a value that reads as an
  identifier and is not one: every consumer had to know that one UUID means
  "none", and one that did not know charged a link to a process that does not
  exist. The engine no longer has a way to write it. Redefining a published
  field is what makes the next release a minor rather than a patch.
- An exchange no longer carries a process link, and responses no longer send
  `processLinkId`. The field held a matrix row index, a number minted when the
  matrices are built and renumbered whenever they are rebuilt, so no reader of
  a source file could ever fill one and none ever did: the key was null in
  every response the engine has ever sent. The four places that asked whether a
  link resolved that way now ask the one question there was ever an answer to.
- What a source says about the supplier of an exchange is now recorded as what
  it is. Every format designates a supplier differently: EcoSpold 2 by the
  activity's identifier, EcoSpold 1 by the number its dataset is published
  under, a Brightway workbook by the activity's name, SimaPro and ILCD by the
  product line itself. All of them had to say it through the same field that
  linking then overwrites with what it resolved to, so the question disappeared
  the moment it was answered, and two formats had a channel of their own
  alongside. An exchange now carries that claim in a field of its own, which
  linking never rewrites, and reports it as `supplierClaim`, which replaces the
  `supplierActivity` of the same release, never shipped. Caches built
  before this are rebuilt on the next load. Wire revision 23.
- The debug matrix files now take seconds to write on a database of any size.
  Naming the activity behind a column meant searching the whole index for it,
  once for the identifier and once again for the name, and reading a supply
  amount meant counting a list from the start. Both grew with the square of the
  database, so the two files that only restate what the solver already computed
  cost more than the solve. On a synthetic chain of 16 000 activities they take
  0.35 seconds instead of 15, and doubling the database no longer quadruples the
  wait. The files themselves are unchanged, to the byte.

### Fixed

- A characterization factor whose name matches no flow no longer reaches,
  through its CAS number, a flow the flow registry files as another substance.
  A CAS number names a molecule, and EF characterizes methane from land
  transformation apart from fossil and biogenic methane under the same number:
  against a database holding no land transformation methane, the land use
  sub-category of climate change charged its factor on fossil and biogenic
  methane instead, several hundred times what that sub-category holds for such
  a database. The factor now stays unmatched. The registry decides what counts
  as another substance, including where a method is less specific than the
  database: it files an unqualified "Methane" with fossil methane, so a method
  whose only methane row is "Methane" no longer charges a database's biogenic
  methane, which it used to reach through the CAS number with the fossil
  factor. A flow whose name the registry does not know still matches by CAS,
  since nothing then says it is another substance.
- An EcoSpold 1 export of a very large database no longer ends in a broken
  download. The file was built whole before a byte of it was sent, and copied
  again on the way to the socket, so an archive of aggregated inventories
  running to several gigabytes of XML needed several times that much memory
  beyond the database itself. The chunked transfer encoding writes a piece's
  length in eight hexadecimal digits, so a body past four gibibytes announced
  its length modulo 2^32 and the reader found XML where the next length
  belonged. The writer now produces one piece per dataset, about a megabyte
  each, and the export sends them as it goes. A database the format cannot
  represent is still refused before the first piece exists, so nobody receives
  half a file.
- The quality report's formula consistency check now lists an EcoSpold 2
  dataset whose formulas could not be evaluated. The load already counted them,
  but the report only showed that count beside formulas that disagreed with
  their stored amount, so a dataset none of whose formulas could be read, and
  where nothing could therefore disagree, looked the same as one whose formulas
  all agree. Such a dataset now reads `7 formula(s) could not be evaluated (e.g.
  "missing_var * 2": unknown variable missing_var)`, naming one of those
  formulas as the dataset writes it and why it could not be read: every name in
  it that has no value, not only the first, a call to a function the evaluator
  does not know, or a variable the file declares with two different amounts,
  named as such rather than as unknown. Same Info severity: the stored amounts
  are still the ones used. A database cache written before this is rebuilt on
  its next load. A scoring-set formula that cannot be evaluated also gives that
  one-line reason now, in place of the parser's four-line report.
- A Brightway Excel exchange row that carries a formula now says so in the load
  log. The format lets a row state both an `amount` and the `formula` that
  produces it; the reader took the amount and never looked at the formula, so
  an amount the writing tool had not recomputed loaded as though it were
  current, and nothing said a formula was there. The formula is still not
  evaluated: it is written in Python, which no evaluator here reads, and reading
  it in another language would be wrong rather than incomplete. Each activity
  now warns once, with the number of its rows that carry one.
- An extracted energy carrier whose name states its energy content is now
  characterized by what the method charges for a unit of energy, and no longer
  by the factor of whichever resource shares its first word. A method file that
  names `Uranium` but not `Uranium ore, 1.11 GJ per kg` was serving the ore the
  factor of uranium metal, 560 000 MJ per kilo against the 1 110 the flow's own
  name states, a factor of five hundred on that line. It reached a published
  result: a kilo of farmed fish came out three percent over the value published
  for it under the same method and the same source, and the surplus was that
  single flow. A method that prices a unit of energy lends that price, whatever
  substance is being priced, which is the one number it can lend a substance it
  never names; a method that prices its carriers by the mass lends nothing, and
  the flow scores zero as it does for a tool that matches factors by name. A
  method whose energy lines disagree is ambiguous and lends nothing either. The
  explanation of such a factor used to promise a price per unit of energy in one
  sentence and print a factor per kilo in the next, which is what let this stand.
- A SimaPro formula now stops at `//`, the way SimaPro itself stops there.
  SimaPro is a Delphi program and its formula parser keeps Pascal's line
  comment, so `weight_g//yield1/yield2` is the weight and the two yields are a
  note. The reader here refused the whole formula instead: the parameter never
  entered the block's environment, and every amount that referred to it fell
  back to zero. Where that parameter was the weight of a packaging material,
  the material, its forming and its transport all left the result while the
  end-of-life credit for the same material stayed, and the packaging came out
  negative. On one food database's twenty-two affected products, ozone
  depletion was computed at three to six per cent of the value that database
  publishes. Formulas without `//` are unchanged, and every cache rebuilds
  itself from its source on the next load.
- A formula is now read in the language it was written in, and the two the
  engine meets no longer borrow each other's punctuation. The comment above is
  SimaPro's, because that program is written in Delphi; an EcoSpold 2
  `mathematicalRelation` and the formulas someone writes in a scoring set have
  no line comment at all, and used to be read as though they did, so
  `total = "cch + acd // and the rest"` quietly became `cch` and a weighted sum
  lost every term after the slashes. Those two now refuse a `//` instead of
  truncating at it. They also separate two arguments of a function with a
  comma, which is what someone writing a scoring set types: `min(a, b)` used to
  fail and blame `min` for being an unknown variable, and now reads. Every
  entry point of the evaluator asks which language it is reading, so neither
  can inherit the other's edges again.
- A file an EcoSpold directory offers and the reader cannot read now stops the
  load instead of disappearing from it. Such a file used to be a warning in
  passing and a dataset silently absent, and the load then described a complete
  database: the counters say what was kept and never what was offered, so
  nothing told a small database from one missing datasets. The warning did not
  even name the file, and it was gone from the log as soon as a longer load
  filled the buffer, or never written at all when the database came back from
  its cache. The load now refuses, says how many of the files it was offered
  became no dataset, and names the first ten of them. A single file holding
  several datasets and yielding none refuses in the same way, as an empty CSV
  already did, and says which of the two it is: a file nothing could be parsed
  from, or one whose datasets were each skipped, with the reasons they were
  skipped for. A file that is read and then divided into several products still
  only warns: there the file is read, and what cannot be kept is a product its
  name has no room to key.
- An EcoSpold 2 archive whose file names carry the dataset number in front of
  the two identifiers now loads in full. Such a name has three parts where the
  reader accepted only two, so every file carrying one was refused and dropped
  with a warning, and what loaded was the handful of files named the other way:
  an archive of several thousand datasets arrived as a few dozen, and said
  nothing about the rest. A name of two parts is read as before, and a longer
  one is read as its last two when both of them are identifiers, which is what
  tells a dataset number in front of a pair from a part added to the end of a
  name. The number itself is dropped, since this format names the supplier of
  an input by its identifier and numbers no dataset. A name this leaves no
  reading of is now a refusal that names the file and stops the load, where
  before it was a warning in passing and a dataset quietly missing from the
  result.
- The unit table now agrees with the units its entries are composed of. A
  composed factor was typed by hand and five were wrong, and the load carried
  the error into the amounts: a hectare year read as 3.1536e11 square metre
  years rather than 10 000, the year counted a second time, so a land
  occupation stated in hectare years arrived thirty one million times too
  large. `kgy`, the unit a published list uses for a kilogram year, was read as
  a dimensionless count under the name of a radiation dose. A rate written per
  hour or per year had its division inverted. Three units sat in a dimension
  that is neither energy per mass, per length nor per time, which made them
  convertible into one another. And five dimensions declared no reference unit
  at all, so a volume over time, a mass over time, a length over time and a
  passenger kilometre normalized to nothing and stayed in whatever unit the
  source wrote, two spellings of one quantity ending up in one column. Every
  dimension now declares its reference, every composed unit agrees with its
  parts, and a test recomputes both. The units that only ever name a parameter
  are gone: a parameter unit is an open set no table can close, and the engine
  converts none of them. A transport service is recorded in tonne kilometres
  rather than kilogram metres, which is what a dataset states it in and what a
  reader expects to see. Units are spelled as their standard writes them. A
  cache records the unit table it was built with, so a cache written before
  this is rebuilt on the next load. Data version 4.
- A year written `y` is now read as a year. The unit table already knew
  `year`, `a` and `yr`, and the compound units built on it, `my` for a metre
  year and `kmy` for a kilometre year, so the one spelling missing was the
  bare letter. A reference product measured in it converted to nothing at all
  rather than to a wrong number, which is why it took a source that uses it to
  notice (data version 4).
- Emissions read from an EcoSpold 1 file now reach the methods that
  characterize them. An elementary exchange names its medium in a `category`
  attribute, and the format is written in two vocabularies there: some exports
  write the bare medium, `air`, and others state the direction as well,
  `emissions to air`. Only the first was read, so in a file of the second kind
  every emission arrived with no compartment at all, matched no
  characterization factor, and scored exactly zero. What made it hard to see is
  that resources are spelled the same way in both, so land use, water use and
  the resource categories came out right while climate change and acidification
  came out as a clean zero, which reads like an empty inventory rather than a
  reading fault. Both vocabularies are now read. A word that still names no
  medium leaves the flow uncharacterizable, as it must, but the reading now
  says which word it was instead of letting the zero pass for an answer. Caches
  built before this are rebuilt on the next load.
- A load slower than the idle timeout no longer shuts the server down under the
  caller. The timeout counted the moment a request *arrived*, so a request that
  is itself long counted as silence for its whole duration: reading a gigabyte
  of source and building its matrices takes longer than the five minutes a
  client typically arms, and the process exited mid-load, leaving a closed
  socket and no answer to say what happened. A request now counts while it runs,
  and the deadline cannot pass while one is in flight. That holds for an
  assistant's tool call as much as for an HTTP one, which is where a load is
  most often asked for. A server that is genuinely unused still shuts down on
  time, and a log stream left open is not mistaken for someone working: it says
  the server was in use when it was opened, and nothing after that.
- A SimaPro export now writes a substitution once. The `Materials/fuels` section
  holds inputs, but the line that built it excluded only the reference product, so
  a coproduct and an avoided product were written there as well as under the header
  each already has. On re-import the duplicated credit met an equal input and
  cancelled, so an activity that exists to record an avoided burden recorded
  nothing, and every chain standing on it read heavier. A round trip of a large
  database moved amounts on more than half of a sample of twenty inventories, by up
  to a factor of three.
- A Brightway Excel inventory now links to the supplier activity its rows name.
  A workbook of that format names each supplier on two columns, the activity
  and the product it makes, and only the product was kept. In a released
  background database, "electricity, medium voltage" in GLO is the reference
  product of 27 different activities, so the product name alone could not say which one a row
  meant and the ranking returned whichever it happened to return. Most of the
  others are cut-off co-outputs that carry no burden, so a wrong pick was quiet
  as well as wrong. The activity name is now read, matched first, and written
  back out on export. It also decides between the candidates a synonym group
  returns, where the dependency spells the product otherwise, and it decides
  inside the workbook as well: a product several of the file's own activities
  make is linked to the one the row names, and when no row names one the load
  report says which activity was chosen and how many produced that product.
  Caches built before this are rebuilt on the next load. Wire revision 23.
- A cross-database link whose candidates tie inside one dependency now says so.
  Several activities scoring the same means nothing in the data chose between
  them, and until now the load said nothing while picking one. The load report
  and the database setup report both list those inputs, the activity linked to
  and how many tied, so the supplier meant can be named. Ties across two
  dependencies were already reported; this is the tie inside one. Wire
  revision 23.
- Loading an EcoSpold 1 or EcoSpold 2 file now says when the file named neither
  its activity nor its reference unit. Such a dataset still loads, under a
  placeholder no reader downstream can tell from a name the file really
  carried, so a database could show an activity called "Unknown Activity"
  measured in "UNKNOWN_UNIT" with nothing in the log to say where it came from.
  Both readers name the file they were reading when they say it, which the
  EcoSpold 2 reader did not do for the remarks it already made.
- An EcoSpold 1 database no longer reports supplier gaps that cannot exist.
  A file of that format files waste with no modelled treatment under a
  category of its own, on an input group, because the format has only four
  flow types and this is a fifth. The loader read the input direction
  literally and turned every such row into a demand waiting for a supplier,
  which no database can ever close: the completeness report filled with edges
  that had nothing to point at. Those rows are elementary flows now, of the
  same medium the equivalent rows of the other formats already use, so a
  method characterizes them and the report only counts what a supplier could
  answer. An export writes them the way it reads them: waste that names no
  treatment goes out as an inventory flow, waste that is consumed by one goes
  out as a technosphere input, and an output that names a treatment is refused
  rather than written with the link silently dropped. Two things change for a
  reader beyond the gap report: such a row no longer carries a waste role, so
  the activity holding it stops being described as treating waste; and in a
  file this engine wrote itself, where the row was on the output side, it used
  to be matched by name to a treatment carried by another loaded database, and
  an elementary flow is matched against methods instead. Caches built before
  this are rebuilt on the next load.
- Two databases read from two formats now describe one physical flow the same
  way. Every format spells a compartment's medium differently: an EcoSpold 2
  file writes `natural resource`, an EcoSpold 1 file writes `resource`, a
  SimaPro file heads the section `Raw`. Each was stored as written, so the same
  extraction carried a different medium depending on which file it came from,
  and every reader, writer and comparison that needed them to agree carried its
  own list of spellings. The medium is now one value with one name, read at the
  boundary and written back in each format's own vocabulary, so a database
  exported and read again comes back with the medium it went out with. Two
  consequences are visible: an inventory from a SimaPro or EcoSpold 1 source
  now reports `natural resource` where it used to report `resource`, and the
  elementary flows of such a database change identity, since the medium is part
  of it. Caches built before this are rebuilt on the next load.
- A technosphere input whose amount is zero is now kept. A SimaPro or Brightway
  Excel file writes one when the author disabled an input or a parameter
  evaluates to zero in this scenario, and dropping it lost what the file said
  without a word, while the loader went on reporting a link rate over the rows
  that survived. No computed number moves, a zero coefficient having no weight
  in any matrix; an export now carries the rows its source carried.
- Waste that leaves a system with no treatment modelled for it is now
  characterized. A SimaPro CSV files such waste in a section of its own, and a
  method that scores it writes the same word in its compartment column. The
  loader was putting those rows on the technosphere waste side instead, where
  no method looks and where a row with no producer never reaches an inventory
  at all: a database could carry thousands of them and still score zero on a
  waste category the method covers. They are elementary flows now, of the
  medium the section is named after, and the exports that have a section for
  them still write them there. The same factor also reaches the equivalent
  flows of an EcoSpold 2 source, whose compartment table gained one line
  (data version 4) pairing its waste indicators with that medium; its
  indicators that count recovered energy or secondary materials are left where
  they are, being nothing of the kind. On a database read from those formats
  these rows now appear as inventory flows rather than waste exchanges, so a
  waste-flow search no longer returns them and a cut-off report no longer
  counts them. One export loses out: ILCD has no category that reads back as
  this medium, so a database carrying such flows is now refused at that export
  rather than written in a shape the reader turns into something else. Caches
  built before this are rebuilt on the next load.
- A waste treatment is published in the universal matrix format with the sign
  the format uses. That format is unnormalised: a coefficient is positive when
  the activity produces and negative when it consumes. A treatment records the
  waste it treats as its reference product with a negative amount, and the
  engine's own coefficients are normalised by that reference, so the whole
  column came out reversed while only its diagonal was corrected. A solver
  reading the export saw an activity that consumed waste on the diagonal and
  produced its own inputs everywhere else.
- An export of a large database reaches the client again. The warnings an
  export collects travel in a response header, one line per warning, and a
  database with thousands of multi-output activities produced a header longer
  than an HTTP client will read: the request died on the header and the archive,
  complete on the server, never arrived. The header now carries as many
  warnings as fit and ends with a line saying how many more there were.
- A Brightway Excel export can now be opened by the tools it is written for.
  The `.xlsx` was missing the manifest a spreadsheet reader looks up before
  anything else, so openpyxl, bw2io and Excel all refused the file even though
  the sheet inside it was complete. Volca's own importer reads the sheet
  directly and never needed the manifest, which is why the file looked fine
  from here.
- An EcoSpold 2 database no longer reports supplier gaps that cannot exist.
  A source of that format declares a handful of inventory indicators, which
  are elementary flows recording how much waste an activity accounts for so
  that a method can characterize the total. The loader read the word "waste"
  in their compartment and moved them to the technosphere waste side, where a
  dataset that writes one as an input reads as a process demanding a supplier
  no activity can be. Two of them are written that way throughout, which was
  enough to leave thousands of unsupplied edges on a database that is in fact
  complete. They are elementary flows again: they appear in the inventory
  where a method can characterize them, and the gap report is empty. Caches
  built before this are rebuilt on the next load.
- The functional unit reported beside a score now says what the score is
  actually per: one unit of the reference product. It used to repeat the
  amount the source declares the process produces, which for a coproduct is
  rarely one: the cream of an Agribalyse cheese block is stated at
  0.0686462 kg, so the score came back labelled `0.07 kg of cream` while the
  number itself was per kilogram, every coefficient of the column having been
  divided by that amount. The same applies to a reference product ingested in
  a canonical unit, a 1 kWh product read as 3.6 mj and scored per megajoule.
  The Python client's documentation said the same thing wrongly and now
  states that `product_amount` describes what the block produces, not the
  basis of the score.
- An EcoSpold 2 dataset whose block a key divides into several processes now
  says that only one of them will be kept. A process is identified by its file
  name there, which names a single product, so the coproducts a key had just
  separated all claimed the same identity and the registry kept the last one:
  a database quietly missing the very products the key was named to produce.
- A released Linux binary now reports the commit it was built from, and a
  release binary the tag it carries. Both used to come out as `unknown` and
  an empty tag on Linux alone (`volca --version`, `GET /api/v1/version`),
  because that build runs in a container without git and had nothing to
  read; the macOS and Windows binaries were already correct.

- Writing an activity whose supplier lives in a dependency database no longer
  produces an exchange that contributes nothing. The write was accepted, but
  the supplier's product flow was never copied into the database being
  written, and cross-database relinking reads the consumer's own flow table:
  finding nothing there it dropped the exchange in silence, leaving an empty
  supply chain and a score of zero. The flow is now copied in with its unit
  remapped, exactly as a biosphere flow from a dependency already was, and a
  product stated in a unit the writing database does not have is refused
  rather than copied. The same applies to an inventory edit that adds such a
  line, and to replaying one from a journal.

  An amount to a supplier in another database must now be stated in that
  supplier's product's own unit. A cross-database link carries the product
  flow's unit rather than the exchange's, and the amount is converted from it,
  so a convertible-but-different unit would have entered the matrix as a
  number in the wrong one (two tonnes demanded as two kilograms) where the
  same exchange to a local supplier is converted. It is refused, naming the
  unit to restate it in.

### Performance

- Scoring a whole catalogue in one request no longer holds every solution at
  once. A solution carries a dense vector the width of the database, and the
  handler used to solve every requested activity before building the first
  entry, so the peak grew with the request rather than with the answer. It now
  solves a chunk at a time and builds that chunk's entries before the next
  solve, reusing the one cached factorisation. One database of 21,510
  activities scored in full against fifteen categories holds 2.4GB where it
  held 13.0GB, and the load beside it is unchanged.
- Reading a large SimaPro CSV export costs about half what it did, in memory
  and in time. The file is read twice rather than kept: the first pass answers
  only what is file wide, the second converts each block where it ends and
  drops it, and flows are collapsed as they are read. A 661MB export peaks at
  6,202MB instead of 12,576MB and parses in 42.2 s instead of 83.3 s, which
  brings a file that size within reach of a 16GB machine.
- Reading an EcoSpold export no longer keeps every raw line alive until the
  whole file has been read. Each exchange, its flow and its unit are built
  where the line closes, so nothing of the reading survives it. A 120MB
  EcoSpold 2 export peaks at 2,964MB instead of 7,813MB, and reads in 16.9 s
  instead of 19.3 s.
- Reading an ILCD package costs several gigabytes less. A package states a
  direction and a location on every exchange, in words and codes repeated
  millions of times over, and the reader built a fresh string for each. It now
  holds one value per distinct answer. A package of 4,633 processes carrying
  close to thirty million exchanges reads cold at 29,100MB where it read at
  31,422MB. Pooling the location codes takes more off again, on a measurement
  whose own spread is wider than the gain: three cold reads of that package give
  29,215, 26,526 and 28,202MB against 30,130, 29,477 and 31,853MB, so only the
  ordering is firm, and the heaviest pooled read still sits below the lightest
  unpooled one.
- Every database, of every format, holds less once loaded. The two identifiers
  an exchange carries now sit in the exchange rather than behind two pointers,
  and the location it states is one of three answers rather than a string of
  its own. A database of 6,534,780 biosphere rows holds 3,042MB instead of
  3,246MB; read back from its cache, the ILCD package above holds 9,285MB
  instead of 11,190MB and is ready in 43 s instead of 61 s. The stored shape of
  an exchange changed, so a cache written by an earlier engine is refused and
  its source read again once, and the cache written in its place is trusted
  from then on.
- A large machine no longer reserves a nursery the size of a small database
  before reading a byte. The startup script sized one capability's allocation
  area and multiplied it by the core count, which the runtime then reserves per
  core again, so a 24 core host reserved over nine gigabytes. The total is now
  budgeted at a thirty-second of the machine's memory, shared between the
  capabilities, capped at 128MB each and floored at 16MB, so a two-gigabyte
  container is no longer handed a nursery the size of half its memory.

## [0.12.0] - 2026-09-02

### Added
- Reading an EcoSpold 1 database from its files now reports, as a warning,
  each input whose dataset number and declared location name two different
  datasets of the same product. A database served from its cache is not
  re-read, so the report appears once, when the cache is built. The number is what the file links and it still wins, as it
  did before; the report names the location declared, the location the number
  resolved to and the number itself, so the contradiction is visible without
  an external diff. BAFU 2026 v1 has eleven, most of them power plants whose
  gas input carries the number of their own country's supply under an `RER`
  label, and the published BAFU results follow the number.
- Each unmapped factor of the method mapping report now carries the
  compartment the method states (`compartment`), so a consumer can see a
  vocabulary gap without reading the log. Wire revision 13.

### Fixed
- A database's matrix cache (`volca.cache.<name>.bin.zst`, beside its
  source) is now trusted only when the unit table and the location aliases
  it was built with are the ones in force. It used to be read back
  regardless, so a cache built while the unit table was missing kept every
  exchange it could not convert unlinked at every later start (one SimaPro
  database: 1,335 unlinked from such a cache, none from a fresh read). The
  log now says which of the two changed, and every existing cache is
  rebuilt once.
- The method mapping report no longer counts as matched a factor whose only
  name hit is filed under another compartment vocabulary ("air" against
  "emissions to air"). Such a method used to report 82% coverage and score
  every activity at zero; it now reports those factors unmapped, and the log
  says which two vocabularies never met and that a `[[compartment-mappings]]`
  table bridges them. Reported by @mklarmann (#346), whose independent
  Brightway comparison showed the engine was right and the report was not.
- A database whose inventory comes from a database it depends on is now
  characterized with the same factors as that database itself. The cascade
  that ties a method's factors to a database's flows was built over the root
  database's own flows alone, while scoring reads the merged inventory of the
  whole cross-database solve. A dependency's flow therefore only ever reached
  the rungs that need no flow to point at: never the synonym bridge, never the
  proxy edges, never the regional projection. Measured on eight processes
  written against Agribalyse, that lost 13% of fossil climate change; and
  because a database with no regional factor of its own is scored on the flat
  path, it also put water use 78 times too high, land use at zero and fossil
  resource use at 44% of its value. The mapping is now built over the flows
  the database reaches, its dependencies' included, and the scores match the
  dependency's own. A database that depends on none is unaffected.
- A database taking part in a cross-database regionalized score no longer
  contributes zero when it carries no regional factor for the method. Its
  emissions were dropped whole rather than scored against the broadcast
  factors, which is where a flow with no regional factor belongs.

### Changed
- The four reference tables (flow synonyms, compartment mapping, units,
  energy densities) and the geographies are built into the engine. A kind a
  configuration says nothing about runs on the built-in table; a kind it
  lists is exactly what it lists, so a configuration written before this
  keeps its tables and its results. It names the built-in with a path to
  replace it with a file, with no path to keep it beside its own, or with no
  path and `active = false` to switch it off. An engine run with no
  configuration at all now characterizes an EcoSpold 1 database correctly
  instead of scoring it at zero. The data bundle a release ships is unchanged
  and still honoured through `VOLCA_DATA_DIR` for configurations that point
  into it; the version route reports the built-in data version when the flow
  registry is the built-in one, and the bundle's own otherwise, as before.
  Reported by @mklarmann (#348).
- An activity the engine cannot allocate is now refused a score, and says so,
  where it used to be scored on its reference product alone with the other
  products' shares silently dropped. The refusal is visible in three places
  with one wording: a warning when the database loads, the new `unallocated`
  check of the quality report, and the answer to any request that would score
  it (HTTP 422; the tools return the same text). The activity itself still
  loads and reads as before. What triggers it: a product output the source
  declares no share for, which happens on an unlinked (multi-output)
  EcoSpold 2 dataset or a multi-output ILCD or Brightway process; and an
  activity without exactly one
  reference exchange, which the EcoSpold parsers used to drop at parse time.
  None of the databases shipped as examples trigger it. Nothing changes in
  any score: a SimaPro block's products are split into one process per
  product exactly as before, each product's declared share applied as
  written, whether or not the block's shares sum to 100.
- A SimaPro "Avoided products" row now carries its own role, `AvoidedProduct`,
  instead of being reported as a `Coproduct`. It is a substitution, a credit
  on the producer of the product it displaces, and its matrix entry is what
  it always was. The EcoSpold writers write it as the negative input ecoinvent
  itself uses for a substitution, the Brightway writer as a `substitution`
  row, and the Brightway reader now reads such a row instead of skipping it.
  A client that decodes the exchange role as an enumeration has to learn the
  new value; this is wire revision 14.
- A product row's declared share now travels on the exchange that carries the
  product (`share`, with the percentage and the raw formula), and so does the
  category the row was filed under (`classification`). A process split from
  a SimaPro block keeps the share of its own product row, which is what the
  `allocationPercent` and `allocationFormula` of an activity summary now
  read; they report the same numbers as before. A process whose product row
  had a category of its own keeps it, where it used to inherit the block's:
  measured on Agribalyse 3.2, 31 blocks file a coproduct under another
  category than their reference product, and the split processes now say so.
- A database whose regional factors all come from a database it depends on is
  now scored on the regionalized path, like the database it mirrors. Two
  consequences, both of them that path's existing behaviour reaching a new set
  of databases: `exclude_long_term` is ignored there, so a request that used it
  against such a database stops filtering; and the per-flow shares reported
  next to a score are still computed region-blind, so they no longer add up to
  a regionalized total. Both were already the case for a database carrying its
  own regional factors.
- A compartment a method row states is now a condition on the flow it
  characterizes, not a preference. When no flow of the row's name sits in the
  medium it names, the name matcher says so and the cascade tries the next one,
  where it used to answer with the first flow of that name whatever its medium
  and stop there. A subcompartment is met exactly rather than by containment,
  so a row written for "low. pop." is no longer the exact match of a flow at
  "low. pop., long-term"; such a flow still takes the row's medium-level value,
  as it does at scoring time. Measured on Agribalyse 3.2 against Environmental
  Footprint 3.1, over 137125 flow readings in 25 categories, four readings move
  and all four are gains: "Fluorochloridone" now picks up its factor through
  CAS, which the method spells "Flurochloridone", where the name matcher used
  to answer with a flow in the wrong compartment and leave it uncharacterized.
- A supply chain names the row that supplies an input, or names none. When
  several rows produce one product flow, the display path used to elect the one
  whose unit was dimensionally compatible with the input. That rule was written
  when the unit was part of a flow identifier and two spellings of one product
  were two flows; every row is now recorded in the reference unit of its
  dimension, so the rivals share a unit and the rule elects nobody anyway.
- What identifies a dataset read from a SimaPro CSV or a Brightway Excel
  workbook is now what the file publishes, not what the engine calls things.
  Two problems came from the old rule. The unit was part of a flow identifier,
  so renaming a reference unit in the engine's own table moved about twelve
  percent of Agribalyse process ids in release 0.10.0 without a single number
  changing. And an activity was named after its process name, so two exports of
  one Agribalyse that disagree on the case of a product name gave the same
  dataset two identifiers on two servers. From now on an activity is named by
  the "Process identifier" its block publishes, and a flow by its name folded in
  case and its compartment. The identifiers of these two formats therefore move
  once more. Converting a stored list means asking the engine for every activity
  it holds and recomputing the ids each one used to answer to: a uuid5 cannot be
  inverted, so that is the only direction that works.
  EcoSpold 1 and 2 and ILCD are untouched: they carry identifiers of their own.
- Every row of these two formats is recorded in the reference unit of its
  dimension, where only the reference product was before. An input written in
  grams is held in kilograms, one written in kWh in MJ, and displays and
  exports show it in that unit. No score moves: the matrix already converted
  what it summed. Two rows that would land on one flow in units no conversion
  relates, an energy against a mass, are now refused by name rather than one of
  them being dropped in silence.
- The SimaPro writer emits the "Process identifier" line it always read.
  Exporting a database and reading it back used to rename every process in it.
- An input is no longer answered with a supplier the file did not name. When a
  product name matched no reference product, the engine fell back to a prefix of
  that name: the text before the first `//`, ` {`, ` [` or ` |`. What follows
  those separators is the geography and the model variant, which is exactly what
  tells two producers apart, so `Urea {RoW}| urea production` was answered with
  whichever activity named `Urea …` the map happened to hold last. Measured on
  ten SimaPro exports the rule earns nothing: on seven of them every input
  already has an exact producer, and it fires on ten rows of one Agribalyse 4.0
  export and one row of Ginko, eight of those eleven choosing among several
  candidates. Between databases it is worse: of the 169 lines pastoeco resolves
  in Agribalyse 3.2, 148 match by name and 21 by prefix, 17 of them ambiguously,
  one choosing among 148 electricity markets. The rule is gone on both sides. An
  input nobody supplies stays unlinked, and the cross-database linker gets its
  turn on it.
- Scores of a SimaPro database fall where an invented supplier used to be
  counted. On the Agribalyse 4.0 export of 13 May 2026, ten inputs name
  ecoinvent unit processes the export does not carry: four French fertiliser
  mixes and one lorry. They were being answered with a market of another
  geography, so every product fertilised in France carried a burden its file
  never asked for. Over a sample of 250 activities half the category readings
  move, and every one of them moves down, by 0.5% at the median and by up to
  56%. The engine reports those ten as unlinked, where it used to report 169113
  of 169113 resolved.
- When several activities produce one product name, the file says which one to
  use: a retired block is filed under an obsolete category, and the block still
  in service supplies. On the Agribalyse 4.0 export of 13 May 2026 that settles
  all ten of its duplicated products, which are the ten coproducts of a pork
  slaughterhouse block shipped twice, once under `Autres\Obsolete`. Until now
  the retired copy won, because "whitout" sorts before "without". The category
  is a convention of the tool that writes these files, which shows retired
  processes under an `Obsolete` subcategory and warns whenever a calculation
  reaches one: 1036 of Agribalyse 4.0's 22822 product rows carry it, and 2551
  of ecoinvent 3.11's 28594. Two blocks the file gives no way to tell apart are
  still ordered by activity name then by location, never by identifier: a
  change in how identity is minted must not move a supply chain.
- Scores of a SimaPro database move where a retired block was supplying.
  Measured on Agribalyse 4.0 over 1062 activities, 771 of them in the pork
  chain and 291 drawn at random, 11453 of 26550 category readings move, on 800
  activities: 9739 rise and 1714 fall, by 1.1% at the median and 1.5% at the
  ninth decile. The largest is black pudding, at 2.8x on several categories: it
  is mostly pork blood, and blood is one of the ten coproducts the two blocks
  allocate differently.
- The quality report says when two activities declare one product, since only
  one of them can supply it. The duplicate-activities check cannot see these,
  because it groups on the activity name and the two spell theirs differently.
  On the Agribalyse 4.0 export of 13 May 2026 it finds twenty, and they are one
  case: the pork slaughterhouse block shipped twice, once current and once
  retired under `Autres\Obsolete`, their process names a typo apart ("whitout"
  against "without"), declaring the same ten products.
- The quality report says when an input's only producer is a dataset the source
  retired. Such a dataset still carries its exchanges and still computes, so
  the score is a number; it is the superseded number, and its author expects it
  to be replaced. This is the warning the tool that writes these files raises
  when a calculation reaches one. On the Agribalyse 4.0 export of 13 May 2026
  it names 874 inputs. A product a retired block and a live block both declare
  is not named: the live one supplies it.
- The quality report gains the other half of a pair it only had one side of: an
  input naming a product no reference product of this database supplies, beside
  the reference product nothing consumes. Expected of a foreground database,
  which draws its background from another; a hole in one meant to stand alone.
  On the Agribalyse 4.0 export of 13 May 2026 it names the nine that were being
  filled with a supplier nobody asked for.
- Every database cache is rebuilt on first load.
- Scoring a batch of activities is faster on a database whose inventories
  carry many flows no method characterizes: on Agribalyse 3.2 with EF 3.1 a
  batch of 500 activities takes about 25 seconds instead of about 70. Such a
  flow used to be looked up again by name, for every method and every
  activity, although the tables had already found it carries no factor; it
  is now skipped. No score changes.

### Removed
- The fuzzy match strategy, which nothing produced. No matcher ever returned
  it, so its counter was always zero and its label never appeared; what it did
  do was swallow an unknown strategy name, which read back as "fuzzy" instead
  of being refused. The `byFuzzy` line disappears from the CLI's method mapping
  report and its JSON. The HTTP API never carried it.

## [0.11.0] - 2026-08-28

### Fixed
- An exchange now names the coproduct it actually asks for. A dataset whose
  production is allocated is written as one activity per coproduct, all
  sharing one activity identifier, and the engine kept an index from that
  identifier to a single one of those activities. So an input for a cheese
  could come back naming the whey permeate produced alongside it, and the
  same swap reached the tree export, the list of activities that use a flow,
  and the matrix debug export. Scores were never affected: they are computed
  from the pair (activity, product), which is the resolution everything now
  uses. What was affected is everything a client does with the identifier it
  was given back, starting with asking for that activity, or substituting it.
  Three visible consequences: an activity written as several coproducts is
  now several nodes in a tree instead of one, an input whose declared supplier
  is in no loaded database is a node of its own type (`MissingNode`) rather
  than a branch that vanished, and a loop node's `loopTarget` is the process
  identifier the schema always said it was rather than a bare activity
  identifier. Every database cache is rebuilt on first load.
- The wire revision moves to 12. A tree export can now report a node type a
  client has not seen, for a link naming a row no loaded database holds, so a
  client has to be able to tell a new engine from an old one before asking.
  pyvolca knows revision 12 and no longer warns that the engine is newer than
  it is.
- Asking for an activity by its identifier alone no longer answers with one of
  its coproducts, and says so rather than reporting the activity as missing. The same index that misdirected exchanges also served the
  bare activity identifier the API, the CLI and the edit journal accept, and it
  held a single row per activity, so an allocated activity resolved to whichever
  coproduct was recorded last. Such an identifier is now refused rather than
  answered wrongly, which is what the code beside it already claimed to do: it
  names one row only when the activity was written as one. The refusal says the
  activity is there and asks for the product alongside it, with a 400 rather
  than the 404 that would send the caller looking for data the engine holds.
  Every database cache is rebuilt on first load.
- An input that names only the product it consumes no longer gets a supplier
  drawn at random. The same product is often made by several activities, one
  per geography, and the index from a product to its producer kept only one of
  them, so such an input was attached to whichever producer came last. It is
  now left unresolved when the product alone does not say which activity is
  meant, the same rule the name-and-unit fallback beside it already applied.
  Scores are unaffected: they never read that index.
- Loading an EcoSpold 1 database no longer attaches an input to a supplier in
  the wrong country. When an input names its product but no location, the
  loader looked the product name up in an index that kept one dataset per name.
  An EcoSpold 1 product name carries no location, so one name covers every
  geography the product is made in: in a 11 947 dataset database, 787 names
  cover 4 526 datasets, and the location always tells them apart. The index now
  keeps all of them and the loader leaves the input unresolved, and says so in
  the unlinked report, when the name alone does not say which dataset is meant.
- Exporting an allocated activity to EcoSpold 1 no longer moves the links that
  point at it. Each coproduct is written as its own dataset with its own
  number, and an input naming that supplier now carries the number of the
  coproduct it asks for. It carried whichever coproduct was written last, so
  reading the exported file back attached the input to the wrong product.
- Comparing two impacts adds up the flows it treats as one instead of keeping
  one of them. The comparison aligns the two databases on a flow's name,
  medium and subcompartment, because their identifiers are unrelated by
  construction. Two flows in one database can carry the same three, and only
  the last was kept, so its neighbour's contribution vanished from the
  comparison or was reported as present on one side only. Both sides are now
  read from the same summed totals, and the largest contributions are chosen
  on those totals too, so a flow split across two lines that together lead the
  comparison is no longer left out of it.
- Loading a Brightway workbook now says when a column heading appears twice.
  Only one such column is read on any given row, and the others were dropped
  without a word.
- A `GET /mcp` is now refused with 405 instead of answered with an empty
  stream. That stream is how a server speaks to a client unprompted; Volca
  never speaks first, so it was returned already closed, which a client reads
  as a dropped connection and reconnects at once. Server and client then loop
  for as long as both are up: one such pair sent 71 644 requests in 21 hours,
  and on an engine holding several gigabytes of loaded data each wake cost a
  full garbage collection, so the engine burned two and a half cores doing
  nothing. A 405 says there is no stream to open, and the client stops
  asking, and it is what the protocol asks of a server that offers no such
  stream. This reads as a fix and not a removal: no working client relied
  on the old answer, the one observed behaviour was the loop.

## [0.10.0] - 2026-08-22

### Added
- `GET /api/v1/version` now says which reference-data bundle the engine reads,
  as `dataVersion`, and pyvolca's `ServerVersion` carries it as
  `data_version`. Two engines of the same version that give two scores for the
  same calculation differ there, and that is where to look first. An engine
  configured with no bundle reports `null`. The number is `data/VERSION`, and a
  check now run on every pull request and before every release keeps it true:
  the last two releases both shipped `volca-data-2.tar.gz` with different
  contents, so two engines reading different data would have answered the
  same `dataVersion`. This is data version 3, and wire revision 11.
- Every waste line of an activity now says what it does, as `wasteRole`. A
  consumer had to work it out from the target being absent, and that reading
  runs two opposite statements together: a waste nothing treats, which is a
  complete description of an end-of-life flow, and a waste whose named
  treatment is in no loaded database, which is a gap in what was loaded. Both
  arrive with no target, and calling the second one final says the burden is
  accounted for when it is missing. The four values are `TreatsWaste` for a
  line the activity treats, `SentToTreatment` for one whose treatment was
  found, `FinalWasteFlow` for an output naming no treatment, and
  `TreatmentNotLoaded` for one naming a treatment that is nowhere to be found.
  Only the engine holds both facts, so the engine now states the role instead
  of leaving it to be guessed. This is wire revision 10.
- A flow search now says what kind of flow each result is, and can be asked for
  one kind alone. Three different things answer to a name: a technosphere flow,
  meaning a product one activity makes and another consumes; a biosphere flow,
  meaning a substance exchanged with nature; and a waste flow. Searching for
  "tap water" or "biowaste" returned all of them mixed together, with nothing
  saying which was which: the only hint was an empty category, which a
  technosphere flow and a waste flow both have. Every result now carries
  `kind`, and `kind=technosphere | biosphere | waste` keeps one of them:
  `search_flows(query="water", kind="biosphere")` for the substance, and
  nothing else. A value that is none of the three is refused rather than
  quietly ignored, which would have read as "no flow of that kind exists".
  The tool description said the search returned biosphere flows, which was
  never true and is now corrected. This is wire revision 9.
- An activity now carries the provenance its dataset states about itself, and
  `GET /api/v1/activity/{id}` reports it as `documentation`: the source it was
  published in, the technology and period it describes, how it was sampled, and
  the reviews it passed. EcoSpold files carry a whole dossier next to the
  general comment - an EcoSpold 1 dataset names its bibliography and the report
  it came from ("ecoinvent report No. 1"), an EcoSpold 2 dataset names its
  author, year and reviewers - and none of it was read, so an analyst asking
  where a number comes from had to open the source file. Each section keeps the
  name its format gives it, and a section the dataset left blank is not
  reported.
  Three things it does not do. The full title of an ecoinvent report lives in
  `MasterData/Sources.xml`, which is not read, so an EcoSpold 2 dataset reports
  its author, year and pages rather than the report's title. The report the
  ecoinvent build process files as a review under the name `[System]` is left
  out, because it is kilobytes of mass-balance warnings per dataset written for
  that process rather than for a reader; a review signed by a person is kept
  whether or not they wrote anything beyond their name and the date. And a
  field an exporter filled with its own placeholder for absence counts as
  blank: openLCA writes the literal `<null>`, and reporting that as what a
  dataset says about its geography would be worse than saying nothing. Only the
  placeholder alone is read that way, since "none" and "not known" are
  statements a person wrote.
  Exporting a database does not write these sections back, the same way it has
  never written anything the general comment does not hold.
- The two quality reports of a database can now be taken as a CSV file, from
  the command line or from a plain web address. Load a database with one
  command and take its report with the next:
  `volca --config volca.toml --db agribalyse --format csv quality-report >
  quality.csv`, or `curl -OJ .../api/v1/db/agribalyse/quality-report.csv`. One
  row per finding, one column per thing a finding says. `--limit` keeps the
  worst findings of each check; without it the file holds them all. This is
  wire revision 8.
- `volca dump-config-schema` prints the keys a configuration file may carry, by
  name, as JSON, the way `dump-mcp-tools` prints the assistant tools. Writing
  about this file has meant reading the decoders, so anything written about it
  drifts quietly; now there is a list to check a text against.
- A hosted server can refuse changes in its operator's own words:
  `read_only_message` under `[hosting]` replaces the default read-only
  sentence on every surface (the REST API, the MCP tools, and the shutdown
  endpoint). `GET /api/v1/hosting` reports the message alongside `read_only`,
  so a client can explain the situation before a change is even attempted.
  The default sentence now opens with "This engine is configured read-only"
  instead of "This instance is read-only", naming who to talk to about it.

### Changed

- A biosphere exchange that names its flow in words now reaches the flow the
  database already declares under that name and compartment, instead of always
  creating one. Writing an emission the way an inventory shows it, `Nitrogen,
  total` in water, used to mint a second flow of that name; no characterization
  method knows that new flow, so the emission scored as zero beside the curated
  one it was meant to be. Only a flow identifier reached the curated flow, and
  nothing in a written inventory shows identifiers. A name nothing answers to
  still brings a flow into the database, with the warning it always carried,
  and a name two flows answer to is refused with both identifiers so the
  exchange can name the one it means. Two flows of one name recorded in
  different units, an energy carrier in kg and in MJ, are told apart by the
  unit the exchange states. The refusal for a name written into the identifier
  field now says where identifiers come from and how a name is written instead.
  A biosphere line reads back with its flow's identifier as well, so a line
  whose words cannot address one flow can still be restated from what the read
  hands back.
  This changes what a database written before now means. Its journal records
  what the author wrote, not what it resolved to, so a line that minted a twin
  of a curated flow last month now reaches the curated flow on the next load,
  and the database's scores move accordingly. A line naming several flows in a
  unit none of them uses, which used to mint a twin in silence, now refuses,
  and refuses the load with it.
- Energy is now measured in megajoules rather than joules. A database imported
  from SimaPro or Brightway Excel records its reference product in the
  canonical unit of that product's dimension, and for energy that unit was the
  joule, so a market for low-voltage electricity delivering one kilowatt hour
  was written down as `3600000 j`, and every amount drawn from it read the same
  way: the electricity a pig farm consumes was `5.07e10 j` where it now reads
  `50652 mj`. Megajoules are the unit those numbers are compared in and
  reasoned about everywhere else in the field.
  Nothing about the inventory moves. A unit conversion has always been a ratio
  between two entries of the unit table, so rescaling the whole energy column
  leaves every ratio where it was: scoring a kilogram of wheat or of cheese
  against EF 3.1 gives the same answer to the last digit a double holds, which
  was measured on two engines built from the same source and differing only in
  that table. Two narrow exceptions are worth knowing. A characterization
  factor whose own unit the table does not know, one written "MJ-Eq" or "MJ
  deprived" rather than plain "MJ", is read against the reference unit of the
  flow it applies to, so on an energy flow it is now read per megajoule rather
  than per joule and its score changes by a factor of a million. That is the
  same correction radioactivity received when kBq became the reference unit,
  and the new number is the right one; no shipped method writes a unit that
  way, so it is a method of your own that would move. And a ratio that used to
  land on a round double may now land one bit away from it, a kilowatt hour
  reading 3600000.0000000005 joules rather than 3600000, since the two factors
  it divides are no longer whole numbers.
  What does move is the functional unit itself, which is the point rather than
  a side effect: an activity that *sells* energy is now scored per megajoule
  instead of per joule, so its score is a million times larger and says the
  same thing. French low-voltage electricity reads 0.021 kg of fossil CO2 per
  MJ where it used to read 2.1e-8 per J.
  Which unit of a dimension is the reference one is now stated rather than
  inferred. A unit spelled two ways carries the same factor, so several names
  compete for the role ("mj" and "megajoule"), and the winner used to be
  whichever sorted first alphabetically. It is now the shortest spelling, which
  is the symbol and not the word. Energy was not the only dimension the
  alphabet was deciding badly. Five others get a new reference name: a volume
  is recorded as `m3` rather than `cubic meter`, a count of things as `p`
  rather than `dimensionless`, a land occupation as `m2a` rather than `m2*a`,
  a freight transport as `kgm` rather than `kg*m`, and a price as `eur` rather
  than `dollar`. All five carry the same factor as the spelling they replace,
  so no amount changes with them. The price one only renames an older defect
  rather than fixing it: seven currencies sit in the table at a factor of 1.0,
  so any of them converts to any other at par, and the reference name says
  which label the amount is written under, not which currency it is. A test now
  pins the reference unit of every dimension, so moving one is a decision and
  not an accident.
  One consequence to know about: the identifier of a product flow is derived
  from the unit that product is measured in, so an activity whose reference
  product is energy, a volume, a count, a land occupation, a freight transport
  or a price now answers to a new `process_id`. A process id of such an
  activity written down before this release no longer resolves; search for the
  activity again to get the current one. Databases already on disk rebuild
  their cache on the next load.
  The same is true of a process id recorded inside a database: an uploaded
  database whose edits are kept in a journal replays them by process id, so an
  edit recorded against one of those activities no longer finds its target and
  the database refuses to load, naming the id it could not resolve. Those edits
  have to be made again against the current ids.
- The shipped `volca.toml` names the settings it never mentioned: `[hosting]`
  and its nine limits, `chem-synonyms`, `substance-edges`, `[server] name`,
  and the three method fields that carry a single score (`scoring`, `patches`,
  `global-methods`). It also stops promising more than the engine does:
  `VOLCA_PASSWORD` is read only when neither `--password` nor the file sets
  one, so it cannot rotate a password written there, and `api_access` is
  reported for whatever fronts the server rather than enforced by it.
- In pyvolca, a method is asked for by name as readily as by UUID, and the
  collection carrying it no longer has to be named: `get_impacts(pid, "Water
  use")` now scores. `collection` lost its old default of `"methods"`, a name
  nothing ever loads, which is why that call used to fail whatever you passed;
  a whole-collection call (`get_impacts_batch`, `score_activities`) runs
  against the only loaded collection. Nothing is guessed: an unknown method, a
  name two collections carry, or several collections loaded with none named
  raises before the request leaves, naming the candidates. Such a refusal
  carries no HTTP status, so read the exception itself rather than
  `status_code`.
- Asking for a method collection that is not loaded now tells you which ones
  are. The refusal used to read "Collection not loaded: methods" and nothing
  more, which looks like a broken engine when it is really the wrong name: a
  collection is named in the configuration file (`[[methods]] name`), and the
  caller had no way to learn those names from the refusal itself. They now
  follow on a second line, as the assistant tools already said them.
- Startup now says which keys of the configuration file nothing reads. A
  configuration is a list of things the engine looks for, so anything it does
  not look for was dropped without a word, however it got that way: written
  under the wrong section header (`geographies` below `[server]` becomes
  `server.geographies`), spelled with the wrong separator, or named the way an
  older release named it. Each unread key gets a line naming its path, and
  `[[databases]] active` is named as having become `load`, which is why a
  configuration written before that rename started up loading nothing at all.
  A warning rather than a refusal: a key from a later release should not stop
  an older engine.
- **The server now listens on the address `[server] host` names, and stops
  answering the network unless it is told to.** That setting had never reached
  the socket: whatever it said, the server accepted on every IPv4 interface, so
  a configuration written to keep an engine on its own machine did not, while
  the password is off by default. The documented default, `127.0.0.1`, is now
  real. A deployment that relied on the old reach without asking for it has to
  ask: `host = "0.0.0.0"` answers the network over IPv4, `"::"` over IPv6. The
  startup banner names the address it bound, so the one case that cannot be
  honoured - `--port 0` takes a free port on loopback - is visible rather than
  silent. The command line reaches such a server at this machine rather than at
  the wildcard, which is not an address anything can connect to.
- The location hierarchy the regionalized scoring path uses is built once at
  startup instead of being rebuilt from the geography table on every call.
  It was two full passes over that table for each scoring request, and each
  method of a panel paid it again, even when the characterization tables
  themselves came back from their cache. The geographies file itself was read
  once at startup before this change as well.
- Startup now refuses a configuration in which two classification presets or
  two method collections share a name, the same way it already refused two
  databases sharing one. Both are looked up by name, so the duplicate would
  have silently shadowed one of its bearers; the error names the offenders
  instead.
- Every download now includes `THIRD-PARTY-LICENSES.md`, naming the numerical
  libraries built into the program and their terms. The Windows zip also
  carries the full licence texts of the runtime libraries beside it.
- Assistant answers now carry their `web_url` deep links when the engine runs
  behind a reverse proxy that serves the web interface upstream. The proxy
  declares itself with the standard `X-Forwarded-Prefix` header; the links then
  carry that prefix and the forwarded protocol. Before, an engine running
  without a bundled frontend emitted no links at all, even when a proxy in
  front of it served those very pages.

### Fixed

- `--jsonpath` now selects what `--format csv` flattens, instead of being
  required and then ignored. The flag was mandatory for CSV and had no effect
  on it: whatever you named, the command guessed the array to flatten by
  looking for the one array field of the response, and a search response holds
  three, so the guess failed and the whole JSON document was printed with exit
  code 0 where a table had been asked for. The path the help text already
  documented is now the one that is read (`srResults`,
  `piActivity.pfaExchanges`), and a path naming nothing, or naming something
  that is not an array, is refused with what was found and which fields exist
  rather than silently falling back.

- A waste output that names its treatment now reaches that treatment when it
  lives in another loaded database. The step that links a database to the ones
  it depends on looked at waste outputs naming no treatment at all, and skipped
  every output that named one, on the assumption that a named treatment is
  always in the same file. That holds for an imported file and not for a
  database written by hand, where naming the treatment is exactly how a waste
  output is written: the waste was silently cut off and its burden counted as
  zero. The link now decides which match applies, not whether the search
  happens: an output naming a treatment is matched on that activity's identity,
  one naming none on the waste flow itself, and neither falls back on the other,
  since substituting a treatment found by name for the one the author named
  would charge an activity nobody asked for. An output the database resolves in
  place is still left to the matrix, so nothing is charged twice.
- A waste output now names the activity that treats it. An exchange records the
  link to its treatment exactly as an input records the link to its supplier,
  but the activity view read that link on the input side only, so a waste output
  answered with no target whatever it was linked to. Anything reading a waste
  output with no target as a final waste flow, which is what a waste nothing
  treats is, then described every linked one as final. The treatment is read off
  the pair the matrix routes the waste on, activity and flow together, so the
  row named is the one the score charged and never another product of the same
  treatment. Databases written by hand are where this shows most, since
  authoring always records the treatment a waste output goes to; an imported
  file that states a link on a waste output is read the same way, which the
  EcoSpold 2 reader carries through as written.
- A Brightway Excel workbook loads from a directory, not only when its own
  path is named. The engine reads five database formats but the step that
  decides what a source directory holds knew four, so an uploaded `.xlsx`,
  which arrives extracted into a directory, was refused with "No supported
  database files found", listing the four formats it did know. The list in
  that sentence is now read off the same place the detection is, so a format
  the engine reads cannot go missing from what it says it reads.
- A substance is now recognised by its CAS number however the source spelled
  it. A CAS reads `registry-group-check`, and only the registry number is ever
  zero-padded: the group is two digits and the check digit one. One of the two
  readers stripped zeros from every segment, turning formaldehyde's `50-00-0`
  into `50-0-0`, so which spelling a value carried depended on which parser had
  read it, and the two never met. Every substance whose group segment begins
  with a zero was affected. Both sides of the bridge now canonicalize, so a
  padded and an unpadded spelling of one substance meet whichever parser
  produced them. **Scores change** where a factor was previously missed: an
  impact that silently counted nothing for such a substance now counts it. A
  `cas` selector in a method patch written as `50-0-0` no longer matches
  anything and should be rewritten as `50-00-0`. A CAS made only of zeros and
  dashes is read as "no CAS stated" rather than as a substance every CAS-less
  flow shares.
- A flow name that finds something in a search now finds the same thing in a
  filter. `get_inventory` and `get_activity` matched the whole query as one
  piece of text, so the name read off a search came back empty as soon as the
  words were retyped without the punctuation: `carbon dioxide fossil` found
  `Carbon dioxide, fossil` in the search and nothing in the inventory of the
  activity emitting it, which reads like an activity that emits no CO2. Both
  filters, and the `--flow-filter` of the debug matrix export, now read a query
  the way the search does: every word, in any order, punctuation optional, and
  synonyms count wherever the flow behind the line is known.
  A filter keeps only the closest match, which a search does not have to do: it
  ranks a lookalike onto a later page, while a filter has no later page. So
  asking for `Carbon dioxide, fossil` as it is written returns exactly it, not
  it plus `Carbon dioxide, non-fossil`; dropping the punctuation returns
  everything the words reach, both of them, each under its own name. And a
  filter naming no word at all (blank, or punctuation only) now filters
  nothing, where it used to answer with an empty inventory.
  `get_inventory` also reports `matched_flows` next to `total_flows` and
  `shown_flows`, so a filter matching three hundred rows and showing fifty says
  so instead of looking like fifty matches.
  Two filters still match the whole query as one string. The characterization
  factor list shows the twenty largest factors of a method out of several
  thousand, so widening what matches without ranking it would push the flow
  asked about off the page. `aggregate`'s `filter_name` also feeds an exclusion
  list and activity names, which need their own answer.
- A password now guards the assistant protocol as well as the REST API.
  `authMiddleware` only ever protected `/api/`, so a server started with
  `password` set answered `/mcp` to anyone who asked - and `/mcp` reaches the
  same operations, including loading, uploading and deleting on a writable
  server. A password that closes one and leaves the other open reads as
  protection and is none. Static files and the login page stay public, so a
  browser can still reach the login screen.
- The Docker image's default configuration declares the chemical synonyms it
  ships. The file was copied into the image and named by nothing, so the
  flow-mapping suggester ran on an empty table, the same way `geographies` did
  before 0.9.6.
- The command line can again find the loaded database on its own, so `--db`
  is only needed when several are loaded. It was reading the database list
  under names the engine stopped using, and reported "No databases loaded on
  the server" for a server that had one. A database whose cross-database links
  did not all resolve now counts as well: it is in memory and answers queries.
  A list the command line cannot read now says so instead of reporting an
  empty one.
- `volca impacts UUID --method M` works again. It read the method list under
  the same stale names, so it answered "Method not found in loaded
  collections" for every method the server was serving.
- Searching flows now finds a flow whose name you didn't punctuate exactly.
  `water fossil` returned nothing at all while `water, fossil` returned eight
  results, because the whole query was looked up as one piece of text and the
  comma is part of the name. Every word of the query is now looked for on its
  own, in any order, so `fossil water` finds it too, and a word is still looked
  for inside longer words: `chlor` reaches `Trichloroethane`.
  Two consequences worth knowing. Results are no longer purely alphabetical:
  with no sort column asked for, the flows whose name carries the query as you
  typed it come first, then those carrying all its words, then the rest. This
  is what keeps the exact flow on the first page, since looking for words
  separately returns a good deal more than before. And a punctuated query is
  now a set of words rather than one string, so `2,4-D` also returns names
  holding a 2, a 4 and a d elsewhere. They sort below the flow actually named
  `2,4-D`.
  A search with an empty query returns nothing instead of the whole catalogue,
  which is what asking for no flow in particular already did.
- `--help` now describes every subcommand, including inside the REPL. Nine
  answered something else. `database upload`, `database delete`,
  `method upload` and `method delete` printed ``Invalid option `--help'`` and
  exited with an error, putting their usage on the error stream where anything
  capturing it got nothing: that is why four of the command pages on the
  website have been empty. `database list`, `method list` and
  `flow ... activities` quietly answered with their parent command's help page
  instead of their own. `dump-openapi` and `dump-mcp-tools` answered with the
  top-level one. In the REPL, every `--help` read as an unknown command,
  because a parser answers the flag by failing with the help text and the REPL
  kept only successes.
- The Docker image's default configuration now loads everything it ships.
  `geographies` was declared below `[server]`, where it parsed as
  `server.geographies` and was silently dropped, so a standalone container
  scored regionalized characterization factors with no geography hierarchy at
  all while its own CSV sat unused. Energy densities were not declared, so
  factors counted per MJ or per m3 could never meet a flow measured by mass
  or volume and their categories silently scored zero. And the built-in
  method's path resolved under `/app` instead of `/data`, so the image
  started with no method at all. One caveat for named volumes created by an
  older image: Docker never repopulates a non-empty volume, so copy
  `energy_density.csv` into it or recreate it.
- A database read from an EcoSpold 1 export now has one flow per substance.
  Each flow used to carry the dataset it happened to be read from, so the same
  substance became a separate flow in every dataset that mentions it: searching
  a 12 000 dataset export for `Water, fossil` returned eight identical lines,
  and one inventory of that export listed `Lead` 150 times. It held 27 935
  biosphere flows for 2 515 real substances. Totals stayed right, but nothing
  that groups by flow was readable. Two things follow on upgrade. The process
  id of an EcoSpold 1 activity changes, because its second half is the identity
  of its reference product, so anything holding one has to look it up again.
  And the cache of every database, whatever its format, is rebuilt from its
  source once, because one version number covers them all.
- A substance an EcoSpold 1 export records in two units stays two flows. One
  export writes waste heat in MJ in some datasets and in kWh in others, and
  natural gas in m3 and Nm3, 193 flows in all; an inventory row is summed
  without conversion, so merging those would have added MJ to kWh and reported
  the total under one of the two units.
- A cache the engine can no longer read is left on disk instead of deleted.
  A cache written by an older version reads the same way a corrupted one does,
  and both were deleted before rebuilding from source. A host that ships only
  the cache, with no source archive beside it, lost the database outright and
  failed to start from then on.
- A CAS number an EcoSpold 1 export declares in one dataset and omits in
  another is kept. It decides whether a flow can be matched to a
  characterization factor by CAS when its name does not match, and which of the
  two datasets was read first was an accident of file distribution.
- One malformed number in an EcoSpold 1 export no longer stops the whole load.
  A dataset or an exchange numbered with something that is not a number ended
  the read there; it is now treated as carrying no number, which the parser
  already handles.
- An EcoSpold 1 export the engine writes reads back the way it was written.
  Exchanges were numbered by their position in their dataset, and a number is
  what names a flow, so re-importing split one substance into one flow per
  position and merged two products that differed only by geography.
- An input of an EcoSpold 1 dataset is now resolved to its supplier through the
  dataset number the export itself points at. That number was read off the last
  numbered element in the dataset's metadata, which is the person who wrote it,
  not off the dataset, so the lookup found nothing and every input was matched
  on name and geography instead. A 12 000 dataset export offered 67 suppliers
  to that lookup where it should have offered 11 947. Inputs still all resolve,
  and a few now resolve to the dataset the export names rather than to another
  one carrying the same name.
- The macOS download for Apple Silicon now runs on a Mac that has no developer
  tools. It was built against the build machine's Homebrew copies of OpenBLAS
  and the Fortran runtime and looked for them at the same paths on yours, so it
  stopped at startup with `Library not loaded: .../libopenblas.0.dylib` unless
  you happened to have Homebrew and those exact formulas. Both are now built
  into the binary, as they already were on Linux. The Intel download still
  needs Homebrew: no way of building OpenBLAS into it produces a library that
  computes correctly there, and the cause sits upstream.
- The Windows download now carries the runtime libraries the program loads.
  Only `volca.exe` was in the zip, so it stopped with `libgfortran-5.dll
  introuvable` on a machine without MSYS2.
- A database read from a SimaPro export can be written back out as one. Long
  descriptions run to several paragraphs, and the export held them on a single
  line with SimaPro's own in-cell line break. Reading one turned that break
  back into a real newline, and the writer then refused the whole database
  because of it, so no such database could be exported at all. Descriptions are
  now written the way SimaPro writes them, and the paragraph breaks survive the
  round trip instead of being flattened to spaces. A line break in a name or a
  geography is still refused: there it means nothing and would tear the row
  apart on re-import.

## [0.9.5] - 2026-08-04

### Added
- You can adjust what an activity consumes and emits without re-describing it.
  `POST /api/v1/db/{db}/activity/{process-id}/exchanges`, `volca database
  edit-exchanges`, `edit_exchanges` in pyvolca and the same tool for an
  assistant all take the same short list: lines to remove, lines to restate,
  lines to add. This reaches activities that writing could not. An activity a
  database file brought in has an identity its parser minted, so no description
  addresses it – and a description could not carry back its classification,
  synonyms, parameters, pedigree or coproducts anyway. Naming only what changes
  leaves all of that exactly as it was. A line is named the way you already
  read it: an input by its provider, a waste output by its treatment, an
  emission by its flow. The reference product and any coproduct are out of
  reach, because changing those changes what the activity is. If a selector
  matches nothing, the edit is refused rather than reported as done; if it
  matches several lines, all of them change and the answer says how many. As
  with writing, a database the engine reads from its configuration is refused:
  copy it first. This is wire revision 7.

- You can ask why a flow scores with the characterization factor it does.
  `GET /api/v1/db/{db}/method/{method}/explain-cf/{flow}` and the `explain_cf`
  MCP tool replay the factor lookup for one flow and answer in sentences the
  engine writes itself: which rung of the cascade found the factor, which line
  of the method it came from, whether a synonym or a CAS number tied the two
  together, and how the amount was carried onto the factor's basis. The reply
  also lists the rungs tried before that one, including any refused because the
  flow's subcompartment forbids them. A contributions table gains the short
  version of the same answer: each flow now carries how its factor was found,
  so the whole table is annotated without asking per row. This is wire revision
  6.
- A factor found but unusable is no longer indistinguishable from no factor at
  all. When a flow's unit cannot be converted to the basis its factor is
  written in, the flow scores nothing, which used to look exactly like an
  uncharacterized flow; the reason is now recorded per flow, reported in the
  explanation, and named in the warning the engine already emitted.

- Activities can be written into a database you uploaded or copied, instead of
  only deleted from it. `POST /api/v1/db/{db}/activities` adds them,
  `PUT /api/v1/db/{db}/activity/{process-id}` rewrites one, and
  `volca database create-activities` / `replace-activity` do the same from the
  command line reading the same JSON document. You never supply a process id:
  it is derived from the activity name, location, product name and product
  unit, so writing the same description twice corrects one activity rather than
  making two. Writing is strict where importing is tolerant - a supplier that
  does not resolve, an amount that is not a finite number, a unit that cannot
  reach the supplier's are all refused, and a batch comes back with every
  complaint at once rather than one per round trip. A database the engine reads
  from its configuration is refused outright: it is background data the whole
  installation shares. This is wire revision 5.
- A server can say what it is called. `name` in `[server]` is repeated in the
  MCP handshake, both in `serverInfo` and in the first line of the
  instructions an assistant reads. Someone connecting several Volca servers
  at once, one per set of loaded databases, can now tell which one answered
  instead of guessing from the data.

### Changed
- Editing a database you uploaded or copied now survives a restart, whatever
  format it is stored in. Previously the sources and the matrix cache kept the
  pre-edit set, so a restart quietly brought every removed activity back. The
  edits are now recorded in a journal beside the database's own files and
  replayed when it is loaded again; the files themselves are never rewritten.
  That is what lets an EcoSpold 1, SimaPro CSV, ILCD or Brightway Excel
  database be edited at all: rewriting them would have worked only for
  EcoSpold 2, because the others derive each process identity from names,
  categories and the position of a dataset in its file, so saving would have
  given every activity a new identity at the next read. A copy now gets a
  directory of its own the moment it is made, holding its identity and its
  edits but no data - it reads the files of the database it was copied from,
  which can no longer be deleted while a copy still needs them. A configured
  database the engine only reads is still edited in memory alone, and the
  delete response says so with two fields, `transient` and `warnings`.

### Fixed
- A copy made from an edited database now keeps the source's edits. What was
  copied is the source as it stands, but those edits live in the source's
  journal and the copy's home had none, so the next load read the untouched
  files and quietly brought back everything the source had removed before the
  copy was made. The copy's journal now starts as a snapshot of the source's;
  edits the source makes afterwards stay the source's alone - the copy forks
  at the current point, as a branch should.
- Every path in a configuration file now means the same thing. A relative
  `path` under `[[databases]]`, `[[flow-synonyms]]`, `[[compartment-mappings]]`,
  `[[units]]`, `[[energy-densities]]` or `geographies` was read next to the
  configuration file, while the same key under `[[methods]]`, `chem_synonyms`
  or `substance_edges` was read next to wherever the engine happened to be
  started from. Two neighbouring lines of one file therefore pointed at two
  different places, and the usual way out was to write absolute paths, which
  makes the file describe one machine. All of them now follow the file, so a
  configuration and the data beside it can be moved or shared as one directory.
  Absolute paths are untouched.
- A flow search now tells same-named flows apart. Agribalyse 3.2 carries seven
  `Deltamethrin` flows that differ only by compartment; a search returned seven
  rows with the same name, medium and unit, in an order that interleaved them.
  Each result now carries its sub-compartment in a `compartment` field, next to
  `category`, which has always held the medium alone, and every sort order
  continues through the remaining displayed columns, so flows that look alike
  arrive adjacent and ordered instead of scattered.
- An uploaded database whose `meta.toml` recorded a path containing a backslash
  or a quote came back with that character doubled. The file escapes them as
  its format requires and nothing undid it on the way back, which on Windows
  meant a nested data path that resolved to nothing.
- An amount written as a signed power of ten is read instead of refused.
  SimaPro writes a scale factor that way – `1*10^-3*50` – and the engine
  understood `10^3` but not `10^-6`: the exponent was read by the
  exponentiation rule itself, which knows numbers but not signs, so the minus
  failed the whole expression and the amount fell back to whatever the cell
  began with. The exponent now goes through the same rule as any other signed
  operand. Exponentiation stays right-associative and still binds tighter than
  multiplication, so `2^3^2` is 512 and `-2^2` is −4.
- A regionalized factor now comes from the method's most specific line, not from
  whichever line the file happened to list last. When a method writes both a
  medium-level factor and one naming the flow's own subcompartment, and both
  carry a location, the two used to collide and the later row won: reordering
  the same file changed the score. The line that names the subcompartment wins,
  and between two of the same kind the larger factor does, as everywhere else.
- An emission to the sea is now characterized by an impact category that writes
  no sea-water factor of its own. A method file spells out a subcompartment only
  when its factor differs from the medium-level ("unspecified") one, so a
  category with nothing different to say about the sea writes nothing at all –
  and the engine was reading that silence as a refusal. Marine eutrophication is
  that case in EF 3.1: it writes no subcompartment line anywhere, because the
  JRC original gives it one and the same factor for fresh water, unspecified
  water and sea water (`nitrogen, total`: 1.0 in all three). Withholding its
  medium-level factor scored a nitrogen discharge to the sea as nothing, and a
  farmed salmon, which discharges most of its nitrogen straight into the sea,
  was scoring a fifth of its marine eutrophication. Categories that do
  distinguish the sea are untouched: they write the line, and the line wins.
  Which side a method lands on is now reported when it loads, so a category
  whose sea factors were lost on import can be told from one that never had any.
- A SimaPro amount cell the engine cannot read is now zero and warned about,
  instead of the number the cell happens to begin with. The reader used to stop
  at the first character that is not part of a number and keep what it had, so
  `1,5 kg` became 1.5 and `124902,34825322*1/Qp` – an expression whose parameter
  went missing – became a hundred and twenty-five thousand. An amount that is
  wrong by orders of magnitude and looks ordinary is the hardest kind to find;
  the import now names the cell it could not read and the value it used.
- A SimaPro amount written as a sum is now added up. An exporter may state a
  quantity in place, `0,45+0,247+,067`, and drop the integer part of a term.
  The reader wanted a digit before every decimal point, so one such term made
  the whole expression unreadable and the amount silently became the number it
  began with: 0.45 where the file says 0.764. In Agribalyse 3.2 this fell on
  the pesticide emission mixes – the shares of a mix stopped adding up to the
  kilogram they divide, and the freshwater ecotoxicity of the cereal crops
  built on them came out about 10% low. And when an amount really cannot be
  read, the import now says so: a warning names the process, the text it could
  not read, and the value used in its place.
- The MCP handshake announced version `0.6.0` whatever the build was; it now
  reports the running version.
- The dependency chosen for an uploaded database is now written into its
  `meta.toml`. It used to live only in memory and in the binary matrix cache,
  so a restart between choosing the dependency and finalizing the database lost
  it silently, and the database came back linked to nothing.

## [0.9.4] - 2026-08-01

### Added
- A quality report says what is malformed in a database, a question no score
  answers: an entry with two reference products, or coproducts allocated to
  90%, still computes – it just computes something wrong in silence.
  `GET /api/v1/db/{db}/quality-report` and the `get_quality_report` MCP tool
  run five structural checks: exactly one reference exchange per entry,
  coproduct percentages summing to 100 (±0.5 for source rounding), duplicate
  activities, non-finite amounts and zero reference amounts, and absent
  description, classification, location or unit. Each finding carries its
  severity, the activity it sits on and a readable detail; `limit` caps the
  list while `offenderCount` still covers all of it. A check with nothing to
  judge reports `applicable: false` rather than a passing zero. The report is
  a structural scan needing no matrices, so it answers on a staged database
  as well as a loaded one – which is when it is most worth reading.
- An instance can declare itself read-only. `read_only = true` in `[hosting]`
  makes it answer every analysis request and refuse every state change:
  loading and unloading, uploads, deletes, copies, relinks, dependency edits,
  and `POST /api/v1/shutdown` and `/api/v1/idle-timeout/{n}`, which decide how
  long the process lives. Refusals are `403` on REST and tool errors on MCP;
  nothing is silently ignored. This is what makes one instance safe to put in
  front of many unrelated callers, none of whom should be able to change the
  working set or end the server for the others.
- The `[hosting]` quotas now bound what a caller may keep. `max_uploads` caps
  how many databases of their own a caller holds, and `max_loaded_uploads` how
  many of those sit in memory at once; a copy spends the same budget as an
  upload. Both count uploaded databases only – the databases the config
  declares are what an uploaded inventory links against, so counting those
  would forbid the very thing uploading is for. Negative means unlimited, and
  where there is no `[hosting]` section at all (local runs, the CLI, the
  desktop app) neither applies. A refusal names what clears the way, unloading
  or deleting one, rather than stopping at a number.
- A method can now write an exception to one of its own wildcard rules: a
  substance starting with `!` takes its flows back out of the patterns declared
  for the same impact category. Some open families hold members that do not
  belong to the quantity the category counts, and no set of prefixes separates
  them – `Occupation, industrial area, benthos` is the sea floor and shares its
  prefix with a real factory yard. Writing the family out as a list instead
  would be the stale, per-database list that patterns exist to avoid. An
  exception that matches nothing is announced at load time, like a pattern that
  matches nothing. Exporting such a method to SimaPro, openLCA or ILCD leaves
  the exception rows out – those formats have no way to say "except this", and a
  row written as a flow would characterize exactly what it removes; Volca's own
  CSV keeps them and reads them back.
- The quality report now says when a geography was never declared. Nearly every
  process of some SimaPro databases leaves the `Geography` field at
  `Unspecified` – 97% of Agribalyse 3.2 – and the only geography left is the
  code inside the dataset name (`… {FR}`, `…//[RER]`, `…/CN U`). Volca reads
  it, which is what makes those databases usable, but the result is a reading of
  a name and not a declaration, and downstream the two are the same text. An
  EcoSpold dataset with no geography at all is filled in with `GLO`, likewise
  silently. The new `undeclaredGeography` check counts both, one finding per
  entry, so a maintainer can see how much of a database's geography is source
  data before treating it as such.
- A warning now reports factor lines that match a flow but cannot be
  converted into its unit – a per-kilogram factor against a flow measured in
  cubic metres, for instance. Refusing such a factor is correct (the
  dimensions do not agree), but the refusal used to be invisible: the flow
  simply scored zero, indistinguishable from a flow the method does not
  cover. Each affected method now says at load time how many flows are
  affected and names samples – for its global factors and its regionalized
  ones alike – so a silent undercount of this kind can no longer hide.
- The database quality report now flags exchange amounts too small to have
  been measured. Below 1e-27 – whatever the unit – a value is smaller than
  anything an instrument can produce (a hydrogen atom weighs 1.7e-27 kg), so
  it is a residue of computation wearing the costume of data. An ordinary
  exchange this small is a warning; a reference exchange this small is a
  danger, because normalization divides every other amount in the process
  by it.

- A characterization-coverage report tells database maintainers which flow
  names a method scores only through a name bridge. When a database names a
  substance differently from the method that characterizes it – `Bromomethane`
  versus `Methane, bromo-, Halon 1001`, say – Volca still scores the flow by
  matching on a synonym or CAS number. A tool that matches factors by their
  exact name, as many downstream consumers do, has no such bridge and scores
  that flow as zero without warning. The report lists each bridged flow grouped
  under the name the method itself uses, so the fix is a rename. It is available
  as the `get_characterization_coverage` MCP tool and at
  `GET /api/v1/db/{db}/characterization-coverage`, with one entry per loaded
  method collection so two method versions can be compared side by side.
- Method collections can be exported as an ILCD LCIA-method package (`ilcd`):
  a zip of one method dataset per impact category plus the flow datasets they
  reference (`lciamethods/` + `flows/`), which loads straight back. It carries
  the most metadata of any of the method export formats – methodology,
  description, per-factor direction, location and CAS all round-trip natively,
  the way a real EF package does. What ILCD's method profile cannot hold – a
  per-factor flow unit (it stores one reference unit per method), damage
  categories, normalization/weighting sets and formula scoring sets – is
  reported in export warnings, never dropped silently. Available through
  `POST /api/v1/method-collections/{name}/export` with `{"format": "ilcd"}`,
  `volca method export NAME --format ilcd`, and pyvolca's
  `export_method_collection(name, fmt="ilcd")`.
- The quality report flags individual allocation percentages outside the
  0-100% range, alongside the existing check that a block's percentages sum to
  100. A single factor can be out of range – a negative share, or more than the
  whole – while the block total still lands on 100.
- The quality report validates flow CAS numbers by their check digit: a CAS
  registry number confirms itself, so a corrupt one – which silently breaks
  the name-to-CAS bridge that matches flows across databases – is flagged. The
  zero-padded and canonical spellings both pass.
- The quality report flags oxygen-demand and organic-carbon measures recorded
  in a physically impossible order: within one entry BOD5 must not exceed COD,
  nor dissolved organic carbon exceed total. A reversed pair is a measurement
  or transcription error. Checked only where both members of a pair are
  present.
- The quality report checks that land transformation balances within each
  activity: the areas transformed *to* a use must match the areas transformed
  *from* another, since a parcel changed into one state was changed out of
  another. A gap beyond one percent – a dropped or mistyped line – is flagged,
  compared per unit so only comparable areas are summed.
- A computed-checks report joins the structural quality report:
  `GET /db/{db}/computed-quality-report` and the `get_computed_quality_report`
  MCP tool score every entry of a loaded database against a method collection
  and report per-category score outliers (median/MAD on a log scale within
  (category, reference-unit) groups – a mg-read-as-kg slip lands three orders
  of magnitude out), entries whose every score is zero, and negative category
  scores (info: avoided-production credits and waste treatment produce them
  legitimately). Separate from the structural report on purpose – that one
  stays identical on staged and loaded databases; this one needs the matrices
  and a loaded method collection.
- The quality report flags distinct activity names that merge under
  SimaPro's 80-character name truncation – each colliding name gets its own
  finding, so an export bound for SimaPro can be repaired before the names
  collapse into one process there.
- The quality report counts the exchanges that carry no pedigree scores, per
  entry – only in databases that carry pedigree scores at all, so formats
  that cannot publish them are not drowned in noise.
- The quality report lists the entries whose reference product nothing in
  the database consumes. Informational by nature: expected for a final
  product, a dangling intermediate in a background database.
- Method collections can be exported as openLCA JSON-LD (`openlca`): a zip
  of one `ImpactCategory` document per impact category, in the olca-schema
  archive layout, that loads straight back. Flow UUIDs, per-factor
  directions (`INPUT`/`OUTPUT`) and location codes are native to this
  format, so regionalized collections round-trip without the name-suffix
  projection the CSV formats use. What it cannot carry (methodology
  labels, damage categories, normalization/weighting and scoring sets) is
  reported in export warnings. The openLCA reader now also picks up the
  document-level `category` field as the impact category's group label,
  and method files load in a deterministic order on every machine.
- Method collections can be exported as columnar CSV – one column per
  impact category, one row per substance: the file you open in a
  spreadsheet. `POST /api/v1/method-collections/{name}/export` with
  `{"format": "csv"}`, `volca method export NAME --format csv`, or
  pyvolca's `export_method_collection(name, fmt="csv")`. Anything the
  format cannot carry (flow directions the compartment does not imply,
  damage categories, normalization/weighting sets, formula scoring sets)
  is reported in export warnings, never dropped silently.
- The columnar CSV method format itself grew the columns real methods
  need, read back by the parser and emitted by the writer: optional `cas`
  and `unit` key columns (real methods mix kg, m3 and MJ flows inside one
  category), and a `top/sub/qualifier` compartment path so subcompartment
  distinctions survive – in EF 3.1, nine factors out of ten are
  subcompartment-specific. Legacy files parse exactly as before, and
  quoted fields now work in these files too.
- Method collections can now be exported as SimaPro method CSV, the inverse
  of the SimaPro method import: `POST /method-collections/{name}/export`,
  `volca method export NAME --format simapro --out FILE`, and
  `export_method_collection` in the Python client. The file carries the
  collection's impact categories, damage categories and
  normalization/weighting sets, so a method imported in one format (for
  example an ILCD Environmental Footprint package) can be handed to a
  SimaPro user. Regionalized factors are written as name-suffixed substances
  (`Water, FR`) and land occupation/transformation factors under the `Raw`
  compartment – the conventions SimaPro method files use themselves; whatever
  the format cannot carry – a factor without a compartment, a factor whose
  direction the compartment column cannot express, formula scoring sets – is
  listed in the export warnings instead of being dropped silently.
- A collection-coverage endpoint:
  `GET /db/{db}/method-collection/{collection}/coverage` reports how many of
  a database's emission and resource flows at least one method of a
  collection characterizes, as a distinct count. No sum over the per-method
  figures can recover it, because a collection's methods overlap on the same
  flows. Exposed in pyvolca as `Client.get_collection_coverage`.

### Changed
- A server started with `--idle-timeout` now follows real work, not traffic.
  A connected MCP assistant polls its server all day (`ping`, `tools/list`),
  and those calls used to hold the server open with nobody behind them; now
  only an actual tool call counts. A matrix solve also counts as use in its
  own right, so an analysis that outlasts the request that asked for it no
  longer has the server exit underneath it.
- An EcoSpold 1 dataset published as `process_<uuid>.xml` (or `<uuid>.xml`)
  now keeps that identifier as its activity UUID instead of getting one
  minted from its name and location. Two releases of such a database can be
  compared dataset by dataset: a renamed dataset no longer reads as one
  deletion plus one creation. The process ids of these databases change once
  when the new engine first loads them, and their caches rebuild
  automatically. Files named any other way, and files holding several
  datasets, keep the minted UUID.
- The engine now advertises wire revision 4 on `/api/v1/version`. The three
  quality-report routes added since 0.9.3 arrived without a revision bump, so
  a client had no way to know whether an engine offered them: an engine too
  old to have the route answers 404, and so does an engine asked about a
  database it has not loaded. Clients gate on revision 4 and can tell the two
  apart. `pyvolca` understands the new revision.
- Log lines now say which database they belong to. When several databases
  load at once their lines used to interleave in one anonymous stream, so a
  page following one load would show another's progress. Each line of
  `GET /api/v1/logs` and of the `/api/v1/logs/stream` SSE feed is now a
  `{db, text}` object – `db` names the database whose operation emitted the
  line, or is null for lines that belong to no particular one. The terminal
  output is unchanged.

### Fixed
- Parametric coal flows no longer score zero energy. A flow carrying its
  calorific value in its name – `Coal, 26.4 MJ per kg`, `Coal, brown, 8 MJ per
  kg` – recovers an energy factor through its family, but coal splits into
  hard and brown and the fallback rightly refuses to pick between the two, so
  every parametric coal variant contributed nothing to fossil resource use
  without saying so. Four registry rows now attach each variant to its own
  family. The conversion still uses the calorific value written in the name,
  so the rows change which factor is found, never the energy accounted for.
- A classification preset that does not resolve is now refused instead of
  quietly filtering nothing. Asking a server for its raw agricultural products
  by a preset name it does not carry – a typo, or a config that never declared
  it – used to answer with every activity in the database, which reads like a
  result. The refusal names the presets the instance does carry. The MCP
  `aggregate` and `get_supply_chain` tools had a second form of the same
  problem: both advertise a `preset` parameter and neither ever read it, so
  even a valid preset was dropped there.
- "Land occupied", in the shipped Plain indicators method, no longer counts the
  sea. Its rule takes every `Occupation, …` flow, and that family holds the open
  ocean and the sea floor alongside fields and roads. Anything fed from the sea
  was reported as standing on it: one aggregated fish-meal process declares 679
  m²·year of `Occupation, sea and ocean`, and a farmed trout came out at 388
  m²·year of land – it now reads 0.87. A land crop is barely touched, since all
  it loses is the water a cargo ship crossed on its behalf: across Agribalyse's
  455 farm-gate products the median change is −0.004%, an apricot orchard goes
  from 6.96202 to 6.96198, and nothing anywhere rises. Sea, seabed and benthic
  occupation are now excepted; inland water bodies stay counted, a reservoir
  being a real surface somebody flooded.
- A region-tagged flow now gets the density that goes with the factor it
  borrows. When a method has no line for `Water, SERC`, Volca lends it the line
  written for `Water` – but that line can be denominated per kilogram while the
  flow is measured in cubic metres, and the density that bridges the two was
  only ever looked up under the flow's full name, region tag included. The tag
  was stripped to find the factor and not to find the density, so the flow ended
  up holding a factor of a dimension it could not reach, and scored nothing.
  Both lookups now strip it the same way.
- A density is now read in both directions. It relates two dimensions – mass to
  energy for a calorific value, mass to volume for a density proper – and a flow
  can meet a factor from either side of it, but only one side was handled: a
  flow in kilograms against a per-cubic-metre factor converted, while the same
  substance in cubic metres against a per-kilogram factor scored zero. A
  non-positive density is now refused outright rather than divided by, and the
  refusal is reported like any other.
- A SimaPro activity is now placed by the location its producer wrote down,
  rather than by one guessed from a name. SimaPro cuts its "Process name"
  field at 80 characters, which on a long name takes the `{FR}` tag off the
  end and leaves only a slash the name has for its own reasons – so
  "Bresaola … Already packed - PP/PE | No preparation" was filed under Peru,
  PE being the plastic. Reading a slash off the end of a name is how the
  WFLDB convention states a location and still works, but it is a reading of
  the name and now loses to a tag, wherever the tag sits. On Agribalyse 3.2
  this moves 73 activities, mostly to France, and retires the four
  "locations" that named no place: `PE` where it meant polyethylene,
  `F-Organic`, `F-Org(Farrrowin` and `Mid-western`. Names stop being cut
  short too, which separates 39 pairs of activities that until now shared one
  identity. Databases whose names really do end in a location – WFLDB, which
  relies on it 1876 times – are unaffected.
- Locations the databases actually use now have a place in the geography
  hierarchy. `data/geographies.csv` listed 91 codes; the databases use several
  hundred, so a Kenyan, Ukrainian or Brazilian-state activity had no wider
  location at all and its characterisation factors fell straight through to the
  global average with nothing said. The table now covers ecoinvent's whole
  vocabulary – every country in its UN subregion and continent, every province
  and grid inside the country it belongs to, and the regional aggregates the
  databases name. Containment comes from Natural Earth's public-domain country
  polygons rather than from hand-written guesses; codes whose membership is a
  judgement call, such as the aluminium industry's IAI areas, carry their
  region and nothing finer. The global codes close every fallback list, so a
  nearer regional factor always wins over the global average.
- A location whose name contains a comma is no longer cut in half. The
  geographies file was split on commas without regard for quoting, so
  `Europe, Western` – the location of 863 Agribalyse activities – parsed as a
  code called `Europe` followed by a stray field, and matched nothing. The file
  now goes through a real CSV reader and is decoded as UTF-8 whatever the
  system locale; a file it cannot read – bad quoting, bad encoding, duplicated
  codes – is reported instead of being quietly replaced by the built-in
  fallback table.

- A method's own per-unit factor lines no longer cancel each other. SimaPro
  names can bake the unit into the flow name – "Gas, natural/m3" and
  "Gas, natural/kg" are the same substance declared in two units, with two
  densities – and name normalization collapses both onto one key, where a
  single winner was crowned. The flow declared in the losing unit then read a
  dimensionally incompatible factor whose unit conversion silently zeroed its
  score: on a real SimaPro database, natural gas contributed nothing to
  fossil resource use, undercounting every gas-heated product by a factor of
  four. Unit-suffixed flows now match the factor line written for their exact
  name first, so each variant scores in its own unit; a lone variant still
  borrows its base resource's factor as before.
- The CAS bridge no longer guesses when one CAS number covers factor lines
  with different values. Water is the canonical case: every water flow shares
  one CAS, but a water-use method values each region differently and
  deliberately leaves rain, ocean and turbined water out – bridging them all
  to one arbitrary line (the world-average factor) made water scores explode
  on databases whose flows carry CAS numbers. Such a CAS class is now left to
  name matching alone; a CAS that identifies a single factor value still
  bridges. The refusal covers the per-location CAS bridge too, so an excluded
  flow cannot pick up a regional factor instead, and a flow that names its
  own region keeps that region's value rather than the consuming activity's.
  Region-located factor lines and subcompartment variants keep working as
  before – their variance is dispatched by location or arbitrated to the
  medium-level default, not guessed.
- Flows from a SimaPro CSV database now carry their CAS numbers. The parser
  used to leave every flow's CAS empty, so a characterization factor that
  could only reach its flow by CAS never matched on a SimaPro-sourced
  database. The CAS now comes from the file's own substance registry – the
  trailing blocks that list every substance with its CAS – filling about 89%
  of biosphere flows on a real export, so methods can match these flows by
  CAS instead of relying on name and synonym matching alone. A database
  cached before this change rebuilds its cache once on the next load, so
  already-imported databases pick the CAS up too instead of serving the
  old CAS-less flows forever.
- openLCA JSON-LD method files now load with the right factor directions,
  compartments, and reference unit – including files openLCA itself
  exported. Such files carry no per-factor direction, so every factor used
  to default to output – a resource factor (water withdrawal, land
  occupation) then matched against the wrong synonym view and could
  silently miss its flow. The direction now comes from the flow's category
  path (`resource/…`, `Raw materials`, `Land use` → input; `Emission to …`
  → output), or from the impact category's own direction when the path
  says nothing either way; a factor that states its direction explicitly
  is untouched. The parser also reads the olca-schema spellings a genuine
  export uses – the category path as a plain string on the flow reference
  (its `Elementary flows` root is dropped) and `refUnit` – where it
  previously only understood its own exporter's shape and silently lost
  the compartment and reference unit.
- Numbers in columnar CSV method files and normalization/weighting CSV
  files now parse exactly. The previous number parser drifted in the last
  decimal (`1.2227e-3` came back as `1.2227000000000002e-3`) – every such
  characterization or normalization factor was off by one ulp. A malformed
  value (`1,23` once imported as `1.0`, truncated at the comma) or a
  non-finite one (`NaN`) is now rejected instead of imported as a wrong
  number.
- Characterization factors loaded from an ILCD method package now parse
  exactly. The XML reader used that same drifting number parser, so a factor
  written as `0.0000010897906999999999` loaded one ulp off the value the file
  states; it now reads the correctly-rounded number.
- SimaPro CSV rows with quoted fields now parse correctly in files with
  Windows (CRLF) line endings. The carriage return left at the end of each
  line made the CSV reader give up and fall back to a naive split, which tore
  a quoted field apart at the separator it contains – a substance or category
  name like `"Ecotoxicity; freshwater"` landed in the wrong columns.
- The free-text comment on a SimaPro Products row (Agribalyse uses it for
  modelling notes such as edible fraction and raw-to-cooked ratios) now
  reaches the reference product and coproduct exchanges, so it shows up in
  activity details and exports like input and emission comments already did.
  Its data-quality pedigree prefix is decoded the same way too, and the
  SimaPro writer emits both back on the Products row instead of leaving the
  comment column empty.
- Multi-line SimaPro comments now display as real lines. SimaPro exports a
  multi-line comment on one physical line with an invisible control character
  (DEL, `\x7f`) between the lines; the parser now decodes it as a line break
  on every exchange comment, and the SimaPro writer encodes line breaks back
  the same way on export.
- The per-method `uniqueDbFlowsMatched` figure on the mapping-status endpoint
  now counts every database flow the method actually characterizes – probed
  with the same lookup scoring uses – instead of only the flows a factor
  resolved to directly. The old count missed every flow reached through a
  fallback (a factor covering a substance across many compartments counted as
  one flow), under-reporting a method's real reach several-fold on typical
  databases.

## [0.9.3] - 2026-07-15

### Changed
- The wire-format revision advertised on `/api/v1/version` is now `3`. Nothing
  breaks: every wire change in this release is additive, and existing clients
  keep working (pyvolca 0.8.x prints at most an upgrade hint). The revision
  exists so a client can tell whether the engine understands the new delete
  `ids` selection – an older engine would silently ignore the unknown key and
  treat the request as an empty filter, i.e. "everything", which is exactly
  the kind of guess a destructive operation must never make.

### Fixed
- `exact=true` on the activity search now applies to the `product=` filter
  too: it becomes a case-insensitive equality check on the reference product
  name, as it already was for names and geographies. Previously the flag was
  silently ignored for products, so an exact search could return near-miss
  substring matches.
- The `name=` filter on the supply-chain and consumers endpoints (REST and
  MCP) now filters. A name matching nothing previously disabled the filter
  and returned every entry – with a matching `filteredActivities` count – so
  a caller could not tell "no match" from "no filter". It now returns an
  empty result.
- A scoring integrity error (a regionalized score whose tables are internally
  inconsistent – mismatched lengths, absent weights) now fails the request
  with a 500 instead of silently scoring the category 0. A consumer could not
  tell that 0 from a real score. Coverage gaps are unaffected: an unmapped
  flow still contributes nothing and is reported as before. In sensitivity
  responses the error lands on the affected perturbation entry, which already
  carries per-entry errors.

### Added
- A supplier-gap report: `GET /db/{db}/gap-report` and the `get_gap_report`
  MCP tool list everything a database still demands but nothing supplies,
  after internal resolution and cross-database linking. Each missing product
  (name, location, unit) carries the blocking reason, how many consumer edges
  demand it, the distinct consumers, the total demanded amount, and the top
  consuming processes. It is the natural read right after a relink: it answers
  "what is missing to switch this database's background dependency?" without
  rebuilding the list by hand from the linking statistics. An optional `limit`
  keeps only the biggest gaps; the header counts always cover the full report.
- Delete-activities accepts an `ids` list to delete exactly the named
  processes, on the API (`"ids": [...]`) and the CLI (repeatable `--id`).
  Previously the only selection mode was a filter, so deleting a known list
  of processes required a deliberately unsatisfiable filter plus the `extra`
  list. `ids` cannot be combined with filter fields – an ambiguous request
  is refused, not guessed at.
- EcoSpold 2 `mathematicalRelation` formulas are now read. Dataset
  `<parameter>` variables are kept on the activity (value and raw formula),
  and each exchange formula is checked against the dataset's parameters and
  exchange variables as a consistency control. The amount stored in the file
  always stays authoritative: a formula that evaluates to a different value
  is reported as a divergence warning at load time, and the formulas that
  cannot be evaluated (unsupported functions, cross-dataset references) are
  summarized in one warning per dataset instead of being silently ignored.
- `volca server` starts without `--config`: it runs on the built-in defaults
  with no databases, ready to receive uploads or API-driven loads. Launchers
  no longer have to write an empty TOML file just to satisfy the flag. An
  explicit `--config` path that does not exist still fails loudly.
- Each factor listed by `GET /method/{id}/factors` now carries its
  compartment, location, and unit. A method routinely holds several factors
  for one substance name – emitted to air vs. water, or one per region – and
  without these fields such rows looked like duplicates.
- The `aggregate` primitive gains a `consumption` scope that answers "how much
  of X is consumed across the whole upstream chain" – total electricity or
  heat feeding a product, grass eaten by cattle. Each row is one scaled
  consumer→supplier link, so filtering by the consuming activity
  (`filter_consumer`, `filter_consumer_not`) avoids the double counting that
  summing cumulative production would give (for example counting the same
  electricity once per voltage level). Grouping by `consumer_name` shows who
  consumes what. Available on the REST endpoint, the MCP tool, and pyvolca.
- The relink mapping CSV's `source_location` and `target_location` columns
  now steer the linking instead of being informational. A row with a source
  location applies only to demands at that exact location (an exact row wins
  over a name-only row for the same name). A row with a target location
  designates the supplier literally: the link goes to that name at that
  location, bypassing the geography policy – so "a French process consuming
  Swiss cement: replace it with the French cement?" is answered row by row in
  the mapping. When nothing supplies the designated target, the relink
  reports a new `alias_target_missing` blocker (visible in the linking stats
  and the gap report) rather than silently falling back.

### Changed
- A mapping row now preempts the direct name cascade instead of being a
  last-resort retry. A curated row is a stronger statement of intent than a
  coincidental direct name match; names the mapping does not mention resolve
  exactly as before.
- The matrix-cache format changed with the new blocker (manual schema bump
  8 → 9): the first start after upgrading rebuilds each database cache once.

## [0.9.2] - 2026-07-14

### Added
- `server --port 0 --desktop` now asks the OS to bind an available loopback
  port and prints the actual `VOLCA_PORT=N` only after the listening socket is
  reserved. Launchers can therefore avoid reserve-then-release port races.
  With port 0 the server is only reachable from the local machine.

## [0.9.1] - 2026-07-11

### Added
- A characterization method declared in the TOML configuration can carry
  `[[methods.patches]]` blocks: declarative adjustments that rescale or
  replace the matched characterization factors every time the collection
  loads. A patch selects factors by impact category, flow name or prefix,
  CAS number, or subcompartment, and is re-applied to the freshly parsed
  source file on each load – so reloading never compounds it. A patch that
  matches no factor is reported at load time instead of being silently
  ignored.
- Bulk impact scoring – the `POST /db/{db}/impacts/{collection}` endpoint and
  the `score_activities` MCP tool – can now exclude long-term emissions, as
  scoring a single activity already could.

### Changed
- The wire-format revision advertised on `/api/v1/version` is now `2`, because
  the export download changed shape (below). pyvolca ≥ 0.7.2 requires an engine
  ≥ v0.9.1 and refuses older ones with a clear message; an older pyvolca gets a
  warning telling it to upgrade.
- Database exports download as raw bytes instead of base64-encoded JSON,
  matching how uploads already work – a third less data on the wire and far
  less memory on both ends for big files. Any export approximation warnings
  now travel in the `X-Volca-Export-Warnings` response header.

### Fixed
- Emissions to immediate groundwater are characterized again in ecotoxicity and
  human toxicity, inheriting the method's unspecified-water factor exactly like
  releases to a river or a lake. They previously scored zero – on a witness
  concrete process a single iron-ion flow was worth about 10% of the freshwater
  ecotoxicity score. Long-term groundwater keeps its explicit zero.
- Two flow-name synonym bridges (`Flupyrsulfuron-methyl sodium ↔
  Flupyrsulfuron-methyl`, `Pyrethrins ↔ Pyrethrum`) so EF 3.1 (adapted 1.03)
  characterizes flows it only lists under a sibling name, instead of silently
  scoring them zero in freshwater ecotoxicity.
- A database holding activities with several products can now be exported to
  ILCD. Each product becomes its own ILCD process, instead of the whole export
  being refused. This unblocks exporting databases read from SimaPro CSV, where
  two unrelated processes can share a name and so look like one multi-product
  activity.
- Exporting a large database to a zipped format (ILCD, EcoSpold 2) no longer
  stalls. The time spent packing the archive grew with the square of the number
  of files, so a full Agribalyse ILCD export – some fifty thousand files –
  exhausted memory and never returned.

## [0.9.0] - 2026-07-06

A characterization-accuracy release. EF 3.1 scores on Agribalyse and ecoinvent
now track the published references far more closely, the plugin framework that
carried no external users is gone, and a database can be loaded or unloaded from
every surface rather than only at start-up.

### Added
- A database can be loaded and unloaded from every surface – the REST API, the
  MCP server, the CLI, and the web UI – not only at server start-up.
- Scoring-set breakdowns can show a human-readable name for computed indicators
  (for example "Ecotoxicity, freshwater" instead of the raw key `etf`), via an
  optional `[methods.scoring.labels]` table in the scoring configuration. A
  label naming an unknown scoring variable is rejected when the configuration
  loads instead of being silently ignored.
- Scoring can optionally exclude long-term emissions – those a method releases
  beyond its time horizon – so results line up with inventories that account for
  them separately.
- A characterization method can be loaded from a bare `.csv` file, not only a
  zip archive; an unsupported file type now fails with a clear message instead
  of being silently misread.

### Changed
- Much closer EF 3.1 agreement with the published Agribalyse 3.2 and ecoinvent
  references, the sum of many corrections to how inventory flows are matched to
  characterization factors: CAS-guided matching with ambiguous bridges dropped,
  a curated and linted registry of name bridges for refrigerants and pesticides,
  a region-fallback chain for water flows, sub-compartment gating, a generalized
  density bridge, an ore-grade resource fallback, and a preference for the
  verbatim flow name when unit-suffixed homonyms collide. Many products that
  previously scored short – pesticide-heavy processes especially – are now
  characterized.
- Auto-extracted flow synonyms are an opt-in candidate set rather than always
  applied, so the shipped mapping rests on the curated bridges.

### Fixed
- Long-term emissions are characterized with the method's long-term factor
  rather than its default, and ionising radiation against its kBq reference unit.
- Water no longer collapses across regions: SimaPro factors are treated as
  name-regionalized rather than keyed on the consumer location.
- An unspecified chromium emission is treated as trivalent, and elemental metal
  emissions bridge to their ionic toxicity factor – correcting large human
  toxicity over-counts.
- EcoSpold 1 flow identity now includes the sub-category, and a SimaPro
  name-less multi-product block stays a single activity instead of splitting.

### Removed
- The plugin framework – its eight-handle registry, the `/analyze` REST
  endpoint, and the `plugin list` CLI command – is gone. It carried a single
  built-in implementation and no external users; flow-to-factor mapping is now a
  plain internal cascade.

### Performance
- Method tables are built once, off the request path, with a parallelized
  cascade and synonym-group memoization – a large speedup on the first scoring
  after a database loads.

## [0.8.1] - 2026-06-24

### Fixed
- Aggregate single scores (e.g. a PEF score) now compute correctly on JRC ILCD
  method collections such as EF 3.1. They previously failed with `Unknown
  variable` whenever a collection held several methods sharing one coarse
  damage category – for EF 3.1 the four climate-change methods, the freshwater
  ecotoxicity methods, and the resource-depletion methods each collapsed
  together, so their per-method scoring variables could not resolve.
  SimaPro-adapted methods were never affected.

## [0.8.0] - 2026-06-24

### Added
- A loaded database can be exported to any of the five supported formats –
  SimaPro CSV, EcoSpold 1, EcoSpold 2, ILCD, and Brightway Excel – from both the
  API and the CLI, so a database can be moved between tools or re-saved after edits.
- A loaded database can be edited in place: copy it under a new name, delete a
  filtered selection of activities, or relink it against a dependency through a
  name-to-name alias map.
- Activity records now carry separate `activity_name` and `product_name` fields,
  instead of the old `name`/`product` that blurred an activity and its reference
  product.
- A partial EcoSpold2 import (a handful of `.spold` files cut from a full
  database) now becomes analyzable by loading its matching ecoinvent background
  as a dependency: each input is linked to the exact background activity it
  names, by `activityLinkId` identity. Previously only nil-link inputs were
  resolved, so partial imports stayed unresolved however the background was
  loaded.
- When the loaded background is a *different* release than the import was cut
  from, the exact identity won't be present, so linking falls back to the usual
  attribute matching (name, location, unit). Those approximate links are flagged
  on the database setup view (and in the load log) so you can verify the
  dependency is the release you intended rather than trust a cross-version match
  as exact.
- `/api/v1/version` now reports a `wireVersion` integer. Clients read it at
  connect time to confirm they speak this engine's JSON format, so a version
  mismatch fails with a clear message instead of a confusing decode error.

### Changed
- Far broader EF 3.1 impact coverage: flows are matched by CAS number across
  naming schemes, a substance registry bridges nomenclatures, sub-compartments
  fall back sensibly, energy-carrier flows are characterized from their energy
  content, land use is regionalized with per-country factors, and a large synonym
  set links ecoinvent and Agribalyse flows to the method. Many products that
  previously scored short are now characterized.
- Large database uploads stream as raw bytes instead of base64-encoded JSON,
  cutting memory use and time on big files.
- A supplier substitution applies across every consumer of the substituted
  product, not only the process you queried.

### Fixed
- ecoinvent waste-treatment activities import and score correctly: the reference
  flow stays in the technosphere (these activities are no longer dropped) and
  cross-database waste keeps the correct sign.
- EcoSpold packages whose datasets live in a sub-directory now load.
- Requesting a well-formed but non-existent process returns a clear "activity not
  found" instead of a confusing error.
- A missing reference CSV is reported as an error instead of crashing the load.

## [0.7.0] - 2026-05-29

A month of engine work: a third flow kind for waste, regionalized impact
assessment, more input formats, and a hardening pass that turns silent
miscounts into explicit errors.

### Added
- Brightway Excel (`.xlsx`) inventories can now be loaded directly.
- Regionalized LCIA scoring via openLCA JSON-LD `ImpactCategory`, including
  uploading openLCA JSON-LD methods through the method pipeline.
- `WasteFlow` / `WasteExchange` as a third top-level flow kind, with an
  exact-match cross-database waste linker and explicit reporting of orphan
  (unlinked) waste.
- Per-database `geography_policy` controlling how activities are matched across
  databases during cross-DB linking.
- Sensitivity analysis: a rank-1 perturbation primitive and a sweep endpoint.
- SimaPro pedigree (uncertainty) matrix parsed and exposed through the API.
- Configurable per-instance upload size limit (hosting policy), enforced both in
  the upload handler and at the HTTP layer.
- macOS Intel (x86_64) engine build target and published release assets.
- One-liner installers for Linux, macOS, and Windows.
- MCP: batched LCIA and scoring sets, columnar `score_activities`, and
  source-native `activity_type` surfaced through search/score/get_activity.
- `/api/v1/licenses` endpoint plus `NOTICE` / `THIRD_PARTY_LICENSES`.

### Changed
- The cross-database dependency pin is now authoritative and persisted to cache,
  and databases auto-relink on every load.
- `Flow` split into `TechnosphereFlow` and `BiosphereFlow` (with `WasteFlow` as
  the third kind) so flow handling is total over the type system.
- Service errors are reported as 4xx, not 5xx: `InvalidUUID` → 400,
  `FlowNotFound` → 404, and cross-DB invariant breakages surface as client
  errors instead of 500s.
- Large LCIA speedups: batched multi-method scoring (~22× on PEF), precomputed
  per-activity weights for regionalized methods, and coalesced matrix solves.
- Docker images standardized on musl with a fully-static build and ARM64
  support.
- pyvolca: typed returns, string enums, and lazily paginated search/consumer
  results.

### Fixed
- Characterization no longer silently returns zero on a compartment,
  subcompartment, or unit mismatch – the gap is surfaced instead of undercounted.
- Regionalized LCIA returns a partial score on tainted columns rather than
  failing the whole computation.
- SimaPro: sign preserved on substitution (Materials/fuels) exchanges, reference
  amounts normalized to the canonical base unit, and split-location products
  exposed to the cross-DB linker.

## [0.6.0] - 2026-05-01

Packaging and distribution milestone (not previously recorded here).

### Added
- GitHub Actions build matrix producing release assets for Linux, macOS, and
  Windows, driven by a tag-based release pipeline with a relocatable data bundle.
- `pyvolca` published to PyPI, with per-exchange comments surfaced through the
  API and Python bindings.

### Changed
- SimaPro location extraction and reference-amount normalization improvements.

## [0.5.0] - 2026-02-02

### Added
- Desktop application (Tauri) for Windows and Linux with branded installer
- Console output panel with live log streaming in the web UI
- Loading screen shown while the backend starts in the desktop app
- MUMPS direct solver support on all platforms for faster matrix solving

### Changed
- Database upload now uses pure Haskell zip-archive (no external tools needed)
- Unified cross-platform build system (single bash script for Linux, macOS, Windows)
- Build dependency versions centralized in versions.env

### Fixed
- Console output panel showing empty in desktop app (optimized binary mismatch)
- Upload cancel now navigates back to databases list
- CSS and fonts bundled locally for offline use in desktop app

## [0.4.0] - 2026-01-18

### Added
- Database upload: load and unload your own EcoSpold databases (BYOL)
- Location aliases in configuration for targeted location overrides
- Production amount displayed in search results and activity header
- Product column in activity search results
- Database format column on databases page

### Changed
- Inventory page split into separate Resources and Emissions tables
- Redesigned left menu with white Explore/Lab sections
- Unified column order and shared ActivityRow component across activity tables

### Fixed
- EcoSpold1 exchanges without location now resolved via name lookup
- Zero-amount missing supplier exchange warnings suppressed
- Dynamic CPU detection for parallel loading (no more hardcoded worker count)
- Frontend minified with SWC for smaller bundles

## [0.3] - 2025-12-24

### Added
- Multi-database support with `--config volca.toml` configuration file
- EcoSpold1 parser for older LCA databases (Ecoinvent 2.x, BAFU)
- SimaPro CSV parser for Agribalyse
- LCIA impact assessment with method loading, flow mapping, and score computation
- Activity aliases configuration for resolving EcoSpold1 supplier links
- HTTP Basic Auth for API and web interface (`--password` or `VOLCA_PASSWORD`)
- Database management API endpoints (`/databases`, `/databases/{name}/activate`)
- LCIA methods API endpoint (`/methods`)
- Databases page in web UI with table layout
- LCIA tab in activity details view

### Changed
- Cache system now uses automatic schema-based invalidation (no manual version bumping)
- Cache filename simplified to `volca.cache.{dbName}.bin.zst`
- Per-database PETSc solver cache for instant database switching
- Web UI redesign: split details tabs into individual pages, sticky headers, improved left menu
- Database name included in URLs for bookmarkable multi-database views

### Fixed
- Double-click navigation and search focus issues
- Navigation history properly returns to search results
- Search removed 2-character minimum requirement

## [0.2] - 2025-12-04

### Added
- Details view with tabs for upstream activities, emissions, natural resources, and products
- Graph view with force-directed layout
- Activity search with multi-word filtering and pagination
- Products tab showing all outputs from multi-product activities
- URL routing for bookmarkable views

### Changed
- Renamed project from acv-engine to volca

## [0.1] - 2025-11-09

### Added
- Core LCA engine with EcoSpold2 XML parsing
- Matrix computation with PETSc/SLEPc
- REST API, CLI, and web interface with Tree and Inventory views
- Database caching for fast startup
