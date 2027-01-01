# AGENTS.md

Guidance for AI agents working in the Volca engine repository.

## What this is

Volca is an in-memory Life Cycle Assessment (LCA) engine in Haskell (GHC 9.12.4,
package `volca`, Apache-2.0). It loads EcoSpold 1/2, SimaPro CSV, ILCD, and Excel
databases, builds supply-chain dependency trees, computes life-cycle inventories (LCI)
via sparse-matrix algebra, and applies characterization methods for impact assessment.
Multiple databases load simultaneously with cross-database flow linking and what-if
substitutions. It exposes a Servant REST API and an MCP server, plus a CLI/REPL.

`README.md` is the short overview of what the engine offers; the reference documentation is on the site (www.volca.run/docs). `docs/` holds what changes with the code: the configuration reference, building and testing, the architecture, and the flow-matching rule.

## Glossary

- **LCI** – life-cycle inventory: the raw physical flows (emissions, resources) for a product.
- **LCIA** – impact assessment: LCI flows × characterization factors → impact scores.
- **CF** – characterization factor: one flow's contribution to one impact category.
- **Activity** – a real-world transformation (`activityUUID`); may be **multi-output**. Owns `activity_name` and `all_products`. A *grouping* – never scored directly.
- **Product** – a reference output (a technosphere flow). Owns `product_name`.
- **Process** – a **single-output** unit = one `(activity, product)` pair, addressed by `process_id = activityUUID_productUUID`. Carries `activity_name` + `product_name`; **it has no name of its own** – a display label is generated on demand (`activity_name` + `product_name`), never stored or emitted as `process_name`. **This is the unit you search, get, and score.**
- **Whole process** – a process of several products as its author wrote it: all its products, and the amounts for all of them together. Read and corrected by the bare `activityUUID`, never scored. The code calls it a *block*, as it does the ones read from files.
- **Product's process** – the process of one product of a whole process: its lines multiplied by the share of that product. Computed by every rebuild, never written: a change goes to the whole process.
- **Key** – what a whole process is shared by between its products: price, wet mass, dry mass, or shares typed by its author. The word stays in the code: a message says "shared by price".
- **Exchange / Flow** – one input-output line / the substance or product exchanged.

**Field names: `process_id`, `activity_name`, `product_name`. There is no `process_name`** – it would be a derived value, so the consumer generates the label. The word "activity" is overloaded in the field: ecoinvent/Brightway call a single-output dataset an "activity" (with a reference product); SimaPro/ILCD/ISO call it a "(unit) process". Volca keeps both crisp – **activity = the grouping, process = the (activity, product) unit.** The API *verbs* are activity-named by ecoinvent convention but all operate on **processes**: **`search_activities` / `get_activity` / `score_activities` / `get_contributing_activities` return one process per `(activity, product)`.** `search_activities` filters by `activity_name` and/or `product_name` and always returns processes – to find the lowest-impact way to make a product, `search_activities(product=X)` → processes → `score_activities` → compare. (SimaPro conflates the two: its process name is often empty and the activity name leaks into the product string; Volca keeps the two fields separate and surfaces the gap honestly rather than fabricating a name.)

### Words shown to readers

Every tool and parameter description, message and command-line help uses one word per notion, the one in bold. Tool names, parameter names, enum values and JSON fields keep their names; prose that explains one uses the bold word (`scope=consumption`: one row per supplier → consumer edge).

- **Process**: what is searched, computed, scored. Never "activity" in that sense; **activity** only for the multi-output grouping before allocation (allocation and coproduct settings, upload) and for the field `activity_name`. Never "dataset" for it.
- **Whole process**: a process of several products, as written. Not block, and no allocation key: it is "shared by price".
- **Variants**: the processes one recipe makes, one per row of its table. Not "family", which stays for the methods of a table of factors or a group of substances.
- **Product**: the flow a process makes.
- **Consumer**: the process that uses a product. Not buyer, consuming activities, downstream consumers, used by.
- **Supplier**: the process that provides a product. Not provider, producer, produced by, target or source meaning a supplier. A new one is "new supplier", never "target".
- **Amount**: how much of a product. Not quantity or scaling factor in prose. Field names such as `scalingFactor` stay.
- **Upstream**: the chain before a process. Not supply chain, productions, contributing activities (write "upstream processes", "contributing processes"). The tool `get_supply_chain` and the French search keywords stay.
- **Emissions** and **resources**: exchanges with nature. Not flows to or from nature, natural resources, biosphere or elementary flows in prose. The value `biosphere` stays. The compartment of a flow is "compartment", never "category".
- **Consumed products** and **produced products**: a process's exchanges with other processes; **exchanges** for all its lines. Not technosphere in prose; the value `technosphere` stays.
- **Impact category**: one row of results, also a row of a scoring set. Not indicator, "category", or "method" meaning one category. The label an impact category carries for grouping (field `impact_category`) is its "group label". **Single score** is the total of a scoring set.
- **Score**: the number of a result. Not "amount".
- **Method collection**: a set of impact categories. Not "method" or "collection" alone for the set.
- **Swap**: trying another supplier without saving it in the data. Not replace, substitution, what-if. **Replace** only for a permanent edit of the data; **substitution** only for crediting coproducts.

## Commands

```bash
./gen-version.sh        # Generate src/Version.hs and src/Builtin/Literals.hs (git metadata, built-in reference data and methods) – REQUIRED before a native build
./build.sh              # Build the engine, at -O1: this binary is going to be run
./build.sh --test       # Build + run the test suite, at -O0: it only has to pass
./build.sh --coverage   # Build + tests + HTML coverage report
cabal test lca-tests --test-options="--match /Inventory/" # Re-run one spec group in a tree ./build.sh --test already built
VOLCA_EXE=$(cabal list-bin exe:volca) cabal test lca-tests --test-options="--match /Server/" # ... and Server and Routes want the binary named
```

**Build and test through `./build.sh --test`, not through `cabal` directly.** It
settles four things a bare `cabal test` leaves to you: it runs `./gen-version.sh`;
it compiles volca's own modules at `-O0`, since a test binary only has to pass and
cabal's own default is `-O1` (a module that reads arrays unchecked carries
`{-# OPTIONS_GHC -O2 #-}`, without which the suite cannot see a read out of bounds); it builds `exe:volca`; and it exports `VOLCA_EXE` so
`ServerSpec` and `RoutesSpec` do not spawn a `cabal list-bin` from inside `cabal
test`. Skip it on a tree the script has not built and those two report `volca
executable not found`; on Windows they do worse, the spawned cabal blocking on the
build lock the parent already holds until the job is killed. `VOLCA_OPT_LEVEL`
overrides the level. The two levels do not share a build tree, so alternating costs
one cold build each way and stays incremental on both sides after that; a bare
`cabal` in between inherits whichever level the last run of the script wrote.

`src/Version.hs` is generated and gitignored. Tests use hspec + hspec-discover;
spec modules are `*Spec.hs` under `test/` and auto-discovered. New behavior needs a
`*Spec.hs`; integration fixtures (sample databases, golden values) live in `test-data/`.

## Module spine

| Area | Modules | Role |
|------|---------|------|
| Domain | `Types` | Central domain types (Activity, Exchange, Flow, …) |
| Solve | `Matrix`, `SharedSolver`, `Matrix.Sparse` | Sparse technosphere/biosphere matrices; the LCI solve, by a sparse LU factorisation written here |
| Formats | `EcoSpold.*`, `SimaPro.*`, `ILCD.*`, `BrightwayExcel.*`, `Method.Parser*` | One namespace per database format, each with a `Parser` (wired into `Database.Loader`) and a `Writer` (wired into `Database.Export`); method readers are `Method.Parser*` |
| Methods | `Method.Mapping`, `Method.FlowResolver`, `Method.ChemSynonyms` | CF mapping (UUID→name→synonym→CAS cascade), flow resolution |
| Database | `Database.*` (`Loader`, `CrossLinking`, `MatrixBuild`, `Manager`) | Load, cross-link, build matrices, manage lifecycle |
| Analysis | `Service`, `Service.Aggregate`, `Tree` | Analysis ops, grouping, supply-chain traversal |
| Search | `Search.BM25`, `Search.Fuzzy`, `Search.Normalize` | Activity/flow search |
| API | `API.Resources`, `API.Routes`, `API.MCP` | `API.Resources` holds the resource registry (one `Resource` per operation); REST routes, MCP tools and OpenAPI derive from it |
| CLI | `CLI.*`, `app/Main.hs` | Arg parsing, commands, HTTP client, REPL; entrypoint (server/client/repl modes) |

A Python client lives in `pyvolca/` (own `pyproject.toml`).

## Where to start

- **A new MCP tool or REST endpoint** → `API.Resources` holds the resource registry that drives REST, MCP and OpenAPI; add one `Resource` there, not in N places.
- **A new database format** → a new namespace with its `Parser` / `Writer` pair (e.g. `Foo.Parser`, `Foo.Writer`), wired into `Database.Loader` and `Database.Export`.
- **Wrong or empty LCI numbers** → `Database.MatrixBuild` plus `Matrix` / `SharedSolver`; check supplier resolution in `Database.CrossLinking`.
- **Characterization mismatches** → `Method.Mapping` (the UUID→name→synonym→CAS cascade) and `Method.FlowResolver`.
- **Search relevance** → `Search.BM25` / `Search.Fuzzy` / `Search.Normalize`.

## Engineering rules

### Code safety
- **Make impossible states impossible** – use the type system.
- **Name domain values with their own type, not a bare primitive.** When a `Text`/`String`/`Int`/`Double` carries domain meaning that crosses more than one signature – database names, flow and activity UUIDs, units, amounts – wrap it in a `newtype` (with a smart constructor where validation applies). This is why `RootDb`/`ThisDb` are newtypes over `Text` and not raw `Text`, so two database names can't be silently swapped. Two guard-rails: don't wrap values that never leave a single expression (boilerplate ≠ safety), and when a comment is *enumerating* the valid strings, reach for a **sum type**, not a newtype.
- **No wildcard patterns on sum types** – exhaustive matches only. They hide incomplete matches from the compiler.
- **No runtime crashes**: never use `error`, `throw`, `undefined`, or partial functions (`head`, `fromJust`). Functions that can fail must return `Either Text a` or `Maybe a`, never crash.
  In `src` and `app` this is checked rather than asked for: `hlint --hint=.hlint-partials.yaml --only="Avoid restricted function" src app` refuses the element accessors, `read`, the unseeded folds, `error`, `fromJust`, `undefined` and `unsafePerformIO`, on Text, ByteString and Vector as well as on lists, and that file carries one baseline per site that stays with what makes that site safe. It does not reach the indexing operators (`V.!`, `M.!`) or the strict `decodeUtf8`, which crash the same way and are named in that file as a job of their own. Fix the site or write the baseline - there is no third option. The test suite is deliberately outside it, for the reason `volca.cabal` gives beside its `-Wno-x-partial`: a fixture that does not match should crash the test at the line that destructured it.
- **No silent errors or silent misbehaviour**: never return zero, empty, or a fallback value when a lookup fails, a unit conversion can't be done, or data is missing. Surface it: `Either Text a` propagated to a 4xx/5xx, a `reportProgress Warning` log line, or a `toolError` in MCP. A score that silently undercounts is worse than a clear failure – the consumer can't tell something is wrong.
- **One reading: take it and say so. Several: stop.** Between guessing and refusing what is plain there is a rule, and it is the condition for being both transparent and right. When the evidence leaves exactly one possible reading, take it and report the choice where the user reads it. When it leaves more than one, refuse and name the candidates it could not choose between. A unit written `KWH` can only mean `kWh`, so the load continues and says the spelling was wrong; a unit written `mj` against a table holding both `mJ` and `MJ` is a coin toss, so the load stops and the answer comes from the data or the config, never from a heuristic that ranks the candidates. Neither half stands alone: a choice taken without a word is the silent misbehaviour above, and refusing something unambiguous moves work to the user for nothing.
- **A factor is read where the data says, never where it seems close.** How a flow meets a characterization factor is written down, not decided in code: a flow reads a factor at its own subcompartment, at the line its substance writes for the whole medium, or where an `if_absent` or `within` row of `data/compartments.csv` sends it; a natural resource then reads the line its own name, or a synonym of it, has at `unspecified`, because a resource's subcompartment says where a flow list files it, not a different damage. Nowhere else (`docs/flow-matching.md`). A flow that a category's own ILCD package defines reads only the lines naming it by its identifier. A new correspondence between two vocabularies is a row in that file, which method and database authors can read and change; any other rule in `Method.Mapping` that lends one subcompartment's factor to another is the hidden behaviour this forbids.
- **An index asserts that its key determines its value.** `fromList` silences duplicate keys, so a key that is only part of a wider identity (an activity UUID taken from the (activity, product) pair, a normalised name taken from a name) quietly keeps one row and drops the rest. Either the key really is the primary key, or the honest type is `Map k (NonEmpty v)` and every reader has to say what it does with several.
  In the format parsers and the tables the engine ships, `hlint` enforces this: `Data.Map.fromList` is an error there, and `.hlint.yaml` carries one baseline per site where the key really does determine its value, with what makes that true. Fix the site or add the baseline with its reason - there is no third option. The baseline names a function rather than a line, so moving the site out of that function fires the error again; nothing removes a baseline whose site has gone, which is a job for whoever reads the list next.
- **A comment that says "arbitrary", "the first match" or "one of them" is describing a bug, not a behaviour.** Put the multiplicity in the type, or open an issue.
- Builds are `-Wall`-clean – introduce no new warnings (incomplete patterns, unused binds). This is what backs the exhaustive-match rule above.

### Code style
Every point below is checkable on the function in front of you, whether you are
writing it or reading someone else's.

**The signature**
- Avoid long function signatures. More than four positional parameters: gather them in a product type. Two neighbours of the same type: a caller can swap them and the compiler will not notice, so newtype one of them.
- A tuple of three or more, or any tuple that crosses a signature, becomes a record with named fields. `(Text, Maybe Text, Maybe Text, Double)` says nothing at the call site.
- A `Bool` argument reads as `f True` where it is called, which says nothing. Two constructors named after what they mean.
- `IO a` for something that can fail becomes `IO (Either Text a)`, propagated. Never a fallback value standing in for a failure, per Code safety.
- Each type should have a sensible domain or technical meaning.

**The body**
- **Pure domain, effectful edges.** Concretely: ask which lines of an IO function would still make sense with no `IO` in sight, then hoist exactly those into a named, signed function. It is the biggest single win on most functions, and it usually leaves the effectful remainder flat enough to read in one pass.
- One `let` in a `do` block is fine. Three or more means the function is doing several things: a `let` is a computation with a name and no type, so move it to a `where` with a signature, or out to the top level.
- Don't overload functions or write diagonal code (deeply nested, staircase-shaped logic). Past four levels of indentation: guards rather than nested `if`, `maybe`/`either`/`fromMaybe` rather than a `case` on `Maybe`/`Either`, `when`/`unless` rather than `if ... then ... else pure ()`, an early exit through `Either` rather than an `else do` that swallows the rest.
- A `case` inside a `case`: match the pair, or name the intermediate type the two cases are really about.
- Every `where` helper carries its type signature. It is one line, and it is the documentation.
- Prefer short point-free style over explicit case pattern matching, when it shortens the read and not when it encrypts it. `fromMaybe []` on a value that is genuinely optional yes, a four-stage composition through `flip` no, and never a `fromMaybe` that stands in for a failure.
- Comments carry *why*. A comment restating what the line does is noise.
- **A name a caller types is short, expressive, and explains itself where it is used.** Judge it by the line that calls it, not the line that defines it. Name the axis that actually separates a family of siblings: `BioExchange.from_id` and `BioExchange.from_name` say which of the two ways the flow is designated, where `existing` and `named` each answered a different question. Leave the verb out when nothing is being done - a constructor builds a value, it does not add one. This holds for every name someone outside this repo types: pyvolca's classes, methods and constructors, and the operations, fields and parameters in `API.Resources` that REST and MCP derive from.
- Use advanced Haskell patterns when they improve expressivity and reduce line count.

### Design philosophy
- Think like "Out Of The Tar Pit": most complexity is accidental. Minimize mutable state, keep logic declarative, separate state / control / computation.
- Simplicity: perfection = nothing left to remove. Avoid over-engineering and cognitive load.
- **A shape on the wire, once published, stays until the next minor (major from `v1.0.0` on).** Between two of those a change is additive: a new field, route or tool, a new wire revision (`wireVersion` counts what the engine learnt to say, so pyvolca can gate a capability on it, never what it stopped saying). A rename ships the new shape, keeps the old one, and says in the CHANGELOG which release drops it, no sooner than that next minor. `docs/release.md` says how it is numbered.
- **`data/` has its own number, `data/VERSION`**, moved in the PR that changes a file under `data/`, and named in that PR's CHANGELOG entry ("data version 3") the way a wire revision is. It names the release asset, the directory the installers extract into and the `dataVersion` an engine reports, so a number left behind makes two different bundles pass for one; `scripts/check-data-version.sh` refuses it in CI. The engine's own number never moves for data.
- **A published Python name is not free in the same way.** Renaming or removing one in `pyvolca` costs its users an afternoon of edits with nothing to point at: their script does not fail on a version check, it fails on the line that used the name. So ship the new name and keep the old one as an alias that warns and says what replaced it (`volca._compat.warn_renamed`), and drop it no sooner than the release `volca._compat.RENAMED_REMOVED_IN` names, never in the one that introduces the replacement.
- Use language servers for fast diagnostics: HLS for Haskell, pyright for the `pyvolca/` Python client.
- Fix a diagnostic the moment you see it, even a pre-existing one you only surfaced in passing – don't defer it to "later" or leave it because it predates your change. A separate small commit keeps it out of your feature's scope.

### Open-source boundary
- This engine stands alone – keep deployment/SaaS concerns and any customer- or product-specific names out of code, comments, and PRs.
- Name things after the standard or format, not the vendor or tool that produces them.
- **The same holds for prose as for code.** An issue, a pull request or a commit message names the *shape* of data that broke (an EcoSpold 2 activity with two reference products, a CSV row carrying an avoided product), never the database it was found in nor the organisation publishing it. The engine reads formats, not brands, and a bug named after one database is already wrong the day the same shape turns up in another. Same rule for branch names and test fixtures.

### Formatting
- Haskell is formatted with `fourmolu` – version pinned in `versions.env` (`FOURMOLU_VERSION`), style in `fourmolu.yaml`. You don't run it by hand:
  - CI fails any PR with unformatted Haskell.
  - A repo pre-commit hook auto-formats staged `.hs` – enable once per clone: `git config core.hooksPath .githooks`.
  - Claude Code also auto-formats `.hs` on edit (`.claude/settings.json`).

### Documentation
- **Re-read this file + README before each PR.** Update them when: (a) you hit a statement contradicting the code, (b) a new convention appears, (c) a command changes; a config key that is added, removed or changed is described in `docs/configuration.md`. The README stays a short overview: a reference table (routes, tools, config keys, commands) belongs to the site's documentation, never to the README. NON-trigger: adding a module, tool, or endpoint that follows the stated conventions – the rules cover it, no list to grow.
- **A change to how a flow meets a factor says so where a reader looks.** A PR that adds, removes or reorders a step of the matching cascade, or changes when one fires, describes the step in `docs/flow-matching.md`, in the same PR, adding it there if the file does not name it yet. A row added to `data/flows.csv` says in its `note` why the two names are one substance: a row nobody can justify from its note is one nobody can catch being wrong.
- Never write hand-maintained counts, versions, or enumerations the code already knows – state the naming rule and point at the source of truth (`versions.env`, `API.Resources`, `volca dump-mcp-tools`, `volca dump-config-schema`).

### Commits & PRs
- Add files by name, never `git add -A`.
- **Keep commit messages tight**: explain *why* the change was made and any non-obvious technical choices; don't restate the diff. Subject line + a few short paragraphs max.
- **Atomic commits – one subject per commit.** If the message needs "and also", split it.
- One PR = one subject.
- **A PR a user would notice writes its changelog entry in a new file, `changelog.d/<branch>.<section>.md`**, never in `CHANGELOG.md`: two PRs editing one file conflict each time the other merges first, two files never do. `changelog.d/README.md` names the sections; only the release writes `CHANGELOG.md` (`scripts/changelog.sh release`), and CI refuses a misnamed file.
- **A pull request description has four parts and stops there**: the problem, the solution as the diff leaves it, any remarks worth a reader's attention, and how to test or use the result. Not the route you took to get there, not a commit by commit account, not the measurements you made and discarded on the way. Title them however you like; leave none out and add nothing else. A skill that opens its own pull requests prescribes its own body, and that prescription wins.
