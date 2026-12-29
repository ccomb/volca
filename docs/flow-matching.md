# How a flow meets a factor's subcompartment

This is the rule the engine follows, kept next to the code that applies it. A
pull request that changes the matching cascade describes its step here. The
user guide on the site explains the same rule with examples:
<https://www.volca.run/docs/guides/flow-mapping/>.

A method writes a factor per substance, medium and subcompartment; a database
files each flow under its own. The compartment mapping (`data/compartments.csv`,
replaced with `[[compartment-mappings]]`) holds three kinds of row, named in its
`kind` column:

- `same` (the default): one place written another way. SimaPro's `Air / low.
  pop.` is EcoSpold 2's `air / non-urban air or from high stacks`. The row
  rewrites a flow and a factor line alike, and never joins two places one
  vocabulary keeps apart.
- `if_absent`: two different places. `water,groundwater,,water,surface water,,if_absent`
  says that a flow emitted to groundwater reads the factor written for surface
  water, but only under a method whose collection never writes groundwater.
  The EF 3.1 package has no groundwater, so the row holds there; a method with
  groundwater factors of its own keeps them. A comparison of two
  method collections reads the row's two places as one only when each
  collection writes one of them and never the other.
- `within`: the first place is part of the second.
  `water,lake,,water,surface water,,within` says that a lake is surface
  water. Scoring reads the row exactly as an `if_absent` row, so no score
  depends on which of the two a row is.

`if_absent` and `within` answer two different questions. `if_absent` answers
« which factor does a flow read when the method writes none for its place? »:
the flow keeps its place, only the factor is borrowed, and the borrowing can be
a bare approximation (`groundwater` reads `surface water`'s factor, yet a
groundwater emission does not end up in a river). `within` answers « is this
place part of that one? »: a fact about the places, not a choice of factor.

The difference matters when a database is exported under the flow names of
another tool, because renaming rewrites the flow itself. A lake emission
written « surface water » loses precision and says nothing false; a groundwater
emission written « surface water » tells the tool that reads it the emission
went to a river. A rename follows `same` rows, and `within` rows when the
target list has no flow at all at the source's place; never an `if_absent`
row. Every `within` row is an `if_absent` row as well, never the reverse.

SimaPro's substance list places a substance in a compartment only: SimaPro
writes any substance at any subcompartment of its compartment. A flow renamed
after that list is matched in its medium alone, and keeps its own place,
written in SimaPro's words: `data/simapro_subcompartments.csv` gives SimaPro's
word for each place as the compartment table makes it canonical (`urban air
close to ground` is `high. pop.`). A place with no word there is never
guessed: the flow keeps its source name, and the renaming report says « no
SimaPro subcompartment ».

An export can name several targets, asked in order: a method's flows first,
then the list of flows of the software that reads the export, say. A flow
takes the first target that gives it exactly one candidate it can be written
in. A target with no candidate passes it on to the next, as does one whose
candidate is in a unit the line does not convert into, one SimaPro has no word
for the flow's place in, one whose identifier a flow that keeps its name
holds, or an earlier target gave another flow, or one that cannot carry the
place the flow's name ends in (below). Two candidates in one target it
cannot tell apart (below) stop the search: the flow keeps its name,
since a later target cannot settle which of the two the earlier one meant. The
renaming report says which target renamed each flow (`target_list`, such as
« flow list SimaPro »), and which targets it passed over and why
(`passed_over`). A unit two targets name alike is written once.

A method collection read from an ILCD package also offers the package's other
emissions and resources, those no impact category characterises, which the
package's tools read as well (`target_list` « method collection EF-JRC, its
other emissions and resources »). They are asked last, after every target the
export names, so a flow renamed before keeps its target: `Cooling water` still
goes to `Water` by its CAS number, though the package also defines `water
vapour`, which no impact category characterises, with that number. Only a
flow every target named passes on reaches them: `Americium-241` or `Argon` in
the JRC EF 3.1 package.

Within one target, two candidates at the source's place are told apart by the
source's name first (the one bearing it, if only one does), then by the
spelling of the place. A target that holds the factors of a method (a method
collection, or an openLCA package holding impact categories) then tells the
rest apart by them. It looks only at those bearing the source's name, else at
those a pair of the synonym table reached; never at candidates a CAS number
alone reached, since one CAS number can join a family (fossil and biogenic
carbon dioxide) whose factors tell the members apart, not which one the source
is. Among them, it takes the one the method characterises, if only one is: the
other copies of the substance the method misses. When several are and they
carry the same factors (same method, same place, same unit, same value), it
takes the source's own identifier if it is one of them, else the one spelt
exactly as the source, else the smallest identifier: that choice changes no
score the method gives. A factor written as zero for everywhere counts as none;
one written as zero for a place counts, since it replaces the factor for
everywhere there. The renaming report says how the flow was chosen
(`characterised` or `same factors` in `rules`) and names the other candidates
in `candidates`. Factors that differ, or none at all, leave the flow its name.

A name can end in a place, `Ammonia, FR`, which scoring reads as the place
of each of the flow's lines that states none, or the globe (below). A target
named after another place is never the source (`Ammonia, DE`), nor is a target
named after a place the source's name lacks. When nothing but a CAS number
reaches a target under the whole name, the name is looked for without its
place: `Ammonia, FR` finds `ammonia`; a SimaPro substance list is searched
under the whole name only. A flow renamed into a target whose name
lacks the place writes the place on those lines, so that they are read where
they were: `ammonia`, at `FR`. The target cannot take the flow, and passes it
on to the next target if any, else the flow keeps its name, when that place
cannot be written so; the renaming report says why, with the name's place in
`name_place`: the format leaves it off a line (EcoSpold 1 and 2,
SimaPro, or ILCD under an EF profile for a place the profile does not take),
the place is `GLO`, which a line cannot state apart from its process's, or a
line of the flow states another place (« a line states another place », with
the places), which the target would be read at where the source was read at
its name's.
A renamed flow's `name_place` is the place its lines took.

A SimaPro export writes every elementary flow's place through the same table,
whatever renamed the flow or none: a flow a method collection renamed, or one
an EcoSpold database places in `high population density`, is written in
`high. pop.`. The medium is never changed, only its word, and the renaming
report states the place the file writes. A word already SimaPro's stays. A
place with no SimaPro word keeps the database's, and the export says so.

A flow reads a factor at these places, in this order, and nowhere else:

1. its own subcompartment;
2. the line its substance writes for the whole medium, with no
   subcompartment. That is what `(unspecified)` means in the SimaPro CSV format,
   whose reader keys it there. In an ILCD package, a JSON-LD package or this
   engine's CSV format, `unspecified` names one subcompartment like any other;
3. the place an `if_absent` row sends it to;
4. for a natural resource only, the line its own name, or a synonym of it,
   has at `unspecified`.

All of them are in the flow's own medium, whether the line states a place in
the world or not. `Water` withdrawn and `Water` released share a name: a line
written for the natural resources as a whole, at 13 in France, charges the
withdrawal and never the release, to a river or to the sea. Only a line that
names the flow by its identifier is read whatever the medium its database files
it in.

The fourth place exists because a resource's subcompartment says where a flow
list files it, not a different damage. Ecological Scarcity 2021 as published
for openLCA writes `Water, unspecified natural origin` and
`Occupation, tropical rain forest` at `unspecified` only, and counts them for a
database that files them `in water` and on `land`. An emission's subcompartment
does change what it does, so an emission never reads it. Only a line that
names the flow itself, by its name or a synonym `data/flows.csv` writes,
reaches the fourth place. A line that lends it another name's factor (one
sharing its CAS number, a proxy edge, the base substance of a region-suffixed
name) reaches the first three, the places an author wrote: never a guessed
place on top of a borrowed name. The same rule decides which database flow a
method line is attached to.

A resource that states no subcompartment reads no factor an impact category
writes only at one: `Coal, hard` with no subcompartment reads nothing from an
impact category that writes it only `in ground`. The engine does not guess the
subcompartment. The quality report names such a resource when the same
database files it at one (`resourcesWithoutSubcompartment`), and the database
corrects it (`POST /db/{db}/flows`, `edit_flows`, `setSubcompartment`): every
exchange of the flow goes to the flow of the same name, medium and unit the
database files there, which then reads its factors.

A flow shares a CAS number with a line only when its source states a valid one.
A text that is not a CAS number (a `0`, a wrong check digit) stays with the
flow, for the quality report to show, and matches nothing, until the database
corrects it (`POST /db/{db}/flows`, `edit_flows`): the number it is given then
matches like one the source stated. When several loaded databases declare the
same flow, a score reads it, CAS number included, as the database it is asked
of describes it, then as its dependencies do.

The table of substances the configuration may name (`substance-edges`) gives a
flow that states no CAS number the one its name is bound to. It leaves a wrong
text in place: that one is corrected by hand. Its `proxyfor` rows lend a factor
to another flow. Its `subsumes` and `distinctfrom` rows, and a `sameas` row
that does not tie a name to a CAS number, are read but change no result:
startup counts them in a warning.

The line's side follows the same rule. A factor meets a flow, and a proxy edge
of the substance table, by its CAS number read as a number: a padded
`007446-09-5` is `7446-09-5`. A factor whose CAS field holds a text that is not
a number keeps it, for the collection to show and export, but meets no flow by
it, and a pattern row stating one selects no flow at all.

A region-suffixed name the method's collection writes itself, in any category,
is never lent another name's factor. Ecological Scarcity 2021 writes
`Water, river, RER` in "Water resources, net balance" and only `Water, river`
in "Water resources, evaporated": the regional flow counts in the first and
not in the second, so neither the base substance's line nor a line sharing its
CAS number reaches it there. `explain-cf` marks the step `declined` and says
why. A name an exclusion line writes counts as written, and so does one a
synonym of the written name gives. A line located at a region rather than
named with it does not.

A CAS number can name several substances the table keeps apart. EF 3.1 writes
fossil methane, biogenic methane and methane from land transformation, each
with its factor, under `74-82-8`. A line found by that number is lent to the
flows of its own substance, and to a flow whose name the table does not know:
`Peat gas` reads the land transformation line, `Methane, fossil` beside it does
not. A name that ends in a place is read without it. `explain-cf` marks the
step `declined` and says why.

A method's line goes to one flow, the best match, and a flow an author wrote
in a database never takes it from another. Written by hand beside an imported
`Ethane, 1,1,1,2-tetrafluoro-, HFC-134a`, an emission named `HFC-134a` takes
the line `HFC-134a` by its name, and the imported flow still takes it by its
CAS number. A line that states the identifier of the flow written by hand, or
a wildcard line that covers it, was written for it and goes to no other.

A flow that a method category's own ILCD package defines, in its `flows/`
directory, reads only the lines that name it by its identifier. Where the
category writes none, it counts nothing there, whatever its name, synonyms or
CAS number would reach: the author placed it in the method's flow list and
chose not to charge it. The EF 3.1 package of the JRC defines `butene`, whose
synonyms say `1-butene`, and charges only `1-butene` for photochemical ozone;
a process emitting `butene` scores what the JRC publishes for it, nothing.
`explain-cf` marks the step `declined` and says why.

A line written for such a flow on purpose still reaches it: a `ProxyFor` row
of the substance table from another substance, or a wildcard line naming its
family. A category read from elsewhere (a factor table, a CSV, an openLCA
package, one added to a copy of the collection) keeps every other way in, and
so does a flow the package does not define: an ecoinvent or SimaPro database
scored with the same package is not touched.

The rule holds while the package's identifiers are kept. An ILCD export of the
collection writes only the flows its categories charge, so it does not carry
the list of the others back. A database renamed into the collection's flows
takes those identifiers, and reads by them alone.

A method can also locate its lines rather than name them: the EF 3.1 package
of the JRC writes `ammonia` at 3.02 mol H+ eq/kg without a place and at 0.857
in France. An `Ammonia` emitted by a French activity takes 0.857 from the
activity's place. A line that states its own place takes that place's factor
instead, wherever its activity is: the JRC's own processes at `EU+EFTA+UK`
list their ammonia country by country, and their published scores read each
line at its country. A line stating no place, or `GLO`, keeps its activity's.
Such a line is a row of its own in the inventory, which names its place. A
flow that names its place, `Ammonia, FR`, is read in that place whichever
activity emits it, in every medium: a line of it stating no place, or `GLO`,
is a line in France, the same row as an `ammonia` line stating `FR`, and it
takes the same factor whichever way the method's lines reached the flow (by
its name, its CAS number or a synonym). A line of it that states another place keeps
that place where the method's lines reached the flow by its CAS number;
reached by name, every line of the flow reads the place of its name. The end
of a name is a place when it is a short code, two to six letters or hyphens
after a capital, that the geographies table holds, or whose part before its
hyphen the table holds (`ES-CN`): `Nickel, Ni` names none, and neither does
`Water, US-SERC`, which the table does not hold, nor `Water, ENTSO-E`, too
long. A place the method does not locate falls back to the wider places the
geographies table gives it, nearest first (`CN-SC` reads `CN`, `SERC` the
United States), or, when the table does not hold that place, to the part of
its code before a hyphen. This holds for an activity's place and a line's as
well as a name's. Otherwise the steps above answer, where a name the
collection writes itself is still declined. For water and
resources only, the line without a place answers last, so that both sides of
a water balance are counted. The name without its place is enough to reach the
method's lines, directly or by a synonym `data/flows.csv` writes: the database
need not hold a flow of that bare name. A flow left without a factor although
the method writes its substance under such a synonym, where the flow reads, is
named in the log when the tables are built and among the probable misses of a
score (`probableMisses`), unless the collection or its package means to leave
it out. The same holds in a collection listed in
`global-methods`: the name keeps its place even when the activity's place
no longer counts.

A flow that states no subcompartment is an `unspecified` emission. The engine
borrows no factor across subcompartments beyond these places: a method that
means a sea or long-term emission to count for nothing writes that line.
This is how a score reads factors; comparing two method collections pairs
their lines by a reading of its own.
The same places decide which database flow a method line is matched to: the
flow that reads it first, and none when no flow reads it. The factors listed
for a flow (`get_characterization`) and the coverage report keep only the
pairs in which the flow reads the line, so neither names a factor the score
never applies. A line whose name
ends in `*` and that is written at `unspecified` selects the flows filed at
`unspecified`, not those of every subcompartment. It also selects only the
flows its prefix names: the other names the registry gives them are not
added, so `Energy, *` takes `Energy, from uranium` but not `Uranium`. A line
naming the flow outranks the wildcard line that takes it.
`explain-cf` names the step that answered (`exact_name`, `compartment_default`,
`if_absent`, `resource_unspecified`, …). It is asked about a flow, not a place:
for a flow the method writes factors for by place, it says that the score
depends on where the flow occurs.

A method can write two values for one flow at one place. An ILCD package
tells two such flows apart by their identifiers; written out as SimaPro CSV,
they share a name and a compartment and nothing else. Scoring reads one value
per place: the line that matched the flow more closely, and between two that
matched alike, the larger value. Synonyms lead to the same choice when two
names of a method reach one database flow. The log names each such place,
with every value written there and the one read.

A line is written per a unit of its flow, and an amount in a unit that does not
convert to it counts nothing. A line read from ILCD bears the unit of its
category's result instead, `kBq U235 eq`. When the unit table does not know that
unit, the line is read in the one its package measures the flow in, `kBq`, or as
it is written when the package states none.

A method can also write one line per unit of a substance, its unit at the
end of the name: "Gas, natural/kg" at 43.1 MJ/kg and "Gas, natural/m3" at
34.5 MJ/m3. A flow named with that unit reads its own line first
(`same_unit_name`). A flow named without one, such as "Gas, natural, in
ground" in m3, reads the line its name leads to like any other; when that
line is in a unit the flow cannot be converted to, the flow reads instead
the per-unit line its own unit converts to, here the one in m3. Two such
lines that would give it different factors give it none (`explain-cf` says
`ambiguous`), and the cascade goes on.

A method can write the place in the name of a factor, as a SimaPro method
does: "Ammonia" at 3.02 without a place, "Ammonia, FR" at 0.857 and
"Ammonia, DE" at 1.5. A flow named "Ammonia, FR" reads 0.857 by its name.
A flow named "ammonia" reads 0.857 only on a line that states FR, or a place
within FR such as FR-IDF, whatever its process's place; a line that states no
place reads 3.02, even in a process at FR, as the method's own software reads
it. A line that states a place the method names no factor at, for a
substance it names places for, also reads 3.02, and the log says so. A factor
the method writes at a place (an ILCD factor with a location) comes before
one named with the same place; one named with a place comes before one written
at a wider place. `GLO` and `RoW` in a name are not places a line reads.

A flow named after a place the method writes no factor at, "Ammonia, RER",
reads the line without a place last (`region_base_name`): the one a flow of the
bare name, "Ammonia", reads in the database, or the one the method writes under
that name. When there is neither, it reads the line a synonym of the bare name
has, and two synonyms whose factors differ give it none (`explain-cf` says
`ambiguous`). A wildcard line and a proxy edge do not reach further through a
synonym here.
