{-# LANGUAGE OverloadedStrings #-}

{- | The skills every engine serves, and how a configuration's own skills
join them.
-}
module Skill.Builtin (builtinSkills, servedSkills, variantsExample) where

import Data.Text (Text)
import qualified Data.Text as T

import Skill (Skill, SkillSource (..), skillFrom, skillName)

{- | The skills built into the engine. They go through 'skillFrom' like a
configuration's own, so a text written here that breaks a rule stops the
engine at start, with the reason, rather than being served and dropped by
the client.
-}
builtinSkills :: Either Text [Skill]
builtinSkills = sequence [carbonFootprint, pefHotspots, processFromDocument, variantsFromDocument, methodFromPublication]

{- | The skills a configuration declares, then each built-in one none of them
replaces by taking its name.
-}
servedSkills :: [Skill] -> Either Text [Skill]
servedSkills own = (own <>) . filter ((`notElem` map skillName own) . skillName) <$> builtinSkills

carbonFootprint :: Either Text Skill
carbonFootprint =
    skillFrom
        SkillSource
            { sourceName = "carbon-footprint"
            , sourceDescription = "Carbon footprint of a product (empreinte carbone, CO2-eq, GHG) from a life-cycle database, with its fossil, biogenic and land use parts and its source. Use when asked for the climate impact of a food, material, packaging, energy or transport."
            , sourceText =
                T.unlines $
                    [ "# Carbon footprint of a product"
                    , ""
                    ]
                        <> findTheProcess
                        <> [ "3. " <> chooseTheCollection <> " Score the process with `score_activity`: one call gives every impact category of the method collection. Take the total climate change impact category, and its parts when the method collection has them: fossil, biogenic, land use and land use change."
                           , "4. The score is for the functional unit it returns: convert it to what the person asked, and say so."
                           , "5. Answer with the total and its unit, then each part on its own line. Name the process and its location, the stage it stops at, the database, the method collection, and give the `web_url` link. When the method collection has no parts, give the total alone and say so."
                           , ""
                           , "Never replace the database's answer with a web estimate."
                           ]
            }

pefHotspots :: Either Text Skill
pefHotspots =
    skillFrom
        SkillSource
            { sourceName = "pef-hotspots"
            , sourceDescription = "Find the most relevant impact categories, processes, and emissions and resources of a product with the PEF method (EF single score, 80 % rule of Recommendation (EU) 2021/2279). Use when asked what drives a product's environmental footprint, for a PEF study or a hotspot analysis."
            , sourceText =
                T.unlines $
                    [ "# Hotspots of a product, PEF method"
                    , ""
                    , "Run every step before you answer."
                    , ""
                    ]
                        <> findTheProcess
                        <> [ "3. " <> chooseTheCollection <> " Score the process with `score_activity`, with `exchange_contributions` and `verbose` set to true and `top_flows` set to 0 (step 6 gives the flows): steps 4 and 7 read its answer. In its `scoringShares`, take the EF single score set: `PEF`, or a set whose name says EF normalisation and weighting; never a set made for a particular tool, nor a carbon footprint set. When there is none, find one with `list_scoring_sets`, score again with its method collection, and say which you took; when no method collection holds one, say so and stop: never weight the impact categories yourself."
                           , "4. Most relevant impact categories: read that set's single score in `scoringShares`. Its rows come largest first: keep them until `cumulativeSharePct` reaches at least 80, and at least three. Report each one's `sharePct`, which keeps its sign as the PEF method reads the impact categories, beside `cumulativeSharePct`, which adds absolute values; when one is negative, say so."
                           , "5. For each of them, `get_contributing_activities` with `cover_percent: 80`: the rows returned are the most relevant processes, the PEF rule on absolute values already applied. Report each one's `absolute_percent` and `cumulative_percent`, not the signed `contribution_percent`. When the last row's `cumulative_percent` is not above 80, the list stopped at its cap: say it is incomplete."
                           , "6. For each of them, `get_contributing_flows` with `cover_percent: 80` and `by_substance: true`: the same rule on emissions and resources, each substance gathered over its sub-compartments. Report each one's `absolute_percent` and `cumulative_percent`, not the signed `contribution_percent`. Say that these are the emissions of the whole chain, not of each process."
                           , "7. Life cycle stages: group the `exchangeContributions` of `score_activity` by the line names in `lineNames` (ingredients, transport, packaging...), add their signed shares, and say how you grouped."
                           , "8. Answer with a table per step: name, share, cumulated share, with the fields steps 4 to 7 name. Name the process and its location, the database, the method collection, and give the `web_url` link."
                           , ""
                           , "When a licence hides the detail of a database (`withheld_databases`), say which lists are incomplete."
                           ]
            }

processFromDocument :: Either Text Skill
processFromDocument =
    skillFrom
        SkillSource
            { sourceName = "process-from-document"
            , sourceDescription = "Turn a life cycle assessment report, a research paper or a picture of an inventory table into processes of a database: every level of the chain the document gives, each input linked to a supplier, the document named as the source. Use when given a PDF, a paper or an image holding an inventory (inputs and outputs with their amounts) to write into the database."
            , sourceText =
                T.unlines
                    [ "# Processes from a document"
                    , ""
                    , "Run every step before you answer. Every amount comes from the document, or from a computation or a general fact you name: never from memory of another study, nor from the web. Write a process for every inventory the document gives along the product's chain, not for the product alone."
                    , ""
                    , "1. Read the whole document. List each inventory it gives: the product, the amount the lines are stated for, the table and the page. An inventory lists inputs and outputs with their amounts. Impact results (kg CO2-eq, points, MJ eq) and a list of the datasets used are not an inventory."
                    , "   - No inventory with amounts: say so, say what the document holds instead, and stop. Never work a recipe back from impact results."
                    , "   - Inventories of several products that do not feed one another: take the one the person named; otherwise list them and ask which."
                    , "   - When the document also gives the inventory of an input of the product (the pulp of a fibre, the wood chips of that pulp), that input is a process of its own, at every level the document describes. Write them from upstream to downstream, each with steps 2 and 4 to 7, into the one database step 3 gives: each process takes the one before it by the process_id it got. Never put a proxy where the document gives the inventory, even when linking the levels needs a conversion: take a density or a yield from general knowledge, and name it."
                    , "2. Write each recipe as a table: one row per input and per output, with the name as the document writes it, the amount, the unit, and where the number comes from: \"document, table 2, page 9\", \"computed: <formula>\" or \"general knowledge: <fact>\" (a density, a heating value). Add up the rows the document gives twice for one input (the same input at two stages), and keep each stage in the source. Keep the document's reference amount and unit for the product (1 t, 1 kg, 1000 m2)."
                    , "3. The database to write into is the one the person names, when it takes writing. When they name none, or the engine refuses to write it because it is shared background data, create one with `create_database`: `new_name` after the study (\"lyocell-smith-2024\"), `depends` the database that holds the suppliers, the one the person names or the one `list_databases` shows whose region and sector fit. When the engine answers that the name you gave `create_database` is taken, that database holds work you did not do here: never write into it, and create one under another name. When the engine refuses for a quota, or offers no tool to write because the instance is read-only, give the recipes, say why nothing was written, and stop. When `create_activities` answers that the database the person named is not loaded, `load_database` it, then write."
                    , "4. Inputs: find each supplier with `search_activities` in the database of the suppliers (a database you created holds none, except the processes you wrote from the document), in the language of the database's names. Read the candidates: prefer the document's location, then a regional or global one. When none is the input, search again with a shorter word, its chemical family or a near substance (a solvent's base molecule), then with a generic product of its kind (\"chemicals organic\", \"chemicals inorganic\"); take the closest one and write \"proxy: <why>\" in the line's comment. Every input the document gives an amount for gets a supplier, a proxy when nothing closer exists: a line left out weighs zero, which is further from the truth than a proxy."
                    , "   Give each amount in the unit of its supplier's product. Prefer a supplier stated in the document's unit (energy in MJ: a heat process; in kWh: electricity). Otherwise convert, and write the conversion in the line's comment: \"document: 7.2 MJ; 1 kWh = 3.6 MJ\"."
                    , "5. Outputs: a single product is the reference product. Wastewater and solid waste go in `waste_outputs`, to the treatment process `search_activities` finds. Emissions to air, water or soil the document gives go in `biosphere`, with `direction` \"emission\" (\"resource\" for what is taken from nature), by name, compartment and unit; find the database's name for each with `search_flows` in the database of the suppliers."
                    , "   When the inventory makes several products, write them all in products, with the amounts for the whole inventory, never divided. If the document says how it shares the inventory between them, use that and name the page. If it does not, ask the person, giving what each way needs (prices, masses, or shares), and wait for the answer: never choose."
                    , "6. Write the process with `create_activities`:"
                    , "   - `name`: the product and its route, with the document's author and year, e.g. \"Glass bottle, production (Smith 2024)\";"
                    , "   - `location`: the one the document gives; GLO when it gives none, and say so;"
                    , "   - `product_name`, `product_amount`, `product_unit`: the document's reference amount, e.g. 1 and \"t\"; for several products, `products` and `shared_by` instead;"
                    , "   - `description`, one string per paragraph. The first one names the document: \"Source: <title>, <authors>, <year>, file <file name>\". Then its reference amount, and what it leaves out;"
                    , "   - `documentation`, one {name, value} per section, with only what the document says: \"Technology\" (the route, its steps and machines), \"Time period\" (the years its data were collected), \"Geography\" (the place they come from, when the document names it), \"Published in\" (authors, year, title, and the table and page of the inventory). Leave out a section the document says nothing about: never write a section to say the document is silent;"
                    , "   - `edition`, one {name, value} too: `referenceYear` and `validUntil`, the first and the last year of the period the data stand for, only when the document gives that period; never the year the document was published;"
                    , "   - `inputs` and `waste_outputs`: {provider, amount, unit, comment}, provider being the supplier's process_id;"
                    , "   - each line's `comment`: its source from step 2, the conversion from step 4, and \"proxy: ...\" when it is one;"
                    , "   - a line the document names without an amount: leave `amount` out, and the person types it."
                    , "   - `source` beside `activities`: {document: <file name>, page}, and a `note` saying the process is read from that document;"
                    , "   When the call refuses a unit, write the amount in the supplier's unit, convert it, and put the conversion in the comment."
                    , "7. Read the new process with `get_activity` (a process of several products by its `processId` in `wholeProcesses`), with `verbose` set to true for the selectors `edit_exchanges` takes, and compare its lines with the recipe table: each row has its line, with its amount and unit. Fix a difference with `edit_exchanges`."
                    , "8. " <> chooseTheCollection <> " Score the last process of the chain, the document's product, with `score_activity`, with `top_flows: 0`. Take the total climate change impact category. The score is for one unit of the product, the `functional_unit` it returns: multiply it by the document's reference amount when that is not 1, and say so."
                    , "9. Answer with:"
                    , "   - the database written into, and whether you created it;"
                    , "   - each process's name and process_id, and the `web_url` link `score_activity` gave;"
                    , "   - each recipe table, with the supplier taken for each line;"
                    , "   - each proxy, each line left out, and why;"
                    , "   - what the document does not say: location, year, allocation, transport, and each section of the documentation left out;"
                    , "   - the climate change total, for the document's reference amount."
                    ]
            }

{- | Three plants read in one report, as 'variantsFromDocument' shows them: each file with its text.
The numbers are invented. The report states the second plant for 1 kg and does not say
what heat the third one uses.
-}
variantsExample :: [(Text, Text)]
variantsExample =
    [
        ( "brick.toml"
        , T.unlines
            [ "name     = \"Fired brick, at plant\""
            , "variants = \"plant\""
            , "process  = \"fired brick production, {plant}\""
            , "place    = \"{place}\""
            , "product  = { name = \"fired brick\", amount = 1, unit = \"kg\" }"
            , ""
            , "# The report prints MJ; 1 kWh = 3.6 MJ."
            , "[[inputs]]"
            , "line     = \"electricity\""
            , "supplier = \"grid\""
            , "amount   = \"electricity / 3.6 / stated_for\""
            , "unit     = \"kWh\""
            , ""
            , "[[inputs]]"
            , "line     = \"heat\""
            , "supplier = \"common.heat\""
            , "amount   = \"heat / stated_for\""
            , "unit     = \"MJ\""
            , ""
            , "# They come by lorry; 1 t = 1000 kg. The database of the suppliers holds no clay and no sand,"
            , "# nor anything close: their own production is left out, and the person is told."
            , "[[inputs]]"
            , "line     = \"lorry\""
            , "supplier = \"common.lorry\""
            , "amount   = \"(clay + sand) / 1000 * distance / stated_for\""
            , "unit     = \"t*km\""
            , ""
            , "# The report prints grams; 1 kg = 1000 g."
            , "[[emissions]]"
            , "line   = \"n2o\""
            , "flow   = \"common.n2o\""
            , "amount = \"n2o / 1000 / stated_for\""
            , "unit   = \"kg\""
            , ""
            , "[[checks]]"
            , "check  = \"materials\""
            , "name   = \"clay and sand add up to the printed total, in kg\""
            , "left   = \"clay + sand\""
            , "right  = \"materials\""
            , "within = 0.01"
            ]
        )
    ,
        ( "plant.csv"
        , T.unlines
            [ "plant,place,grid,stated_for,electricity,heat,clay,sand,materials,distance,n2o"
            , "north,IN,grid_in,1000,180,2400,1150,50,1200,30,4"
            , "south,TR,grid_tr,1,0.2,2.6,1.1,0.1,1.2,45,0.005"
            , "east,TR,grid_tr,1000,210,,1180,40,1220,25,6"
            ]
        )
    , ("common.csv", T.unlines ["heat,lorry,n2o", "gas_heat,lorry,n2o"])
    ,
        ( "suppliers.csv"
        , T.unlines
            [ "suppliers,database,process,place,product,unit,id,recipe,variant"
            , "grid_in,background,electricity supply,IN,electricity,kWh,,,"
            , "grid_tr,background,electricity supply,TR,electricity,kWh,,,"
            , "gas_heat,background,heat from liquefied gas,GLO,heat,MJ,,,"
            , "lorry,background,lorry transport,GLO,lorry transport,t*km,,,"
            ]
        )
    ,
        ( "flows.csv"
        , T.unlines
            [ "flows,name,compartment,subcompartment,unit,cas,id,new"
            , "n2o,Dinitrogen monoxide,air,,kg,,,"
            ]
        )
    ,
        ( "sources.csv"
        , T.unlines
            [ "table,row,column,unit,source"
            , "plant,,stated_for,kg,\"Brick report 2024, table 2, page 9\""
            , "plant,,electricity,MJ,\"Brick report 2024, table 2, page 9\""
            , "plant,,heat,MJ,\"Brick report 2024, table 2, page 9\""
            , "plant,,clay,kg,\"Brick report 2024, table 2, page 9\""
            , "plant,,sand,kg,\"Brick report 2024, table 2, page 9\""
            , "plant,,materials,kg,\"Brick report 2024, table 2, page 9\""
            , "plant,,n2o,g,\"Brick report 2024, table 2, page 9\""
            , "plant,north,distance,km,\"Brick report 2024, page 7\""
            , "plant,south,distance,km,\"Brick report 2024, page 8\""
            , "plant,east,distance,km,\"Brick report 2024, page 8\""
            ]
        )
    ]

variantsFromDocument :: Either Text Skill
variantsFromDocument =
    skillFrom
        SkillSource
            { sourceName = "variants-from-document"
            , sourceDescription = "Turn a report, a research paper or a workbook that gives the same inventory for several cases (plants, farms, countries, years, scenarios) into the variants of one process: one recipe, one row per case, each number as printed with its page. Use when given a document with two or more comparable inventories to write into the database, or cases to add to variants that exist. For one inventory, or inventories that feed one another, use process-from-document."
            , sourceText =
                T.unlines $
                    [ "# Variants of a process from a document"
                    , ""
                    , "Go through the steps in order, and stop where step 7 says: nothing is written before the person has said yes. The document gives the same product for several cases: the lines are written once, in a recipe, and each case is a row of a table. Every number of a table is the one the document prints, in the document's unit: never one you converted, estimated, took from another case or remember from another study."
                    , ""
                    , "## Steps"
                    , ""
                    , "1. Read the whole document. List the cases (plants, farms, countries, years), and for each: the table and its page, and the amount of product its numbers are stated for. Then list the lines (inputs, wastes, emissions, resources), and say for each whether it is in every case, under which printed names and in which units. Tell apart what changes from case to case and what is the same for all."
                    , "   - Fewer than two cases of one product: there are no variants to make. Say so, and follow the skill `process-from-document` instead when you have it; otherwise write the process with `create_activities`, with the document named as its source and a supplier, or a proxy, for every input."
                    , "   - Impact results (kg CO2-eq, points) are not an inventory: never work amounts back from them."
                    , "   - Two printed names that may be one thing (\"HCl 30 %\", \"hydrochloric acid\"): one line only when the document shows they are the same; otherwise ask."
                    , "2. Choose the database to write into: the one the person names. Read its model with `get_recipes`. When a recipe there already makes this product, ask whether to add the cases to it or to make a recipe of its own. To add: keep every row and column of its tables, add your rows, and send only the files that change."
                    , "   - The recipes of a database share its files. A file you send replaces the one of that name: when `get_recipes` shows a `sources.csv`, a `suppliers.csv`, a `flows.csv` or a table of a name you need, send it with all its rows and yours. A row of `sources.csv` left out erases, without a refusal, where the numbers of another recipe come from."
                    , "   - When the person names no database, create one with `create_database`, `depends` being the database that holds the suppliers (`list_databases`). When the name is taken, that database holds work you did not do here: never write into it, and create one under another name."
                    , "   - When the engine refuses for a quota, or offers no tool to write because the instance is read-only, give the files, say why nothing was written, and stop."
                    , "3. Write the tables, with the numbers as printed."
                    , "   - One row per case, one column per number that changes. A column `stated_for` holds the amount of product each case is stated for, in the product's unit; each `amount` of the recipe divides by it."
                    , "   - A number that is the same for all cases goes once, in a table of a single row."
                    , "   - Lines of the same kind whose number differs from case to case (fertilisers, chemicals) go in a list: a table with a column `row`, repeated by `for_each`."
                    , "   - The document prints zero, or says that none is used: write 0. It prints a dash, nothing, or leaves the line out: leave the cell empty and put it on the list of questions of step 7. Zero and \"not said\" are two different things."
                    , "   - `sources.csv` says where the numbers come from: the document, the table and the page, and the printed unit. A line names a `table` and a `column`; without a `row` it holds for the whole column, with one for that cell alone. A case added from another document takes one line per cell, or its numbers would be said to come from the first document. So it is when each case has a table of its own in the document: one line per cell, each with its page."
                    , "   - When the document is a workbook and you can run a program, copy the cells with it, and name the sheet and the range in `sources.csv`. Keep the workbook's formulas as formulas of the recipe: do not copy their results."
                    , "4. Write the recipe. Every conversion is in a formula, with a comment that says it (`electricity / 3.6`, 1 kWh = 3.6 MJ), never done by you in a cell. When cases print one line in different units, add a column for the factor. A constant the document does not give (a density, a heating value) is written once, in a table, with \"general knowledge: ...\" as its source in `sources.csv`, and is named in your answer. Never look for a formula behind printed amounts: calculate only what the document says it calculates."
                    , "5. Find each supplier with `search_activities` in the database of the suppliers, and each emission or resource with `search_flows`. Copy into `suppliers.csv` and `flows.csv` the names, the place and the unit as they are written there, and the identifier in `id`. A supplier that depends on the place (electricity) is a column of the table of cases; one that is the same for all is in the table of a single row. When nothing is the input itself, take the closest process and tell the person it is a proxy. A supplier stated in another unit than the document: convert in the formula."
                    , "6. When the document prints a total, a balance or a yield that its other numbers must give, write it as a check."
                    , "7. Try the files with `try_recipes`, which writes nothing. It needs `collection`: the one the person names, otherwise the Environmental Footprint (EF) one `list_methods` lists (often EF-3.1), not a variant adapted for a particular tool nor `plain-indicators`. When it lists none, ask which to take. Correct what `refusals` says and try again. When it refuses because there are too many processes to score at once, say so and ask whether to write without the scores. Then show the person, before you write:"
                    , "   - the table of the cases, with each number and its page;"
                    , "   - what would change of what the database already holds: in `processes`, those whose `fate` is `leaves`, `stops` or `changes`. When you only add cases there is none: if there is, a row or a file is missing from what you sent;"
                    , "   - the cases that wait (`blocked`, in `write`) and the number each one waits for. A case that waits is no failure: the others are made without it;"
                    , "   - the checks that fail (`heldBack`): read the page again. When the document itself does not add up, say so and let the person decide. To make a case all the same, write an exception with `check`, `accept` (the value the left side gives for that case, as `accept = 1180`) and the `reason` the person gives;"
                    , "   - the climate change score of each case, and any case far from the others: read its numbers again on the page before you call it right;"
                    , "   - the proxies, the constants the document does not give, and your questions."
                    , "   Then wait for the person's answer."
                    , "8. Once the person has said yes, send the same files with `write_recipes`, with a `note` naming the document. Read one process back with `get_recipe_lines` and compare each cell with the page."
                    , "9. Answer with the database, the processes made with their links, the cases that wait and for what, the proxies and constants, and what of the document you left out."
                    , ""
                    , "## The files"
                    , ""
                    , "A recipe is a `.toml` file, a table a `.csv` file. A table `NAME.csv` has a column called NAME, which names its rows."
                    , ""
                    , "- `variants` names the table whose rows each give a process. `{column}` in `process` and `place` is replaced by the cell of the row."
                    , "- `amount` is a formula for the `amount` of the recipe's `product`. It reads the columns of the row by name: `+ - * /`, parentheses, and the functions `get_formula_language` lists. `[computed]` names a value used by several lines: `share = \"a / b\"`."
                    , "- A column called like another table holds the name of one of its rows, and `table.column` reads there: with a column `fertiliser` and a table `fertiliser.csv`, `fertiliser.n_content`."
                    , "- A table of a single row, without a column of its own name, holds for all the cases: `common.lorry`."
                    , "- A list has a column `row` (1, 2, 3) and a column called like the table of cases: `for_each = \"list\"` repeats a line for each of its rows of the case, `total(list; formula)` adds them up."
                    , "- Lines: `[[inputs]]` with `supplier`, or with `recipe = \"other\"` to buy from the same row of another recipe; `[[wastes]]`, whose `supplier` is the treatment; `[[emissions]]` and `[[resources]]` with `flow`. Each has a `line` (its name, once in the recipe), an `amount` and a `unit`."
                    , "- `supplier` and `flow` name a column. The cell of that column names a row of `suppliers.csv` or `flows.csv`. In a line, never write the name of the row itself; only the `replace` of an exception does."
                    , "- `suppliers.csv` and `flows.csv` have all the columns of the example, in that order. `new` in `flows.csv` holds the reason to create a flow, only when the database has none of that name."
                    , "- `[[exceptions]]` makes one case differ, always with a `reason`: `variant`, `line`, and `replace = { amount = 0.0005 }` (or `supplier` or `flow`, each naming a row of `suppliers.csv` or `flows.csv`, or `unit`), or `remove = true`. Use it only when the document says that this case differs."
                    , "- `[[checks]]`: `check` (a short name), `name` (what it says), `left` and `right` (formulas), `within` (how far apart they may be). A case that fails is not made."
                    , "- `[[taken_from]]` is written by the engine: the database whose processes a recipe was made from, and its licence. Send it back as it is."
                    , "- An empty cell means \"not known\". It holds back the cases that read it, and only those."
                    , "- A write is all or nothing: every fault is listed with its file, and nothing is written."
                    , ""
                    , "## Example"
                    , ""
                    , "A report gives three brick plants side by side in its table 2, and their distances in its text. The second plant is stated for 1 kg, the two others for 1000 kg. The report does not say what heat the third one uses: the cell is empty, `east` waits, `north` and `south` are made."
                    ]
                        <> concat [["", "`" <> name <> "`", "", "```", T.stripEnd text, "```"] | (name, text) <- variantsExample]
            }

methodFromPublication :: Either Text Skill
methodFromPublication =
    skillFrom
        SkillSource
            { sourceName = "method-from-publication"
            , sourceDescription = "Build an impact assessment method in the engine from its publication (a report or a paper in PDF): its impact categories as the publication lists them, every factor as its tables print them, written into a method collection of one's own and checked against the database's flows. Use when given the document of a characterization or weighting method to implement."
            , sourceText =
                T.unlines
                    [ "# Impact method from its publication"
                    , ""
                    , "Run every step before you answer, for every impact category: never answer with part of the categories written, or with a table you did not transcribe. Every factor comes from the publication, as it prints it: never from memory of another implementation of the method, nor from the web. You compute nothing yourself: where a factor needs a multiplier, the engine applies it (step 6)."
                    , ""
                    , "1. Read the table of contents and the list of tables first, then read only the pages that carry factors: the overview table of the impact categories, the factor tables of each chapter, and the annexes that give the complete lists. Read at most twenty pages at a time."
                    , "2. When you work from text extracted from the pages rather than from the pages themselves, check each table against its page: a two-column layout interleaves the lines of the two columns."
                    , "3. Keep the factor tables only: a value per unit of a substance, a resource or an emission, in the method's unit or as a characterization factor towards a reference substance. Current flows, critical flows, normalisation flows, targets and their ratios are not factors. A table the publication tells you to apply to the inventory's flows (a share or a correction per type of flow) is part of the factors: write the category's factor on each of those flows and scale each by its value from that table (step 6), and say so. A measure the publication says to use only when another one is missing (a substitute) is not written: its factor would count the same emission twice. When a chapter prints factors for selected substances and an annex gives the complete list, take the annex, and check a few values against the chapter. When they disagree, keep the annex and list the disagreements in your answer."
                    , "4. The impact categories are the ones the publication lists in its table of impact categories (one row per category, with what it assesses), not the rows of a summary of factors per substance (CO2, NOx, nitrogen): a summary row is a factor of one category. Keep their names as it prints them, in the order of that table: one impact category each, in the method's unit (points, eco-points, as printed). Never merge, split, rename or add one. A category is left out only when the publication gives it no factor table (assessed outside the inventory), and you say so. A factor per unit the database seldom uses (per vehicle-kilometre, per person) is still a factor: `search_flows` by the words of what it counts (noise, vehicle, person) before you decide, since the search reads flow names, not units."
                    , "5. For each factor, one row:"
                    , "   - the substance as the table names it, and its CAS number when the publication prints one;"
                    , "   - the compartment, spelt as the database spells it: before the first category, `search_flows` a few substances of the tables (an air emission, a water emission, a soil emission, a resource) in the database the person names, and copy the compartments its flows carry. A table for a medium alone (emissions to air) gives the medium alone (`air`); a table that separates sub-compartments (surface water and groundwater, rivers and sea) gives one row each, with the database's sub-compartment. The medium a chapter or a table names is the one its factors hold for. The medium alone (`water`) reaches every sub-compartment of the database, so when a chapter covers only part of a medium, write one row per sub-compartment it covers, as `medium/sub-compartment` (`water/river`), including the database's unspecified one, and none for a sub-compartment the publication assesses in a chapter of its own;"
                    , "   - the flow unit the table's heading gives the factor per (per g: `g`; per m3: `m3`; per kBq: `kBq`), never converted. When the database carries the flow in another unit (MJ for a fuel the table gives per kg), write the factor the publication prints in that unit (per MJ of primary energy); when it prints none, say that the factor cannot reach that flow;"
                    , "   - the country, when the table gives one factor per country: one row per country, with the code the database's processes carry (`CH`, `DE`), or under the flow's name when the database names one flow per country (`Water, CH`), and one row without a country for the value the table gives for the rest of the world or on average. When it gives none, the row without a country takes the value the publication gives for its own country (its main table), and you say so."
                    , "6. Copy each value as printed. A multiplier goes through the engine instead of a computation of yours, as in these two cases:"
                    , "   - A table of characterization factors (kg CO2-eq per kg, g Sb-eq per g) with one factor for the reference substance (1 UBP per g CO2-eq): write the characterization factors, with the flow unit that matches the reference factor (a characterization factor in kg CO2-eq per kg is the same number per g: write `g` when the reference factor is per g CO2-eq), then scale the category by the reference factor with `edit_method_factors` op `scale`, `match: {category: <the category's name>}`. When the publication also prints the product for some substances, check two of them against your result."
                    , "   - A factor printed per element (per g N, per g P) goes on the element's own flows and on every compound of that element that the publication's table of conversion factors lists (ammonium, nitrate, phosphate), and on no other measure that table converts: write each compound's row with the element's factor, then scale that row by the ratio of element in the compound the table prints, with `edit_method_factors` op `scale` and `match: {category, flowName}`. Say so in your answer. The engine converts no substance into another."
                    , "7. Write the method collection:"
                    , "   - Create it with `create_method_collection`, under the name the person gives, or the method's name and year. When the engine answers that the name is taken, that method collection is not this work: create one under another name, and never copy or edit it."
                    , "   - Before you send a category, look up with `search_flows` the substances of its table that the database may spell otherwise (CAS number first, then name), so that each category goes out once."
                    , "   - Send each category with `edit_method_categories` op `import`: one call per category, holding all its rows, in the CSV the tool describes. Keep the `method_id` each call returns."
                    , "   - Check each category with `get_flow_mapping` on the database the person names, with `verbose: true` and `max_unmatched` above the category's number of factors, so that it lists every factor that reaches no flow. For each factor that reaches no flow, find the database's name for it with `search_flows`, by its CAS number first, then by name. When you find one, write the row with the database's name; to send the category again, `remove` it by its `method_id`, then `import` it whole. A substance the database does not carry stays as the publication names it: a factor that reaches no flow is not an error. A category none of whose factors reaches a flow is not finished, though: the database names that resource or that waste in its own words (a volume occupied, a quantity of waste to a deposit), so search for it by the words of the factor's unit and of the table's heading until you find the database's flows, or say which searches found none. Two rows that share a CAS number (one substance split by origin) must reach two different flows: read them with `get_characterization`, `flow` the substance's name, and when both show the same database flow, write them without CAS, under the database's names."
                    , "   - Apply the scales of step 6 last, once you will not send the category again."
                    , "   - Check two factors of each category with `get_characterization` against the publication's page: a factor you scaled reads as the printed value times its scale."
                    , "   When the engine offers no tool to create a method collection (a read-only instance), or refuses for a quota, give the tables you read, say why nothing was written, and stop."
                    , "8. Answer with:"
                    , "   - the method collection's name, and each category with its number of factors and the share of them that reaches a flow of the database;"
                    , "   - each category or table left out, and why;"
                    , "   - each scale you applied, with the reference factor or the ratio and the table it comes from;"
                    , "   - each factor that reaches no flow and has no other name in the database."
                    ]
            }

{- | The first two steps of every skill that finds a product to score, written once:
a client may load one skill alone, so each carries them whole.
-}
findTheProcess :: [Text]
findTheProcess =
    [ "1. Choose the database with `list_databases`: the one whose description, region and sector fit the product."
    , "2. Find the process with `search_activities`, in the language of the database's names. Read every candidate, and keep each detail the person gave: variety, production mode (conventional, organic), quality, location, stage (at farm gate, at plant, at consumer). When no candidate holds them, search again with those words."
    , "   A generic process (\"Cow milk {FR}\") is not the specific one (\"Cow milk, organic, at farm gate {FR}\"), even when their scores are close. When two candidates fit, say which you took and why, or ask."
    , "   A packaging, an ingredient or a by-product of the product is not the product: when every candidate is one of those, search again with another spelling or another word for the product."
    , "   If no process fits, say so, name the closest one and how it differs, and stop there."
    ]

{- | Which method collection scores a product. The engine takes the instance's
default when the call names none, so a small model has no choice to get wrong.
-}
chooseTheCollection :: Text
chooseTheCollection = "Leave `collection` out unless the person names one: the engine then uses the method collection this instance offers first, and `basis` names it. If the engine refuses because several method collections are loaded, take the Environmental Footprint (EF) one it lists (often EF-3.1), not a variant adapted for a particular tool nor `plain-indicators`. Once you use a method collection other than the one the engine took (named by the person, taken after a refusal, or holding the set you looked for), pass it in every later call."
