- **A file of a process model can be sent as what it says.** A program that
  changes one amount no longer has to write TOML or CSV: it gives the columns and
  rows of a table, or the keys and values of a recipe as JSON, and the engine
  changes only that part of the text. Comments, quotes and line ends stay. The
  write and the trial take both forms: `POST /db/{db}/recipes`,
  `POST /db/{db}/recipes/try`, the tools `write_recipes` and `try_recipes`, and
  the Python client (wire revision 170).
