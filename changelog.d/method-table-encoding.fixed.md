- A method table saved in Windows-1252, as a spreadsheet does on Windows, keeps
  its accented letters, and the load says that they were converted. Each one was
  replaced by an unknown character, so the flow and category names no longer
  matched any database. A dash or a quote that an earlier conversion had turned
  into a control character is put right too. An edit made in the engine to a
  factor or a category whose name changes this way no longer finds it: the
  collection is refused, naming the line of its journal, and the edits have to
  be made again on a new copy of the table. A single score made in the engine on
  such a category is not refused: it is left out of the results, with a warning
  in the log, until it is made again.
