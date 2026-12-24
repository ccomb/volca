- A classification filter that cannot be read is refused instead of dropped,
  which answered as if nothing had been filtered: a `filter_classification` of
  `aggregate` without `=` or with a mode that leaves out, a classification
  without its value or a value without its classification, over MCP and REST.
- `filter_classification` keeps a value holding a colon whole, reads
  `:equals` as `:exact`, and reads the mode whatever its case.
