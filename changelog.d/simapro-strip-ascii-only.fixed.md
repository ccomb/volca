- A name in a SimaPro file that ends in a no-break space, as some flows of
  large databases do, or in some accented letters such as `à`
  ("Produzione di qualità"), is read as written. The reader cut half of that
  character and left an invalid one, so the flow or process came back under
  another name, and a SimaPro export of such a database read back with flows
  moved. The list of SimaPro substance names keeps that character too, as the
  other readers now do.
