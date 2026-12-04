- A name in a SimaPro file that ends in a no-break space, as some flows of
  large databases do, is read as written. The reader cut half of that
  character and left an invalid one, so the flow came back under another name,
  and a SimaPro export of such a database read back with flows moved.
