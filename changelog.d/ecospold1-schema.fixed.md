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
