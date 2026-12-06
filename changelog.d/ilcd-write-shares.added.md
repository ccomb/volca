- An ILCD export of a database read with `allocation = "none"` now states the
  share of each product of a block kept whole, weighed as the EcoSpold 1 and
  openLCA exports weigh it: by the prices its products state, else by the
  shares they declare. Read back under `declared`, the block is divided as the
  source database would have been; under `none`, it is the block again, and a
  process buying one of its coproducts stays linked to it. A share with more
  digits than the schema's percentage holds is written rounded and kept whole
  in the engine's extension. A process whose share is already applied to its
  lines states none, so it is not divided a second time.
