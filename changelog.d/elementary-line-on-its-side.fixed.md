- Some datasets take in a flow that belongs to air, water or soil, such as
  waste heat. A SimaPro export wrote that line among the resources, and a
  re-import read it as a natural resource, another flow, so inventories
  changed. It is now written under its medium's emissions, with the same
  amount, and the inventory comes back the same. A Brightway export refused a
  database holding such a line; it now writes it the same way. Both exports
  list these lines in their warnings, as the openLCA export already did.
