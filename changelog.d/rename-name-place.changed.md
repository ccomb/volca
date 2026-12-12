- An export renamed after another list of flows keeps the place a flow's name
  ends in. "Ammonia, FR" is looked for as "Ammonia" when nothing but its CAS
  number reaches a target under its whole name, and the renamed lines that
  state no place, or the globe, now state FR, where scoring read them. A
  target named after another place is no longer taken ("Ammonia, DE"). The
  flow keeps its name when that place cannot be written: in a format that
  writes no place on an elementary line (EcoSpold 1 and 2, SimaPro), for
  `GLO`, or when a line of it states a place of its own. It used to be renamed
  by its CAS number and lose its place. The renaming report gains a
  `name_place` column.
