- A method that writes the place in the name of its factors, as a SimaPro
  method does ("Ammonia" at 3.02, "Ammonia, FR" at 0.857), now gives an
  "ammonia" line that states FR, or a place within FR, the French factor,
  whatever its process's place. It took 3.02 before, as it still does on a
  line that states no place, even in a process at FR: a database whose lines
  leave their place to their process scores as before. A line that states a
  place the method names no factor at, for a substance it names places for,
  reads the factor without a place, and the log counts those lines. A line
  that states its own process's place now stands apart in an inventory, with
  its `location`, and an aggregated ILCD dataset writes that place on its
  line; summed over those rows, an inventory can differ from before in its
  last digits.
