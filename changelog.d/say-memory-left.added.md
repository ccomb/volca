- The engine says how much of the memory given to it the loaded databases hold.
  At its limit it stops, so `GET /stats` now answers `memory`: `held_bytes`,
  `limit_bytes`, and `close_to_limit` from three quarters of the limit on. It is
  `null` for an engine started without a limit (`+RTS -M`). The tables the
  engine builds after a load, or for a first score, show up to a minute later,
  and a database replaced under its name up to ten. The route no longer needs
  the engine to be started with `+RTS -T`. Wire revision 162. In pyvolca,
  `get_stats()` gives the same.
