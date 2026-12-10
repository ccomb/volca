- The dependencies the engine keeps for a database, those picked on its setup
  page and those found by linking, now live in `uploads/dependencies.toml`,
  beside the uploaded databases they speak of. A host that keeps only the
  uploads between two starts used to lose them. An engine that finds only the
  file an earlier release wrote at the top of the data directory reads it, and
  moves it at its first change.
