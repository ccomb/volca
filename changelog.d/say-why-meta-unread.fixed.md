- An uploaded database or method collection whose `meta.toml` gives nothing is
  left out with the reason in the log: the file cannot be read, or what in it
  is not taken. Setting its licence, its name or its data path answers with the
  same reason.
- A database whose system model file cannot be read is left out alone. It used
  to stop the engine from starting.
- Deleting a database is refused while another one, whose `meta.toml` or system
  model does not read, may be a copy that reads its files. The files were
  deleted, and the copy could never load again.
- An engine with no uploaded database no longer warns that its own folders,
  `uploads/databases` and `uploads/methods`, could not be read.
