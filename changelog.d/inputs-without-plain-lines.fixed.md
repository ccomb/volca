- Loading a database from its cache, which had become slower in 0.20.0, is
  close to its 0.19 speed again: the inputs of each process are found without
  rebuilding every one of its elementary flow lines. A large database reloads
  about 0.1 s faster.
