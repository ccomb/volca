- Reloading a database from its cache, which had become slower in 0.20.0, is
  quicker again: the inputs of each process are found without rebuilding
  every one of its elementary flow lines. On a large database, most of the
  slowdown is gone.
