- When the configured geographies file cannot be read, a database now links
  to the same suppliers at load and at every later relink, so its scores no
  longer change after a relink. Every linking step now runs with no location
  hierarchy, as the warning says, where loading used to bring the built-in one
  back.
