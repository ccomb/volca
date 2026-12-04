- Loading a database from its cache no longer builds its supplier index a
  second time when it checks its links to the other databases loaded. A large
  database reloads about 0.2 s faster, as fast as in 0.19 again.
