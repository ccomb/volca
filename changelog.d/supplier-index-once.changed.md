- Loading a database from its cache no longer builds its supplier index a
  second time when it checks its links to the other databases loaded. A large
  database reloads about 0.3 s faster, quicker than in 0.19.
