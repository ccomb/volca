- The search for suppliers in other databases, which runs on every load from
  the cache, reads each process's lines once and skips its elementary flows.
  A large database reloads about 0.08 s faster, with no more memory.
