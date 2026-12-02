- An export of more than 65 535 files, or holding a file past 4 GB, failed
  part way, since its zip took the classic format, which counts no further.
  It is now written in ZIP64, which every current reader opens, and the
  engine reads such a package back on upload. A smaller export keeps the
  classic format, which older readers open too. An EcoSpold 1 export,
  written as it is read so that its size is known only at the end, takes
  ZIP64 whenever it is zipped, its package included.
- Uploading a package no longer holds its export in memory: the export is
  written where it is read from, its digest checked as it passes.
- A package names its export after the database in plain letters and
  digits, so a database whose name holds a colon or a slash, or is the name
  of a device Windows reserves such as `aux`, makes a package that reads
  back.
- An upload whose zip end record places its directory past the end of the
  file is refused before it is opened, rather than read into memory at the
  size it claims.
- A Brightway workbook needing more rows than the 1 048 576 a sheet holds is
  refused with a message rather than written cut.
