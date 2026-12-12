- A flow whose name ends in a place, such as "Ammonia, FR", is now read in
  that place on every line that states no place of its own, or the globe,
  whichever process emits it: in an inventory it is the same row as an
  "ammonia" line stating FR. Under a method that locates its factors, such a
  flow took France's factor when the method's line reached it by name, but
  its process's place when it reached it by its CAS number; both ways now
  give France's. A place the method does not locate is read at the wider
  places the geographies table gives it, nearest first, on both ways: a flow
  named after a North American grid region reads the United States. A name
  ends in a place only when its last part is a code of the geographies table,
  or one whose part before a hyphen is ("ES-CN"); the table gains OECD.
  Built-in data version 25.
