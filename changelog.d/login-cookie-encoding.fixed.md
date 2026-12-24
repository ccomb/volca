- A password holding a semicolon or an accent opens the engine from a browser.
  The login accepted it, and every page then answered as if nobody had logged
  in.
- A password sent in a header is read in UTF-8 as well as in Latin-1. A
  character Latin-1 lacks, such as `œ`, was replaced by another, so the engine
  accepted a second password beside its own.
