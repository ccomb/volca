- A flow whose source states a CAS number that is not one (a `0`, a wrong check
  digit) keeps that text, for the quality report and the search to show, but
  the text no longer acts as a number: it matches no factor, no export writes
  it, and it gives way to a valid number another dataset states for the same
  flow. Every export now says which such texts it leaves out. Caches rebuild at
  the first load.
