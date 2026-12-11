- A CAS number is read the same way wherever it is checked: valid, invalid or
  absent. The quality report and the EcoSpold 1 export accept the spellings of
  a correct number that sources use (a zero-padded registry, blanks,
  typographic dashes), and the export writes it in its canonical form. A `0` is an error of the source, not a missing number: the quality
  report flags it, and the export leaves it out and says so.
- The quality report says why a CAS number is invalid: the shape it should
  have, or the check digit its other digits call for.
