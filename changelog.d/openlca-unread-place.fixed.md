- An openLCA factor whose location gives neither code nor name is now refused
  with its category, naming the factor. It was read as having no location, so
  it counted everywhere. A CAS number that is not written as text is refused
  too, where it was read as absent.
