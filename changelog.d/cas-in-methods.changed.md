- A method that states, for a factor, a CAS number that is not one (a `0`, a
  wrong check digit) keeps that text, for the collection to show and export,
  but the text no longer joins the factor to a flow stating the same one. A
  patch of the configuration, or a change asked through the API, whose `cas` is
  not a CAS number is refused with the reason, instead of matching nothing. A
  table of substances refuses one as a key, naming its line.
