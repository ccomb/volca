- A method that states, for a factor, a CAS number that is not one (a `0`, a
  wrong check digit) keeps that text, for the collection to show and export,
  but the text no longer joins the factor to a flow stating the same one. A
  patch of the configuration, or a change asked through the API, whose `cas`
  selector is not a CAS number is refused with the reason, instead of matching
  nothing; a blank one is refused too, instead of reaching every factor the
  other fields select. A table of substances refuses one as a key, naming its
  line.
