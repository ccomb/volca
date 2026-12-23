- An openLCA impact category with a factor that cannot be read is refused, and
  the factor is named: a value that is not a number, no value, or no flow. Such
  a factor was left out without a word, as were a normalization or a weight that
  is not a number and a category the method lists without its identifier; the
  method file is then the one refused. A package with a method file that cannot
  be read loads only when the method wanted is named. A flow file that cannot be
  read is named among the warnings of the load, since its factors then carry no
  CAS number.
