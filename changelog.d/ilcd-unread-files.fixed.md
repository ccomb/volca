- An ILCD database with a file that cannot be read no longer loads without it.
  A malformed process, flow, flow property or unit group was left out without a
  word, and a process cut short by a copy was taken with the exchanges written
  before the cut. The load now stops and names the files. A source or a life
  cycle model is named in the log and left out, and a method collection names,
  among the warnings of its load, the flows and units it could not read. An ILCD
  method file cut short is refused, where it gave the factors written before the
  cut. Hidden files are passed over, in an ILCD database and in a method
  collection. The folder where an archive made on macOS mirrors its own is no
  longer taken for the directory of the database or of the method. The first
  start reads every database again, since a cache may hold one that was built
  without such a file.
