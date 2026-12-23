- An ILCD database with a file that cannot be read no longer loads without it.
  A malformed process, flow, flow property or unit group was left out without a
  word, and the inventories were computed as if it did not exist. The load now
  stops and names the files. A source or a life cycle model is named in the log
  and left out, and a method collection names, among the warnings of its load,
  the flows and units it could not read.
