- An export can name its emissions and resources after several targets, asked
  in order: `flowsLike` takes an array, and `--flows-like` can be given more
  than once. A flow takes the first target that gives it exactly one candidate
  it can be written in; two candidates in one target keep its name. The report
  on every flow says which target renamed it (`target_list`, by its kind and
  name) and which it passed over and why (`passed_over`). A target never takes
  an identifier an earlier one gave another flow, and a unit two targets name
  alike is written once. Wire revision 133: an engine of an
  earlier revision still reads a request naming one target.
