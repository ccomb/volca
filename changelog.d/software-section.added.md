- A configuration can name the software an export is written for, in
  `[[software]]` entries: its `name`, the `formats` it reads (by the keyword an
  export names them by, the first being the one proposed), the `flow-list` it
  links its emissions and resources to, and a `description`. The configuration
  is refused at load for a format the engine does not write or listed twice, an
  empty list of formats, a flow list no `[[flow-lists]]` entry names, or two
  entries of one name. Wire revision 132: `GET /api/v1/software` lists them in
  the order written.
