- A database can be exported with its emissions and resources written under the names
  another piece of software knows: those of a list of flows the configuration
  names, of a loaded database, or of a loaded method collection. Each flow
  takes the name of the one flow of that list it is the same substance as, in
  the same place or in a place that contains its own. When several qualify at
  its own place, the one spelt as the flow is taken, if only one is, then the one whose place is
  spelt as the flow's, if only one is; a flow
  that has none, or several otherwise, keeps its own name. A quantity is converted into the unit of
  the flow it takes, through the density scoring uses when the two units
  measure different things (water written in kg, for a flow in m3). The report on every flow
  (`FLOW-RENAMING.csv`: the name it took or why it kept its own) comes with
  the export, in the `ro-crate` package or in a zip holding the two. On the
  command line: `database export DB --flows-like flow-list:NAME`
  (or `database:NAME`, `method-collection:NAME`). A configuration names its
  lists in `[[flow-lists]]` entries (`name`, `path` to the master data file of
  the flows or to an openLCA JSON-LD package of them, `description`). Wire revision 131: `flowsLike` on
  `POST /api/v1/db/{name}/export` (`{"flowList": name}`, `{"database": name}`
  or `{"methodCollection": name}`), and `GET /api/v1/flow-lists`, which lists
  the configured lists by name and description.
