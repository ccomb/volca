- The CAS number of a flow can be corrected in a database, for every process
  that exchanges the flow (`POST /db/{db}/flows`, the assistant tool
  `edit_flows`, pyvolca's `Client.edit_flows`). The new number links the flow to
  the factors of methods that name the same substance otherwise, so scores may
  move. The change is kept in the database's history, with the number it
  replaced. A database whose journal holds such a change needs an engine of this
  release or later.
- The flow search and the lines of a process give the CAS number of each flow,
  or the text the database has in its place when that is not one (`cas`, wire
  revision 144).
