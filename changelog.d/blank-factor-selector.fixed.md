- A change to a method's factors whose `flowNamePrefix` or
  `subcompartmentContains` is blank is refused, over HTTP, MCP and in the
  configuration: it reached every factor of the collection, so a scale of zero
  erased them all. A database's patches already refused such a selector.
