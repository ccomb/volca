- An ILCD database is now refused when a field that says how its lines fit
  together does not read, and the message names the process, the exchange and
  the field: the number of an exchange, of the reference flow or of a
  co-product, a direction, an allocated share, or the value of a parameter.
  `12a` was read as 12, another unreadable reference as the first exchange, and
  an unknown direction as an output. A flow or unit group whose reference number
  does not read is named the same way, and an ILCD method is refused when a
  factor states a direction that is neither input nor output. The first start
  reads every database again, since a cache may hold one of these readings.
