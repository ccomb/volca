- An MCP tool refuses an argument that is not of the type it declares, naming it
  and the type it takes. Several tools read one as absent:
  `"exclude_long_term": "true"` answered with the long-term emissions, and
  `"limit": "5"` with the default number of rows. A list holding something else
  than texts is refused too, where the entry was left out.
- `list_classifications` answers an error for a classification system the
  database does not have, where it answered a success holding the message.
- The `aggregate` tool declares `filter_exchange_type`, which it already read.
