- Over MCP, `get_flow_mapping` answers with the reason when the process it is
  given is not in the database or cannot be scored, or when its inventory cannot
  be computed. It answered an empty `unmatched_db_flows`, as if the method
  reached every flow. The list now comes with `cutoff_notice` when the inventory
  counts as zero an input nothing supplies.
