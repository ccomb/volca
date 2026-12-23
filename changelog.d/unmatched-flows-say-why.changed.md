- Over MCP, `get_flow_mapping` no longer gives `unmatched_db_flows` when no
  `process_id` is given: the list was always empty then. When the chain of the
  process reaches an input only a database not loaded would supply, the whole
  answer is now that refusal; it came under `withheld`, beside the coverage.
