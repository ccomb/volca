- The `repl` command says when the server it starts stops before answering, or
  has not answered after a minute, where it said "ready". It no longer starts a
  local server when `--url` names another machine, and says why an address gives
  no answer.
- A server started by a `repl` session never outlives it: one that is still
  loading, or that refuses the request to stop, is ended. `:server stop` on any
  other server says when it refused.
- A file that cannot be read no longer ends the `repl` session, and `--format`
  applies to it.
