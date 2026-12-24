- The `repl` command says when the server it starts stops before answering, or
  has not answered after a minute, where it said "ready". It no longer starts a
  local server when `--url` names another machine, and `:server stop` says when
  the server refused.
- A file that cannot be read no longer ends the `repl` session, and `--format`
  applies to it.
