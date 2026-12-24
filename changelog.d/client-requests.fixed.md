- The command line reaches a server over `https`, which it refused, and takes an
  address that ends in a slash.
- An accent in a filter (`--name blé`) and in the name of a database reaches the
  server as written. The filter matched nothing.
- An answer that is not JSON, such as the login page of a proxy, is an error.
  It was printed as `{}` with a success status.
- With `--url` or `VOLCA_URL`, `VOLCA_PASSWORD` comes before the password of the
  configuration, which belongs to another server.
