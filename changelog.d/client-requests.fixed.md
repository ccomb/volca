- The command line reaches a server over `https`, which it refused, and takes an
  address that ends in a slash.
- An accent in a filter (`--name blé`) reaches the server as written, where the
  filter matched nothing, and so does a slash or a question mark in the name of
  a database.
- An answer that is not JSON, such as the login page of a proxy, is an error.
  It was printed as `{}` with a success status.
