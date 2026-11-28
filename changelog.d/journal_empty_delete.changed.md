- The last process of a database created empty can be deleted: the database
  goes back to holding none, as when it was created, and loads so after a
  restart. A database read from files still refuses a delete that would leave
  it with no process.
