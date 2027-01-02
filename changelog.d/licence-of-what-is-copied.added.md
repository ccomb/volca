- **Variants keep the licence of what they were made from.** Variants made of
  the processes of another database hold its amounts, and nothing said so. The
  recipe now records that database, its processes and its licence, in
  `[[taken_from]]`, and so do variants made from these variants. Making stays
  allowed to whoever can read the amounts. An export or a package of the
  database is refused when that licence refuses it: the licence the source has
  today, or the recorded one when the source is gone. A package is also refused for variants
  since removed, which its history still holds. `GET /api/v1/db` says it
  before, with `copiedFrom` and `sharingRefusal`, which `DatabaseInfo` reads
  (wire revision 174).
- **A licence can refuse that a modified version is shared**, with `modified`
  among what it `refuses`. It holds for a copy whose data were changed and for
  a database that holds variants made from it. A licence written before says
  nothing of it, and so grants it: add `modified` to refuse it.
