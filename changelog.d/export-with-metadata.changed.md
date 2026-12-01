- A database export is now a zip holding the file and its metadata: the file at
  the zip's root, its licence and the databases it was built on in
  `ro-crate-metadata.json`, every note of the export in `EXPORT-REPORT.json`, and
  a page to read first, `ro-crate-preview.html`. The download is named after the
  database, the day and the software it is for (`mydb.2026-12-01.brightway.zip`),
  and memory no longer grows with the package. The file alone takes
  `"metadata": false` (API), `--without-metadata` (command line) or
  `metadata=False` (pyvolca). An engine at wire revision 134 or earlier does not
  read these packages.
- A database whose dependency declares no release is now packaged rather than
  refused: the description names that dependency without a version. An engine
  reading such a package checks none of its links, links it to every database
  loaded as it would the file alone, and says so once on upload.
