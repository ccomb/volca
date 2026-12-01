- Both exports send the `X-Volca-Export-Report` header: each note of the export
  with its level (`refused`, a reader that checks the format may refuse the
  whole file; `unlinked`, flows the reading software will not link; `changed`,
  the file says less or differently than the source), its sentence, the first
  ten items it concerns and how many it concerns in all. Refusals come first;
  every note gets its sentence before any gets its items, and notes are left
  out, and counted, only when even their sentences no longer fit. The CLI
  reads it, and pyvolca surfaces each note as an `ExportNoteWarning` carrying
  its level. Wire revision 134.
- An ILCD or openLCA export names the activities of several products it splits
  in one note, the first ten and how many, rather than one note each.
