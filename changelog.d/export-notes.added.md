- Both exports send the `X-Volca-Export-Report` header: each note of the export
  with its level (`refused`, a reader that checks the format may refuse the
  whole file; `unlinked`, flows the reading software will not link; `changed`,
  the file says less or differently than the source), its sentence, the first
  ten items it concerns and how many it concerns in all. Refusals come first,
  and whole notes are left out, and counted, when the header would grow too
  long. The CLI reads it, and pyvolca surfaces each note as an
  `ExportNoteWarning` carrying its level. Wire revision 134.
