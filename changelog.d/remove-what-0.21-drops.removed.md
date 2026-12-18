- The `X-Volca-Export-Warnings` header of the exports, deprecated in 0.20.0:
  read `X-Volca-Export-Report`, which gives each note with its level. Wire
  revision 155.
- Asking for an export's package by name, `"package": "ro-crate"` (API) or
  `--package ro-crate` (command line), deprecated in 0.20.0: an export comes
  with its metadata unless it asks otherwise, so leave it out. A request that
  still names it is refused. pyvolca's `package` argument keeps working. Wire
  revision 155.
- The `percent`, `formula` and `by` of a `share` marked `"byLine": true`, which
  said 100 % and nothing else: read `byLine` first. Wire revision 155.
