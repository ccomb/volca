- `volca database delete-activities` refuses `--class-system` without
  `--class-value`, and the reverse. It dropped the half it was given and
  deleted every process the rest of the filter matched, the whole database when
  there was none.
