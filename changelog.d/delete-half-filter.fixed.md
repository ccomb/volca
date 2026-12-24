- `volca database delete-activities` refuses `--class-system` without
  `--class-value`, and the reverse. It dropped the half it was given and
  deleted every process the rest of the filter matched, the whole database when
  there was none. A blank filter, as a script passes when a variable it reads is
  not set, is refused for the same reason.
