# Changelog entries

Each pull request that changes something a user would notice writes its entry
in a new file here, `<branch>.<section>.md`, the section one of `added`,
`changed`, `deprecated`, `removed`, `fixed` or `security`. The file holds one
or more list items in plain language, the way `CHANGELOG.md` reads.

A deprecation promises its removal for a release after the one it waits for.
While `volca.cabal` reads a patch number, `0.21.1-dev`, that excludes 0.22 as
well, since a change no script survives raises the release to it:
`scripts/changelog.sh check` refuses `0.21.1` and `0.22.0` there, and only
`0.21.0` under `0.21.0-dev`.

`CHANGELOG.md` is written only at release time, by
`scripts/changelog.sh release X.Y.Z`, and `scripts/changelog.sh show` prints
what is waiting. Two pull requests never edit the same file, so neither has
to catch up with the other's entry.
