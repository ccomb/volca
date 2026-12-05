# Changelog entries

Each pull request that changes something a user would notice writes its entry
in a new file here, `<branch>.<section>.md`, the section one of `added`,
`changed`, `deprecated`, `removed`, `fixed` or `security`. The file holds one
or more list items in plain language, the way `CHANGELOG.md` reads.

An entry never names the release it waits for. What the release does, the
entry says in the present; a removal it announces is promised for a later
release, since one already under way may be cut before the removal is ready.

`CHANGELOG.md` is written only at release time, by
`scripts/changelog.sh release X.Y.Z`, and `scripts/changelog.sh show` prints
what is waiting. Two pull requests never edit the same file, so neither has
to catch up with the other's entry.
