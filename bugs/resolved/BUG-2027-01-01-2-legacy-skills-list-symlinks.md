# BUG-2027-01-01-2: Legacy skills-list ignores skill symlinks
**Severity**: Medium -- symlinked agent skill roots appear empty to the CLI
**Component**: `bin/main.ml`, `lib/inputs.ml`
**Discovered**: 2027-01-01 -- Clawdia Boilerplate port on jupiter
**Status**: OPEN

**Symptom**
With `BOILERPLATE_SKILLS=/srv/boilerplate/skills/clawdia`,
`boilerplate --config /srv/boilerplate/config/clawdia.toml skills-list`
lists only the direct `torrent-search` directory. Other entries are symlinks
to `../shared/<skill>`, including `academic-writing` and
`boilerplate-workspace`, and are omitted. The model-facing `skill_list`
catalogue includes those symlinked skills.

**Root cause**
Verified: `bin/main.ml` routes `skills-list` to `Inputs.list_skills`
(`bin/main.ml:1950`). `lib/inputs.ml:42-57` requires `Unix.lstat` to report
`Unix.S_DIR`, so `Unix.S_LNK` entries are filtered out. The model-facing
discovery in `lib/skills.ml:697-734` explicitly accepts both `S_DIR` and
`S_LNK` and resolves the target directory.

**Fix directions**
Make the legacy CLI discovery consistent with the supported symlink layout,
or explicitly establish and document a different contract with tests. The
bug report does not prescribe an implementation.

**Where**
`bin/main.ml` `skills-list`; `lib/inputs.ml:42-70`; `lib/skills.ml:697-734`.

**Related**
None.
