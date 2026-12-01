---
synopsis: "`plan.json` gives each unit's test and benchmark options"
packages: [cabal-install]
prs: 12690
---

The `build-settings` of each configured unit in `plan.json` now has two more
fields, `test-options` and `benchmark-options`, from the fields of the project
file with the same names. They are templates, and `plan.json` gives them as
they were written. Cabal only expands their variables, such as `$test-suite`,
when it runs each test suite or benchmark. The variables are listed in the
documentation of `--test-options`.
