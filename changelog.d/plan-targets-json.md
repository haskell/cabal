---
synopsis: "`plan-targets.json` says which units of `plan.json` a command needs"
packages: [cabal-install]
prs: 12691
---

Each command that selects targets from the plan, such as `cabal build`,
`cabal test` or `cabal run`, now writes `plan-targets.json` next to
`plan.json`, even with `--dry-run`. `plan.json` describes the plan for the
whole project, but a command only needs part of it. For example, `cabal
build lib:p` doesn't need `p`'s test-suite, and a test-suite isn't needed
unless tests are enabled. `plan-targets.json` lists the unit ids of the
command's `targets`, and of all the `units` that the command needs, so that
a tool can tell which units of `plan.json` the command configured or built.
