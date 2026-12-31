---
synopsis: "Add `--output-format=json` to `cabal target`"
packages: [cabal-install]
prs: 12842
issues: 12456
---

`cabal target --output-format=json` prints the targets as JSON. Each target
comes with its `unit-id`, which is the `id` of the unit in `plan.json` that
the target is in. A tool can use this to find the units of `plan.json` that a
command such as `cabal build` would build.
