---
synopsis: Share builds between `cabal build` and `cabal haddock-project`
packages: [cabal-install]
prs: [12817]
---

`cabal haddock-project` now builds the project with the same settings as
`cabal build`, so that each reuses the builds of the other: local packages are
no longer reconfigured and recompiled, and dependencies keep the same store
instances. Its documentation and Haddock output options apply only to local
packages; to document dependencies, enable the options under `package *`.
