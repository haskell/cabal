---
synopsis: Preserve configured compiler arguments when generating documentation
packages: [Cabal]
prs: [12817]
---

Haddock now gets the same GHC options as the build, including those from
`cabal.project` files and compiler plugins, for vanilla and shared-only
builds. It therefore reuses the build's compilation artifacts instead of
compiling modules again, and no longer misses options or plugins that the
code needs.
