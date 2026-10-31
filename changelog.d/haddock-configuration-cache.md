---
synopsis: Avoid reconfiguring packages for Haddock output settings
packages: [cabal-install]
prs: [12667]
---

Changing Haddock settings, such as `haddock-css`, `haddock-quickjump` or
`haddock-html-location`, no longer reconfigures and recompiles local
packages; only Haddock is run again. For example, switching between
`cabal build` and `cabal haddock-project` now reuses the existing build.
