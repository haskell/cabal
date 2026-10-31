---
synopsis: Keep the build cache valid after `cabal haddock`
packages: [cabal-install]
prs: [12667]
---

`cabal build` after `cabal haddock` no longer rebuilds the documented
packages as "additional components to build". After a `cabal repl`
session that replaced compiled files, e.g. with `-fobject-code`, the next
`cabal build` compiles the affected packages again instead of reusing them.
