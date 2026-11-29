---
synopsis: Do not rebuild packages after `cabal haddock`
packages: [cabal-install]
prs: [12667]
---

`cabal build` after `cabal haddock` or `cabal haddock-project` no longer
rebuilds:

- the documented packages, as "additional components to build";
- packages that depend on the ones built for documentation, reporting that a
  dependency's `cache/build` file changed.

After a `cabal repl` session that replaced compiled files, e.g. with
`-fobject-code`, the next `cabal build` compiles the affected packages again
instead of reusing them.
