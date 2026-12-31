---
synopsis: Only provide the data directories of dependencies
packages: [cabal-install]
prs: [12772]
issues: [10072]
---

When building, testing or running a component, `cabal-install` now only sets the
`<pkg>_datadir` environment variables of the packages in its dependency closure,
instead of those of the entire install plan (which could for example make an
installed `happy` use the data files of a local version of `happy`).

`cabal repl --enable-multi-repl` now also sets these variables. Previously,
`getDataFileName` returned paths that don't exist in a multi-package repl.

This change means that packages that run an executable from another local
package will now need to declare it in `build-tool-depends` for it to be able to
find its data files.
