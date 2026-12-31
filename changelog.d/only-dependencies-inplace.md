---
synopsis: "`--only-dependencies` leaves out the packages that depend on a target"
packages: [cabal-install]
prs: 12672
---

`cabal build --only-dependencies` and `cabal install --only-dependencies`
used to fail with "Cannot select only the dependencies" when a dependency of
a target itself depended on a target. That happens, for example, when a
package from Hackage depends on a local package of the project. Now such a
package is left out, along with the targets, and the other dependencies are
built.
