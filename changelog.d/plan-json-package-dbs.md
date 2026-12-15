---
synopsis: "`plan.json` lists the package dbs"
packages: [cabal-install]
prs: 12674
---

`plan.json` has a new top-level field, `package-dbs`. It lists, in order, the
package dbs that the packages which aren't built in place come from: GHC's
global db, any that the project adds with `package-dbs`, and the store's db.
Each db is an object with a `type` (`global`, `user` or `specific`) and, if
cabal knows it, an absolute `path`.
