---
synopsis: "`--with-ghc-pkg` and `ghc-pkg-location` are honoured again"
packages: [cabal-install]
prs: 12695
issues: 12694
---

Since cabal-install 3.18, the `ghc-pkg` that the user gave with
`--with-ghc-pkg`, or with `ghc-pkg-location` in the `program-locations` of the
project file, was never run. cabal-install used the `ghc-pkg` that it found
next to `ghc` instead. Now it uses the user's `ghc-pkg` again, as 3.16 did.
`--with-hc-pkg` still takes precedence over both.
