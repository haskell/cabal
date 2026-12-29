---
synopsis: Honor the build directory when collecting project documentation
packages: [cabal-install]
prs: [12817]
---

`cabal haddock-project --builddir=DIR` now collects the documentation from the
requested build directory. Previously it looked in the default one, so the
contents page could miss project packages and the index could be empty.
