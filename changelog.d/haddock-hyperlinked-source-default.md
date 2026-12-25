---
synopsis: Enable hyperlinked source by default when building documentation
packages: [cabal-install]
prs: [12667]
significance: significant
---

`cabal haddock` and `documentation: True` now enable hyperlinked source,
unless it is disabled with `haddock-hyperlink-source: False`.

With GHC 8.8 and later, the build then also writes `.hie` files
(`-fwrite-ide-info`), which Haddock reuses instead of compiling the modules
again.
