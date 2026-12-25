---
synopsis: Link to dependency documentation in the Haddock output directory
packages: [Cabal]
prs: [12817]
---

Packages documented into the same `--haddock-output-dir=DIR`, for example with
`cabal haddock all --haddock-output-dir=DIR`, now link to each other there,
with relative links, so that `DIR` can be moved or served over HTTP.
