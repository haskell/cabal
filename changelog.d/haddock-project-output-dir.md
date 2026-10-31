---
synopsis: Generate haddock-project documentation directly in its output directory
packages: [cabal-install]
prs: [12817]
---

`cabal haddock-project` now creates the haddocks of local packages directly in
its output directory, so it no longer overwrites the haddocks of a build with
`documentation: True`. Their hyperlinked sources now link to dependencies with
relative links instead of `file://` links, so they also work when the output
directory is served over HTTP.
