---
synopsis: "`plan.json` lists the configured programs"
packages: [cabal-install]
prs: 12675
---

`plan.json` has a new top-level field, `programs`. It lists the programs that
cabal has configured for the whole project, such as `ghc`, `ghc-pkg`, `gcc`
and `hsc2hs`, by their names in Cabal. Each program has an absolute `path`,
the `args` that Cabal passes to it, and a `version` if cabal knows it. A
package can change these settings for itself, for example with
`program-locations` or `ghc-options` in its own `package` stanza of the
project file.
