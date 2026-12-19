---
synopsis: Allow a code generator from the same package as the test suite
packages: [Cabal]
prs: 12787
issues: 8421
---

A test suite's `code-generators` can now name an executable of its own
package, listed in `build-tool-depends` as `pkg:exe`. Before, with the
per-component builds that cabal-install does by default, Cabal looked for that
executable in the test suite's build directory and failed with `createProcess:
does not exist`.
