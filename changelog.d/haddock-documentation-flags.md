---
synopsis: Do not reconfigure packages when enabling documentation
packages: [cabal-install]
prs: [12667]
significance: significant
---

Enabling or disabling documentation no longer reconfigures local packages.
Enabling it still rebuilds them with `-haddock`, but disabling it reuses the
existing build. A `-haddock` given explicitly in `ghc-options` is still part
of the package configuration. Packages with a custom Setup built against
Cabal older than 3.19 are reconfigured as before.
