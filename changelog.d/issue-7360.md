---
synopsis: Fix `cabal install` of a package from a tarball URI
packages: [cabal-install]
significance: significant
prs: 12499
issues: 7360
---

Given a tarball URI, `cabal install` failed to find the executables of the
package. Now we wait for the tarball to be read before choosing what to install
from it.

Includes an API change;

```diff
- woPackageTargets :: WithoutProjectTargetSelector -> TargetSelector
+ woPackageTargets :: WithoutProjectTargetSelector -> Maybe TargetSelector
```
