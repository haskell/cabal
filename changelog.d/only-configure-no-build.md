---
synopsis: "`--only-configure` no longer builds the in-place packages that the targets depend on"
packages: [cabal-install]
prs: 12682
---

Previously, `cabal build --only-configure` built any in-place package that
another package in the plan depended on, such as a local library used by
another local package. Now these packages are configured but not built. A
library that is only configured is registered in the in-place package
database straight away, so the packages that depend on it can be configured.
A later `cabal build` builds it and keeps that registration.

The packages that go in the store are still built, as are the libraries that
a `Setup.hs` script depends on. So `cabal build all --only-configure` builds
everything that the project needs from the store and configures every package
that is built in place. Another build system can take over from there.

Also, a package configured with `--only-configure` is no longer configured
again by a later `cabal build`, if nothing else has changed.
