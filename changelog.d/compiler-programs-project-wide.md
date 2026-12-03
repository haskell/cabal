---
synopsis: "Project-wide compiler toolchain program locations"
packages: [Cabal, cabal-install]
prs: 12556
---

The locations of the programs in a compiler toolchain (for GHC: `ghc`,
`ghc-pkg`, `gcc`, `g++`, `ld`, `ar` and `strip`) are now consistently project-wide.

  - Locations given at the top level of the project (e.g. in a top-level
    `program-locations` section of `cabal.project`) apply to all packages,
    not only to local packages. Locations given on the command line, such as
    `cabal install --with-gcc=clang`, also apply to the whole project,
    including the targets of `cabal install`.
  - Specifying the location of any of these programs for a specific package
    (in a `package` stanza) is an error (this was previously only checked for
    `ghc` and `ghc-pkg`). The other programs that come with GHC, such as
    `hsc2hs` or `haddock`, are not part of the toolchain, so this does not
    apply to them.
  - User-specified locations are taken into account when configuring the
    toolchain programs at the project level, so that `--with-ghc-pkg` and
    `ghc-pkg-location` are honoured again (a cabal-install 3.18 regression),
    and packages are configured with the same programs as the project.

The locations of the other programs given at the top level of the project
(e.g. `hsc2hs-location` in a top-level `program-locations` section) now only
apply to local packages. Previously, they also applied to the dependencies.

`cabal install` now configures the compiler in the same way as the other
commands, taking into account the program locations and `extra-prog-path`
from the global configuration and `package *` stanzas. The targets of
`cabal install` get the configuration for local packages (top-level settings
and command-line flags) in the same way as local packages.

When a `Setup` script reads back its `LocalBuildInfo`, programs associated with
the compiler (e.g. `gcc` or `haddock`) now take precedence over `hookedPrograms`
of the same name. This makes the behaviour consistent with `Setup configure`.
