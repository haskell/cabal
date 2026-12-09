---
synopsis: "Program settings: project-wide compiler toolchain, per-package for other programs"
packages: [Cabal, cabal-install]
prs: 12556
issues: [12535, 12694]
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
    `ghc` and `ghc-pkg`).
  - User-specified locations are taken into account when configuring the
    toolchain programs at the project level, so that `--with-ghc-pkg` and
    `ghc-pkg-location` are honoured again (a cabal-install 3.18 regression),
    and packages are configured with the same programs as the project.

The settings of the other programs, including those that come with GHC but are
not part of its toolchain (e.g. `hsc2hs` or `haddock`), apply to the packages
they are given for:

  - A `PROG-location` in a `package` stanza is honoured again for programs
    that come with the compiler (a cabal-install 3.18 regression), e.g.

    ```
    package p
      hsc2hs-location: /path/to/hsc2hs
    ```

  - Locations given at the top level of the project (e.g. `hsc2hs-location` in
    a top-level `program-locations` section), and a top-level
    `extra-prog-path`, only apply to local packages, as documented. Previously,
    they also applied to the dependencies. To apply them to all packages, give
    them in a `package *` stanza instead.
  - `cabal haddock` runs the `haddock` configured for each package, instead of
    the `haddock` of the project (`cabal haddock-project` still runs its
    `haddock`, as given by its `--with-haddock`, on every package).

`cabal install` now configures the compiler in the same way as the other
commands, taking into account the program locations and `extra-prog-path`
from the global configuration and `package *` stanzas. The targets of
`cabal install` get the configuration for local packages (top-level settings
and command-line flags) in the same way as local packages.

When a `Setup` script reads back its `LocalBuildInfo`, programs associated with
the compiler (e.g. `gcc` or `haddock`) now take precedence over `hookedPrograms`
of the same name. This makes the behaviour consistent with `Setup configure`.
