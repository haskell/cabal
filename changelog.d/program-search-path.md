---
synopsis: "Consistent program lookup: build tools, compiler programs, extra-prog-path, PATH"
packages: [Cabal, cabal-install]
prs: 12556
issues: [9756, 12544]
---

Programs are now consistently looked up in the following order:

  - (O) An explicit location, e.g. `--with-hsc2hs=<path>` or `hsc2hs-location`.
  - (B) The build tools of the package (`build-tool-depends`).
  - (C) For a program that comes with the compiler (e.g. `hsc2hs` or
    `haddock`), the program next to the compiler.
  - (E) The `extra-prog-path` directories.
  - (P) `PATH`.

In particular:

  - A build tool such as `hsc2hs:hsc2hs` takes precedence over the program of
    the same name that comes with the compiler.
  - The `extra-prog-path` directories take precedence over `PATH`, also when
    running a `Setup` script directly and in v1 commands.
  - The program search path no longer contains duplicate entries.

cabal-install now passes the directories of `build-tool-depends` executables to
`Setup` as `--extra-prog-path` instead of adding them to the `PATH` of the
`Setup` process (except for `Setup` scripts built against Cabal < 3.19,
which need them in `PATH` to find them first). When running a `Setup` script
directly, the build tools of a package are thus looked for in the
`--extra-prog-path` directories before anywhere else.

Custom Setup scripts will now need to use Cabal's program database to run
external programs that Cabal finds, as they are no longer added to `PATH`.
Alternatively, they can add the `--extra-prog-path` directories to `PATH`
before invoking.
