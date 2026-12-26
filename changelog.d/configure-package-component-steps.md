---
synopsis: Split configure into whole package and per-component
packages: [Cabal, Cabal-hooks]
prs: 12562
issues: 12538
---

The Cabal configure function has been split up into two:

  - `configurePackage` configures the package as a whole.
  - `configureComponents` configures the components, given the result of
    `configurePackage`.

These replace `configureFinal`.

`PreConfPackageInputs` no longer has a `configFlags` field: it has
`commonFlags` and `packageConfigFlags` instead, as package-wide hooks only
receive package-level flags.

The order some steps happen in `configure` has changed, which affects packages
with `build-type: Hooks`:

  - The pre-configure hook now runs after resolving the flag assignment (i.e.
    after finalising the package description and settling its conditionals).
  - The package-wide hooks no longer see build tools or `pkg-config` programs
    in the `ProgramDb`, nor the directories of the build tools or the
    `<pkg>_datadir` variables in the environment of programs, because they
    depend on which components have been enabled. The per-component
    pre-configure hooks continue to see them.

Similarly, the directories of the `build-tool-depends` executables are no
longer added to the `PATH` of the `configure` script of a
`build-type: Configure` package.

`./Setup configure` has two new options for the component-level inputs of the
programs of a component: `--build-tool-dirs=PATH`, the directories of its
build tools, and `--package-datadir=PKG=DIR`, the data directories of packages
(e.g. of inplace dependencies). cabal-install passes these to `Setup` scripts
built against `Cabal >= 3.19` (rather than passing the build tool directories as
part of `--extra-prog-path`), and the `Setup` process itself then only gets the
`<pkg>_datadir` variables of its own `setup-depends`.

`pkgPathEnvVar` now takes a `PackageName` instead of a `PackageDescription`.
