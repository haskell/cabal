---
synopsis: Store per-component configuration in ComponentBuildDescr
packages: [Cabal, Cabal-hooks]
prs: 12562
issues: 12538
---

`PackageBuildDescr`, the information determined by configuring a package as a
whole, no longer contains information that can differ between components.

The following fields move to `ComponentBuildDescr`:

  - `componentConfigFlags`,
  - `componentEnabledSpec`,
  - `installDirTemplates`,
  - `withPackageDB`,
  - `extraCoverageFor`.

The `LocalBuildInfo` pattern synonym keeps all these fields.

`localPkgDescr` is now a function rather than a field of `LocalBuildInfo`, so
it can no longer be used to update a `LocalBuildInfo`: update
`packageLevelPkgDescr` instead.

`PreConfComponentInputs` gains a `componentConfigFlags` field, with the
component-level configure flags of the component being configured.

The `configure` script of a `build-type: Configure` package (or of a custom
setup using `autoconfUserHooks`) is no longer passed the installation
directories (`--prefix`, `--bindir`, `--libdir`, `--dynlibdir`, `--datadir`,
`--libexecdir`, `--sysconfdir`), as these can differ between the components
of the package. A `configure` script which uses `@prefix@`, `@datadir@` or
similar must obtain these locations at run time instead, e.g. with the
`Paths_` module.
