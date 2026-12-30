---
synopsis: "`build-info.json` is written at configure, and has each component's configured build info"
packages: [Cabal, cabal-install]
prs: 12681
---

With `--enable-build-info`, `build-info.json` is now written when a package
is configured, not just when it is built. So `cabal build --only-configure
--enable-build-info` writes `build-info.json` without building anything.

`build-info.json` also has several new fields:

* modules, by kind: `exposed-modules`, `other-modules`,
`autogen-modules`, `signatures`, and `reexported-modules`
* the unit ids of its dependencies: `depends` and `exe-depends`
* its build info after configure (`build-info`). The field names in
`build-info` are the same as those in the `.cabal` file.
* A new top-level `package` field gives the package's name, version,
  build type, data files and extra source files.
