---
synopsis: "`build-info.json` is written at configure, and has each component's configured build info"
packages: [Cabal, cabal-install]
prs: 12681 12689
---

With `--enable-build-info`, `build-info.json` is now written when a package
is configured, not just when it is built. So `cabal build --only-configure
--enable-build-info` writes `build-info.json` without building anything.

`--enable-build-info` on the command line now applies to every package that
is configured, not only to the packages of the project.

`build-info.json` also has several new fields:

* under `package`: `components`, which names all of the package's buildable
  components, including the ones that weren't configured.

These new fields are per-component:

* modules, by kind: `exposed-modules`, `other-modules`, `autogen-modules`, `signatures`, and `reexported-modules`
* the unit ids of its dependencies: `depends` and `exe-depends`
* its build info after configure (`build-info`). The field names in `build-info` are the same as those in the `.cabal` file.
* A new top-level `package` field gives the package's name, version,
  build type, data files and extra source files.
* `build-depends`, `build-tool-depends`
* `custom-fields`, which lists the fields whose names start with `x-`.
* `main-is`, for an executable
* `test-module` for a `detailed-0.9` test-suite
* `interface`, which is the `type` field of a test-suite or benchmark
* `visibility` and `exposed` for a library
