---
synopsis: "`cabal exec` prefers the project's own executables"
packages: [cabal-install]
prs: [12772]
---

`cabal exec` now only adds the following to the `PATH`, in this order:

- the executables of the packages listed in the project (including
  `extra-packages`), starting with the local packages,
- the build tools that the local packages declare in `build-tool-depends`.

Previously, it added the executables of every package in the install plan, in
alphabetical order. If a dependency was built with a tool that had the same name
as one of the local executables, `cabal exec` would run that tool instead.

This breaks uses of `cabal exec` to run a tool that is only used to build a
dependency. Add the package of that tool to `extra-packages` to keep using it.
