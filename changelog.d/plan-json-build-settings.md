---
synopsis: "`plan.json` gives the settings, the build type and the source directory of each unit"
packages: [cabal-install]
prs: 12676
---

Each configured unit in `plan.json` has a new field, `build-settings`. It
gives the settings that cabal configures the unit with, such as
`optimization`, `library-profiling`, `shared`, `extra-lib-dirs`,
`program-locations` and `program-options`. Each key is named after the field
of the project file that sets it. The values are the ones that cabal decided
on, which can differ from what the user asked for. For example, cabal builds
a profiling library for a package if a package that depends on it needs one.

Each configured unit also has a new field, `build-type`. It is the build
type that the package's `.cabal` file gives, such as `Simple` or `Custom`.

Each unit that is built in place also has a new field, `src-dir`, next to
its `dist-dir`. It is the directory that the unit is built from. For a local
package that is the package's own directory. A package from a tarball, a
package repository or a source repository is unpacked into the project's
dist directory, and `src-dir` is where it is unpacked to.
