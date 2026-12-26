---
synopsis: Remove solver support for base shims
packages: [cabal-install-solver]
issues: 9467
prs: 12751
---

The solver no longer gives each package its own choice of `base` when an
installed `base` depends on another version of `base`. The last `base` to do
so was 3.0.3.2, which depends on `base >= 4.0 && < 4.3`.

The `QualBase` constructor of `Qualifier` and the `qoBaseShim` field of
`QualifyOptions` are removed. `defaultQualifyOptions` no longer takes an
`Index` and moves to `Distribution.Solver.Modular.Dependency`.
