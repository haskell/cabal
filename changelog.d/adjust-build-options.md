---
synopsis: Consistently adjust build options
packages: [Cabal, cabal-install]
prs: 12770
---

The logic in `cabal-install` for adjusting the requested build options to what
the compiler supports is now kept in sync with `Cabal`, with a shared
implementation.

For packages that `cabal-install` configures without an external `Setup`
(`build-type: Simple`, `Configure` and `Hooks`), the following now match the
behaviour of `./Setup configure`:

- Executables and libraries are no longer stripped when `debug-info` is enabled.
- An unknown `profiling-detail` level is replaced by the default level, with a
  warning. Previously, no cost centres were added automatically.
- Profiling is disabled, with a warning, when the compiler does not support it
  at all. Previously, `cabal-install` still tried to build profiled executables.

For all packages built by `cabal-install`:

- When the compiler does not support profiled shared libraries, requesting them
  builds static profiled libraries instead of no profiled libraries.
- There is now a warning when a profiled executable is linked statically, despite
  `executable-dynamic: True`, because the compiler does not support profiled
  dynamic linking.
- A warning about a build option that is not supported is emitted once, listing
  the affected packages, instead of once per package.

For `./Setup configure`:

- `--enable-shared` is ignored, with a warning, when the compiler does not support
  shared libraries.
- `--enable-library-profiling` is ignored, with a warning, when the compiler only
  supports profiled shared libraries.
- Warnings that linking will fail, because libraries are not built in the way that
  executables need, are no longer emitted twice.

For packages with `build-type: Hooks`, build options set by the package-wide
pre-configure hook now go through all of these adjustments. Previously, those
for profiling and stripping were skipped.
