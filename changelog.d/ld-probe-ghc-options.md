---
synopsis: Don't pass user GHC options to the `ld -x` probe
packages: [Cabal]
prs: 12486
---

When probing whether `ld` supports `-x`, Cabal compiles a small C file with
GHC. It no longer passes user-supplied `ghc-options` to that compilation, in
line with the other GHC queries done during configuration. Previously options
such as `-plugin-package` could make the probe, and thus configuration, fail
with `cannot satisfy -plugin-package`.

This only affects GHC versions without `--merge-objs`, as the probe is skipped
otherwise.
