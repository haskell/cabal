---
synopsis: Show why each mirror of a secure repository failed
packages: [cabal-install]
prs: 12738
issues: [9516]
---

When `cabal` cannot get a file from a mirror of a secure repository, it now
prints the error as a warning before it tries the next mirror. Before, these
errors were shown only with `-v2`. So when every mirror failed, the user saw
only the error of the last mirror, and not the error of the primary server.
