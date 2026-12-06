---
synopsis: Close the file handle in rewriteFileLBS on asynchronous exceptions
packages: [Cabal]
prs: [12667]
---

`rewriteFileLBS` and `rewriteFileEx` read the existing file lazily, so an
asynchronous exception arriving while it was being read left its handle open
until it was garbage collected. On Windows this kept the file locked, so the
next attempt to replace it could fail. The file is now read within a bracket.
