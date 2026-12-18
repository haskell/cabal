---
synopsis: Show why each mirror of a secure repository failed
packages: [cabal-install]
prs: 12738
issues: [9516]
---

When `cabal` cannot get a file from a mirror of a secure repository, it now
warns why it gave up on that mirror before trying the next one. When a
transport such as `curl` fails, the error now also shows the URL of the file.
