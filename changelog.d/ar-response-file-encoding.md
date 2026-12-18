---
synopsis: Write the response files of ar and ld in the encoding the tools read
packages: [Cabal]
prs: 12780
issues: 12769
---

On Windows with GHC 9.4 or later, Cabal now writes the response files it
passes to `ar` and `ld` in UTF-8, which is what the LLVM tools that GHC ships
read. Before, they were written in the code page, so a library failed to build
in a directory with a non-ASCII character such as `é`, and could not be written
at all for a character outside the code page. On other systems the files are
written in the file system encoding, so that file names which the locale can't
decode reach the tools unchanged.
