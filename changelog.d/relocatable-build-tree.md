---
synopsis: Reuse a copied build tree for packages in subdirectories
packages: [cabal-install]
prs: 12145
issues: 12137
---

The build directory of a package in a subdirectory of the project was an
absolute path. When the project and its build tree were copied to another
directory, GHC saw changed flags and recompiled the whole package.

The path is now relative to the package directory, so GHC reuses the existing build.
The path stays absolute if the package directory is behind a symbolic link.
