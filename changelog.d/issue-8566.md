---
synopsis: Clearer error message for an invalid `--constraint` argument
packages: [cabal-install]
prs: 12706
issues: [8566]
---

The error for an invalid `--constraint` argument is now easier to understand:

- It shows the text that cabal could not parse.
- It no longer shows the internal parser name `"<eitherParsec>"`.
- It explains the syntax of a constraint and gives examples. For example, a
  constraint such as `ghc:installed` is invalid. The package name and the
  constraint are separated by a space, as in `ghc installed`.

The parser of a constraint also lists all the words that are valid at the place
of the error, for example `"installed"`, `"source"`, `"test"` and `"bench"`.
Before, it listed only the last one. This also applies to the `constraints`
field of a project file.
