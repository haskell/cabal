---
synopsis: Predictable precedence of package configuration
packages: [cabal-install]
prs: 12556
---

The configuration of a package is now combined from the configuration sources
in a single order:

- A later source takes precedence over an earlier one: the user-wide
  configuration file, then `cabal.project` (with the files it imports),
  `cabal.project.freeze`, `cabal.project.local`, and finally the command line.
  The project configuration of a script comes after the user-wide
  configuration file and before the command line.
- Within one source, the most specific setting takes precedence: a
  `package <name>` stanza over the top level, and the top level over
  `package *`.

Previously, a `package <name>` stanza took precedence over all top-level
settings wherever they were given, so that it could not be overridden from the
command line, nor by `cabal.project.local` (e.g. as written by
`cabal configure`).

The options that are search paths (`extra-prog-path`, `extra-lib-dirs`,
`extra-lib-dirs-static`, `extra-include-dirs` and `extra-framework-dirs`) list
the directories of the setting with the highest precedence first, so that they
are searched first.

Flags given both at the top level and in a `package` stanza are now combined in
the same way, instead of being passed to the solver as separate constraints, so
that contradictory values no longer make the plan unsolvable.

Top-level `flags` are now only applied to the local packages, like the other
top-level settings. Previously, the solver also applied them to the other
packages of the project (e.g. `extra-packages` and `source-repository-package`
entries), although these packages were then configured without them.
