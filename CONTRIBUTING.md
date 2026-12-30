# Contributing to Cabal

## The fortnightly meeting

We have a dev call every 2 weeks at https://meet.jit.si/FavourableEvilsAnnounceAppallingly. All contributors and potential contributors are welcome.


## Issue triage [![Open Source Helpers](https://www.codetriage.com/haskell/cabal/badges/users.svg)](https://www.codetriage.com/haskell/cabal)

You can contribute by triaging issues, which may include reproducing bug reports or asking for vital information such as version numbers or reproduction instructions. If you would like to start triaging issues, one easy way to get started is to [subscribe to cabal on CodeTriage](https://www.codetriage.com/haskell/cabal).


## Building Cabal for hacking

If you use the `cabal` executable from the latest version of the
[cabal-install](https://hackage.haskell.org/package/cabal-install) package
published on Hackage, it is sufficient to run:

```
$ cabal build cabal
```

If you have trouble building the testsuite for this initial build, try building
with the release project that excludes this testsuite:

```
$ cabal build cabal --project-file=cabal.release.project
```

> [!NOTE]
> The default `cabal.project` is picked up implicitly as if the
> `--project-file=cabal.project` explicit option had been given.

For developing, we recommend using the locally built version of `cabal`, the
executable, if only because one of the released versions available may be
lacking a fix. This can be installed:

```
$ cabal install cabal-install:exe:cabal --overwrite-policy=always
```

It can be run without first installing it with `cabal run cabal --` followed by
its own arguments, as shown here for `build --help`:

```
$ cabal run cabal -- build --help
```

> [!NOTE]
> If you're using Nix, you might find it convenient to work within a shell that has the following `Cabal` development dependencies:
> ```bash
> $ nix-shell -p cabal-install ghc ghcid pkg-config zlib.dev # incomplete
> ```
> One dependency that we left out in the above command is `haskellPackages.fourmolu_0_12_0_0` which would need to be installed manually.
> A Nix flake developer shell with these dependencies is also available, supported solely by the community, through the command `nix develop github:yvan-sraka/cabal.nix`.

The location of your build products will vary depending on which version of
cabal-install you use to build; see the documentation section
[Where are my build products?](http://cabal.readthedocs.io/en/latest/nix-local-build.html#where-are-my-build-products)
to find the binary (or just run `find -type f -executable -name cabal`).

Here are some other useful variations on the commands:

```
$ cabal build Cabal                  # build library only
$ cabal build Cabal-tests:unit-tests # build Cabal's unit test suite
$ cabal build cabal-tests            # etc...
```

## Running tests

There are two ways to run tests: in CI with GitHub actions and locally with
`./validate.sh`.

### Using GitHub Actions

If you are not in a hurry, the most convenient way to run tests on Cabal
is to make a branch on GitHub and then open a pull request; our
continuous integration service on GitHub Actions builds and
tests your code.  Title your PR with WIP so we know that it does not need
code review.

Some tips for using GitHub Actions effectively:

* GitHub Actions builds take a long time.  Use them when you are pretty
  sure everything is OK; otherwise, try to run relevant tests locally
  first.

* If you are only changing documentation in the `docs/` subdirectory,
  or if you change `README.md` or `CONTRIBUTING.md`, then we only run a
  small subset of the CI jobs. You can therefore open small PRs with
  improvements to the documentation without feeling guilty about wasted
  resources!

* Watch over your jobs on the [GitHub Actions website](http://github.org/haskell/cabal/actions).
  If you know a build of yours is going to fail (because one job has
  already failed), be nice to others and cancel the rest of the jobs,
  so that other commits on the build queue can be processed.

### How to debug a failing CI test

One of the annoying things about running tests on CI is when they
fail, there is often no easy way to further troubleshoot the broken
build.  Here are some guidelines for debugging continuous integration
failures:

1. Can you tell what the problem is by looking at the logs?  The
   `cabal-testsuite` tests run with `-v` logging by default, which
   is dumped to the log upon failure; you may be able to figure out
   what the problem is directly this way.

2. Can you reproduce the problem by running the test locally?
   See the next section for how to run the various test suites
   on your local machine.

3. Is the test failing only for a specific version of GHC, or
   a specific operating system?  If so, try reproducing the
   problem on the specific configuration.

4. Is the test failing on a GitHub Actions per-GHC build?
   In this case, if you click on "Branch", you can get access to
   the precise binaries that were built by GitHub Actions that are being
   tested.  If you have an Ubuntu system, you can download
   the binaries and run them directly.

If none of these let you reproduce, there might be some race condition
or continuous integration breakage; please file a bug.

### Running tests locally

The [`./validate.sh`](./validate.sh) script runs all the test suites. It takes
various options to restrict the test suites it runs; use `--help` to list them.

To run tests locally with `cabal`, you will need to know the
name of the test suite you want.  Cabal and cabal-install have
several.  Also, you'll want to read [Where are my build products?](http://cabal.readthedocs.io/en/latest/nix-local-build.html#where-are-my-build-products)

The most important test suite is `cabal-testsuite`: most user-visible
changes to Cabal should come with a test in this framework.  See
[cabal-testsuite/README.md](cabal-testsuite/README.md) for more
information about how to run tests and write new ones.  Quick
start: use `cabal-tests` to run `Cabal` tests, and `cabal-tests
--with-cabal=/path/to/cabal` to run `cabal-install` tests
(don't forget `--with-cabal`! Your cabal-install tests won't
run without it).

There are also other test suites:

* `Cabal-tests:unit-tests` are small, quick-running unit tests
  on small pieces of functionality in Cabal.  If you are working
  on some utility functions in the Cabal library you should run this
  test suite.

* `cabal-install:unit-tests` are small, quick-running unit tests on
  small pieces of functionality in cabal-install.  If you are working
  on some utility functions in cabal-install you should run this test
  suite.

* `cabal-install:long-tests` are QuickCheck tests on
  cabal-install's dependency solver, VCS, and file monitoring code.
  If you are working on the solver you should run this test suite.

* `cabal-install:integration-tests2` are integration tests on some
  top-level API functions inside the `cabal-install` source code.

For these test executables, `-p` which applies a regex filter to the test
names. When running `cabal-install` test suites, one need only use `cabal test` or
`cabal run <test-target>` in order to test locally.

## Using Haskell Language Server

[Haskell Language Server][hls] (HLS) works on this repository as it is, with
the default project, `cabal.project`. There is nothing to configure beyond
having an HLS that matches the `ghc` on your `PATH`, and a `cabal` on your
`PATH` that is cabal-install 3.18 or later, which the default project needs
because of the custom setup of `cabal-testsuite`. HLS loads the components for
the files you open as you open them, using [hie-bios][hie-bios] to ask
`cabal repl` how to build them.

To check the setup from the command line, run HLS on a file. It loads the file
the same way as it would in an editor and reports what it found:

```
$ haskell-language-server-9.14.1 cabal-install/main/Main.hs
...
Completed (1 file worked, 0 files failed)
```

The first load takes a few minutes while hie-bios builds the dependencies into
its own build directory, under `~/.cache/hie-bios`, leaving `dist-newstyle`
alone. After that, loading takes about a minute.

> [!WARNING]
> HLS shares that build directory with the Haskell debugger, and with any other
> HLS working on the same checkout, and they do not coordinate. Two of them
> building there at once fail with errors renaming `.o.tmp` files. Wait for one
> to finish loading before starting the other.

[hls]: https://haskell-language-server.readthedocs.io/

## Using the Haskell Debugger

We can debug `cabal` with the [Haskell debugger][hdb] to set breakpoints, step
through, and watch variables. This can be done from the command line or within
any editor that supports the [Debug Adapter Protocol][debug-protocol], such as
VS Code.

To get set up:

1. Install `hdb`. It needs GHC 9.14 or later, and the `ghc` on your `PATH` when
   you run `hdb` has to be the version `hdb` was built with.

2. Make sure the `cabal` on your `PATH` is cabal-install 3.18 or later, which
   the default project needs because of the custom setup of `cabal-testsuite`.
   `hdb` uses [hie-bios][hie-bios] to find out how to load the project and
   hie-bios in turn runs `cabal repl --with-repl`.

There is nothing to configure in this repository. `hdb` loads the default
project, `cabal.project`, with every component of every package, so breakpoints
can be set anywhere in our own code.

[hdb]: https://well-typed.github.io/haskell-debugger/
[debug-protocol]: https://microsoft.github.io/debug-adapter-protocol/
[hie-bios]: https://github.com/haskell/hie-bios

### Debugging from the Command Line

Run `hdb` from the root of the repository, giving it the file with `main` in it
and, after `--`, the arguments for `cabal`:

```
$ hdb cabal-install/main/Main.hs -- --version
```

Each time it starts, `hdb` loads all of the components as bytecode, more than
600 modules. Expect this to take a minute or two and several gigabytes of
memory. The first time, `hie-bios` also builds the dependencies into its own
build directory, under `~/.cache/hie-bios`, leaving `dist-newstyle` alone.

Once loaded, set breakpoints by file and line, with the path relative to the
root of the repository, and then `run`:

```
(hdb) break cabal-install/src/Distribution/Client/Main.hs 323
(hdb) run
Stopped at breakpoint
(hdb) variables
_result : IO () = <fn> :: IO ()
args : [String] = [...]
  0 : [Char] = "--version"
(hdb) next
(hdb) continue
cabal-install version 3.19.0.0
compiled using version 3.19.0.0 of the Cabal library
(hdb) exit
```

The `cabal` being debugged runs in the root of the repository. To have it work
on another project, use `--project-dir`:

```
$ hdb cabal-install/main/Main.hs -- build all --dry-run --project-dir=/path/to/project
```

> [!TIP]
> If a breakpoint is not hit, check that `cabal` has not skipped that work.
> For instance, the solver does not run when the project already has an
> up-to-date plan. If `hdb` fails to start, add `-v 3` to see what hie-bios
> and `cabal repl` are doing.

> [!TIP]
> Each time it stops or evaluates an expression, `hdb` repeats some warnings
> from GHC, such as `<interactive>:1:1: warning: [GHC-15328] [-Wdeprecations]`.
> Add `--extra-ghc-args=-w` before the file with `main` in it to silence these.

### Debugging from VS Code

Install the [Haskell Debugger
extension](https://marketplace.visualstudio.com/items?itemName=Well-Typed.haskell-debugger-extension)
and start VS Code from a shell that has the right `ghc` and `hdb` on its
`PATH`. Then add a configuration to `.vscode/launch.json`, changing `entryArgs`
to the arguments for `cabal`:

```json
{
  "version": "0.2.0",
  "configurations": [
    {
      "type": "haskell-debugger",
      "request": "launch",
      "name": "cabal --version",
      "projectRoot": "${workspaceFolder}",
      "entryFile": "cabal-install/main/Main.hs",
      "entryPoint": "main",
      "entryArgs": ["--version"],
      "extraGhcArgs": ["-w"]
    }
  ]
}
```

The `-w` in `extraGhcArgs` keeps the debug console free of the warnings GHC
would otherwise repeat each time the debugger stops or evaluates an expression.

### Debugging a Test Suite

To debug a test suite, give `hdb` the file with the `main` of the test suite
and the arguments for the test suite. Where we would run a test with:

```
$ cabal run cabal-install:test:unit-tests -- --pattern simpleTest1
```

The equivalent for debugging that test is:

```
$ hdb cabal-install/tests/UnitTests.hs -- --pattern simpleTest1
```

> [!NOTE]
> A test suite ends by exiting with an exit code, which is an exception that
> the debugger reports as uncaught. So when all tests pass, expect to see
> `ExitSuccess`, and from VS Code:
>
> ```
> Uncaught exception of type SomeException was thrown!
> ExitSuccess
> ```
>
> This goes to the debug console. The output of the test suite itself, with the
> results of the tests, can be seen in the terminal window.

A test suite runs in the root of the repository, not in the directory of its
package.  Some tests read or write files relative to the directory of their
package. To run a test suite from there with the command line debugger, start
`hdb` in the package directory, with paths relative to the package for the file
with `main` and for breakpoints:

```
$ cd cabal-install
$ hdb tests/UnitTests.hs -- --pattern simpleTest1
(hdb) break tests/UnitTests.hs 32
```

`hdb` has no setting for the working directory of the program being debugged.
When it is started from an editor, the way to change directory is to stop at a
breakpoint on the first line of `main` and evaluate this, in the debug console
for VS Code, before continuing:

```
System.Directory.setCurrentDirectory "cabal-install"
```

## Running other checks locally

Various other checks done by CI can be run locally to make sure your code doesn't
fail annoyingly once you push it. `make checks` will do these checks. The list of
checks is expected to grow over time, to make it easier to avoid CI turnaround on
simple problems.

## API diff

CI runs an informational "Check API" job (`.github/workflows/check-api.yml`) on
every pull request. Using [packdiff](https://github.com/composewell/packdiff),
it computes the public API diff of `Cabal-syntax`, `Cabal`, `cabal-install`,
`cabal-install-solver` and `Cabal-hooks` between the merge base of the PR and
its head, and prints it in the job log and the job summary.

The job fails if the API changed and the PR adds no changelog entry under
`changelog.d/` (see the PR template checklist); with a changelog entry it
passes, while still showing the diff in the summary.

> [!NOTE]
> `packdiff` literally runs `git checkout` on both revisions.
>
> `packdiff` derives its output from the haddock hoogle files, so it does not cover `other-modules`.

To run the same diff locally:

```console
$ make api-install                               # once; installs the pinned version of packdiff
$ make api-diff                                  # all library packages, against origin/master
$ make api-diff PKG=Cabal-syntax API_BASE=3.14   # one package, against a branch/tag
```

## QA Notes

Manual Quality Assurance (QA) is performed to ensure that the changes impacting
the command-line interface, whether adding or modifying a behaviour,
are tested before being released. This allows us to catch UX regressions and put
a human perspective into testing.

Contributions that touch `cabal-install` are expected to include notes for the QA team.
They are a description of an expected result upon calling `cabal-install` with certain parameters,
and should be written in the body of the ticket or PR under their own heading, like this:

```markdown
## QA Notes

Calling `cabal haddock-project` should produce documentation for the whole
cabal project with the following defaults enabled:
* Documentation lives in ./haddocks
* The file `./haddocks/index.html` should exist
```

Manual QA is not expected to find every possible bug, but to really challenge the assumptions of the contributor, and to verify that their own testing
of their patch is not influenced by their setup or implicit knowledge of the system.

## LLM Policy

If you write your PR using LLMs, you must add the `ai-assisted` label.

Additionally, please edit the pull request to remove verbosity.
Good documentation, release notes, comments are clear and concise.

We acknowledge the dangers and promises of LLMs, and share the nuanced view
and many of the practical recommendations that the Haskell community expressed
in the [GHC Policy on LLM contributions](https://gitlab.haskell.org/ghc/ghc/-/wikis/contributing/AI).

## Code Style

We use automated formatting, checked in the CI process, to enforce a unified
style across the code bases and include these makefile targets to help with
formatting:

* `make style` - Format the `Cabal`, `Cabal-syntax` and `cabal-install` directories.
* `make style-modified` - Format files modified in the current tree.
* `make style-commit COMMIT=<ref>` - Format files modified between HEAD and the given reference.

> [!NOTE]
> We use `fourmolu-0.12.0.0` for formatting. If installing it with `cabal
> install`, please make sure to use a version of `GHC >= 9.2.1 && < 9.8`.
> Its requirement of `GHC2021` sets the lower bound, and its reliance on
> `ghc-lib-parser` sets the upper bound on GHC versions. A command for
> installing it this way is:
>
> ```
> $ cabal install fourmolu-0.12.0.0 --overwrite-policy=always --ignore-project
> ```

> [!Tip]
> If you have multiple versions of GHC installed with `ghcup`, a series-specific
> GHC can be used by adding an option of `--with-compiler=ghc-x.y` (for the
> latest installed `x.y.z` version in the `x.y` series) or an option of
> `--with-compiler=ghc-x.y.z` to the above install command.
>
> ```
> $ ghc --numeric-version
> 9.10.1
>
> $ ghc-9.6 --numeric-version
> 9.6.6
>
> $ ghc-9.4.8 --numeric-version
> 9.4.8
> ```
>
> If not using the `--with-compiler` option then the system `ghc` version should
> be one in the `ghc-9.2`, `ghc-9.4` or `ghc-9.6` series when installing
> `fourmolu`.

> [!WARNING]
> If you have need of another `fourmolu` version for other work and want to
> switch between versions then your options are reinstalling or using a nix shell
> or something similar. It is not yet possible to specify development
> environment tools within a package with different constraints on dependencies,
> see [issue-9230][issue-9230].

[issue-9230]: https://github.com/haskell/cabal/issues/9230

## Code Linting

We check for HLint warnings and suggestions in CI. Where possible, configuration
is all kept in one place, in [.hlint.yaml](/.hlint.yaml).

The `make lint` recipe is `hlint -j .` but if checking a single file, it is
quicker to `hlint <.../filename.hs>`. It is possible to have HLint do the
refactoring itself with:

[^rel-path-file]: Where `.../` is the elided path to the file.

```
$ hlint --refactor --refactor-options=--inplace <.../filename.hs>
```

> [!NOTE]
> We use `hlint-3.10` for linting. As of writing, this compiles with `ghc-9.12`
> but not with `ghc-9.14`.
>
> ```
> $ cabal install hlint-3.10 --overwrite-policy=always --ignore-project --with-compiler=ghc-9.12
> $ cabal install apply-refact --overwrite-policy=always --ignore-project
> ```
>
> Use of `hlint --refactor` has some gotchas. It obliterates `-XCPP`
> conditionals, duplicates comments and sometimes does nothing. Its refactoring is
> not recursive. Any linting failures it introduces will not be fixed until it
> is run again.

### Notes

Longer explanations in the source go in Notes, in the style GHC uses. A Note is
a comment headed by `Note [Some name]` with a rule of tildes under the heading,
and any other `Note [Some name]` in the tree refers to it, usually as
`See Note [Some name]`, or `See Note [Some name] in Some.Module` when the Note
is in another module.

```haskell
{- Note [Some name]
~~~~~~~~~~~~~~~~~~~
The explanation.
-}
```

CI checks the Notes in the Haskell sources. Every reference must name a Note
that exists, a reference must not leave out the word Note, and no Note may be
defined twice. Locally that check is `make lint-notes`, which prints a count of
the files, Notes and references when it passes. The same tool lists the Notes
and their references with
`cabal run --project-file=cabal.meta.project lint-notes -- defs`, or `refs`,
`unreferenced` or `dump`. The tool has golden tests in
`cabal-dev-scripts/tests/lint-notes`, run with `make lint-notes-tests`.


## Whitespace Conventions

We use automated whitespace convention checking. Violations can be fixed by
running [fix-whitespace](https://hackage.haskell.org/package/fix-whitespace). If
you push a fix of a whitespace violation, please do so in a _separate commit_. For convenience,
`make whitespace` will show violations and `make fix-whitespace` will fix them, if the
`fix-whitespace` utility is installed.

## Other Conventions

* Format your commit messages [in the standard way](https://chris.beams.io/posts/git-commit/#seven-rules).

* A lot of Cabal does not have top-level comments.  We are trying to
  fix this.  If you add new top-level definitions, please Haddock them;
  and if you spend some time understanding what a function does, help
  us out and add a comment.  We'll try to remind you during code review.

* If you do something tricky or non-obvious, add a comment.

* For local imports (Cabal module importing Cabal module), import lists
  are NOT required (although you may use them at your discretion.)  For
  third-party and standard library imports, please use either qualified imports
  or explicit import lists.

* You can use basically any GHC extension supported by a GHC in our
  support window, except Template Haskell, which would cause
  bootstrapping problems in the GHC compilation process.

* `Cabal` has its own Prelude, in `Distribution.Compat.Prelude`,
  that provides a compatibility layer and exports some commonly
  used additional functions. Use it in all new modules.

* As far as possible, please do not use CPP. If you must use it,
  try to put it in a `Compat` module, and minimize the amount of code
  that is enclosed by CPP.  For example, prefer:
  ```
  f :: Int -> Int
  #ifdef mingw32_HOST_OS
  f = (+1)
  #else
  f = (+2)
  #endif
  ```

  over:
  ```
  #ifdef mingw32_HOST_OS
  f :: Int -> Int
  f = (+1)
  #else
  f :: Int -> Int
  f = (+2)
  #endif
  ```

## Adding or changing a `.cabal` file format field

Any change that lets a `.cabal` file express something a previously released
`Cabal` could not parse (or would parse with different semantics) **must** be
guarded behind `cabal-version`. Otherwise an older `Cabal`/`cabal-install`
silently accepts the field and does the wrong thing, or a newer field leaks
into a package that claims an old `cabal-version`. This is the class of bug
described in [#9331](https://github.com/haskell/cabal/issues/9331): features
that influence generated files (`Paths_*.hs`, `cabal_macros.h`, autogen
sources, …) are especially dangerous when ungated.

The mechanism is the `CabalSpecVersion` enum in
`Cabal-syntax/src/Distribution/CabalSpecVersion.hs`. The full checklist when
introducing a new field (or otherwise changing the accepted syntax):

1. **Make sure a `CabalSpecVersion` constructor exists for the next
   *unreleased* spec version.** Published spec versions track even `Cabal`
   library versions (3.14, 3.16, 3.18, …); odd versions (e.g. 3.17) are
   unreleased development branches. New features land under the next *even*
   version that has not shipped yet — so if the library is at `3.17.x` the new
   field belongs to `CabalSpecV3_18`.

   If that constructor does not yet exist, add it. **Adding a constructor to
   `CabalSpecVersion` is an API-breaking change and requires a major version
   bump** of `Cabal-syntax` (and, transitively, its reverse dependencies).
   When you add a constructor, also extend the total functions that pattern
   match on it: `showCabalSpecVersion`, `cabalSpecFromVersionDigits`,
   `cabalSpecToVersionDigits`, and `cabalSpecVersionToSPDXListVersion` in
   `Cabal-syntax/src/Distribution/SPDX/LicenseListVersion.hs`.

2. **Bump `cabalSpecLatest`** (in the same module) to that constructor, in the
   *same change* that adds it. The constructor and `cabalSpecLatest` should
   never drift apart: a constructor for an unreleased spec version that is not
   yet `cabalSpecLatest` is a latent bug. (As of this writing the tree is in
   exactly that state — `CabalSpecV3_18` was added this cycle for the
   `build-type: Make` removal, but `cabalSpecLatest` was left at
   `CabalSpecV3_16` — which is why new fields were misgated. If you add a
   field now, also fix the bump.)

3. **Gate the field in the grammar.** In
   `Cabal-syntax/src/Distribution/PackageDescription/FieldGrammar.hs` mark the
   field with `availableSince <Constructor> <default>`.

   The second argument has the field's own type (see
   `Distribution.FieldGrammar.Class`): it is the value the field takes in a
   package declaring an older `cabal-version`, i.e. the behaviour that was in
   effect before the field existed. For list-valued fields that is `[]`, for
   optional fields `Nothing`, and for enumerations the constructor matching
   the old behaviour — e.g. `availableSince CabalSpecV3_0
   LibraryVisibilityPrivate` and `availableSince CabalSpecV2_0
   ExecutablePublic`.

   > ⚠️ Use the **same literal constructor you set `cabalSpecLatest` to in
   > step 2** (e.g. `availableSince CabalSpecV3_18 []`) — **not** the name
   > `cabalSpecLatest`. `cabalSpecLatest` is bumped on every new spec version,
   > so writing the name would retroactively (and wrongly) move the field's
   > introduction version forward each time the spec advances. Hard-code the
   > value; it must stay pinned to the version in which the field actually
   > appeared.

   Picking an *already published* version here (as an earlier draft of the
   `autogen-cmm-sources` field did, by annotating it `CabalSpecV3_16`) defeats
   the purpose: shipped `Cabal`s claiming that version do not understand the
   field.

4. **Add the corresponding spec-version check.** The grammar's
   `availableSince` is not the only gate — `cabal check` independently reports
   fields used below their introduction version. Add a `checkSpecVer
   <Constructor> …` (or equivalent) for the new field in
   `Cabal/src/Distribution/PackageDescription/Check/Target.hs` (see the
   `checkCVSources` / `checkSpecVer` uses there), so that using the field with
   an older `cabal-version` produces a diagnostic instead of silently building.

5. **Document the change** in `doc/file-format-changelog.rst` under the
   matching `cabal-version: X.Y` heading, and add a `changelog.d/` entry.

If you are only loosening or extending an existing field's syntax (not adding
a brand-new field), the same versioning discipline applies: bump the spec
version and gate the new behaviour behind it.

## Proposal Process

For larger changes which require additional discussion or consensus building,
the [proposal process](proposals.md) can be used. Proposals are discussed in
the [`cabal-proposals`](http://github.com/haskell/cabal-proposals) repository.

When does a change require a proposal?

* Bug fixes or small improvements do not require proposals.
* Improving features which already see wide agreement does not require
  proposals (for example, migrating existing commands from v1- to v2-).
* Larger features should be first discussed on a proposal (for example, a new
  command, Hooks, private dependencies).
* Significant changes to existing behaviour should be discussed on proposals.

In general, most changes do not require proposals, developers are trusted to
use their judgement about when seeking a broader consensus is necessary.


## GitHub Ticket Conventions

Each major `Cabal`/`cabal-install` release (e.g. 3.4, 3.6, etc.) has a
corresponding GitHub Project and milestone. A ticket is included in a release's
project if the release managers are tentatively planning on including a fix for
the ticket in the release, i.e. if they are actively seeking someone to work on
the ticket.

By contrast, a ticket is milestoned to a given release if we are open to
accepting a fix in that release, i.e. we would very much appreciate someone
working on it, but are not committing to actively sourcing someone to work on
it.

## GitHub Pull Request Conventions

Every (non-backport) pull request has to go through a review and get 2
approvals. After this is done, the author of the pull request is expected to add
any final touches they deem important and put the `merge me` label on the pull
request. If the author lacks permissions to apply labels, they are welcome to
explicitly signal the merge intent on the discussion thread of the pull request,
at which point others (e.g., reviewers) apply the label. Merge buttons are
reserved for exceptional situations, e.g., CI fixes being iterated on or
backports/patches that need to be expedited for a release.

Currently there is a 2 day buffer for potential extra feedback between the last
update of a pull request (e.g. a commit, a rebase, an addition of the `merge me`
label) and the moment the Mergify bot picks up the pull request for a merge.

If your pull request consists of several commits, consider using `squash+merge
me` instead of `merge me`: the Mergify bot will squash all the commits into one
and concatenate the commit messages of the commits before merging.

The Mergify bot also sets three status labels on open pull requests and removes
them when they no longer apply:

* "👻 haunting the review queue", marks a stale pull request that has had no
  reviews. These pull requests are [where help is most needed][label-ghost].
* "1️⃣ more approval needed", marks a pull request with one of the two required
  approvals and no changes requested. These are [the quickest to get over the
  line][label-one].
* "🧵 loose review threads", marks a pull request with review threads that are
  not yet resolved.

[label-ghost]: https://github.com/haskell/cabal/pulls?q=is%3Apr+is%3Aopen+label%3A%22%3Aghost%3A+haunting+the+review+queue%22
[label-one]: https://github.com/haskell/cabal/pulls?q=is%3Apr+is%3Aopen+label%3A%22%3Aone%3A+more+approval+needed%22


### Pull Requests & Issues

A pull request *fixes* a problem that is *described* in an issue. Make sure to
file an issue before opening a pull request. In the issue you can illustrate
your proposed design, UX considerations, tradeoffs etc. and work them out with
other contributors. The PR itself is for implementation.

If a PR becomes out of sync with its issue, go back to the issue, update
it, and continue the conversation there. Telltale signs of an issue and PR diverging
are, for example: the PR growing bigger in scope; lengthy discussions
about things that are *not* implementation choices; a change in design.

If your PR is trivial you can omit this process (but explain in the PR why you
think it does not warrant an issue). Feel free to open a new issue (or new
issues) when appropriate.


### Pull request size

Keep your pull requests small, write one pull request per feature, make
the content of the pull request match the title of the pull request.

As mentioned above, your pull request needs to be reviewed by two other
contributors. Large pull requests are daunting to inspect, and the
back-and-forth between the author and reviewer can get frustrating and
difficult to follow.

Split your pull requests into multiple ones if possible (e.g. a refactor
and a feature implementation should go in two different pull requests).
This is *especially* important when we decide to backport a pull request
(be it fix or a feature).

Thorough reviews mean fewer regressions, keeping your pull requests small
will improve Cabal codebase quality.


### Pull requests for `gh` users

Are you a [`gh`](https://cli.github.com/) (GitHub’s official command line tool)
user? Input this command to create a pull request:

```
gh pr create --template pull_request_template.md
```

This way you will not erase the
[PR template](.github/pull_request_template.md)
all contributors use.


## Changelog

Anything that changes `cabal-install:exe:cabal`, changes exports from library
modules, or changes behaviour of functions exported from packages published to
hackage is a <a id="user-visible-change">user-visible change</a>. Raising the
lower bound on `base` is most definitely a user-visible change because it
excludes versions of GHC from being able to build these packages.

When opening a pull request with a user-visible change, you should write one
changelog entry (or more in case of multiple independent changes). The
information will end up in our release notes.

Changelogs for the next release are stored in the `changelog.d` directory.
The files follow a simple key-value format similar to the one for `.cabal` files.
Free-form text fields (`synopsis` and `description`) allow Markdown markup — please,
use markup to make our release notes more readable.

Here's an example:

```cabal
synopsis: Add feature xyz
packages: cabal-install
prs: #0000
issues: #0000 #0000
significance: significant

description: {

- Detail number 1
- Detail number 2

}
```

Changelogs may also be written in "markdown-frontmatter" format. This is useful
if your description contains braces, which must be escaped with backslashes in
`.cabal` file format. Another benefit of using an `.md` extension with your
changelog is that it will be checked for typos.

The front matter is in YAML syntax, not `.cabal` file syntax, and the file
_must_ begin with a line containing only hyphens.

```markdown
---
synopsis: Add feature xyz
packages: [cabal-install]
prs: 0000
issues: [0000, 0000]
significance: significant
---

- Detail number 1
- Detail number 2

```
The package list must be enclosed in square brackets and comma-separated, but this
isn't needed for `prs` or `issues`; those are free-form and any YAML syntax will
be accepted. Note that the number signs on PR and issue numbers are required in
`.cabal` file syntax, but won't work in markdown-frontmatter syntax because they
signify comments in YAML.

Only the `synopsis` and `prs` fields are required, but you should also set the others where applicable.

| Field          | Description                                                                                                        |
| -----          | -----------                                                                                                        |
| `synopsis`     | Brief description of the change. Often just the pr title.                                                          |
| `description`  | Longer description, with a list of sub-changes. Not needed for small/atomic changes.                               |
| `packages`     | Packages affected by the change (`cabal-install`, `Cabal`...). Omit if it's a non-package change.                  |
| `prs`          | Space-separated hash-prefixed pull request numbers containing the change (usually just one).                       |
| `issues`       | Space-separated hash-prefixed issue numbers that the change fixes/closes/affects.                                  |
| `significance` | Set to `significant` if the change is significant, that is if it warrants being put near the top of the changelog. |

You can find a large number of real-world examples of changelog files
[here](https://github.com/haskell/cabal/tree/bc83de27569fda22dbe1e10be1a921bebf4d3430/changelog.d).

At release time, the entries will be merged with
[this tool](https://github.com/fgaz/changelog-d).

In addition, if you're changing the `.cabal` file format specification you should
add an entry in `doc/file-format-changelog.rst`.

### Is my change `significant`?

Use your best judgement and if unsure ask the
[maintainers](MAINTAINERS.md).
If your PR fixes a specific ticket, how busy was the discussion there?
A new command or option most likely warrants a `significance: significant`
tag, as do command line changes that disrupt the workflow of many users or
API changes that require substantial updates for downstream users.

Put yourself in the shoes of the user: would you appreciate seeing this
change highlighted in the announcement post or release notes overview? If
so, add `significance: significant`.


## Communicating

There are a few main venues of communication:

* Most developers subscribe to receive messages from [all issues](https://github.com/haskell/cabal/issues); issues can be used to [open discussion](https://github.com/haskell/cabal/issues?q=is%3Aissue+is%3Aopen+custom+label%3A%22type%3A+discussion%22).  If you know someone who should hear about a message, CC them explicitly using the @username GitHub syntax.

* For more organizational concerns, the [mailing
  list](http://www.haskell.org/mailman/listinfo/cabal-devel) is used.

* Many developers idle on `#hackage` on [`irc.libera.chat`](https://libera.chat). The `#ghc` channel is also a decently good bet.
  * You can join the channel using a web client, even anonymously: https://web.libera.chat/#hackage
  * Alternatively you can join it using [matrix](https://matrix.org/): https://matrix.to/#/#hackage:matrix.org


## Preview Releases

We make preview releases available to facilitate testing of development builds.

Artifacts can be found on the [`cabal-head` release page](https://github.com/haskell/cabal/releases/tag/cabal-head).
The Build and release CI pipeline generates tarballs with a `cabal` executable. The executable gets uploaded to this release by the pipelines that run on `master`.

We currently make available builds for:
  - Linux, dynamically linked (requiring `zlib`, `gmp`, `glibc`)
  - Linux, statically linked
  - MacOS
  - Windows

The statically linked Linux executables are built using Alpine.
To reproduce these locally, set up an Alpine build environment using GHCup,
and then build by calling `cabal build cabal-install --enable-executable-static`.


## API Documentation

Auto-generated API documentation for the `master` branch of Cabal is automatically uploaded here: http://haskell.github.io/cabal-website/doc/html/Cabal/.


## Hackage Revisions

We are reactive rather than proactive with revising bounds on our dependencies
for code already released on Hackage. If you would benefit from a version bump,
please, open a ticket and get familiar with
[our revision policy](https://github.com/haskell/cabal/issues/9531#issuecomment-1866930240).
You should ensure that the bump is harmless remains with you, but we will test in our CI
before making the revision.
