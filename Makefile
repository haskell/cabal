.PHONY: phony
  # Adding dependency "phony" is like declaring a target as ".PHONY":
  # See https://www.gnu.org/software/make/manual/html_node/Force-Targets.html

CABALBUILD := cabal build
CABALRUN   := cabal run

CABAL_DOCTEST := cabal doctest
REPL_WITH_DOCTEST := cabal repl --with-compiler=doctest --build-depends=QuickCheck --verbose=0 --repl-options='-w -Wdefault -Wno-inconsistent-flags'

# default rules

.PHONY: all
all: help-banner exe lib ## Build the Cabal libraries and cabal-install executables.

.PHONY: lib
lib: ## Builds the Cabal libraries.
	$(CABALBUILD) Cabal:libs

.PHONY: exe
exe: ## Builds the cabal-install executables.
	$(CABALBUILD) cabal-install:exes

.PHONY: init
init: ## Set up git hooks and ignored revisions.
	@git config core.hooksPath .githooks
	## TODO

# NOTE: Keep this in sync with `.github/workflows/format.yml`, and sorted alphabetically.
FORMAT_DIRS := \
	Cabal \
	Cabal-syntax \
	Cabal-tests/exes \
	cabal-install \
	cabal-testsuite/src \
	cabal-validate

FORMAT_DIRS_TODO := \
	Cabal-QuickCheck \
	Cabal-described \
	Cabal-hooks \
	Cabal-tests \
	Cabal-tree-diff \
	bootstrap \
	buildinfo-reference-generator \
	cabal-benchmarks \
	cabal-dev-scripts \
	cabal-install-solver \
	cabal-testsuite/main \
	cabal-testsuite/static \
	solver-benchmarks

.PHONY: check
check:
	@cd Cabal && cabal check | grep -q "No errors or warnings could be found in the package."
	@cd cabal-install && cabal check | grep -q "No errors or warnings could be found in the package."
	@cd Cabal-syntax && cabal check | grep -q "No errors or warnings could be found in the package."
	@cd Cabal-hooks && cabal check | grep -q "No errors or warnings could be found in the package."
	@cd hooks-exe && cabal check | grep -q "No errors or warnings could be found in the package."
	@cd cabal-install-solver && cabal check | grep -q "No errors or warnings could be found in the package."

.PHONY: style-todo
style-todo: ## Configured for fourmolu, avoiding GHC parser failures.
	@fourmolu -q $(FORMAT_DIRS_TODO) > /dev/null

.PHONY: style
style: ## Run the code styler.
	@fourmolu -q -i $(FORMAT_DIRS)

.PHONY: style-modified
style-modified: ## Run the code styler on modified files.
	@git ls-files --modified $(FORMAT_DIRS) \
		| grep '.hs$$' | xargs -P $(PROCS) -I {} fourmolu -q -i {}

.PHONY: style-commit
style-commit: ## Run the code styler on the previous commit.
	@git diff --name-only HEAD $(COMMIT) -- $(FORMAT_DIRS) \
		| grep '.hs$$' | xargs -P $(PROCS) -I {} fourmolu -q -i {}

.PHONY: whitespace
whitespace: ## Run fix-whitespace in check mode.
	fix-whitespace --check --verbose

.PHONY: fix-whitespace
fix-whitespace: ## Run fix-whitespace in fix mode.
	fix-whitespace --verbose

.PHONY: lint
lint: ## Run HLint.
	hlint -j .

.PHONY: lint-json
lint-json: ## Run HLint in JSON mode.
	hlint -j --json -- .

# local checks

.PHONY: checks
checks: whitespace users-guide-typos markdown-typos style lint-json lint-notes  ## Run all local checks: whitespace, typos, style, and lint.

# Note: the 'lint-notes' goal is used in .github/workflows/lint.yml.
# Any changes to this goal need to be reconciled with this workflow.
#
.PHONY: lint-notes
lint-notes: ## Check that every Note reference names a Note that exists.
	mkdir -p _build/lint-notes
	ghc --make -v0 -icabal-dev-scripts/src -outputdir _build/lint-notes -o _build/lint-notes/lint-notes cabal-dev-scripts/src/LintNotes.hs
	_build/lint-notes/lint-notes broken-refs

.PHONY: lint-notes-tests
lint-notes-tests: ## Run the golden tests of the lint-notes tool.
	cabal test --project-file=cabal.meta.project --builddir=dist-newstyle-meta lint-notes-tests

# source generation: SPDX

SPDX_LICENSE_HS:=Cabal-syntax/src/Distribution/SPDX/LicenseId.hs
SPDX_EXCEPTION_HS:=Cabal-syntax/src/Distribution/SPDX/LicenseExceptionId.hs

# Note: the 'spdx' goal is used in .github/workflows/quick-jobs.yml.
# Any changes to this goal need to be reconciled with this workflow.
#
.PHONY: spdx
spdx : $(SPDX_LICENSE_HS) $(SPDX_EXCEPTION_HS)

SPDX_LICENSE_VERSIONS:=3.0 3.2 3.6 3.9 3.10 3.16 3.23 3.25 3.26 3.28

$(SPDX_LICENSE_HS) : templates/SPDX.LicenseId.template.hs cabal-dev-scripts/src/GenUtils.hs cabal-dev-scripts/src/GenSPDX.hs license-list-data/licenses-3.0.json license-list-data/licenses-3.2.json
	cabal run --builddir=dist-newstyle-meta --project-file=cabal.meta.project gen-spdx -- templates/SPDX.LicenseId.template.hs $(SPDX_LICENSE_VERSIONS:%=license-list-data/licenses-%.json) $(SPDX_LICENSE_HS)

$(SPDX_EXCEPTION_HS) : templates/SPDX.LicenseExceptionId.template.hs cabal-dev-scripts/src/GenUtils.hs cabal-dev-scripts/src/GenSPDXExc.hs license-list-data/exceptions-3.0.json license-list-data/exceptions-3.2.json
	cabal run --builddir=dist-newstyle-meta --project-file=cabal.meta.project gen-spdx-exc -- templates/SPDX.LicenseExceptionId.template.hs $(SPDX_LICENSE_VERSIONS:%=license-list-data/exceptions-%.json) $(SPDX_EXCEPTION_HS)

# source generation: templates

TEMPLATE_MACROS:=Cabal/src/Distribution/Simple/Build/Macros/Z.hs
TEMPLATE_PATHS:=Cabal/src/Distribution/Simple/Build/PathsModule/Z.hs

# Note: the 'templates' goal is used in .github/workflows/quick-jobs.yml.
# Any changes to this goal need to be reconciled with this workflow.
#
.PHONY: templates
templates : $(TEMPLATE_MACROS) $(TEMPLATE_PATHS)

$(TEMPLATE_MACROS) : templates/cabal_macros.template.h cabal-dev-scripts/src/GenCabalMacros.hs
	cabal run --builddir=dist-newstyle-meta --project-file=cabal.meta.project gen-cabal-macros -- $< $@

$(TEMPLATE_PATHS) : templates/Paths_pkg.template.hs cabal-dev-scripts/src/GenPathsModule.hs
	cabal run --builddir=dist-newstyle-meta --project-file=cabal.meta.project gen-paths-module -- $< $@

# generated docs
# Use cabal build before cabal run to avoid output of the build on stdout when running
doc/buildinfo-fields-reference.rst : \
  $(wildcard Cabal-syntax/src/*/*.hs Cabal-syntax/src/*/*/*.hs Cabal-syntax/src/*/*/*/*.hs) \
  $(wildcard Cabal-described/src/Distribution/Described.hs Cabal-described/src/Distribution/Utils/*.hs) \
  buildinfo-reference-generator/src/Main.hs \
  buildinfo-reference-generator/template.zinza
	cabal build buildinfo-reference-generator
	cabal run buildinfo-reference-generator buildinfo-reference-generator/template.zinza | tee $@
	git diff --exit-code $@

.PHONY: analyse-imports
analyse-imports :
	find Cabal-syntax/src Cabal/src cabal-install/src -type f -name '*.hs' | xargs cabal run --builddir=dist-newstyle-meta --project-file=cabal.meta.project analyse-imports --

# ghcid

.PHONY: ghcid-lib
ghcid-lib: ## Run ghcid for the Cabal library.
	ghcid -c 'cabal repl Cabal'

.PHONY: ghcid-cli
ghcid-cli: ## Run ghcid for the cabal-install executable.
	ghcid -c 'cabal repl cabal-install'

# doctests

# To find package directories that might have doctests:
# $ grep --exclude generics-sop-lens.hs -E "\- >>>" **/*.hs | awk -F/ '{print $1}' | sort -u
DOCTEST_PACKAGES := \
  Cabal \
  Cabal-described \
  Cabal-syntax \
  cabal-install \
  cabal-install-solver \
  # Can't include cabal-testsuite because of the --keep-temp-files problem
  # cabal-testsuite

DOCTEST_TARGETS := $(addprefix doctest-, $(DOCTEST_PACKAGES))

doctest-%: ## Run doctests for a specific package.
	cabal --numeric-version
	@echo "Running doctests for $*:" && cd $* && $(CABAL_DOCTEST) $*

doctest-PACKAGENAME: ## Run doctests for a single package (replace PACKAGENAME).
	@echo 'Please use one of the following targets:'
	@printf "%s\n" $(DOCTEST_TARGETS)

# TODO: Fix this problem
# Configuring cabal-testsuite-3...
# unrecognized 'repl' option `--keep-temp-files'
# Error: [Cabal-7125]
# repl failed for cabal-testsuite-3.
# make: *** [Makefile:172: doctest-cabal-testsuite] Error 1
doctest-cabal-testsuite: ## Run doctests for a specific package.
	@echo "Running doctests for cabal-testsuite:" && $(CABAL_DOCTEST) cabal-testsuite

.PHONY: doctest
doctest: ## Run doctests in all packages.
doctest: $(DOCTEST_TARGETS)

# If we pin and periodically bump the version of doctest, we get more
# reproducible testing. Initially we pinned to doctest-0.25.0 to avoid failures
# with doctest-0.24.3 but `cabal install doctest` depends on index state that
# itself gets bumped when `cabal update --ignore-project` is run.
# SEE: https://github.com/haskell/cabal/issues/11493#issuecomment-4615438425
.PHONY: doctest-install
doctest-install: ## Install doctest tool needed for running doctests.
	cabal install doctest-0.25.0 --overwrite-policy=always --ignore-project --flag cabal-doctest

# tests

.PHONY: check-tests
check-tests :
	$(CABALRUN) check-tests -- --cwd Cabal-tests ${TEST}

.PHONY: parser-tests
parser-tests :
	$(CABALRUN) Cabal-tests:parser-tests -- --cwd Cabal-tests ${TEST}
	cd cabal-install && $(CABALRUN) cabal-install:parser-tests -- ${TEST}

.PHONY: parser-tests-accept
parser-tests-accept :
	$(CABALRUN) Cabal-tests:parser-tests -- --cwd Cabal-tests --accept ${TEST}

.PHONY: custom-setup-tests
custom-setup-tests :
	$(CABALRUN) custom-setup-tests --

.PHONY: hackage-parsec-tests
hackage-parsec-tests :
	$(CABALRUN) hackage-tests -- parsec +RTS -s -qg -I0 -A64M -N${THREADS} -RTS ${TEST}

.PHONY: hackage-roundtrip-tests
hackage-roundtrip-tests :
	$(CABALRUN) hackage-tests -- roundtrip +RTS -s -qg -I0 -A64M -N${THREADS} -RTS ${TEST}

.PHONY: cabal-install-test
cabal-install-test:
	$(CABALBUILD) -j3 cabal-tests cabal
	rm -rf .ghc.environment.*
	cd cabal-testsuite && `cabal list-bin cabal-tests` --with-cabal=`cabal list-bin cabal` --hide-successes -j3 ${TEST}

# hackage-benchmarks (solver)

.PHONY: hackage-benchmarks-run
hackage-benchmarks-run:
	$(CABALBUILD) -j3 hackage-benchmark cabal
	rm -rf .ghc.environment.*
	$$(cabal list-bin hackage-benchmark) --cabal1=cabal --cabal2=$$(cabal list-bin cabal) --packages="hakyll servant-auth-server" --print-trials --concurrently


# This doesn't run build, as you first need to test with cabal-install-test :)
.PHONY: cabal-install-test-accept
cabal-install-test-accept:
	rm -rf .ghc.environment.*
	cd cabal-testsuite && `cabal list-bin cabal-tests` --with-cabal=`cabal list-bin cabal` --hide-successes -j3 --accept ${TEST}

# API diff (packdiff)
##############################################################################

# https://github.com/composewell/packdiff
# Bump the version and the checksum of the Linux binary together.
PACKDIFF_VERSION := 0.1.0
PACKDIFF_SHA256 := 82a4deed88b9a573287a5db35d479f1d360c219675cde2b5684cae2bfaf4447b
PACKDIFF_URL := https://github.com/composewell/packdiff

API_PACKAGES := Cabal-syntax Cabal cabal-install cabal-install-solver Cabal-hooks
API_BASE ?= origin/master

.PHONY: api-install
api-install: ## Install the packdiff tool used for API diffing.
	rm -rf "$${TMPDIR:-/tmp}/packdiff-install"
	mkdir -p "$${TMPDIR:-/tmp}/packdiff-install" "$(HOME)/.local/bin"
ifeq ($(shell uname -sm), Linux x86_64)
	cd "$${TMPDIR:-/tmp}/packdiff-install" && \
		curl -sSfLO $(PACKDIFF_URL)/releases/download/v$(PACKDIFF_VERSION)/packdiff-linux-x86_64.tar.gz && \
		echo "$(PACKDIFF_SHA256)  packdiff-linux-x86_64.tar.gz" | sha256sum -c && \
		tar -xzf packdiff-linux-x86_64.tar.gz -C "$(HOME)/.local/bin" packdiff
else
	curl -sSfL $(PACKDIFF_URL)/archive/refs/tags/v$(PACKDIFF_VERSION).tar.gz | tar -xz -C "$${TMPDIR:-/tmp}/packdiff-install"
	cd "$${TMPDIR:-/tmp}/packdiff-install/packdiff-$(PACKDIFF_VERSION)" && \
		cabal install exe:packdiff --install-method=copy --installdir=$(HOME)/.local/bin --overwrite-policy=always
endif

.PHONY: api-diff
api-diff: ## API diff of PKG (default: all library packages) between API_BASE (default: origin/master) and HEAD.
	@command -v packdiff >/dev/null || { echo "packdiff not found; run 'make api-install'"; exit 1; }
	@# NB: packdiff literally runs 'git checkout' on the given revisions, so:
	@#  * revisions are resolved to SHAs *before* running (a literal "HEAD"
	@#    would be re-resolved after switching to the base revision);
	@#  * the worktree must be clean (commit or stash first);
	@#  * the base revision must be buildable with the local GHC;
	@#  * the base is resolved to its merge base with HEAD, so a branch that
	@#    is behind API_BASE does not report API_BASE's own API changes;
	@#  * on success the worktree is left at HEAD, on failure at the base.
	@set -eu; \
	base=$$(git merge-base $(API_BASE) HEAD); \
	head=$$(git rev-parse HEAD); \
	for pkg in $(if $(PKG),$(PKG),$(API_PACKAGES)); do \
		echo "== packdiff $$pkg: $$base -> $$head =="; \
		packdiff diff $$pkg $$base $$pkg $$head; \
	done

# Docker validation

# Use this carefully, on big machine you can say
#
#   make validate-via-docker-all -j4 -O
#
.PHONY: validate-via-docker-all
validate-via-docker-all : validate-via-docker-8.2.2
validate-via-docker-all : validate-via-docker-8.4.4
validate-via-docker-all : validate-via-docker-8.8.4
validate-via-docker-all : validate-via-docker-8.10.4

.PHONY: validate-dockerfiles
validate-dockerfiles : .docker/validate-8.10.4.dockerfile
validate-dockerfiles : .docker/validate-8.8.4.dockerfile
validate-dockerfiles : .docker/validate-8.4.4.dockerfile
validate-dockerfiles : .docker/validate-8.2.2.dockerfile

.docker/validate-%.dockerfile : .docker/validate.dockerfile.zinza cabal-dev-scripts/src/GenValidateDockerfile.hs
	cabal run --builddir=dist-newstyle-meta --project-file=cabal.meta.project gen-validate-dockerfile -- $* $< $@

# This is good idea anyway
# and we have a test relying on this limit being sufficiently small
DOCKERARGS:=--ulimit nofile=1024:1024

.PHONY: validate-via-docker-8.2.2
validate-via-docker-8.2.2:
	docker build $(DOCKERARGS) -t cabal-validate:8.2.2 -f .docker/validate-8.2.2.dockerfile .

.PHONY: validate-via-docker-8.4.4
validate-via-docker-8.4.4:
	docker build $(DOCKERARGS) -t cabal-validate:8.4.4 -f .docker/validate-8.4.4.dockerfile .

.PHONY: validate-via-docker-8.8.4
validate-via-docker-8.8.4:
	docker build $(DOCKERARGS) -t cabal-validate:8.8.4 -f .docker/validate-8.8.4.dockerfile .

.PHONY: validate-via-docker-8.10.4
validate-via-docker-8.10.4:
	docker build $(DOCKERARGS) -t cabal-validate:8.10.4 -f .docker/validate-8.10.4.dockerfile .

.PHONY: validate-via-docker-old
validate-via-docker-old:
	docker build $(DOCKERARGS) -t cabal-validate:older -f .docker/validate-old.dockerfile .

# tags
.PHONY : tags
tags: ## Generate editor tags, vim ctags and emacs etags.
	hasktags -b Cabal-syntax/src Cabal/src Cabal-described/src cabal-install/src cabal-testsuite/src

# bootstrapping
##############################################################################

BOOT_GHCUP := $(shell ghcup --version 2>/dev/null)
BOOT_NIX := $(shell nix-shell --version 2>/dev/null)
CABALCONF := $(shell if test -f $$HOME/.config/cabal/config; then echo CABAL_CONFIG=$$HOME/.config/cabal/config; fi)

bootstrap-json-%: phony
	ghcup install ghc "$*" --no-verbose --no-guess-version
	$(MAKE) "bootstrap-subr-$*"

# "subroutine", make style
bootstrap-subr-%: phony
	rm -rf dist-bootstrap
	$(CABALBUILD) --distdir=dist-bootstrap --project-file=cabal.bootstrap.project --with-compiler=ghc-$* --dry-run \
		cabal-install:exe:cabal
	cp dist-bootstrap/cache/plan.json bootstrap/linux-$*.plan.json
	@# -v0 to avoid build output on stdout
	cd bootstrap && $(CABALCONF) $(CABALRUN) -v0 cabal-bootstrap-gen -- linux-$*.plan.json \
		| python3 -m json.tool > linux-$*.json

BOOTSTRAP_GHC_VERSIONS := 9.6.7 9.8.4 9.10.3 9.12.4 9.14.1

.PHONY: bootstrap-jsons
bootstrap-jsons: ## Generate bootstrap JSONs for Linux (autodetects method).
ifeq ($(BOOT_GHCUP), )
ifeq ($(BOOT_NIX), )
	@echo If you do not have the following ghc versions, you will need to install them manually.
	@echo They can be obtained from https://downloads.haskell.org/ghc.
	@echo "   " $(BOOTSTRAP_GHC_VERSIONS)
	$(MAKE) bootstrap-jsons-no-dl
else
	$(MAKE) bootstrap-jsons-nix
endif
else
	$(MAKE) bootstrap-jsons-ghcup
endif

.PHONY: bootstrap-jsons-no-dl
bootstrap-jsons-no-dl: $(BOOTSTRAP_GHC_VERSIONS:%=bootstrap-subr-%) ## Generate bootstrap JSONs for Linux using existing ghcs.

.PHONY: bootstrap-jsons-nix
bootstrap-jsons-nix: ## Generate bootstrap JSONs for Linux using Nix-provided ghcs.
	cd ./bootstrap && $(CABALCONF) ./generate_bootstrap_plans

.PHONY: bootstrap-jsons-ghcup
bootstrap-jsons-ghcup: $(BOOTSTRAP_GHC_VERSIONS:%=bootstrap-json-%) ## Generate bootstrap JSONs for Linux using ghcup.

# this lets the Nix bootstrap script use the Makefile's definitions instead of hardcoding them itself
.PHONY: bootstrap-jsons-nix-helper
bootstrap-jsons-nix-helper:
	@echo "$(BOOTSTRAP_GHC_VERSIONS)"

# documentation
##############################################################################

.PHONY: users-guide
users-guide: ## Build the users guide.
	$(MAKE) -C doc users-guide

ifeq ($(shell uname), Darwin)
PROCS := $(shell sysctl -n hw.logicalcpu)
else
PROCS := $(shell nproc)
endif

.PHONY: help
help: ## Show the commented targets.
	@grep -E '^[a-zA-Z0-9_-]+:.*## .*$$' $(MAKEFILE_LIST) | \
	sort | awk 'BEGIN {FS = ":.*## "}; {printf "\033[36m%-30s\033[0m %s\n", $$1, $$2}'

.PHONY: help-banner
help-banner: ## Show the help banner.
	@echo "===================================================================="
	@echo "§ all                  make with no arguments also shows this banner"
	@echo "§ help                 make help will list targets with descriptions"
	@echo "===================================================================="

.PHONY: typos-install
typos-install: ## Install typos-cli for typos target using cargo.
	cargo install typos-cli

GREP_EXCLUDE := grep -v -E 'dist-|cabal-testsuite|python-'
FIND_NAMED := find . -type f -name

.PHONY: hs-typos
hs-typos: ## Find typos in Haskell source files: .hs, .cabal, etc.
	typos --config .typos-srcs.toml --force-exclude

.PHONY: hs-fix-typos
hs-fix-typos: ## Fix typos in Haskell source files: .hs, .cabal, etc.
	typos --config .typos-srcs.toml --write-changes --force-exclude

.PHONY: users-guide-typos
users-guide-typos: ## Find typos in users guide.
	cd doc && $(FIND_NAMED) '*.rst' | xargs typos --config ../.typos-docs.toml --force-exclude

.PHONY: users-guide-fix-typos
users-guide-fix-typos: ## Fix typos in users guide.
	cd doc && $(FIND_NAMED) '*.rst' | xargs typos --config ../.typos-docs.toml --write-changes --force-exclude

.PHONY: markdown-typos
markdown-typos: ## Find typos in markdown files.
	$(FIND_NAMED) '*.md' | $(GREP_EXCLUDE) | xargs typos --config .typos-docs.toml --force-exclude

.PHONY: markdown-fix-typos
markdown-fix-typos: ## Fix typos in markdown files.
	$(FIND_NAMED) '*.md' | $(GREP_EXCLUDE) | xargs typos --config .typos-docs.toml --write-changes --force-exclude
