.PHONY: bootstrap init build test info clean lint lint-package bench bench-graph bench-material bench-interactive bench-readers loc

bootstrap:
	@command -v eask >/dev/null 2>&1 || { \
	  command -v npm >/dev/null 2>&1 \
	    || { echo "bootstrap: npm is required to install eask" >&2; exit 1; }; \
	  echo "bootstrap: installing eask"; \
	  npm install --global @emacs-eask/cli; \
	}

info:
	eask info

# WHAT THE REPOSITORY IS MADE OF, by `git ls-files'.  Elisp keeps its prose in
# two places, so comments and DOCSTRINGS are counted apart.
loc:
	@tools/loc

init: bootstrap
	eask install-deps
	eask recompile
	eask package ./dist
	eask install
	eask test activate

build:
	eask install-deps
	eask recompile
	eask package ./dist
	eask reinstall

test: init
	eask run command test

# Gate: checkdoc (AGENTS.md docstring rules) + relint (store regexps).
# package-lint is advisory only -- its hyphen-separator rule conflicts with
# the project's documented `:' public-API naming (see AGENTS.md).
lint:
	make clean
	eask lint checkdoc
	eask lint regexps

lint-package:
	eask lint package

bench:
	eask run command bench

.PHONY: bench-check
bench-check:
	uv run --locked ty check
	uv run --locked python test/test-bench-driver.py
	uv run --locked python test/test-picker-terminal.py

bench-graph bench-material bench-interactive bench-readers:
	eask run command $@

clean:
	eask clean elc

# --- Version bumping ---------------------------------------------------------
# org-glance versions are MAJOR.MINOR.PATCH.BUILD.YYYYMMDD.REV (package-build /
# ELPA style, e.g. 0.1.0.0.20260709.0).  `make major|minor|patch|build' bumps
# that base component, resets the lower base components, stamps today's date and
# resets REV; `make rev' bumps REV for another release the same day.  The version
# is written to the package header; Eask derives its metadata from it.
.PHONY: major minor patch build rev bump-version
major: BUMP := major
minor: BUMP := minor
patch: BUMP := patch
build: BUMP := build
rev:   BUMP := rev
major minor patch build rev: bump-version

bump-version:
	@set -e; \
	cur=`sed -n 's/^;; Version: *\([0-9.]*\).*/\1/p' org-glance.el`; \
	test -n "$$cur" || { echo "error: could not read version from package header"; exit 1; }; \
	set -- `echo "$$cur" | tr '.' ' '`; \
	maj=$${1:-0}; min=$${2:-0}; pat=$${3:-0}; bld=$${4:-0}; olddate=$${5:-0}; rev=$${6:-0}; \
	today=`date +%Y%m%d`; \
	case "$(BUMP)" in \
	  major) maj=$$((maj+1)); min=0; pat=0; bld=0; rev=0 ;; \
	  minor) min=$$((min+1)); pat=0; bld=0; rev=0 ;; \
	  patch) pat=$$((pat+1)); bld=0; rev=0 ;; \
	  build) bld=$$((bld+1)); rev=0 ;; \
	  rev)   if [ "$$olddate" = "$$today" ]; then rev=$$((rev+1)); else rev=0; fi ;; \
	  *) echo "usage: make major|minor|patch|build|rev"; exit 1 ;; \
	esac; \
	new="$$maj.$$min.$$pat.$$bld.$$today.$$rev"; \
	export ORG_GLANCE_NEW_VERSION="$$new"; \
	perl -pi -e \
	  's/^(;; Version: )[0-9][0-9.]*/$$1.$$ENV{ORG_GLANCE_NEW_VERSION}/e' org-glance.el; \
	perl -pi -e \
	  's{(\]\[https://img\.shields\.io/badge/version-)[0-9.]+(?=-176B62\.svg\]\])}{$$1.$$ENV{ORG_GLANCE_NEW_VERSION}}e' README.org; \
	echo "org-glance: $$cur -> $$new"

# --- Podman: reproducible Emacs on a pinned version --------------------------
# Override the Emacs version with: make podman-test EMACS_VERSION=30.1
PODMAN ?= podman
EMACS_VERSION ?= 29.1
IMAGE ?= org-glance-test:emacs-$(EMACS_VERSION)

.PHONY: podman-build podman-test podman-sessions podman-bench podman-emacs podman-shell podman-clean

podman-build:
	$(PODMAN) build --build-arg EMACS_VERSION=$(EMACS_VERSION) -t $(IMAGE) -f Containerfile .

# Run the full ERT suite on the pinned Emacs.
podman-test: podman-build
	$(PODMAN) run --rm $(IMAGE)

# Exercise the exact checkout offline using the image's pinned dependencies.
podman-sessions:
	$(PODMAN) image exists $(IMAGE) || $(MAKE) podman-build
	$(PODMAN) run --rm --network none -v "$(CURDIR):/candidate:ro" $(IMAGE) sh -ec '\
	  rm -rf src test; \
	  cp -R /candidate/src /candidate/test .; \
	  cp /candidate/org-glance.el /candidate/Eask /candidate/packages.json .; \
	  rm -f org-glance.elc; \
	  find src test -name "*.elc" -delete; \
	  eask recompile; \
	  python3 test/session-daemons.py'

podman-bench: podman-build
	$(PODMAN) run --rm -e OG_BENCH_QUICK -e OG_BENCH_LARGE $(IMAGE) eask run command bench

# Interactive Emacs (TUI) on the pinned version with org-glance loaded; data
# under ./.podman-data persists across runs as `org-glance-directory'.
podman-emacs: podman-build
	mkdir -p .podman-data
	$(PODMAN) run --rm -it -v "$(CURDIR)/.podman-data:/root/org:Z" $(IMAGE) \
	  eask emacs -nw --eval "(progn (require 'org-glance) (setq org-glance-directory \"/root/org\"))"

# Shell inside the container (sources + deps baked in).
podman-shell: podman-build
	$(PODMAN) run --rm -it $(IMAGE) /bin/bash

podman-clean:
	-$(PODMAN) rmi $(IMAGE)

ELPA_TOOLS ?= $(abspath ../elpa)
-include $(ELPA_TOOLS)/package.mk

# Both projects use the same paired Linux gate.
GLANCE_HOME ?= $(CURDIR)/../glance
.PHONY: pre-merge
pre-merge:
	$(MAKE) -C "$(GLANCE_HOME)" pre-merge OG_HOME="$(CURDIR)"
