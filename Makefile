# SPDX-License-Identifier: GPL-3.0-or-later
EMACS ?= emacs
PYTHON ?= python3
AGENT ?= claude
RECORD ?=

# Two packages, one directory each (README, "Install").
LISP := $(wildcard emagent-acp-client/*.el emagent/*.el)
TESTS := $(wildcard test/*-test.el)
TOOLS := tools/emagent-complexity.el
BATCH := $(EMACS) -Q --batch -L emagent-acp-client -L emagent -L test \
	--eval '(setq load-prefer-newer t)'

.PHONY: all compile lint lint-deps complexity test bench live manual clean

all: compile lint complexity test

compile:
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $(LISP) $(TOOLS)

# Installs package-lint from MELPA into .lint/ for `make lint'.
lint-deps:
	$(EMACS) -Q --batch --eval "(progn (setq package-user-dir \"$(CURDIR)/.lint/elpa\") \
	  (require 'package) \
	  (add-to-list 'package-archives '(\"melpa\" . \"https://melpa.org/packages/\") t) \
	  (package-initialize) (package-refresh-contents) (package-install 'package-lint))"

lint:
	$(BATCH) --eval '(setq checkdoc-arguments-in-order-flag nil)' \
	  -l test/emagent-lint.el -f emagent-lint-batch $(LISP) $(TOOLS)

# Fails when a definition passes the limits in tools/emagent-complexity.el.
complexity:
	$(BATCH) -l $(TOOLS) -f emagent-complexity-batch $(LISP)

test: compile
	EMAGENT_PYTHON=$(PYTHON) $(BATCH) -l ert \
	  $(foreach t,$(TESTS),-l $(t)) \
	  -f ert-run-tests-batch-and-exit

bench: compile
	$(BATCH) -l test/emagent-bench.el -f emagent-bench-batch

# RECORD=docs/probes/live writes redacted fixtures and results there.
live: compile
	EMAGENT_LIVE_AGENT=$(AGENT) EMAGENT_LIVE_RECORD=$(RECORD) \
	  $(BATCH) -l ert -l test/emagent-live.el \
	  --eval '(ert-run-tests-batch-and-exit (or (getenv "EMAGENT_LIVE_SELECT") t))'

# The Info manual, from the Org manual (needs makeinfo, from texinfo).
manual: docs/emagent.info

docs/emagent.info: docs/emagent.org
	@command -v makeinfo >/dev/null || { echo "make manual needs makeinfo (texinfo)"; exit 1; }
	$(EMACS) -Q --batch --eval "(progn (require 'ox-texinfo) \
	  (find-file \"docs/emagent.org\") (org-texinfo-export-to-info))"

clean:
	rm -f emagent-acp-client/*.elc emagent/*.elc test/*.elc
