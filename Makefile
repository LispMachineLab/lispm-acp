EMACS ?= emacs
# Optional sibling checkouts for lispm-acp-agents integration tests.
# Core lispm-acp, lispm-acp-terminal, lispm-acp-adapters, and lispm-acp-store
# have zero external dependencies beyond Emacs 29.1+.
LISPM_AGENT ?= ../lispm-agent/lisp
LISPM_UI ?= ../lispm-ui
LISPM_AUTH ?= ../lispm-auth
LISPM_KERNEL ?= ../lispm-kernel/lisp

CORE_FILES = lispm-acp.el lispm-acp-terminal.el lispm-acp-adapters.el lispm-acp-store.el lispm-acp-ui.el
ALL_FILES = $(CORE_FILES) lispm-acp-agents.el
EXTRA_LOAD_PATH = $(foreach dir,$(wildcard $(LISPM_UI) $(LISPM_UI)/src/*/ $(LISPM_AUTH) $(LISPM_KERNEL) $(LISPM_AGENT)),-L $(dir))
LOAD_PATH = -L . $(EXTRA_LOAD_PATH)

.PHONY: all test compile checkdoc clean

all: compile checkdoc test

test:
	$(EMACS) -Q --batch $(LOAD_PATH) -L test \
	  --eval '(setq native-comp-enable-subr-trampolines nil)' \
	  -l test/lispm-acp-test.el \
	  -f ert-run-tests-batch-and-exit

# Remove compiled files so checkout loads cannot shadow the sources.
compile:
	$(EMACS) -Q --batch -L . --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $(CORE_FILES); \
	status=$$?; \
	if [ $$status -eq 0 ] && [ -d "$(LISPM_AGENT)" ]; then \
	  $(EMACS) -Q --batch $(LOAD_PATH) --eval '(setq byte-compile-error-on-warn t)' \
	    -f batch-byte-compile lispm-acp-agents.el; \
	  status=$$?; \
	fi; \
	rm -f *.elc; exit $$status

checkdoc:
	$(EMACS) -Q --batch -L . \
	  --eval "(require 'checkdoc)" \
	  --eval "(let ((checkdoc-diagnostic-buffer \"*Warnings*\")) \
	            (dolist (f command-line-args-left) \
	              (checkdoc-file f)))" \
	  $(ALL_FILES)

clean:
	rm -f *.elc test/*.elc
