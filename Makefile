# Makefile for org-capture-helper

# Emacs executable
EMACS ?= emacs

# Source files
SOURCES = org-capture-helper.el
TEST_SOURCES = test-org-capture-helper.el

# Targets
.PHONY: all test clean compile check help

help:	## Show this help
	@echo "Available targets:"
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) | sort | awk 'BEGIN {FS = ":.*?## "}; {printf "  %-15s %s\n", $$1, $$2}'

all: compile test	## Compile and test

compile:	## Compile Emacs Lisp files
	$(EMACS) -batch -f batch-byte-compile $(SOURCES)

test:	## Run all tests
	$(EMACS) -batch -l ert -l $(SOURCES) -l $(TEST_SOURCES) -f ert-run-tests-batch-and-exit

test-interactive:	## Run tests interactively
	$(EMACS) -l $(SOURCES) -l $(TEST_SOURCES) --eval "(ert-run-tests-interactively \"test-\")"

check: compile test	## Run compile and test (alias for 'all')

clean:	## Clean compiled files
	rm -f *.elc

# Continuous testing - requires entr (http://eradman.com/entrproject/)
watch:	## Watch files and run tests on change (requires entr)
	ls $(SOURCES) $(TEST_SOURCES) | entr -c make test

# Package testing
package-test:	## Test package installation
	$(EMACS) -batch --eval "(progn (require 'package) (add-to-list 'load-path \".\") (package-initialize) (require 'org-capture-helper))"

lint:	## Run basic linting
	$(EMACS) -batch --eval "(progn (require 'bytecomp) (setq byte-compile-error-on-warn t) (batch-byte-compile))" $(SOURCES)

