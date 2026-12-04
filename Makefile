ELPA_DIR = $(CURDIR)/.elpa
SANDBOX_DIR = $(CURDIR)/.sandbox
MELPAZOID ?= $(HOME)/GitHub/riscy/melpazoid/melpazoid/melpazoid.el

SRCS = test-check.el test-check-random.el test-check-rose.el test-check-gen.el \
	test-check-prop.el test-check-ert.el
TESTS = $(wildcard test/*-tests.el)

# -Q and --batch do not relocate user-emacs-directory: without
# --init-directory and the eln redirect, every unset default (eln cache,
# auto-save-list, package dirs) resolves against the real ~/.emacs.d.
EMACS_Q = emacs -Q --init-directory "$(SANDBOX_DIR)" \
	--eval "(when (and (featurep 'native-compile) (fboundp 'startup-redirect-eln-cache)) (startup-redirect-eln-cache \"$(SANDBOX_DIR)/eln-cache/\"))" \
	--eval "(setq package-user-dir \"$(ELPA_DIR)\")" \
	--eval "(setq load-prefer-newer t)"

EMACS_BATCH = $(EMACS_Q) --batch \
	--eval "(require 'package)" \
	--eval "(add-to-list 'package-archives '(\"melpa\" . \"https://melpa.org/packages/\"))" \
	--eval "(package-initialize)"

.PHONY: help test deps lint package-lint checkdoc check-compile melpazoid clean

help:
	@echo "Available commands:"
	@echo "  make test           Run the ERT suite"
	@echo "  make lint           check-compile, checkdoc and package-lint"
	@echo "  make check-compile  Byte-compile with warnings as errors"
	@echo "  make checkdoc       Run checkdoc"
	@echo "  make package-lint   Run package-lint (installs it into .elpa)"
	@echo "  make melpazoid      Run melpazoid, the checks a MELPA reviewer runs"
	@echo "  make clean          Remove compiled files and the sandbox"

$(SANDBOX_DIR):
	@mkdir -p $(SANDBOX_DIR)

# Order-only: every batch run touches the sandbox, which must not make .elpa stale.
$(ELPA_DIR): | $(SANDBOX_DIR)
	$(EMACS_BATCH) \
	--eval "(package-refresh-contents)" \
	--eval "(package-install 'package-lint)" \
	--eval "(package-install 'pkg-info)"

deps: $(ELPA_DIR)

test: $(SANDBOX_DIR)
	$(EMACS_Q) --batch -L . -L test \
	$(foreach t,$(TESTS),-l $(t)) \
	-f ert-run-tests-batch-and-exit

lint: check-compile checkdoc package-lint

check-compile: $(SANDBOX_DIR)
	@rm -f *.elc test/*.elc
	@# a check, not a build: stale .elc files would shadow the sources in `make test`
	$(EMACS_Q) --batch -L . -L test \
	--eval "(setq byte-compile-error-on-warn t)" \
	-f batch-byte-compile $(SRCS) $(TESTS); \
	status=$$?; rm -f *.elc test/*.elc; exit $$status

checkdoc: $(SANDBOX_DIR)
	@# Emacs 31 turned the verb check off by default; 29 and 30, and MELPA's
	@# reviewers, still run it
	@out=$$($(EMACS_Q) --batch \
	--eval "(require 'checkdoc)" \
	--eval "(setq checkdoc-verb-check-experimental-flag t)" \
	--eval "(dolist (f '($(foreach f,$(SRCS),\"$(f)\"))) (checkdoc-file f))" 2>&1); \
	if [ -n "$$out" ]; then echo "$$out"; exit 1; else echo "checkdoc: clean"; fi

package-lint: $(ELPA_DIR)
	$(EMACS_BATCH) -L . \
	--eval "(require 'package-lint)" \
	--eval "(setq package-lint-main-file \"test-check.el\")" \
	-f package-lint-batch-and-exit $(SRCS)

melpazoid: $(ELPA_DIR)
	@test -f "$(MELPAZOID)" || { echo "no melpazoid at $(MELPAZOID)"; exit 1; }
	@# melpazoid resolves dependencies against (locate-user-emacs-file "elpa")
	@ln -sfn "$(ELPA_DIR)" "$(SANDBOX_DIR)/elpa"
	@# it checks every .el file beside the one it is pointed at: stage only the shipped ones
	@stage=$$(mktemp -d) && cp $(SRCS) $$stage/ && \
	out=$$(cd $$stage && PACKAGE_MAIN=test-check.el $(EMACS_BATCH) \
	--load="$(MELPAZOID)" 2>&1); \
	rm -rf $$stage; \
	if [ -n "$$out" ]; then echo "$$out"; exit 1; else echo "melpazoid: clean"; fi

clean:
	rm -f *.elc test/*.elc
	rm -rf $(ELPA_DIR) $(SANDBOX_DIR)
