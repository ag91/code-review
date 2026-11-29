# Makefile for code-review
#
# Replaces the old cask-based build.  Dependencies are expected to be
# installed as ordinary package.el packages (see `make deps' which
# installs them from MELPA).  Point PKG_DIR at your package-user-dir.

EMACS   ?= emacs
PKG_DIR ?= $(HOME)/.emacs.d/elpa
LOAD_PATH := -L . -L test $(addprefix -L ,$(wildcard $(PKG_DIR)/*))

DEPS = a closql magit transient ghub uuidgen deferred markdown-mode forge emojify s dash

.PHONY: deps compile autoloads test check clean

deps: ## install package dependencies from MELPA
	$(EMACS) -Q --batch \
	  --eval "(require 'package)" \
	  --eval "(add-to-list 'package-archives '(\"melpa\" . \"https://melpa.org/packages/\") t)" \
	  --eval "(package-initialize)" \
	  --eval "(package-refresh-contents)" \
	  --eval "(dolist (p (quote ($(DEPS)))) \
	           (unless (package-installed-p p) (package-install p)))" \
	  --eval "(message \"deps ok\")"

compile: ## byte-compile all package files
	## Macro-defining files (code-review-section.el defines
	## code-review--stage-time, used by code-review-local.el;
	## code-review-actions.el defines code-review-set-obsolete-fns)
	## come FIRST: the loop is alphabetical, and a file compiled
	## before the section that defines a macro it calls ships the
	## macro call UNEXPANDED — (invalid-function ...) at render time.
	$(EMACS) -Q --batch $(LOAD_PATH) \
	  --eval "(byte-compile-file \"code-review.el\")" \
	  --eval "(byte-compile-file \"code-review-section.el\")" \
	  --eval "(byte-compile-file \"code-review-actions.el\")" \
	  --eval "(dolist (f (directory-files \".\" nil \"^code-review-.*\\\\.el\\\\'\")) \
	           (unless (member f (quote (\"code-review-autoloads.el\" \"code-review-pkg.el\")) ) \
	             (byte-compile-file f)))"

autoloads: ## regenerate code-review-autoloads.el the package.el way
	## package.el's own generator, NOT a bare `loaddefs-generate': the
	## EXTRA-DATA `add-to-list load-path' form is inserted only when the
	## output file is created FRESH (update mode silently drops it, and
	## the next Emacs restart dies with "Cannot open load file" — see
	## AGENTS.md), so delete the old file first and assert the form.
	rm -f code-review-autoloads.el
	$(EMACS) -Q --batch $(LOAD_PATH) \
	  --eval "(require 'package)" \
	  --eval "(package-generate-autoloads \"code-review\" \"$(CURDIR)\")" \
	  --eval "(with-temp-buffer \
	           (insert-file-contents \"code-review-autoloads.el\") \
	           (goto-char (point-min)) \
	           (unless (search-forward \"add-to-list 'load-path\" nil t) \
	             (error \"autoloads missing the load-path form\")))" \
	  --eval "(message \"autoloads ok\")"

test: ## run the ERT test suite in batch mode
	$(EMACS) -Q --batch $(LOAD_PATH) -l test/run-tests.el

check: compile test ## compile then test

clean: ## remove build artifacts
	rm -f *.elc test/*.elc
