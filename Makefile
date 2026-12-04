## Makefile

# Copyright (C) 2019  Naoya Yamashita

# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU Affero General Public License as
# published by the Free Software Foundation, either version 3 of the
# License, or (at your option) any later version.

# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
# See the GNU Affero General Public License for more details.

# You should have received a copy of the GNU Affero General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.

all:

REPO_USER    := conao3
PACKAGE_NAME := dired-git
REPO_NAME    := dired-git.el

EMACS        ?= emacs
CASK        ?= cask
ELS          := dired-git.el

GIT_HOOKS    := pre-commit

##################################################

.PHONY: all git-hook help build lint test check clean

all: git-hook help

git-hook: $(GIT_HOOKS:%=.git/hooks/%)

.git/hooks/%: git-hooks/%
	cp -a $< $@

help:
	$(info )
	$(info Commands)
	$(info ========)
	$(info   - make          # Install git-hook to your local .git folder)
	$(info   - make build    # Compile Elisp files)
	$(info   - make lint     # Run package-lint and checkdoc)
	$(info   - make test     # Compile Elisp files and test $(PACKAGE_NAME))
	$(info )
	$(info Cleaning)
	$(info ========)
	$(info   - make clean    # Clean compiled files)
	$(info )
	$(info This Makefile required `cask`)
	$(info See https://github.com/$(REPO_USER)/$(REPO_NAME)#contribution)
	$(info )

##############################

.cask/installed: Cask $(ELS)
	EMACS="$(EMACS)" $(CASK) install
	touch $@

%.elc: %.el .cask/installed
	EMACS="$(EMACS)" $(CASK) exec $(EMACS) -Q --batch \
	  --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $<

##############################

build: $(ELS:%.el=%.elc)

lint: .cask/installed
	EMACS="$(EMACS)" $(CASK) exec $(EMACS) -Q --batch -l package-lint \
	  --eval "(setq package-archives '((\"gnu\" . \"https://elpa.gnu.org/packages/\") (\"melpa\" . \"https://melpa.org/packages/\")))" \
	  -f package-lint-batch-and-exit $(ELS)
	EMACS="$(EMACS)" $(CASK) exec $(EMACS) -Q --batch -l checkdoc $(ELS) \
	  --eval '(let ((checkdoc-pending-errors nil) (checkdoc-diagnostic-buffer "*dired-git checkdoc*")) (checkdoc-current-buffer t) (with-current-buffer checkdoc-diagnostic-buffer (goto-char (point-min)) (when (re-search-forward ":[0-9]+: " nil t) (princ (buffer-string)) (kill-emacs 1))))'

test: build
	EMACS="$(EMACS)" $(CASK) exec $(EMACS) -Q --batch -L . -l test/dired-git-tests.el -f cort-test-run

check: lint test

clean:
	rm -rf $(ELS:%.el=%.elc) .cask
