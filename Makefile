EMACS ?= emacs

.PHONY: all
all: clean autoloads compile test

.PHONY: clean
clean: 
	@echo "Removed: " *.elc elpaca-autoloads.el
	@rm -f *.elc elpaca-autoloads.el

.PHONY: compile
compile: *.el
	$(EMACS) -Q --batch -L . -f batch-byte-compile *.el

%.elc: %.el
	$(EMACS) -Q --batch -L . -f batch-byte-compile $<

.PHONY: test
test: elpaca.elc
	$(EMACS) -Q --batch -L . -l ert -l ./test/elpaca-tests.el \
  --eval "(let ((ert-quiet t)) (ert-run-tests-batch-and-exit))"

.PHONY: test-all
test-all:
	scripts/test-emacs

.PHONY: test-matrix
test-matrix:
	scripts/test-emacs --containers

.PHONY: smoke
smoke:
	$(EMACS) -Q --batch -L . -l test/smoke.el

.PHONY: autoloads
autoloads:
	$(EMACS) -Q -L . -l elpaca --batch --eval '(elpaca-generate-autoloads "elpaca" default-directory)'
