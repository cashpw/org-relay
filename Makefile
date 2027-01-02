EMACS ?= emacs
PACKAGE_LINT_DIR ?=
SELECTOR ?= t

CORE_SRC = org-relay-backend.el org-relay-model.el org-relay-org.el org-relay.el org-relay-auto.el
OPT_SRC  = org-relay-org-mem.el
ALL_SRC  = $(CORE_SRC) $(OPT_SRC)
TEST_SRC = test/org-relay-test-helpers.el \
           test/org-relay-model-test.el \
           test/org-relay-org-test.el \
           test/org-relay-test.el \
           test/org-relay-auto-test.el

CHECKDOC_EVAL = \
  (progn \
    (require (quote checkdoc)) \
    (dolist (f (quote ($(patsubst %,"%",$(ALL_SRC))))) \
      (checkdoc-file f)) \
    (dolist (name (list checkdoc-diagnostic-buffer "*Warnings*")) \
      (let ((buf (get-buffer name))) \
        (when buf \
          (with-current-buffer buf \
            (when (> (buffer-size) 0) \
              (princ (buffer-string)) \
              (kill-emacs 1)))))))

PACKAGE_LINT_EVAL = \
  (setq package-lint-main-file "org-relay.el" \
        package-lint-batch-fail-on-warnings t)

.PHONY: test lint check clean

test:
	$(EMACS) --batch -Q -L . -L test \
	  -l org-relay-model-test \
	  --eval '(let ((sel $(SELECTOR))) (when (or (not (symbolp sel)) (eq sel t) (ert-test-boundp sel)) (ert-run-tests-batch-and-exit sel)))'
	$(EMACS) --batch -Q -L . -L test \
	  $(foreach f,$(filter-out test/org-relay-test-helpers.el test/org-relay-model-test.el,$(TEST_SRC)),-l $(basename $(notdir $(f)))) \
	  --eval '(let ((sel $(SELECTOR))) (when (or (not (symbolp sel)) (eq sel t) (ert-test-boundp sel)) (ert-run-tests-batch-and-exit sel)))'

lint: clean
	$(EMACS) --batch -Q -L . \
	  --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $(CORE_SRC)
	@if [ -n "$(strip $(OPT_SRC) $(TEST_SRC))" ]; then \
	  $(EMACS) --batch -Q -L . -L test \
	    --eval '(setq byte-compile-error-on-warn t)' \
	    -f batch-byte-compile $(OPT_SRC) $(TEST_SRC); \
	fi
	@rm -f *.elc test/*.elc
	$(EMACS) --batch -Q --eval '$(CHECKDOC_EVAL)'
	@if [ -n "$(PACKAGE_LINT_DIR)" ]; then \
	  $(EMACS) --batch -Q -L "$(PACKAGE_LINT_DIR)" -l package-lint \
	    --eval '$(PACKAGE_LINT_EVAL)' \
	    -f package-lint-batch-and-exit $(ALL_SRC); \
	else \
	  echo "Skipping package-lint (set PACKAGE_LINT_DIR=/path/to/package-lint to run)."; \
	fi

check: lint test

clean:
	rm -f *.elc test/*.elc
