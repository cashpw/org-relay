EMACS ?= emacs
PLZ_DIR ?=
PACKAGE_LINT_DIR ?=
SELECTOR ?= t

CORE_SRC = org-relay-backend.el org-relay-model.el
OPT_SRC  =
ALL_SRC  = $(CORE_SRC) $(OPT_SRC)
TEST_SRC = test/org-relay-test-helpers.el \
           test/org-relay-model-test.el

PLZ_FLAGS = $(if $(PLZ_DIR),-L "$(PLZ_DIR)",)

.PHONY: test lint check clean

test:
	$(EMACS) --batch -Q $(PLZ_FLAGS) -L . -L test \
	  $(foreach f,$(filter-out test/org-relay-test-helpers.el,$(TEST_SRC)),-l $(basename $(notdir $(f)))) \
	  --eval '(ert-run-tests-batch-and-exit $(SELECTOR))'

lint: clean
	$(EMACS) --batch -Q -L . \
	  --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $(CORE_SRC)
	@if [ -n "$(strip $(OPT_SRC) $(TEST_SRC))" ]; then \
	  $(EMACS) --batch -Q $(PLZ_FLAGS) -L . -L test \
	    --eval '(setq byte-compile-error-on-warn t)' \
	    -f batch-byte-compile $(OPT_SRC) $(TEST_SRC); \
	fi
	@rm -f *.elc test/*.elc
	$(EMACS) --batch -Q \
	  --eval '(progn \
	            (require '\''checkdoc) \
	            (dolist (f '\''($(patsubst %,"%",$(ALL_SRC)))) \
	              (checkdoc-file f)) \
	            (dolist (name (list checkdoc-diagnostic-buffer "*Warnings*")) \
	              (when-let* ((buf (get-buffer name))) \
	                (with-current-buffer buf \
	                  (when (> (buffer-size) 0) \
	                    (princ (buffer-string)) \
	                    (kill-emacs 1))))))'
	@if [ -n "$(PACKAGE_LINT_DIR)" ] && [ -f org-relay.el ]; then \
	  $(EMACS) --batch -Q -L "$(PACKAGE_LINT_DIR)" -l package-lint \
	    --eval '(setq package-lint-main-file "org-relay.el" \
	                  package-lint-batch-fail-on-warnings t)' \
	    -f package-lint-batch-and-exit $(ALL_SRC); \
	else \
	  echo "Skipping package-lint (requires org-relay.el and PACKAGE_LINT_DIR)."; \
	fi

check: lint test

clean:
	rm -f *.elc test/*.elc
