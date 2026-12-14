EMACS ?= emacs
SRCS := $(wildcard elff*.el)
TESTS := $(wildcard test/*-test.el)

.PHONY: test compile checkdoc clean

test:
	$(EMACS) -Q --batch --eval "(setq load-prefer-newer t)" -L . -L test -l test/elff-test-helper.el \
	  $(addprefix -l ,$(TESTS)) -f ert-run-tests-batch-and-exit

compile:
	$(EMACS) -Q --batch -L . \
	  --eval '(setq byte-compile-error-on-warn t load-prefer-newer t)' \
	  -f batch-byte-compile $(SRCS)

checkdoc:
	$(EMACS) -Q --batch -L . \
	  --eval '(setq checkdoc-arguments-in-order-flag nil)' \
	  --eval '(dolist (f command-line-args-left) (checkdoc-file f))' $(SRCS)

clean:
	rm -f *.elc test/*.elc
