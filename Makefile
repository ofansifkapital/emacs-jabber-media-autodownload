EMACS ?= emacs
EMACS_OPTS ?= -Q --batch
LOADPATH := -L lisp -L /usr/share/emacs/site-lisp/elpa/fsm-0.2.1 -L /usr/share/emacs/site-lisp/elpa/keymap-popup-0.4.3
JABBER_LISP ?= ../emacs-jabber/lisp

.PHONY: test compile checkdoc clean

test: compile
	$(EMACS) $(EMACS_OPTS) $(LOADPATH) -L $(JABBER_LISP) -L tests \
	  -l tests/jabber-test-media-autodownload.el -f ert-run-tests-batch

compile:
	$(EMACS) $(EMACS_OPTS) $(LOADPATH) -L $(JABBER_LISP) \
	  --eval "(setq byte-compile-error-on-warn t)" \
	  -f batch-byte-compile lisp/*.el

checkdoc:
	$(EMACS) $(EMACS_OPTS) --eval "(checkdoc-file \"lisp/emacs-jabber-media-autodownload.el\")"

clean:
	rm -f lisp/*.elc tests/*.elc
