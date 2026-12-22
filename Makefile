# Commands for working on the repository without Nix. With Nix: `nix flake check`.

EMACS   ?= emacs
# Sinopia (avit-io/sinopia): a clone beside this one, or SINOPIA=… its root. Its lisp/ is the
# library, and its tools/good-parts.el is the check of the subset this is written in.
SINOPIA ?= ../sinopia
# Ocra (avit-io/ocra): a clone beside this one, or OCRA=… its lisp/. Only for the site.
OCRA    ?= ../ocra/lisp

.PHONY: test compile libro site

# The book (libro/*.org): every example evaluated again, and what Emacs answers written under
# it. The test spolvero-libro-is-current checks it stays so.
libro:
	$(EMACS) --batch -Q -L lisp -L $(SINOPIA)/lisp -l tools/libro.el -f spolvero-libro-update

# The laws, as tests of ERT.
test:
	$(EMACS) --batch -Q -L lisp -L $(SINOPIA)/lisp -l $(SINOPIA)/tools/good-parts.el \
	  $(patsubst %,-l %,$(wildcard test/*-test.el)) -f ert-run-tests-batch-and-exit

# No warning is let through.
compile:
	$(EMACS) --batch -Q -L lisp -L $(SINOPIA)/lisp --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile lisp/*.el; \
	  status=$$?; rm -f lisp/*.elc; exit $$status

# The site, in _build/spolvero: the book, a page a chapter, as Ocra writes a folder of Org.
site:
	$(EMACS) --batch -Q -L $(OCRA) -l ocra-libro -f ocra-libro-batch libro _build/spolvero
	@echo "Open _build/spolvero/index.html"
