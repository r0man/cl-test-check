# Run inside the Guix development shell:
#   guix shell -D -f guix.scm -- make test
#
# On ECL, in the development shell of the ECL variant of the package:
#   guix shell -D -f guix-ecl.scm -- make test LISP=ecl

LISP ?= sbcl
SBCL_FLAGS = --noinform --non-interactive --no-userinit
ECL_FLAGS = --norc

# The flags that make $(LISP) evaluate its --eval options without the
# user's initialisation files and without a debugger, and the options that
# end the image after them.  SBCL exits by itself; ECL would go on to read
# from the terminal.  Both exit non-zero when a form signals an error.
ifeq ($(findstring ecl,$(notdir $(LISP))),ecl)
LISP_FLAGS = $(ECL_FLAGS)
LISP_EXIT = --eval '(ext:quit 0)'
else
LISP_FLAGS = $(SBCL_FLAGS)
LISP_EXIT =
endif

LOAD_ASD = --eval '(require :asdf)' \
           --eval '(asdf:load-asd (truename "test-check.asd"))'

# Exit non-zero when a Parachute run has failures.  The failure database is
# off, so that no suite writes a .test-check/ directory into the repository;
# the tests of the database use temporary directories.
define run-suite
$(LISP) $(LISP_FLAGS) $(LOAD_ASD) \
  --eval '(asdf:load-system "$(1)")' \
  --eval '(setf test.check:*database-mode* :off)' \
  --eval '(let ((r (parachute:test (quote $(2)) :report (quote parachute:plain)))) (uiop:quit (if (eq :passed (parachute:status r)) 0 1)))'
endef

.PHONY: test test-core test-stateful test-parachute compile bench shrinking-challenge \
        doc info html pdf install-info clean

test: test-core test-stateful test-parachute

test-core:
	$(call run-suite,test-check/core-tests,:test.check.tests)

test-stateful:
	$(call run-suite,test-check/stateful-tests,:test.check.stateful.tests)

test-parachute:
	$(call run-suite,test-check/parachute-tests,:test.check.parachute.tests)

# Compile everything from scratch and fail on warnings.
compile:
	$(LISP) $(LISP_FLAGS) $(LOAD_ASD) \
	  --eval '(setf asdf:*compile-file-failure-behaviour* :error)' \
	  --eval '(asdf:load-system "test-check/tests" :force (quote ("test-check" "test-check/stateful" "test-check/parachute")))' \
	  $(LISP_EXIT)

# Benchmarks of the engine; prints a table.  Not part of `make test`.
bench:
	$(LISP) $(LISP_FLAGS) $(LOAD_ASD) \
	  --eval '(asdf:load-system "test-check/bench")' \
	  --eval '(test.check.bench:run)' \
	  $(LISP_EXIT)

# The shrinking-challenge problems; rewrites doc/shrinking-challenge.texi,
# an appendix of the manual.
shrinking-challenge:
	$(LISP) $(LISP_FLAGS) $(LOAD_ASD) \
	  --eval '(asdf:load-system "test-check/bench")' \
	  --eval '(test.check.bench:write-shrinking-challenge-report "doc/shrinking-challenge.texi")' \
	  $(LISP_EXIT)

# The manual, in Texinfo, as Info, HTML and PDF.  Building it needs GNU
# Texinfo, and TeX for the PDF; the Guix development shell has both:
#   guix shell -D -f guix.scm -- make doc
MAKEINFO ?= makeinfo
TEXI2PDF ?= texi2pdf
MANUAL = doc/test-check.texi
MANUAL_SOURCES = $(MANUAL) doc/shrinking-challenge.texi doc/manual.css

doc: info html pdf

info: doc/test-check.info

# Install the Info manual, by the GNU directory conventions:
#   make install-info prefix=/usr/local
# It does not update the Info dir file; package managers do that.
prefix ?= /usr/local
datarootdir ?= $(prefix)/share
infodir ?= $(datarootdir)/info
INSTALL ?= install
INSTALL_DATA ?= $(INSTALL) -m 644

install-info: doc/test-check.info
	$(INSTALL) -d $(DESTDIR)$(infodir)
	$(INSTALL_DATA) doc/test-check.info $(DESTDIR)$(infodir)/test-check.info

doc/test-check.info: $(MANUAL_SOURCES)
	$(MAKEINFO) --no-split -o $@ $(MANUAL)

# The HTML manual, on one page, with the stylesheet inlined and the Lisp
# examples (@example common-lisp) highlighted by Pygments.  The table of
# contents at the top is its navigation: the bars and menus of the nodes are
# left out.  doc/html/ is the tree the Pages workflow publishes.
html: doc/html/index.html

doc/html/index.html: $(MANUAL_SOURCES)
	rm -rf doc/html
	mkdir -p doc/html
	$(MAKEINFO) --html --no-split -c HEADERS=0 -c FORMAT_MENU=nomenu \
	  -c HIGHLIGHT_SYNTAX=pygments --css-include=doc/manual.css \
	  -o $@ $(MANUAL)

pdf: doc/test-check.pdf

doc/test-check.pdf: $(MANUAL_SOURCES)
	cd doc && $(TEXI2PDF) --batch --clean -o test-check.pdf test-check.texi

clean:
	find . -name '*.fasl' -delete
	rm -rf doc/html doc/test-check.info doc/test-check.pdf
