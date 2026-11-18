# Run inside the Guix development shell:
#   guix shell -D -f guix.scm -- make test

LISP ?= sbcl
SBCL_FLAGS = --noinform --non-interactive --no-userinit
LOAD_ASD = --eval '(require :asdf)' \
           --eval '(asdf:load-asd (truename "test-check.asd"))'

# Exit non-zero when a Parachute run has failures.  The failure database is
# off, so that no suite writes a .test-check/ directory into the repository;
# the tests of the database use temporary directories.
define run-suite
$(LISP) $(SBCL_FLAGS) $(LOAD_ASD) \
  --eval '(asdf:load-system "$(1)")' \
  --eval '(setf test.check:*database-mode* :off)' \
  --eval '(let ((r (parachute:test (quote $(2)) :report (quote parachute:plain)))) (uiop:quit (if (eq :passed (parachute:status r)) 0 1)))'
endef

.PHONY: test test-core test-stateful test-parachute compile bench shrinking-challenge clean

test: test-core test-stateful test-parachute

test-core:
	$(call run-suite,test-check/core-tests,:test.check.tests)

test-stateful:
	$(call run-suite,test-check/stateful-tests,:test.check.stateful.tests)

test-parachute:
	$(call run-suite,test-check/parachute-tests,:test.check.parachute.tests)

# Compile everything from scratch and fail on warnings.
compile:
	$(LISP) $(SBCL_FLAGS) $(LOAD_ASD) \
	  --eval '(setf asdf:*compile-file-failure-behaviour* :error)' \
	  --eval '(asdf:load-system "test-check/tests" :force (quote ("test-check" "test-check/stateful" "test-check/parachute")))'

# Benchmarks of the engine; prints a table.  Not part of `make test`.
bench:
	$(LISP) $(SBCL_FLAGS) $(LOAD_ASD) \
	  --eval '(asdf:load-system "test-check/bench")' \
	  --eval '(test.check.bench:run)'

# The shrinking-challenge problems; rewrites doc/shrinking-challenge.md.
shrinking-challenge:
	$(LISP) $(SBCL_FLAGS) $(LOAD_ASD) \
	  --eval '(asdf:load-system "test-check/bench")' \
	  --eval '(test.check.bench:write-shrinking-challenge-report "doc/shrinking-challenge.md")'

clean:
	find . -name '*.fasl' -delete
