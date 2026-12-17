# test-check

Property-based testing for Common Lisp, with stateful, model-based and
parallel testing in the style of Quviq QuickCheck's `eqc_statem`.

A property states something that should hold for all values of some
generators. The library generates cases, and when one fails it shrinks the
case to a small one and prints it. For a system with state, the generated
value is a sequence of commands, which is run against the real system and
judged by a model of it; the same model also judges commands run in parallel
threads, which is how race conditions are found.

- Shrinking edits the recorded *choice sequence* of a failing case (the
  random decisions its generators made) and runs generation again, as
  Hypothesis does. No shrinker is written per generator, and dependent
  generators shrink well.
- A failing command sequence is printed as a Lisp form that runs when it is
  pasted into the REPL.
- Failures are saved as regression cases under `.test-check/` and replayed
  by every later run.
- External services are mocked as part of the model: the model says which
  calls a command is expected to make and generates their answers.
- A stepper runs a failing command sequence one command at a time, showing
  the model beside the real results.

Documentation:

- [doc/guide.md](doc/guide.md): the user guide, with three worked examples.
- [doc/api.md](doc/api.md): reference of every exported symbol.
- [examples/](examples/): the worked examples as loadable files.

## A property in 60 seconds

Packages are reached through package-local nicknames: `tc` for the engine,
`gen` for the generators. The snippets below run in order in one image,
started in the root of the repository, once ASDF finds the system (see
[Installation and development](#installation-and-development)).

```lisp
(asdf:load-system "test-check")

(defpackage #:example
  (:use #:cl)
  (:local-nicknames (#:tc #:test.check)
                    (#:gen #:test.check.generators)))
(in-package #:example)

(tc:defproperty reverse-involutive ((xs (gen:list (gen:integer))))
  (equal xs (reverse (reverse xs))))

(tc:check 'reverse-involutive)
```

```text
✓ REVERSE-INVOLUTIVE passed 100 cases (seed 2016389515109161968)
```

A property that does not hold: a sort that loses duplicates.

```lisp
(defun my-sort (xs)
  "Sorts, but drops duplicates: the bug."
  (sort (remove-duplicates xs) #'<))

(tc:defproperty sort-keeps-length ((xs (gen:list (gen:integer))))
  (let ((sorted (my-sort xs)))
    (tc:is= (length xs) (length sorted))
    (loop for (a b) on sorted
          while b
          do (tc:is (<= a b)))))

(tc:check 'sort-keeps-length :seed 42)
```

```text
✗ SORT-KEEPS-LENGTH falsified after 4 cases; shrunk in 15 attempts, 3 accepted (0 ms)

  xs = (0 0)

  (tc:is= (length xs) (length sorted)) was false
    expected: 2
    actual:   1

  seed 42, case seed 6349198060258255764, size 3
  replay: (tc:check 'example::sort-keeps-length :case-seed 6349198060258255764 :size 3)
```

The report shows the smallest failing case the shrinker found, the assertion
that was false with its values, and the form that runs this one case again.

## A stateful test in 60 seconds

[examples/circular-buffer.lisp](examples/circular-buffer.lisp) holds a
bounded queue, John Hughes's circular buffer, and this model of it. A model
state is a pure value; each command says when it may run (`:pre`), how to
call the real system (`:run`), what the state is afterwards (`:next`) and
what the result must be (`:post`). The stateful layer has the nickname `st`.

Load the stateful system and the example, and work in the example's
package, which has the three nicknames:

```lisp
(asdf:load-system "test-check/stateful")
(load "examples/circular-buffer.lisp")
(in-package #:test.check.examples.circular-buffer)
```

This is the model and the property, as the file defines them:

```lisp
(st:defmodel queue ()
  ((ptr :initform nil)
   (capacity :initform 0)
   (items :initform '())))

(st:defcommand new (queue) ((n (gen:integer 1 4)))
  (:pre  (null ptr))
  (:run  (make-buffer n))
  (:next :ptr result :capacity n :items '()))

(st:defcommand put (queue) ((q ptr) (x (gen:integer 0 9)))
  (:pre  (and ptr (< (length items) capacity)))
  (:run  (buffer-put q x))
  (:next :items (append items (list x)))
  (:post (tc:is= x result)))

(st:defcommand get (queue) ((q ptr))
  (:pre  (and ptr items t))
  (:run  (buffer-get q))
  (:next :items (rest items))
  (:post (tc:is= (first items) result)))

(st:defcommand size (queue) ((q ptr))
  (:pre  (and ptr t))
  (:run  (buffer-size q))
  (:post (tc:is= (length items) result)))

(tc:defproperty queue-sequential ((cmds (st:commands 'queue)))
  (st:run-commands cmds))
```

With one of the buffer's bugs switched on:

```lisp
(let ((*bug* :size-modulo-capacity))
  (tc:check 'queue-sequential :seed 1))
```

```text
✗ QUEUE-SEQUENTIAL falsified: postcondition of SIZE after 17 cases; shrunk 24 → 3 commands (18 attempts, 1 ms)

  cmds =
  (let* ((q (new 1)))    ; => #S(BUFFER :CELLS #(0) :INPUT 0 :OUTPUT 0 :COUNT 1)
    (put q 0)            ; => 0
    (size q))            ; => 0   ✗ postcondition

  The postcondition of size does not hold.
    (tc:is= (length items) result) was false
      expected: 1
      actual:   0
  model before SIZE: #<QUEUE :ptr #S(BUFFER :CELLS #(0) :INPUT 0 :OUTPUT 0 :COUNT 1) :capacity 1 :items (0)>
  The form runs as it stands inside (st:with-context (queue) ...).
  It reproduces the calls and their results, not the model's verdict: it checks no postcondition.
  To run the case against the model: (tc:recheck 'test.check.examples.circular-buffer:queue-sequential) or (st:step-through tc:*last-failure*).

  (st:run-commands queue) was false: the postcondition of SIZE does not hold

  seed 1, case seed 11904322950028659555, size 16
  replay: (tc:check 'test.check.examples.circular-buffer:queue-sequential :case-seed 11904322950028659555 :size 16)

  commands: 54 in 17 sequences
   37.0% SIZE
   27.8% PUT
   22.2% NEW
   13.0% GET
```

A sequence of 24 commands failed and was shrunk to three: a buffer of
capacity 1 that holds one element reports the size 0. The guide carries this
example, a race condition found by a parallel property, and a command with
mocked external calls from model to report.

## Systems and packages

| System | Package | Nickname | Contents |
|---|---|---|---|
| `test-check` | `test.check` | `tc` | Properties, assertions, runner, shrinker, reports, failure database |
| `test-check` | `test.check.generators` | `gen` | The generator library |
| `test-check/stateful` | `test.check.stateful` | `st` | Models, commands, sequential and parallel runs, mocking, stepper |
| `test-check/parachute` | `test.check.parachute` | | Properties as Parachute tests |

The nicknames are a convention, not global nicknames: declare them with
`:local-nicknames` in the test package, as above. `test.check.generators`
exports names such as `list`, `integer` and `let`, so it is not meant to be
used with `:use`.

Dependencies: `test-check` needs `alexandria`; `test-check/stateful` adds
`bordeaux-threads` and `closer-mop`; `test-check/parachute` adds
`parachute`.

## Installation and development

The library is not in Quicklisp. Put the repository where ASDF finds it, or
load the system definition by hand:

```lisp
(asdf:load-asd "/path/to/cl-test-check/test-check.asd")
(asdf:load-system "test-check/stateful")   ; loads test-check too
```

The repository has a Guix file that provides SBCL and the dependencies.
All development commands run inside that shell:

```sh
guix shell -D -f guix.scm               # a shell with SBCL and dependencies
guix shell -D -f guix.scm -- make test     # the three test suites
guix shell -D -f guix.scm -- make compile  # recompile everything; warnings are errors
guix shell -D -f guix.scm -- make bench    # engine benchmarks; prints a table
```

`make test` runs `test-core`, `test-stateful` and `test-parachute`, which
can also be run one at a time. The suites run with the failure database
off, so they write no `.test-check/` directory into the repository.
`make shrinking-challenge` runs the public shrinking-challenge problems and
rewrites [doc/shrinking-challenge.md](doc/shrinking-challenge.md).

The suites also run on ECL. `guix-ecl.scm` is the ECL variant of the
package; ECL compiles through C, so a full run takes several minutes:

```sh
guix shell -D -f guix-ecl.scm                         # a shell with ECL and dependencies
guix shell -D -f guix-ecl.scm -- make test LISP=ecl   # the three test suites on ECL
guix build -f guix-ecl.scm                            # build the ECL package and run its tests
```

To run one of the examples from a shell:

```sh
guix shell -D -f guix.scm -- sbcl --noinform --non-interactive --no-userinit \
  --eval '(require :asdf)' \
  --eval '(asdf:load-asd (truename "test-check.asd"))' \
  --eval '(asdf:load-system "test-check/stateful")' \
  --eval '(setf test.check:*database-mode* :off)' \
  --load examples/circular-buffer.lisp \
  --eval '(test.check:check (quote test.check.examples.circular-buffer:queue-sequential))'
```

### A REPL in Emacs with SLY or SLIME

The simplest way is to let Emacs start SBCL inside the Guix shell. Add the
implementation to your Emacs configuration; SLY and SLIME then load their
own server into it, so the versions always match.

```elisp
;; SLY
(setq sly-lisp-implementations
      '((test-check ("guix" "shell" "-D" "-f" "guix.scm" "--" "sbcl"))))

;; SLIME
(setq slime-lisp-implementations
      '((test-check ("guix" "shell" "-D" "-f" "guix.scm" "--" "sbcl"))))
```

Run `M-x sly` or `M-x slime` from a buffer in the top directory of the
repository (`README.md`, say, or a Dired buffer of it), so that `guix.scm`
is found in the current directory. With several implementations
configured, `M-- M-x sly` or `M-- M-x slime` asks which one to start.

The other way is to start the server in a terminal and connect to it. The
server comes from the Guix package `sbcl-slynk` for SLY or
`sbcl-slime-swank` for SLIME, and its version has to match the one of the
Emacs package (`emacs-sly` and `emacs-slime` from Guix do).

```sh
# SLY; then M-x sly-connect RET localhost RET 4005 RET
guix shell -D -f guix.scm sbcl sbcl-slynk -- sbcl \
  --eval '(require :asdf)' \
  --eval '(asdf:load-system "slynk")' \
  --eval '(slynk:create-server :port 4005 :dont-close t)'

# SLIME; then M-x slime-connect RET localhost RET 4005 RET
guix shell -D -f guix.scm sbcl sbcl-slime-swank -- sbcl \
  --eval '(require :asdf)' \
  --eval '(asdf:load-system "swank")' \
  --eval '(swank:create-server :port 4005 :dont-close t)'
```

Either way, load the library at the REPL. The dependencies come from the
Guix shell; the library itself is loaded from the checkout:

```lisp
(asdf:load-asd (truename "test-check.asd"))
(asdf:load-system "test-check/stateful")
```

## Status and limits

Version 0.1.0. The interfaces described in the guide are implemented and
tested; they may still change.

- The library is developed on SBCL and its suites also pass on ECL, where
  it is much slower and failure reports carry no backtrace; see the
  guide's section on Lisp implementations. Code that depends on the
  implementation is confined to `src/impl.lisp`. CCL is untested.
- A failing run writes to `.test-check/` in the current directory unless
  `tc:*database-mode*` is `:off` or `:read-only`; see the guide's chapter
  on the failure database.
- Parallel properties depend on thread scheduling and are not
  reproducible: a failure that was found may not fail again when replayed.
  They take two or three branches of a few commands each; the search for
  an explanation of a parallel run is exponential in the branch length.
- There is no deterministic scheduler, no targeted or coverage-guided
  generation, no FiveAM integration and no JSON reporter.
- Timeouts are cooperative: a case or a command is measured and fails if it
  returns late. A call that never returns is not interrupted unless
  `tc:check` is given `:interrupt t`, which is unsafe for code that holds
  locks or connections.

## Licence

MIT; see [LICENSE](LICENSE).
