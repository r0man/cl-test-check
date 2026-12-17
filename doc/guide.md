# test-check user guide

This guide explains how to write properties and generators, how to test a
stateful system against a model, sequentially and in parallel, how to mock
the external calls of a command, and how to work with the failures the
library finds. Every piece of output shown was printed by the library;
long backtraces are cut with `...`. Durations and object addresses differ
from run to run.

The [API reference](api.md) lists every exported symbol. The three worked
examples are loadable files under [`examples/`](../examples/).

## Contents

1. [Setup](#1-setup)
2. [Writing properties](#2-writing-properties)
3. [Generators](#3-generators)
4. [Worked example: the circular buffer](#4-worked-example-the-circular-buffer)
5. [Rules for model functions](#5-rules-for-model-functions)
6. [Worked example: the ticket dispenser in parallel](#6-worked-example-the-ticket-dispenser-in-parallel)
7. [Worked example: mocked external calls](#7-worked-example-mocked-external-calls)
8. [The failure database](#8-the-failure-database)
9. [The stepper](#9-the-stepper)
10. [Parachute integration](#10-parachute-integration)
11. [Troubleshooting](#11-troubleshooting)

## 1. Setup

The library is three ASDF systems. `test-check` holds the engine and the
generators; `test-check/stateful` adds models and commands;
`test-check/parachute` runs properties as Parachute tests.

A test package reaches the library through package-local nicknames. The
guide uses these three throughout:

```lisp
(asdf:load-system "test-check/stateful")

(defpackage #:example
  (:use #:cl)
  (:local-nicknames (#:tc #:test.check)
                    (#:gen #:test.check.generators)
                    (#:st #:test.check.stateful)))
(in-package #:example)
```

Do not `:use` `test.check.generators`: it exports `list`, `integer`, `let`
and other names of `common-lisp`.

A failing run saves its minimal case under `.test-check/` in the current
directory ([chapter 8](#8-the-failure-database)). To keep experiments at the
REPL from writing there, turn the database off first:

```lisp
(setf tc:*database-mode* :off)
```

All output in this guide was produced with the database off unless the text
says otherwise.

### 1.1 Lisp implementations

The library is developed on SBCL, and its three test suites also pass on
ECL (24.5.10). The output in this guide is SBCL's. Everything that depends
on the implementation is in `src/impl.lisp`, with a portable fallback for
any other Lisp. On ECL these things differ:

- **Symbols in reports.** A report shows forms in the package of the
  property or the model. SBCL prints a symbol there with the package-local
  nickname, `(tc:is (< x 10))`; ECL's printer writes the name of the
  package, `(test.check:is (< x 10))`. Both read back as the same form, so
  a printed case can be pasted on either.
- **Mocking by replacing a function.** ECL compiles a call between two
  functions of one file as a direct call, which a replaced global
  definition does not reach. The `notinline` declaration of
  [section 7.1](#71-the-system-under-test) is therefore required on ECL
  and must stand before the first caller in the file. The library cannot
  see the omission; a mock that is never reached shows as a missing call
  with the hint that the mock "has never been called".
- **`:interrupt t`** ([section 2.6](#26-errors-timeouts-and-rejected-cases))
  works where ECL has threads, as on SBCL. ECL has no timers, so every
  case starts a thread that watches the clock, which costs a few
  milliseconds per case.
- **Backtraces.** A failure that signals carries no backtrace: ECL has no
  record of the calls of natively compiled code.
- **`long-float`** is a format of its own on ECL. `(gen:of-type
  'long-float)` yields long floats, with the values that `gen:double`
  generates; the failure database writes and reads them as they are.
- **`gen:let` and `for-all`** evaluate a generator form once, ahead of the
  draws, when it mentions no earlier binding. SBCL finds out by walking
  the code. Elsewhere the library expands every macro it can find by name
  in the form, which may count a form as dependent that is not; that form
  is then evaluated at every draw, which costs time and changes no result.
- **The stepper.** `st:step-into` runs the command under `cl:step`, which
  on ECL steps evaluated code only ([section 9.2](#92-stepping)).
- **Speed and allocation.** The figures in this guide and the bounds the
  suite asserts for time and allocation are SBCL's. ECL runs a trivial
  property at some 50,000 cases per second, where SBCL runs more than a
  million, and it compiles through C, so loading the library for the
  first time takes a minute or two. The allocation tests do not run on
  ECL, and the one bound on shrinking time is skipped there.

## 2. Writing properties

### 2.1 Properties and runs

`tc:defproperty` defines a named property: a list of bindings, each a
variable and a generator form, and a body that is run with generated values.

```lisp
(tc:defproperty reverse-involutive ((xs (gen:list (gen:integer))))
  (equal xs (reverse (reverse xs))))

(tc:check 'reverse-involutive)
```

```text
✓ REVERSE-INVOLUTIVE passed 100 cases (seed 2016389515109161968)
```

`tc:check` generates cases, by default 100, and stops at the first that
fails. Each case is generated at a *size*, a number that generators use to
bound what they produce; sizes ramp from 0 to 100 across the run, so the
first cases are small. A run has a *seed*, printed in the report, and each
case has a seed of its own, derived from the run seed and the case number.

`tc:for-all` makes an anonymous property with the same syntax, for use at
the REPL:

```lisp
(tc:check (tc:for-all ((x (gen:integer))) (= x (- (- x)))))
```

The most used arguments of `tc:check`:

| Argument | Meaning | Default |
|---|---|---|
| `:cases` | number of cases | `tc:*default-cases*`, 100 |
| `:seed` | seed of the run | random |
| `:max-size` | size of the last case | `tc:*default-max-size*`, 100 |
| `:case-seed`, `:size` | run this one case and nothing else | |
| `:timeout` | seconds one case may take | none |
| `:time-budget` | seconds for the whole run, checked between cases | none |
| `:shrink` | `nil` turns shrinking off | `t` |
| `:reporter` | `nil` prints nothing | `tc:*reporter*` |
| `:database` | `:read-write`, `:read-only` or `:off` | `tc:*database-mode*` |

A property can set defaults for its own runs with options at the head of
its body: `(:cases 500)`, `(:timeout 2)`, and so on.

`tc:check` returns a `tc:result`. `tc:result-passed-p` says whether the run
passed, `tc:result-failure` returns the failure object, and
`tc:*last-failure*` always holds the most recent failure.

### 2.2 Reading a failure report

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

- The heading gives the *failure class* (`falsified`), how many cases the
  run had started, and what shrinking did: it ran the property 15 times and
  accepted 3 smaller cases.
- `xs = (0 0)` is the *minimal case*: the smallest failing case the shrinker
  found. The values of all bindings are printed.
- The false assertion is printed as written, with the values it compared.
- The last lines give the seeds and the form that runs the case the failure
  was found in again. That form regenerates the *original* case from its
  seed and shrinks it again; it needs no database.

The failure classes:

| Class | Meaning |
|---|---|
| `falsified` | an assertion was false, or a boolean-style body returned false |
| `signalled` | the body signalled an error |
| `timeout` | the case returned after its timeout |
| `gave-up` | too many cases were rejected ([11.1](#111-gave-up)) |
| `flaky` | the case failed, then passed when it was replayed ([11.3](#113-flaky)) |
| `overrun` | a case drew more than `tc:*max-choices*` choices |
| `insufficient-coverage` | no case failed, but a `tc:cover` requirement was not met |

### 2.3 Assertion style and boolean style

A case passes when its body signals nothing and no assertion in it was
false. Whether the body's *return value* also counts depends on the style
of the property, which `tc:defproperty` decides when it expands:

- **Assertion style.** The source of the body names an assertion operator:
  `tc:is`, `tc:is=`, `tc:is<`, or one a layer registered, such as
  `st:run-commands`. The return value is ignored.
- **Boolean style.** The source names no assertion operator. The body must
  return true, as in test.check or QuickCheck.

The search looks at the source as written and expands no macros.

The reason for the rule is that a body made of assertions often ends in a
form that returns `nil`. This property is in assertion style and passes,
also on the empty list, where `dolist` returns `nil` and no assertion runs:

```lisp
(tc:defproperty all-small ((xs (gen:list (gen:integer 0 5))))
  (dolist (x xs) (tc:is (<= x 5))))

(tc:check 'all-small :seed 1)
```

```text
✓ ALL-SMALL passed 100 cases (seed 1)
```

The source search cannot see an assertion made in a helper function. The
next body names no assertion operator, so it is in boolean style. In a case
that evaluates an assertion through the helper, the return value is ignored
after all; but on the empty list no assertion runs, `dolist` returns `nil`,
and the case fails:

```lisp
(defun check-small (x) (tc:is (<= x 5)))

(tc:defproperty helper-style ((xs (gen:list (gen:integer 0 5))))
  (dolist (x xs) (check-small x)))

(tc:check 'helper-style :seed 1)
```

```text
✗ HELPER-STYLE falsified after 1 case; shrunk in 1 attempt, 0 accepted (0 ms)

  xs = NIL

  The body returned NIL, and no assertion ran.
  If the return value is not meant to count, end the body with T,
  or define the property with (:result nil).

  seed 1, case seed 10451216379200822465, size 0
  replay: (tc:check 'example::helper-style :case-seed 10451216379200822465 :size 0)
```

The report names both remedies. The option `(:result nil)` makes the return
value never count; `(:result t)` makes it count always.

```lisp
(tc:defproperty helper-style-2 ((xs (gen:list (gen:integer 0 5))))
  (:result nil)
  (dolist (x xs) (check-small x)))

(tc:check 'helper-style-2 :seed 1)
```

```text
✓ HELPER-STYLE-2 passed 100 cases (seed 1)
```

A package that defines its own assertion macros registers them with
`tc:define-assertion-operator`, in a file or form that is compiled before
the properties that use them.

### 2.4 The assertions

`(tc:is form)` asserts that `form` is true. When `form` is a function call,
the values of its arguments are recorded. An optional string is shown in
the report:

```lisp
(tc:defproperty msg ((x (gen:integer)) (y (gen:integer)))
  (tc:is (< (+ x y) 10) "sums stay small"))

(tc:check 'msg :seed 1)
```

```text
✗ MSG falsified after 15 cases; shrunk in 18 attempts, 2 accepted (0 ms)

  x = 0
  y = 10

  (tc:is (< (+ x y) 10)) was false: sums stay small
    with: 10 10

  seed 1, case seed 8042142155559163816, size 14
  replay: (tc:check 'example::msg :case-seed 8042142155559163816 :size 14)
```

`(tc:is= expected actual)` compares with `equal`, or with the function
given as `:test`, and reports both values. `(tc:is< a b ...)` asserts that
real numbers are strictly increasing.

### 2.5 An assertion is not a predicate

An assertion returns `t` or `nil` and never transfers control: the body
goes on after a false assertion. It also *records* its outcome in the
*assertion scope* it runs in, and the body of a property is such a scope. A
case fails when any assertion recorded in the scope of its body was false,
whatever was done with the value the assertion returned.

So an assertion cannot be used as a test whose result is then combined:

```lisp
(tc:defproperty one-or-two ((a (gen:element '(1 2))))
  (or (tc:is= 1 a) (tc:is= 2 a)))

(tc:check 'one-or-two :seed 1)
```

```text
✗ ONE-OR-TWO falsified after 1 case; shrunk in 2 attempts, 0 accepted (0 ms)

  a = 2

  (tc:is= 1 a) was false
    expected: 1
    actual:   2

  seed 1, case seed 10451216379200822465, size 0
  replay: (tc:check 'example::one-or-two :case-seed 10451216379200822465 :size 0)
```

When `a` is 2, the first assertion is false and is recorded; that the `or`
then succeeds changes nothing. Combine the conditions inside one assertion:

```lisp
(tc:defproperty one-or-two-right ((a (gen:element '(1 2))))
  (tc:is (or (= a 1) (= a 2))))
```

Assertions do not transfer control so that code can evaluate a check
speculatively. `tc:with-assertion-scope` opens a nested scope and returns
the records of the false assertions instead of failing anything; the
stateful layer evaluates every postcondition this way.

Because the body continues after a false assertion, later code often
signals an error on the same bad value. The *first failing event* decides
the failure class; the error is shown after the assertion:

```lisp
(tc:defproperty first-event ((xs (gen:list (gen:integer))))
  (tc:is (consp xs))
  (tc:is (integerp (car (the cons xs)))))

(tc:check 'first-event :seed 1)
```

```text
✗ FIRST-EVENT falsified after 1 case; shrunk in 1 attempt, 0 accepted (1 ms)

  xs = NIL

  (tc:is (consp xs)) was false
    with: nil
  Then the body signalled TYPE-ERROR:
    The value
      NIL
    is not of type
      CONS
  backtrace:
    ...

  seed 1, case seed 10451216379200822465, size 0
  replay: (tc:check 'example::first-event :case-seed 10451216379200822465 :size 0)
```

An assertion belongs to the thread that opened the scope. One evaluated in
a thread the body started records nowhere; see the documentation string of
`tc:is` for what to do instead.

### 2.6 Errors, timeouts and rejected cases

A body that signals an error fails as `signalled`. The report shows the
condition and the backtrace taken where it was signalled:

```lisp
(tc:defproperty div ((x (gen:integer)) (y (gen:integer)))
  (integerp (floor x y)))

(tc:check 'div :seed 1)
```

```text
✗ DIV signalled DIVISION-BY-ZERO after 1 case; shrunk in 2 attempts, 1 accepted (1 ms)

  x = 0
  y = 0

  The body signalled DIVISION-BY-ZERO:
    arithmetic error DIVISION-BY-ZERO signalled
    Operation was (/ 0 0).
  backtrace:
    Backtrace for: #<SB-THREAD:THREAD tid=30073 "main thread" RUNNING {10019A0593}>
    0: (SB-KERNEL::FLOOR1 0 0)
    ...

  seed 1, case seed 10451216379200822465, size 0
  replay: (tc:check 'example::div :case-seed 10451216379200822465 :size 0)
```

Which conditions count is set by `tc:*signalled-condition-type*`, by
default errors and stack exhaustion.

`tc:assume` rejects a case that does not meet a condition; a rejected case
counts neither as passed nor as failed:

```lisp
(tc:defproperty some-rejected ((x (gen:integer)) (y (gen:integer)))
  (tc:assume (/= y 0))
  (integerp (floor x y)))

(tc:check 'some-rejected :seed 1)
```

```text
✓ SOME-REJECTED passed 100 cases, 7 rejected (seed 1)
```

A timeout is cooperative: the case is measured, and fails when it returns
late. Nothing is interrupted unless `:interrupt t` is passed, which is
unsafe for code that holds locks or connections.

```lisp
(tc:defproperty slow ((x (gen:integer 0 10)))
  (:timeout 0.01)
  (when (> x 5) (sleep 0.05))
  t)

(tc:check 'slow :seed 1)
```

```text
✗ SLOW timed out after 3 cases; shrunk in 6 attempts, 1 accepted (100 ms)

  x = 6

  The case took 50 ms.

  seed 1, case seed 17911839290282890590, size 2
  replay: (tc:check 'example::slow :case-seed 17911839290282890590 :size 2)
```

### 2.7 Statistics

`tc:classify` counts the case under a label when a condition holds,
`tc:collect` counts it under a value, and the report of a passing run shows
the distribution:

```lisp
(tc:defproperty stats ((xs (gen:list (gen:integer))))
  (tc:classify (null xs) "empty")
  (tc:classify (> (length xs) 5) "long")
  (tc:collect (min 3 (length xs)))
  (equal xs (reverse (reverse xs))))

(tc:check 'stats :seed 1)
```

```text
✓ STATS passed 100 cases (seed 1)
   81.0% long
    3.0% empty
   89.0% 3
    6.0% 1
    3.0% 0
    2.0% 2
```

`tc:cover` is `tc:classify` with a requirement: the run fails when the
label is under-represented, although no case failed.

```lisp
(tc:defproperty covered ((xs (gen:list (gen:integer))))
  (tc:cover 50 (null xs) "empty")
  (equal xs (reverse (reverse xs))))

(tc:check 'covered :seed 1)
```

```text
✗ COVERED has insufficient coverage

  empty: 3.0% of the cases, at least 50% required.
```

### 2.8 Shrinking and the failure signature

A property can fail in more than one way. While shrinking, the library
accepts a smaller case only when it fails with the same *failure
signature* as the case being shrunk: the failure class plus a detail, which
is the printed assertion for `falsified` and the condition class for
`signalled`. Otherwise a failure could turn into another one on the way
down, and the report would describe a bug that was not the one found.

A case that fails with another signature is kept as a *secondary failure*
and listed after the main one:

```lisp
(tc:defproperty two-bugs ((xs (gen:list (gen:integer 0 100))))
  (tc:is (< (length xs) 4))
  (when (find-if (lambda (x) (>= x 90)) xs)
    (error "too big")))

(tc:check 'two-bugs :seed 5 :cases 300)
```

```text
✗ TWO-BUGS falsified after 21 cases; shrunk in 9 attempts, 3 accepted (0 ms)

  xs = (0 0 0 0)

  (tc:is (< (length xs) 4)) was false
    with: 4 4

  seed 5, case seed 2118876895552091609, size 6
  replay: (tc:check 'example::two-bugs :case-seed 2118876895552091609 :size 6)

  Shrinking also met another failure, (:SIGNALLED SIMPLE-ERROR):

  xs = (22 90 17)
  The body signalled SIMPLE-ERROR:
    too big
```

Secondary failures are not shrunk. At most 8 are held.

Shrinking is bounded by `:shrink-attempts` (default 5000 runs of the
property) and `:shrink-seconds` (default 30). The report says when a budget
ended it.

### 2.9 Failures in interactive use

When a property fails, `tc:check` signals the condition
`tc:property-failed`, which is not an error: unhandled, it does nothing and
`tc:check` returns. While it is signalled these restarts are active:

| Restart | Effect |
|---|---|
| `tc:debug-minimal` | run the minimal case again with the debugger enabled, so that the failing frame is live |
| `tc:show-original` | report the first failing case, as it was before shrinking |
| `tc:shrink-more` | go on shrinking with a fresh budget |
| `continue` | return the result |

With `tc:*break-on-failure*` true, or `:break-on-failure t`, `tc:check`
enters the debugger with this condition, and the restarts can be chosen
there. A handler can invoke them too; each has a function of the same name:

```lisp
(handler-bind ((tc:property-failed #'tc:show-original))
  (tc:check 'div :seed 1))
```

After the usual report this prints:

```text
The first failing case of DIV:

  x = 0
  y = 0

  The body signalled DIVISION-BY-ZERO:
    arithmetic error DIVISION-BY-ZERO signalled
    Operation was (/ 0 0).
```

## 3. Generators

### 3.1 Trying generators out

A generator is an object that produces values from random choices and a
size. `gen:sample` returns values at sizes 0, 1, 2 and so on, and
`gen:generate` returns one value; both take a `:seed`.

```lisp
(gen:sample (gen:integer) :seed 1)
;; => (0 1 2 -1 2 -3 2 -3 -8 4)

(gen:sample (gen:list (gen:integer 0 9)) :seed 1)
;; => (NIL NIL NIL (6 1 9) (5 2 5 6) NIL (3 6 8 4) (6 8 0 2 3 4 4) (1) (8 0 8 1))

(gen:generate (gen:tuple (gen:boolean) (gen:keyword)
                         (gen:ascii-string :max-length 5))
              :seed 1)
;; => (NIL :IPD ".")
```

The library, by group; the reference has the arguments of each:

| Group | Generators |
|---|---|
| Primitive | `return` `boolean` `integer` `natural` `ratio` `float` `double` `character` `element` |
| Text | `string` `ascii-string` `symbol` `keyword` `octets` |
| Collections | `list` `vector` `tuple` `plist` `alist` `hash-table` `set` `shuffle` `subsequence` |
| Combinators | `fmap` `bind` `such-that` `one-of` `frequency` `weighted` `sized` `resize` `scale` `recursive` `no-shrink` |
| Syntax | `gen:let` |
| Types | `of-type` |

Some points that are easy to get wrong:

- `(gen:integer)` without bounds ranges over [-size, size]; it does not
  produce large numbers. Give bounds for a fixed range:
  `(gen:integer 0 1000000)`.
- `gen:symbol` and `gen:keyword` draw from a fixed pool of 18 278 names, `A`
  to `ZZZ`. Symbols are interned, and an interned symbol is never
  collected, so names drawn without a bound would fill a package for good.
  `gen:symbol` interns in the package `TEST.CHECK.SYMBOLS` unless given
  `:package`:

  ```lisp
  (gen:sample (gen:symbol) :seed 1 :count 5)
  ;; => (TEST.CHECK.SYMBOLS::VR TEST.CHECK.SYMBOLS::TIX TEST.CHECK.SYMBOLS::C
  ;;     TEST.CHECK.SYMBOLS::WBH TEST.CHECK.SYMBOLS::VNO)
  ```

- A binding form takes a generator, never a bare type specifier:
  `(integer 0 100)` cannot be told from a function call when the macro
  expands. Wrap a type in `gen:of-type`:

  ```lisp
  (gen:sample (gen:of-type '(or null (integer 0 100))) :seed 1)
  ;; => (51 NIL 20 97 NIL 72 NIL 88 63 NIL)
  ```

  Types defined with `deftype` that expand to supported types work as they
  are; for others, define a method on `gen:type-generator`.

### 3.2 Dependent values: `gen:let`

`gen:let` draws its bindings in sequence, and a generator form may use the
variables bound before it. Bindings in `tc:defproperty` work the same way.

```lisp
(defun range ()
  (gen:let ((lo (gen:integer 0 10))
            (hi (gen:integer lo 20)))
    (cons lo hi)))

(gen:sample (range) :seed 1 :count 5)
;; => ((5 . 8) (2 . 18) (7 . 11) (3 . 9) (4 . 6))

(tc:check (tc:for-all ((r (range)))
            (tc:is (< (- (cdr r) (car r)) 7)))
          :seed 1)
```

```text
✗ anonymous property falsified after 1 case; shrunk in 7 attempts, 2 accepted (0 ms)

  r = (0 . 7)

  (tc:is (< (- (cdr r) (car r)) 7)) was false
    with: 7 7

  seed 1, case seed 10451216379200822465, size 0
```

Both parts shrank, although the second depends on the first. `gen:bind` is
the same thing as a function, for programmatic use.

### 3.3 How shrinking works

The library does not shrink values. Every random decision a generator makes
is a *choice*: a non-negative integer drawn from a *source*. A test case is
the sequence of the choices its generators made. To shrink a failing case,
the shrinker edits that sequence (deletes parts, lowers numbers, sorts
parts) and runs the generators again on the edited sequence. A generator
that replays a sequence reads the choices from it instead of drawing them;
a choice that is out of range is clamped, and past the end every choice
reads as 0.

Three consequences:

- No generator needs a shrinker of its own, and values built with
  `gen:fmap`, `gen:let` or `gen:bind` shrink like any others.
- A shrunk value is always one the generator can produce: an invariant the
  generator establishes holds for the minimal case too.
- How well a generator shrinks depends on how it maps choices to values.
  "Smaller" means a shorter choice sequence, or the same length with lower
  numbers. A generator shrinks well when lower choices give simpler values.

A generator must be a pure function of its choices and the size. One that
consults a global counter, the clock or `cl:random` cannot be replayed, and
its failures show up as `flaky`.

### 3.4 Generators that shrink well

The built-in generators follow these encoding rules, and a composed
generator inherits their effect when its author keeps them in mind.

**The choice 0 is the simplest value.** Integers are encoded as the
distance from the bound nearest zero, with the sign in the lowest bit, so
they shrink toward zero and a negative number shrinks toward its positive
counterpart. `gen:element` shrinks toward the first element of its
sequence, characters toward `#\a`, floats toward small non-negative
integers.

**List the simple alternatives first.** `gen:one-of`, `gen:frequency` and
`gen:element` shrink toward their first alternative. In the two generators
below only the order differs. The property fails for any `n` of 5 or more,
whatever `s` is:

```lisp
(defun bad-shape ()
  (gen:one-of (gen:list (gen:integer) :min-length 1)
              (gen:return :none)))

(defun good-shape ()
  (gen:one-of (gen:return :none)
              (gen:list (gen:integer) :min-length 1)))

(tc:check (tc:for-all ((s (bad-shape)) (n (gen:integer))) (< n 5)) :seed 1)
```

```text
✗ anonymous property falsified after 9 cases; shrunk in 19 attempts, 6 accepted (0 ms)

  s = (0)
  n = 5
  ...
```

```lisp
(tc:check (tc:for-all ((s (good-shape)) (n (gen:integer))) (< n 5)) :seed 1)
```

```text
✗ anonymous property falsified after 7 cases; shrunk in 13 attempts, 3 accepted (0 ms)

  s = :NONE
  n = 5
  ...
```

With the list first, the minimal case carries a list that has nothing to do
with the failure. In a recursive generator this rule is what makes values
shrink toward leaves: the leaf must be the first alternative.

**Collections ask "one more?" before each element.** A collection is not
encoded as a length followed by elements. Before each element a choice says
whether there is another one, so the choices of one element form a
contiguous region, called a *span*, and deleting the span deletes the
element. With a length prefix, deleting an element's choices would leave
the length unchanged, and the following choices would be read as other
elements. Build collections with `gen:list`, `gen:vector`, `gen:set` and
the like; when the length must depend on another value, pass it as
`:length`, `:min-length` or `:max-length`:

```lisp
(tc:check (tc:for-all ((pair (gen:let ((n (gen:integer 0 20))
                                       (xs (gen:list (gen:integer)
                                                     :length n)))
                               (cons n xs))))
            (tc:is (< (length (cdr pair)) 3)))
          :seed 1)
```

```text
✗ anonymous property falsified after 1 case; shrunk in 26 attempts, 14 accepted (1 ms)

  pair = (3 0 0 0)

  (tc:is (< (length (cdr pair)) 3)) was false
    with: 3 3

  seed 1, case seed 10451216379200822465, size 0
```

**Build valid values; do not filter.** `gen:such-that` draws again when its
predicate fails, up to `:max-tries` times, and then rejects the case. Every
retry spends choices that the shrinker must work through, and a predicate
that rarely holds ends the run as "gave up". `(gen:fmap (lambda (n) (* 2
n)) (gen:integer 0 50))` is better than `(gen:such-that #'evenp
(gen:integer 0 100))`.

**Draw the same choices at every depth of a recursive structure.** The
shrinker simplifies a recursive value by replacing a subtree with one of
its own subtrees or with a leaf, which on the choice sequence means
deleting the choices around the inner structure. The choices that remain
were recorded at one depth and are replayed at another. If each level
draws the same things in the same order (first the choice between leaf and
node, then the parts), the remaining choices mean the same at the new
depth, and the result is the subtree. If a generator draws something else
at some depths, say a tag at even levels or a different set of
alternatives near the root, the replayed choices are read as other things
and the candidate is an unrelated value, which rarely fails in the same
way. `gen:recursive` arranges this: it takes a generator of leaves and a
function that wraps a generator of smaller structures, applies the same
wrapper at every level, and puts the leaf first.

```lisp
(defstruct node left right)

(defun tree ()
  (gen:recursive (gen:integer 0 9)
                 (lambda (inner)
                   (gen:let ((left inner) (right inner))
                     (make-node :left left :right right)))))

(defun depth (tree)
  (if (node-p tree)
      (1+ (max (depth (node-left tree)) (depth (node-right tree))))
      0))

(tc:check (tc:for-all ((tree (tree))) (tc:is (< (depth tree) 2)))
          :seed 1 :cases 300)
```

```text
✗ anonymous property falsified after 7 cases; shrunk in 32 attempts, 4 accepted (0 ms)

  tree = #S(NODE :LEFT 0 :RIGHT #S(NODE :LEFT 0 :RIGHT 0))

  (tc:is (< (depth tree) 2)) was false
    with: 2 2

  seed 1, case seed 16184226688143867045, size 2
```

When writing recursion by hand, use the size to bound the depth
(`gen:sized`, `gen:resize`) and keep each level's draws identical.

### 3.5 Writing a generator from choices

Most generators are compositions. When one must be written from scratch,
`gen:make-generator` takes a function of a source and a size that draws
with `tc:draw-choice` (an integer from 0 to a maximum, 0 being the
simplest) and `tc:draw-boolean` (false being the simpler), or with
`gen:draw` on other generators.

```lisp
(defun even-integer (max)
  "A generator of the even integers in [0, MAX]; shrinks toward 0."
  (gen:make-generator
   (lambda (source size)
     (declare (ignore size))
     (* 2 (tc:draw-choice source (floor max 2))))))

(gen:sample (even-integer 100) :seed 1)
;; => (42 4 78 76 40 46 8 78 50 16)

(tc:check (tc:for-all ((n (even-integer 100))) (tc:is (< n 37))) :seed 1)
```

```text
✗ anonymous property falsified after 1 case; shrunk in 11 attempts, 2 accepted (0 ms)

  n = 38

  (tc:is (< n 37)) was false
    with: 38 37

  seed 1, case seed 10451216379200822465, size 0
```

The rules: map 0 to the simplest value; map a lower choice to a value that
is no more complex; take every random decision through the source. A
generator that draws more than `tc:*max-choices*` choices in one case, as a
recursive generator without a bound does, ends the case as `overrun`.

## 4. Worked example: the circular buffer

This chapter tests a small stateful system against a model, sequentially.
The file is [`examples/circular-buffer.lisp`](../examples/circular-buffer.lisp).

The code blocks of this chapter are the contents of that file. To follow
the chapter at the REPL, load the file from the root of the repository
instead of typing the definitions, and work in its package, which has the
three nicknames of [chapter 1](#1-setup):

```lisp
(asdf:load-system "test-check/stateful")
(load "examples/circular-buffer.lisp")
(in-package #:test.check.examples.circular-buffer)
(setf tc:*database-mode* :off)
```

The runs of the chapter then print what is shown.

### 4.1 The system under test

A bounded queue of integers in a ring of cells, after the C code in John
Hughes's talk "Testing the Hard Stuff and Staying Sane". The special
variable `*bug*` switches on one of the three bugs of the talk.

```lisp
(defvar *bug* nil
  "Which bug the buffer has; NIL for the correct one.")

(defstruct (buffer (:constructor %make-buffer (cells count)))
  (cells nil :type simple-vector)
  (input 0 :type fixnum)
  (output 0 :type fixnum)
  (count 0 :type fixnum))

(defun make-buffer (n)
  "An empty buffer with room for N elements."
  (let ((count (if (eq *bug* :size-modulo-capacity) n (1+ n))))
    (%make-buffer (make-array count :initial-element 0) count)))

(defun buffer-put (buffer x)
  "Add X at the end of BUFFER and return X.  Does not check for overflow."
  (setf (svref (buffer-cells buffer) (buffer-input buffer)) x
        (buffer-input buffer) (mod (1+ (buffer-input buffer))
                                   (buffer-count buffer)))
  x)

(defun buffer-get (buffer)
  "Remove the first element of BUFFER and return it.  Does not check for
underflow."
  (prog1 (svref (buffer-cells buffer) (buffer-output buffer))
    (setf (buffer-output buffer) (mod (1+ (buffer-output buffer))
                                      (buffer-count buffer)))))

(defun buffer-size (buffer)
  "The number of elements in BUFFER."
  (let ((difference (- (buffer-input buffer) (buffer-output buffer)))
        (count (buffer-count buffer)))
    (case *bug*
      (:negative-remainder (rem difference count))
      (:absolute-value (rem (abs difference) count))
      (t (mod difference count)))))
```

Like the original, `buffer-put` does not check for overflow and
`buffer-get` does not check for underflow. The model has to say when they
may be called.

### 4.2 The idea

A stateful test has three parts:

- A **model**: a simple description of the state the system should be in.
  For the queue that is its capacity and the list of items it should hold.
- **Commands**: the operations of the system. For each, the model says
  when it may run (the *precondition*), how the state changes (the *next
  state*), and what the real result must be (the *postcondition*).
- A **property**: generate a sequence of commands, run it against the real
  system, and check each result against the model.

The library generates the whole sequence *before* it runs anything. That
is what lets it shrink a failing sequence by deleting commands and checking
against the model, without running the system, whether what is left is
still a valid sequence. It has a consequence the next chapter treats in
full: while a sequence is generated, the results of its commands are not
known yet.

### 4.3 The model

```lisp
(st:defmodel queue ()
  ((ptr :initform nil)
   (capacity :initform 0)
   (items :initform '())))
```

`st:defmodel` is `defclass` with `st:model` among the superclasses. An
instance is one model *state* and is treated as a pure value: nothing ever
mutates a state; a command yields a new one. The initial state is what
`make-instance` returns, so the initforms describe it: no buffer yet.

`ptr` will hold the buffer that the real `make-buffer` returns. The model
needs it only to pass it to later commands.

### 4.4 The commands

```lisp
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
```

`(st:defcommand name (model) (argument ...) clause ...)` defines one
command of the model. Reading `put`:

- **Arguments.** Each is `(name form)`. The forms are evaluated in order
  when a step is generated, with the model's slots bound by name. A form
  whose value is a generator is drawn from: `x` is an integer from 0 to 9.
  Any other value is passed as it is: `q` is the value of the slot `ptr`.
  A later form may use the arguments before it.
- **`:pre`**, the precondition, with the slots and the arguments bound.
  `put` needs a buffer and room in it. The generator only produces
  sequences in which every precondition holds.
- **`:run`** calls the real system. It becomes the body of an ordinary
  function `put` whose parameters are the arguments. It sees the arguments
  and nothing of the model.
- **`:next`** gives the state after the command: a plist of slot updates.
  Slots not named keep their values. `result` is bound to the result of
  the command.
- **`:post`**, the postcondition, is evaluated after the call, with the
  state *before* the command, the arguments and `result`. Clauses that use
  an assertion are in assertion style, like property bodies
  ([2.3](#23-assertion-style-and-boolean-style)).

A clause that is left out has a default: no precondition, the state
unchanged, any result accepted. Other clauses are `(:weight form)` for how
often the command is chosen, `(:signals type ...)`, `(:timeout seconds)`,
`(:function name)` and `(:callouts ...)`; they appear in later chapters.

Two things in `new` matter for what follows. It may run only while there is
no buffer, so every sequence begins with one `new`. And its `:next` stores
`result` in the slot `ptr` without looking at it.

**Command names.** A command name names a class and a function, so
`defcommand` refuses a name it does not own. `get` is a symbol of
`common-lisp`; the example's package shadows it:

```lisp
(defpackage #:test.check.examples.circular-buffer
  (:use #:common-lisp)
  (:shadow #:get)
  (:local-nicknames (#:tc #:test.check)
                    (#:gen #:test.check.generators)
                    (#:st #:test.check.stateful))
  (:export #:*bug* #:queue #:new #:put #:get #:size #:queue-sequential))
```

Without the `:shadow`, the definition is refused with an error that names
the remedies. This one is for a command called `push`:

```text
COMMAND-DEFINITION-ERROR: PUSH cannot name a command in the package EXAMPLE: it is a symbol of COMMON-LISP, and a command name names a class and, by default, a function.  ST:DEFCOMMAND never defines a name that another package owns.  Do one of these:
  1. shadow the symbol in the test package: (:shadow #:push) in its DEFPACKAGE;
  2. choose another name, such as stack-model-push.
```

`defcommand` likewise refuses to redefine a function that other code
defined, and an argument that has the name of a model slot.

### 4.5 The property

```lisp
(tc:defproperty queue-sequential ((cmds (st:commands 'queue)))
  (st:run-commands cmds))
```

`(st:commands 'queue)` is an ordinary generator; its value is a command
sequence. `st:run-commands` runs it and records its verdict as an
assertion, so the property is in assertion style and other bindings and
forms can stand beside it.

With the correct buffer:

```lisp
(tc:check 'queue-sequential :seed 1)
```

```text
✓ QUEUE-SEQUENTIAL passed 100 cases (seed 1)
  commands: 2350 in 100 sequences
   42.9% SIZE
   28.9% PUT
   24.5% GET
    3.8% NEW
```

Every stateful run ends with the frequency of the commands in the
sequences it generated. Read it: a command that hardly ever appears is
hardly tested. `new` is rare here by design.

### 4.6 The first bug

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

How to read it:

- **The heading** names the check that failed and the command:
  `postcondition of SIZE`. The first failing sequence had 24 commands; the
  minimal one has 3.
- **The case** is printed as a Lisp form. A result that a later command
  uses is a `let*` binding. It is named after the argument it is passed as,
  here `q`, or `v` and the number of its step when it is used in another
  way. After each line comes the result that the command returned in the
  failing run, and the failing step is marked. The values are those
  recorded in that run; the report runs nothing again.
- **The failed check** follows, with the assertion's values: the model
  holds one item, so `size` should have returned 1.
- **`model before SIZE`** is the model state in which the failing command
  ran.
- The line `(st:run-commands queue) was false` is the assertion that
  `st:run-commands` recorded in the property body.

So: a buffer made for one element, after one `put`, reports the size 0.
`make-buffer` allocated `n` cells where the ring needs `n + 1`.

The printed form is runnable. Every command is a function, and
`st:with-context` sets up what the commands need (nothing here; see
[5.6](#56-the-context)):

```lisp
(let ((*bug* :size-modulo-capacity))
  (st:with-context (queue)
    (let* ((q (new 1)))
      (put q 0)
      (size q))))
;; => 0
```

It reproduces the calls, not the verdict. To run the case against the
model again use the stepper ([chapter 9](#9-the-stepper)) or `tc:recheck`
([chapter 8](#8-the-failure-database)).

### 4.7 The other two bugs

```lisp
(let ((*bug* :negative-remainder))
  (tc:check 'queue-sequential :seed 1 :cases 1000))
```

```text
✗ QUEUE-SEQUENTIAL falsified: postcondition of SIZE after 72 cases; shrunk 15 → 5 commands (21 attempts, 1 ms)

  cmds =
  (let* ((q (new 1)))    ; => #S(BUFFER :CELLS #(0 0) :INPUT 0 :OUTPUT 0 :COUNT 2)
    (put q 0)            ; => 0
    (get q)              ; => 0
    (put q 0)            ; => 0
    (size q))            ; => -1   ✗ postcondition

  The postcondition of size does not hold.
    (tc:is= (length items) result) was false
      expected: 1
      actual:   -1
  model before SIZE: #<QUEUE :ptr #S(BUFFER :CELLS #(0 0) :INPUT 0 :OUTPUT 1 :COUNT 2) :capacity 1 :items (0)>
  ...
```

The input index has wrapped around, and the remainder of a negative
difference is negative. Hughes's first repair was to take the absolute
value:

```lisp
(let ((*bug* :absolute-value))
  (tc:check 'queue-sequential :seed 1 :cases 1000))
```

```text
✗ QUEUE-SEQUENTIAL falsified: postcondition of SIZE after 97 cases; shrunk 17 → 6 commands (44 attempts, 2 ms)

  cmds =
  (let* ((q (new 2)))    ; => #S(BUFFER :CELLS #(0 0 0) :INPUT 0 :OUTPUT 0 :COUNT 3)
    (put q 0)            ; => 0
    (put q 0)            ; => 0
    (get q)              ; => 0
    (put q 0)            ; => 0
    (size q))            ; => 1   ✗ postcondition

  The postcondition of size does not hold.
    (tc:is= (length items) result) was false
      expected: 2
      actual:   1
  model before SIZE: #<QUEUE :ptr #S(BUFFER :CELLS #(0 0 0) :INPUT 0 :OUTPUT 1 :COUNT 3) :capacity 2 :items (0 0)>
  ...
```

This needs a buffer of capacity 2 and six commands in the right order; the
arguments that do not matter have shrunk to 0.

### 4.8 How a command sequence shrinks

A command sequence is shrunk by a shrinker of its own, in the manner of
`eqc_statem`:

1. Delete commands, in chunks of decreasing size.
2. Validate what is left against the model alone: a command that uses the
   result of a deleted command is dropped, and so is one whose precondition
   no longer holds. This runs no system code.
3. Run the candidates that survive, and keep one that fails with the same
   signature. The signature of a stateful failure is the kind of check and
   the command, here `(:falsified (:postcondition size))`.
4. Shrink the arguments of each remaining command.

Preconditions therefore do two jobs: they keep generated sequences
meaningful, and they keep shrunk sequences meaningful. A model whose
preconditions are too weak produces minimal cases that fail for reasons of
their own, such as a `get` on an empty buffer.

## 5. Rules for model functions

### 5.1 The protocol behind `defcommand`

`st:defcommand` is shorthand. A command is a class whose slots are the
arguments, and the clauses are methods on generic functions that dispatch
on the model state and the command. This model is written without the
macro:

```lisp
(defclass counter (st:model)
  ((count :initarg :count :initform 0 :reader counter-count)))

(defclass increment (st:command)
  ((by :initarg :by :reader increment-by)))

(st:register-command 'counter 'increment :weight 3)

(defmethod st:setup ((model counter) state)
  (declare (ignore state))
  (list 0))

(defmethod st:arguments ((state counter) (command increment))
  (list :by (gen:integer 1 5)))

(defmethod st:precondition and ((state counter) (command increment))
  (< (counter-count state) 100))

(defmethod st:execute ((command increment) context)
  (incf (car context) (increment-by command)))

(defmethod st:next-state ((state counter) (command increment) result)
  (declare (ignore result))
  (st:update state :count (+ (counter-count state) (increment-by command))))

(defmethod st:postcondition and ((state counter) (command increment) result)
  (tc:is= (+ (counter-count state) (increment-by command)) result))
```

The functions:

| Function | `defcommand` clause | Purpose |
|---|---|---|
| `st:weight` | `:weight` | how likely the command is chosen in a state; 0 excludes it |
| `st:arguments` | the argument list | a generator of the argument plist |
| `st:precondition` | `:pre` | whether the command may run in a state |
| `st:execute` | `:run` | call the real system |
| `st:next-state` | `:next` | the state after the command |
| `st:postcondition` | `:post` | whether the result is right |
| `st:invariant` | | a check on the state after every step |
| `st:expected-condition-p` | `:signals` | whether the command may signal a condition |
| `st:callouts` | `:callouts` | the external calls the command is expected to make |

`st:precondition`, `st:postcondition` and `st:invariant` use the `and`
method combination, so that a mixin or a superclass can add a condition. A
method on them carries the qualifier `and`. One without it is refused when
it is defined:

```text
SPECIFICATION-ERROR: Specification error in ST:PRECONDITION: A method on ST:PRECONDITION needs the qualifier AND, but has none.
  hint: Write (defmethod ST:PRECONDITION and (...) ...).  The methods of ST:PRECONDITION are combined with AND, so that a mixin can add a condition; the only other qualifier allowed is :AROUND.
```

A hand-written `st:postcondition` method must return true itself; the rule
that ignores the value of an assertion-style clause belongs to
`defcommand`'s `:post`.

`st:update` returns a copy of a state with some slots replaced. Slot values
are shared between the copies, so treat them as immutable: build a new
list, do not `push` onto or `setf` into the old one, and do not keep a
hash table in a slot and mutate it.

`st:execute`, the `:run` clause, gets copies of the argument data: every
list, string, vector and hash table among the arguments is fresh for that
call. Code under test that modifies an argument, by sorting a list in place
for instance, changes neither the case, which is replayed, shrunk, reported
and saved, nor what the model sees. Results of earlier steps are not
copied: a command that is given a result gets the object the system
returned. Two commands generated with the same list therefore receive
lists that are `equal` and not `eq`.

### 5.2 Generation comes before execution

A case is generated completely, then run. The library therefore works with
two kinds of state:

- During **generation**, shrink validation and the interleaving check of
  parallel cases, there is no real system. The result of step *n* is
  represented by a *variable*, printed `#<var n>`: a placeholder for a
  value that will exist later. The model state threaded through these
  phases is the **symbolic state**; its slots may hold variables.
- During **execution**, results are real. The library keeps an environment
  from variables to results, replaces the variables in each command's
  arguments by the real values before the call, and threads a **dynamic
  state** that holds real values only.

The same `next-state` method computes both. In the queue model, generation
calls the `:next` of `new` with `result` bound to `#<var 1>`, so the
symbolic state has `ptr = #<var 1>`; `put` then gets `q = #<var 1>` as its
argument. At execution, `new` returns a buffer, `ptr` is that buffer, and
`put` is called with it.

Which function sees what:

| Function | Called during | State | Arguments | Result |
|---|---|---|---|---|
| `weight` | generation | symbolic | none | none |
| `arguments` | generation, argument shrinking | symbolic | the earlier ones, possibly symbolic | none |
| `callouts` | generation, argument shrinking, validation | symbolic | possibly symbolic | none |
| `precondition` | generation, shrink validation, interleaving check, execution | symbolic, then dynamic | symbolic, then real | none |
| `execute` | execution | none | real | none |
| `next-state` | all phases | symbolic, then dynamic | symbolic, then real | variable, then real |
| `postcondition` | execution, verdict search of a parallel run | dynamic, before the call | real | real |
| `invariant` | execution | dynamic | none | none |

From the table follow the rules.

**A symbolic value can be stored and passed on, but not inspected.**
`weight`, `arguments`, `precondition` and `next-state` may put a variable
into a slot, hand it to a command as an argument, or test whether a slot
holds anything at all (`(null ptr)` is fine: a variable is not `nil`).
They must not call a function on it that needs the real value. What a
precondition may depend on is the part of the state that the model itself
computed: `capacity`, `items`.

**`next-state` must not branch on the result.** During generation the
result is a variable; a test on it gives an answer that has nothing to do
with what the real result will be, and the symbolic state takes one branch
while the dynamic state later takes the other. The model must predict the
outcome of each command from the state and the arguments alone. Whether the
real system agreed with the prediction is the business of `postcondition`,
which always sees real values.

**`execute` sees no model state.** It gets the command, with real
arguments, and the context. Anything the call needs from the model must
travel as an argument, as `ptr` does through `q`. The reason is parallel
testing: while two branches run in threads, there is no single model state.

**The context does not exist during generation.** `st:*context*` and
`(st:context)` are for `:run`, postconditions and invariants.

### 5.3 What happens when a rule is broken

A fault of the model is reported as a *specification error*, under a
heading of its own, so that it is not mistaken for a bug in the system.

A `next-state` that branches on the result:

```lisp
(st:defmodel counter-a () ((n :initform 0)))

(st:defcommand bump-a (counter-a) ()
  (:run 1)
  (:next :n (if (eql result 1) (1+ n) n)))

(tc:check (tc:for-all ((cmds (st:commands 'counter-a)))
            (st:run-commands cmds))
          :seed 1)
```

```text
✗ anonymous property has a specification error at BUMP-A after 3 cases; shrunk 5 → 1 command (4 attempts, 0 ms)

  cmds =
  (let* ()
    (bump-a))    ; => 1   ✗ specification error

  The model is at fault here, not the system under test:
  Specification error in ST:NEXT-STATE (dynamic state): after BUMP-A the state predicted during generation differs from the state computed from the real result in the slot N.
    predicted: #<COUNTER-A :n 0>
    computed:  #<COUNTER-A :n 1>
    command: #<BUMP-A>
    hint: ST:NEXT-STATE must not depend on the result: it gets a variable during generation and the real value at execution, and both must lead to the same state (D16).  Predict the outcome from the state and the arguments; store the result, or wrap it in ST:CALL.  :CHECK-MODEL NIL turns this comparison off.
  model before BUMP-A: #<COUNTER-A :n 0>
  ...
```

During generation `result` was a variable, `(eql result 1)` was false, and
the predicted state kept `n` at 0. At execution the result was 1. A
sequential run compares the symbolic state, with its variables replaced by
the real results, with the dynamic state after every step; this is the
check that caught the difference. `(st:run-commands cmds :check-model
nil)` turns it off. ("D16" and similar tags in messages are the numbers of
design decisions.)

A `next-state` that computes with the result fails earlier, while the case
is generated. The sequence ends at the offending step, and the run reports
it without executing anything:

```lisp
(st:defmodel counter-b () ((total :initform 0)))

(st:defcommand bump-b (counter-b) ()
  (:run 1)
  (:next :total (+ total result)))

(tc:check (tc:for-all ((cmds (st:commands 'counter-b)))
            (st:run-commands cmds))
          :seed 1)
```

```text
✗ anonymous property has a specification error at BUMP-B after 3 cases; 1 command, no smaller case found (2 attempts, 0 ms)

  cmds =
  (let* ()
    (bump-b))    ; not executed   ✗ specification error

  The model is at fault here, not the system under test:
  Specification error in ST:NEXT-STATE (symbolic state): NEXT-STATE signalled TYPE-ERROR: The value
                                     #<var 1>
                                   is not of type
                                     NUMBER
    command: #<BUMP-B>
    hint: ST:PRECONDITION and ST:NEXT-STATE also run before the system does, on variables and symbolic calls; they may store such a value or wrap it in ST:CALL, but must not inspect it (D16).  Predict the outcome from the state and the arguments, and judge the real result in ST:POSTCONDITION.
  ...
```

The message says where the fault is: the error arose in `ST:NEXT-STATE` on
the *symbolic state*, and the offending datum is `#<var 1>`. The step is
marked `not executed`, because the system was never called.

`st:signalled-p` and the readers of a `st:signalled` object
([5.5](#55-commands-that-signal)) refuse a variable in the same way,
instead of returning false:

```text
    Specification error in ST:SIGNALLED-P: ST:SIGNALLED-P was called on #<var 1>, a result that is not known yet.
```

Other specification errors: a precondition that held during generation and
is false at execution; an error signalled by a model function; reading the
context outside execution:

```text
SPECIFICATION-ERROR: Specification error: ST:*CONTEXT* was read outside the execution phase.
  hint: The context exists during execution only.  ST:WEIGHT, ST:ARGUMENTS, ST:CALLOUTS, ST:PRECONDITION and ST:NEXT-STATE also run during generation and shrink validation and must not use it; pass what a call needs as an argument (D9).
```

### 5.4 Using part of a result: `st:call`

Often the model needs a part of a result: the id of a created record, not
the record. `next-state` cannot take the part, because the result is a
variable. It stores a *symbolic call* instead: `(st:call 'function arg
...)` stands for a call to be made once its arguments are known. At
execution the library makes the call and puts the value in its place.

```lisp
(defstruct token id secret)

(defvar *next-id* 0)

(defun create-token ()
  (make-token :id (incf *next-id*) :secret (random 1000)))

(defun lookup-token (id) (* 2 id))

(st:defmodel registry ()
  ((ids :initform '())))

(st:defcommand create (registry) ()
  (:run (create-token))
  (:next :ids (append ids (list (st:call 'token-id result))))
  (:post (tc:is (token-p result))))

(st:defcommand lookup (registry) ((id (st:one-of-known ids)))
  (:weight (if ids 2 0))
  (:run (if (> id 3) :lost (lookup-token id)))   ; the bug: ids above 3
  (:post (tc:is (integerp result))))

(tc:defproperty registry-sequential ((cmds (st:commands 'registry)))
  (setf *next-id* 0)
  (st:run-commands cmds))

(tc:check 'registry-sequential :seed 1)
```

```text
✗ REGISTRY-SEQUENTIAL falsified: postcondition of LOOKUP after 10 cases; shrunk 23 → 5 commands (35 attempts, 2 ms)

  cmds =
  (let* ((v14 (create))                  ; => #S(TOKEN :ID 1 :SECRET 143)
         (v15 (create))                  ; => #S(TOKEN :ID 2 :SECRET 865)
         (v16 (create))                  ; => #S(TOKEN :ID 3 :SECRET 938)
         (v20 (create)))                 ; => #S(TOKEN :ID 4 :SECRET 308)
    (declare (ignorable v14 v15 v16))
    (lookup (token-id v20)))             ; => :lost   ✗ postcondition

  The postcondition of lookup does not hold.
    (tc:is (integerp result)) was false
      with: :LOST
  model before LOOKUP: #<REGISTRY :ids (1 2 3 4)>
  ...
```

Points to note:

- During generation the slot `ids` holds symbolic calls, such as
  `(token-id #<var 14>)`. `(st:one-of-known ids)` is a generator of "one of
  the things created so far": it draws an element of a collection taken
  from the symbolic state. The argument `id` is then a symbolic call, and
  the printed case shows it as one: `(lookup (token-id v20))`.
- At execution `:run` receives the real id, an integer.
- On an empty collection `st:one-of-known` rejects the draw. A command that
  needs a known thing should have weight 0 while there is none, as
  `lookup` has; otherwise generation wastes attempts.
- A function named in `st:call` is named by symbol, must depend on its
  arguments only and have no side effect. Each distinct call is made once
  per execution and its value reused.
- Symbolic values have identity. A variable is the same object wherever it
  occurs, and so is a symbolic call: `(st:call 'token-id result)` is `eq`
  to itself in the state, in the argument that `st:one-of-known` drew from
  the state, in every validation the shrinker runs, and in a case loaded
  from the failure database. A model may therefore find a symbolic value
  with `member`, `remove`, `position`, `assoc` or in an `eql` hash table.
  A precondition "the id is still known" is written the obvious way:

  ```lisp
  (st:defcommand lookup (registry) ((id (st:one-of-known ids)))
    (:weight (if ids 2 0))
    (:pre (member id ids))
    ...)
  ```

  The identity of a symbolic call follows its arguments. A call is the
  same object every time when its arguments mention a variable or another
  symbolic call and hold, besides those, only numbers, characters, symbols,
  strings and lists of these. Any other call is a new object every time:
  one with a vector, a hash table or an instance among its arguments, or
  one on real values only. Compare those with `st:state-equal`, which always
  compares symbolic values by structure. At execution the same functions
  see real values, and `member` compares real ids with `eql`; give it a
  `:test` when the real values are strings or lists.
- The minimal case needs four `create` commands because the bug needs the
  fourth id; three of the results are unused, hence the `ignorable`
  declaration that keeps the pasted form free of warnings.

### 5.5 Commands that signal

A condition signalled by a command fails the step, unless the model says
that the command may signal it. An unexpected one:

```lisp
(st:defmodel boom-model () ())

(st:defcommand boom (boom-model) ((x (gen:integer 0 9)))
  (:run (when (> x 5) (error "boom ~a" x)) x))

(tc:check (tc:for-all ((cmds (st:commands 'boom-model)))
            (st:run-commands cmds))
          :seed 1)
```

```text
✗ anonymous property failed: BOOM signalled SIMPLE-ERROR after 3 cases; shrunk 4 → 1 command (9 attempts, 0 ms)

  cmds =
  (let* ()
    (boom 6))    ; => #<signalled SIMPLE-ERROR>   ✗ signalled

  BOOM signalled SIMPLE-ERROR: boom 6
  model before BOOM: #<BOOM-MODEL>
  ...
```

`(:signals type ...)` declares condition types a command is allowed to
signal. An expected condition becomes the result of the step, wrapped in a
`st:signalled` object, and goes to `:next` and `:post` like any other
result. `:next` still must not look at it; `:post` decides whether
signalling was right in that state.

A stack whose `pop` signals on the empty stack, with a bug in its
bookkeeping:

```lisp
(define-condition empty-stack (error) ())

(defstruct stack (items '()) (count 0))

(st:defmodel stack-model ()
  ((items :initform '())))

(defmethod st:setup ((m stack-model) state)
  (declare (ignore state))
  (make-stack))

(st:defcommand stack-push (stack-model) ((x (gen:integer 0 9)))
  (:run (let ((s (st:context)))
          (push x (stack-items s))
          (incf (stack-count s))
          x))
  (:next :items (cons x items)))

(st:defcommand stack-pop (stack-model) ()
  (:signals empty-stack)
  (:run (let ((s (st:context)))
          (decf (stack-count s))      ; the bug: counted before the check
          (when (null (stack-items s)) (error 'empty-stack))
          (pop (stack-items s))))
  (:next :items (rest items))
  (:post (if items
             (tc:is= (first items) result)
             (tc:is (st:signalled-p result)))))

(st:defcommand stack-depth (stack-model) ()
  (:run (stack-count (st:context)))
  (:post (tc:is= (length items) result)))

(tc:defproperty stack-sequential ((cmds (st:commands 'stack-model)))
  (st:run-commands cmds))

(tc:check 'stack-sequential :seed 1 :cases 300)
```

```text
✗ STACK-SEQUENTIAL falsified: postcondition of STACK-DEPTH after 22 cases; shrunk 13 → 2 commands (14 attempts, 0 ms)

  cmds =
  (let* ()
    (st:catching (stack-pop))    ; => #<signalled EMPTY-STACK>
    (stack-depth))               ; => -1   ✗ postcondition

  The postcondition of stack-depth does not hold.
    (tc:is= (length items) result) was false
      expected: 0
      actual:   -1
  model before STACK-DEPTH: #<STACK-MODEL :items NIL>
  ...
```

The model predicts from its own state whether `pop` signals: `:next` is
`(rest items)` in both cases, and `:post` tests `items`, not the result,
to know which outcome to expect. In the printed case a step whose result
was an expected condition is wrapped in `st:catching`, which returns the
`st:signalled` object instead of signalling, so the pasted form runs
through.

### 5.6 The context

The *context* is the real system of one execution: whatever the commands
operate on that is not passed between them as results. `st:setup` builds it
from the model's initial state and returns it; `st:cleanup` releases it.
Both receive the model's class prototype, so methods specialise on the
model class.

```lisp
(defmethod st:setup ((m stack-model) state)
  (declare (ignore state))
  (make-stack))
```

During execution `st:*context*` is bound to it, and `(st:context)` returns
it. Every execution of a case gets a context of its own: each of the
hundred cases, each shrink attempt, each repetition of a parallel case. A
system whose state lives outside the context, in a global variable or a
database, must be reset in `st:setup`. (The registry example above resets
its counter in the property body, which works for that sequential property
only.)

A model that needs a `with-...` macro around the execution specialises
`st:call-with-context` instead of the pair.

### 5.7 State-dependent generation

- **Weights.** `(:weight form)` is evaluated with the model's slots bound;
  0 excludes the command in that state. A constant weight sets how often
  the command is chosen in relation to the others; the default is 1.
- **Dependent arguments.** A later argument form may use an earlier
  argument: `((lo (gen:integer 0 10)) (hi (gen:integer lo 20)))`.
- **Per-run filters.** `st:commands` takes `:only` and `:except`, lists of
  command names, and `:weights`, a plist from command name to weight:

  ```lisp
  (st:commands 'stack-model :except '(stack-depth) :weights '(stack-pop 5))
  ```

- **A generated initial state.** `(st:commands 'model :initial-state
  state)` starts from a given state, which may be built from values
  generated earlier in the same property. `st:setup` receives that state,
  so it can set the real system up to match:

  ```lisp
  (st:defmodel tally ()
    ((total :initarg :total :initform 0)))

  (defmethod st:setup ((model tally) state)
    (list (slot-value state 'total)))

  (st:defcommand add (tally) ((by (gen:integer 1 3)))
    (:run (let ((new (+ (car (st:context)) by)))
            (setf (car (st:context)) (min new 12))))   ; the bug: a ceiling
    (:next :total (+ total by))
    (:post (tc:is= (+ total by) result)))

  (tc:defproperty tally-from
      ((start (gen:integer 0 10))
       (cmds (st:commands 'tally
                          :initial-state (make-instance 'tally :total start))))
    (st:run-commands cmds))

  (tc:check 'tally-from :seed 1)
  ```

  ```text
  ✗ TALLY-FROM falsified: postcondition of ADD after 6 cases; 4 commands, no smaller case found (19 attempts, 1 ms)

    start = 5
    cmds =
    (let* ()
      (add 2)     ; => 7
      (add 1)     ; => 8
      (add 3)     ; => 11
      (add 2))    ; => 12   ✗ postcondition

    The postcondition of add does not hold.
      (tc:is= (+ total by) result) was false
        expected: 13
        actual:   12
    model before ADD: #<TALLY :total 11>
    initial state: #<TALLY :total 5>
    The form runs as it stands inside (st:with-context (tally :initial-state ...) ...),
    given the initial state above.
    ...
  ```

  The report prints the initial state. This case is not the smallest
  possible one (a start of 10 and one `(add 3)` also fails): the shrinker
  works on the sequence and on `start` in turn and does not find the
  combination.

## 6. Worked example: the ticket dispenser in parallel

A parallel property runs commands in several threads at once and asks the
model whether what they returned can be explained. The file is
[`examples/ticket-dispenser.lisp`](../examples/ticket-dispenser.lisp).

The code blocks of 6.1 to 6.3 are excerpts of that file. To follow the
chapter at the REPL, load the file from the root of the repository and
work in its package, which has the three nicknames of
[chapter 1](#1-setup) and `bt` for `bordeaux-threads`:

```lisp
(asdf:load-system "test-check/stateful")
(load "examples/ticket-dispenser.lisp")
(in-package #:test.check.examples.ticket-dispenser)
(setf tc:*database-mode* :off)
```

### 6.1 The system under test

A dispenser hands out ticket numbers 1, 2, 3, ... It reads a counter and
writes it back without holding a lock, unless it was made with one. The
class `dispenser` and the macro `with-dispenser-lock` are in the file.

```lisp
(defun take-ticket (dispenser)
  "The next ticket number: 1 for the first call, then 2, and so on."
  (with-dispenser-lock (dispenser)
    (let ((ticket (1+ (last-ticket dispenser))))
      ;; Yielding between the read and the write widens the race, so that
      ;; it shows on every machine.  The bug is there without it.
      (bt:thread-yield)
      (setf (last-ticket dispenser) ticket))))

(defun reset-dispenser (dispenser)
  "Start numbering from 1 again.  Returns NIL."
  (with-dispenser-lock (dispenser)
    (setf (last-ticket dispenser) 0)
    nil))
```

### 6.2 The model

```lisp
(defvar *locked* nil
  "When true, the dispenser under test takes a lock around each call.")

(st:defmodel tickets ()
  ((last :initform 0)))

(defmethod st:setup ((model tickets) state)
  (declare (ignore state))
  (make-instance 'dispenser
                 :lock (and *locked* (bt:make-lock "dispenser"))))

(st:defcommand take (tickets) ()
  (:weight 4)
  (:run  (take-ticket (st:context)))
  (:next :last (1+ last))
  (:post (tc:is= (1+ last) result)))

(st:defcommand reset (tickets) ()
  (:run  (reset-dispenser (st:context)))
  (:next :last 0))
```

The dispenser is the context. Nothing in the model mentions threads: it
says what a dispenser does when one command runs after another.

### 6.3 Two properties from one model

```lisp
(tc:defproperty tickets-sequential ((cmds (st:commands 'tickets)))
  (st:run-commands cmds))

(tc:defproperty tickets-parallel ((cmds (st:parallel-commands 'tickets)))
  (st:run-parallel-commands cmds))
```

Sequentially the unlocked dispenser is correct:

```lisp
(tc:check 'tickets-sequential :seed 1)
```

```text
✓ TICKETS-SEQUENTIAL passed 100 cases (seed 1)
  commands: 2483 in 100 sequences
   80.0% TAKE
   20.0% RESET
```

In parallel it is not:

```lisp
(tc:check 'tickets-parallel :seed 1)
```

```text
✗ TICKETS-PARALLEL failed: no valid interleaving after 10 cases; shrunk 4 → 2 commands (9 attempts, 1 ms)

  cmds =
  prefix: (none)
  then, in parallel:
    branch 1       │ branch 2      
    (take)  ; => 1 │ (take)  ; => 1

  no valid interleaving: the model accepts no order of the commands of the branches
  with these results (threaded run 3 of a shrink candidate, which gets up to 50; :repeat is 10).
  model after the prefix: #<TICKETS :last 0>
  closest attempted orders (2 of 2 rejected):
  1. [1] (take) => 1, [2] (take) => 1   ✗ postcondition of TAKE
    (tc:is= (1+ last) result) was false
      expected: 2
      actual:   1
    model before TAKE: #<TICKETS :last 1>
  2. [2] (take) => 1, [1] (take) => 1   ✗ postcondition of TAKE
    (tc:is= (1+ last) result) was false
      expected: 2
      actual:   1
    model before TAKE: #<TICKETS :last 1>
  Thread scheduling is not reproducible: a replay may pass.
  To run the case against the model again: (tc:recheck 'test.check.examples.ticket-dispenser:tickets-parallel).

  (st:run-parallel-commands tickets) was false: no order of the commands of the branches explains their results

  seed 1, case seed 14646652180046636950, size 9
  replay: (tc:check 'test.check.examples.ticket-dispenser:tickets-parallel :case-seed 14646652180046636950 :size 9)

  commands: 11 in 10 sequences
   54.5% RESET
   45.5% TAKE
  parallel cases: 10, of which 3 (30%) have commands in two or more branches
```

Thread scheduling differs from run to run, so the numbers of a parallel
report can differ from those shown here, such as the case that failed and
the threaded run ([6.7](#67-why-parallel-properties-are-nondeterministic)).

With the lock, the same property passes:

```lisp
(let ((*locked* t))
  (tc:check 'tickets-parallel :seed 1))
```

```text
✓ TICKETS-PARALLEL passed 100 cases (seed 1)
  commands: 2483 in 100 sequences
   80.0% TAKE
   20.0% RESET
  parallel cases: 100, of which 87 (87%) have commands in two or more branches
```

### 6.4 What a parallel case is and how it is judged

A parallel case has a **prefix**, a sequence of commands run one after
another to bring the system into some state, and then two **branches** (or
three, with `:branches 3`), each a short sequence that runs in a thread of
its own, all at the same time.

`st:run-parallel-commands` does this with a case:

1. It runs the whole case once **without concurrency**: the prefix, then
   the commands of the branches. If that fails, the case has a sequential
   bug, and it is reported as one ([6.6](#66-fails-without-concurrency)).
2. It runs the case with threads, several times (`:repeat`, default 10).
   Each repetition is a complete execution with a fresh context: the prefix
   runs sequentially, then the threads start together.
3. After each repetition it looks at what every command returned and
   searches for an **interleaving**: an order of the branch commands that
   keeps the order within each branch, and in which, starting from the
   model state after the prefix, every precondition and postcondition
   holds. If the operations of the system are atomic, the threads' calls
   took effect in *some* order, and the model must accept the results in
   that order. If the model accepts no order, the system did something that
   no sequential execution can do.

The model's `:pre`, `:next`, `:post` and invariant never run in the
threads. The threads only call the system and record results; the model is
consulted afterwards. This is why a command's `:run` cannot see the model
state. The one piece of model code a thread does call is a function named
in `st:call` (section 5.4) among the arguments of a branch command: the
thread makes that call when it resolves the arguments, just before the
command runs. Such a function has to be pure anyway; in a parallel
property it must also be safe to call from several threads at once.

A parallel case is generated so that it is valid in every order: no branch
uses a result of the other branch, and every precondition holds in every
interleaving.

### 6.5 Reading the parallel report

- **The heading** says `no valid interleaving`, the mark of a race, and
  that a case of 4 commands shrank to 2.
- **The case.** The prefix is empty. Then one column per branch, each
  command with the result it returned: both threads were handed ticket 1.
- **`threaded run 3 of a shrink candidate`**: the minimal case was observed
  while the failure was being shrunk. A freshly generated case gets
  `:repeat` threaded runs, 10 by default; a shrink candidate gets up to
  five times as many, here 50, and this one failed in its third.
- **`model after the prefix`** is the state the search started from.
- **`closest attempted orders`** lists the orders the search tried, each
  with the step at which the model rejected it. `[1]` and `[2]` are the
  branches. Order 1: branch 1's `take` returning 1 is accepted, the model
  moves to `last = 1`, and then branch 2's `take` returning 1 is rejected,
  because the postcondition expects 2. Order 2 is the mirror image. There
  are no other orders of two commands, so nothing explains the results.
  A postcondition that is false in a rejected order is not a failure by
  itself; it is shown only as the reason for rejecting that order.

- **`parallel cases: 10, of which 3 (30%) ...`** closes every report of a
  run with parallel cases. Only a case with commands in two or more
  branches tests concurrency; the others had all their commands moved into
  the prefix or one branch. `(st:concurrent-ratio result)` returns the
  share. A low share over a whole passing run means that the model seldom
  allows two commands side by side: sequences are too short, or each
  command needs the result of the one before.

What the report cannot show is the schedule that produced the results. It
shows the results, and that no sequential order yields them. Here the
conclusion is short: two calls of `take-ticket` read the counter before
either wrote it.

### 6.6 "Fails without concurrency"

A parallel property also meets ordinary bugs. The sequential run that
comes first catches them, so that a sequential bug is never reported as a
race. This dispenser returns 4 for the third ticket. Its command has a
name of its own, since `take` already names a command of `tickets`, and a
command name belongs to one model:

```lisp
(st:defmodel wrong-tickets ()
  ((last :initform 0)))

(defmethod st:setup ((m wrong-tickets) state)
  (declare (ignore state))
  (list 0))

(st:defcommand take-wrong (wrong-tickets) ()
  (:run (let ((n (incf (car (st:context))))) (if (= n 3) 4 n)))
  (:next :last (1+ last))
  (:post (tc:is= (1+ last) result)))

(tc:check (tc:for-all ((cmds (st:parallel-commands 'wrong-tickets)))
            (st:run-parallel-commands cmds))
          :seed 1)
```

```text
✗ anonymous property falsified: postcondition of TAKE-WRONG after 3 cases; shrunk 5 → 3 commands (13 attempts, 1 ms)

  cmds =
  fails without concurrency: the commands were run one after another,
  the prefix and then the commands of the branches in the order they were generated in.
  (let* ()
    (take-wrong)     ; => 1
    (take-wrong)     ; => 2
    (take-wrong))    ; => 4   ✗ postcondition
  ...
```

The two kinds of failure have different signatures, so shrinking never
turns one into the other: a race has the detail `(:no-interleaving)`, any
other failure of a threaded run a detail that starts with `:threaded`, and
a failure of the sequential run the detail of a sequential property. While
a sequential failure is shrunk, each candidate is judged by one sequential
run and no thread is started. `:sequential-check nil` skips the sequential run
in suites that run the sequential property anyway.

### 6.7 Why parallel properties are nondeterministic

A stateless property and a sequential stateful property are functions of
the generated case: the same case gives the same outcome, and a failure
replays from its seed. A parallel property also depends on how the
operating system schedules the threads, which the library does not
control. The same case can fail in one run and pass in the next.

The library does what it can to make a race show:

- **Repetition.** Each case runs 10 times with threads (`:repeat`), and
  fails if any run fails.
- **Jitter.** Before each command a thread yields the processor with
  probability 1/2 and spins for a few microseconds (`:jitter :yield`, the
  default). `:jitter seconds` sleeps for a random time up to that many
  seconds instead; `:jitter nil` does nothing.
- **A check that the threads overlapped.** A threaded run in which the
  branches happened to run one after another tested no concurrency; it is
  made again, and the report of the run warns when that was the rule.

and it treats the property as *nondeterministic* in everything that
follows a failure:

- The report is rendered from what was recorded in the failing run. The
  case is not run again to print it, since the second run might pass.
- A parallel failure is never classed `flaky`.
- During shrinking a candidate counts as failing when any of up to
  `:shrink-repeat` runs fails with the same signature. A smaller case that
  happens not to fail in those runs is not accepted, so the minimal case of
  a rare race can be larger than necessary.
- `tc:recheck` replays a saved parallel case up to 100 times and says "did
  not reproduce" if none fails ([8.4](#84-nondeterministic-entries)).

Practical consequences:

- Finding a race is a matter of probability. A passing parallel property
  does not show that there is no race. More cases, more repetitions and a
  machine with idle cores raise the odds.
- Do not make a parallel property a gate of a build: its verdict can
  differ between two runs of the same code. Run the sequential property in
  the gate and the parallel one separately, and look at what it finds.
- Give each thread its own resources where the system requires it. All
  threads share the context; a model whose context holds something that is
  not thread-safe, such as a database connection, creates one per worker in
  `st:setup` or rebinds it in a method on `st:call-in-worker`, which wraps
  the body of each thread.
- Worker threads see the global values of special variables, not the
  bindings of the thread that runs the property. That is why the example
  reads `*locked*` in `st:setup`, which runs in the property's thread, and
  not in `take-ticket`.

Limits: two or three branches, and a tail of at most 8 commands for two
branches or 6 for three. The search for an interleaving is exponential in
the length of the branches.

A branch that does not finish within `:timeout` seconds (default 30) fails
the case as a timeout. The threads are told to stop, which they do before
their next command. A thread that is still inside one call is not
destroyed, because it may hold a lock: it is abandoned, runs nothing
further when that call returns, and is listed by `(st:abandoned-threads)`.
The case is reported without shrinking, and the run of the property ends.

## 7. Worked example: mocked external calls

A command of the system under test often calls a service that the test
cannot use: a payment gateway, a mailer. The model can state which calls a
command is expected to make, called its *callouts*, and generate what they
answer, including failures. The file is
[`examples/mocking.lisp`](../examples/mocking.lisp).

The code blocks of 7.1 and 7.2 are excerpts of that file. To follow the
chapter at the REPL, load the file from the root of the repository and
work in its package, which has the three nicknames of
[chapter 1](#1-setup):

```lisp
(asdf:load-system "test-check/stateful")
(load "examples/mocking.lisp")
(in-package #:test.check.examples.mocking)
(setf tc:*database-mode* :off)
```

### 7.1 The system under test

The special variable `*bug*`, defined in the file, switches on one of the
shop's four bugs.

```lisp
(define-condition gateway-timeout (error) ())

(declaim (notinline create-charge)
         (ftype (function (t t) t) create-charge))
(defun create-charge (account amount)
  "Charge AMOUNT to ACCOUNT at the payment gateway.  No test may get here."
  (error "The real payment gateway was called: ~S ~S." account amount))

(defgeneric send-mail (mailer address text)
  (:documentation "Send TEXT to ADDRESS through MAILER."))

(defstruct (shop (:constructor make-shop (mailer)))
  mailer
  (balance 0))

(defun shop-checkout (shop amount)
  "Charge AMOUNT, book it and mail a receipt.  Returns :PAID, or :DECLINED
when the gateway timed out."
  (handler-case
      (progn
        (create-charge :shop (if (eq *bug* :wrong-amount) (1+ amount) amount))
        (incf (shop-balance shop) amount)
        (unless (eq *bug* :no-receipt)
          (send-mail (shop-mailer shop) :customer amount))
        (when (eq *bug* :double-receipt)
          (send-mail (shop-mailer shop) :customer amount))
        :paid)
    (gateway-timeout ()
      (when (eq *bug* :charge-on-timeout)
        (incf (shop-balance shop) amount))
      :declined)))
```

The shop reaches its two services in different ways, and the library mocks
each in the way that fits:

- `create-charge` is an ordinary function. While a command with a callout
  on it runs, the global definition of the function is replaced, and
  restored afterwards. A call that the compiler inlined cannot be replaced
  this way, hence the `notinline` declaration. The `ftype` declaration is
  needed for a stand-in like this one, whose body only signals: without
  it the compiler concludes that the function never returns, and compiled
  callers in the same file fail when the mock does return. On SBCL the
  error reads `Function CREATE-CHARGE declared to return NIL returned 1
  value`, and it may show only under `(debug 3)`, where the call is no
  longer a tail call. Write both declarations before every function you
  mock by replacing it.
- `send-mail` is a generic function called on a mailer object. For such a
  protocol, define a class of *mock objects* and give the system an
  instance. Nothing global is replaced, which is the better route when the
  system allows it:

  ```lisp
  (st:defmock mock-mailer ()
    "A mailer that answers from the callouts of the running step."
    (send-mail (mailer address text)))
  ```

  `st:defmock` defines the class `mock-mailer`, a subclass of `st:mock`,
  and for each clause `(generic-function lambda-list)` a method specialised
  on it that hands the call to the callouts of the running step.

### 7.2 The model

```lisp
(st:defmodel shop-model ()
  ((booked :initform 0)))

(defmethod st:setup ((model shop-model) state)
  (declare (ignore state))
  (make-shop (make-instance 'mock-mailer)))

(st:defcommand checkout (shop-model) ((amount (gen:integer 1 9)))
  (:callouts
   (charge (create-charge st:_ amount)
           (gen:frequency (9 (gen:return :ok))
                          (1 (st:signals 'gateway-timeout))))
   (receipt (send-mail st:_ st:_ amount)
            (gen:return :sent)
            (:when (eq charge :ok))))
  (:run  (shop-checkout (st:context) amount))
  (:next :booked (if (eq charge :ok) (+ booked amount) booked))
  (:post (tc:is= (if (eq charge :ok) :paid :declined) result)))

(st:defcommand balance (shop-model) ()
  (:run  (shop-balance (st:context)))
  (:post (tc:is= booked result)))

(tc:defproperty shop-sequential ((cmds (st:commands 'shop-model)))
  (st:run-commands cmds))
```

Each clause of `:callouts` is `(name (function pattern ...) answer option
...)`:

- **`name`** names the callout. In `:next` and `:post`, and in the callout
  clauses after it, the name is bound to the answer.
- **`(function pattern ...)`** is the expected call. A pattern is a form
  whose value the actual argument must equal, or `st:_` for any argument.
  The charge must be for exactly `amount`, to any account.
- **`answer`** is a form. If its value is a generator, the answer is drawn
  from it and kept with the step; otherwise the value is the answer, and it
  is computed again whenever the arguments change, so `(* 2 amount)`
  follows `amount` through shrinking. Here the gateway answers
  `:ok` nine times out of ten and times out otherwise: `(st:signals
  'gateway-timeout)` is a generator of the answer that makes the mock
  signal a condition of that class. Since `gen:frequency` shrinks toward
  its first clause, a timeout stays in a minimal case only if it matters.
- **Options.** `(:when form)` makes the call expected only when the form
  is true: the receipt is expected only if the charge succeeded. `(:times
  form)` expects the call that many times; the answer is then a list.

The answers are generated together with the step's arguments, when the
case is generated, and are stored in the case. That has an important
effect: **an answer is a real value in every phase**. `:next` may branch on
`charge`, although it may never branch on `result`. This is the way to
model an outcome that the model cannot predict from its state: let it
depend on a generated answer (or a generated argument), not on the result.

Which calls a step expects is decided from the state, the arguments and
the earlier answers. The model state and the arguments may be symbolic in
the callout clauses and must not be inspected there, as in `:pre`.

Outside `defcommand`, the callouts are a method on `st:callouts` whose
value is built with `st:expected-calls`, and `(st:answer command 'charge)`
reads an answer. Let the method's body be the `st:expected-calls` form:
the library asks each such method once, before the first case, which
functions it mocks. A method that reads the state or the command first, or
builds its callouts in another way, cannot be asked ahead; then name the
functions for the model, so that none of its commands reaches the real one:

```lisp
(defmethod st:mocked-functions ((model shop-model))
  '(create-charge))
```

### 7.3 A passing run and a bug

```lisp
(tc:check 'shop-sequential :seed 1)
```

```text
✓ SHOP-SEQUENTIAL passed 100 cases (seed 1)
  commands: 2734 in 100 sequences
   50.8% BALANCE
   49.2% CHECKOUT
```

The first bug books a charge although the gateway timed out:

```lisp
(let ((*bug* :charge-on-timeout))
  (tc:check 'shop-sequential :seed 1 :cases 500))
```

```text
✗ SHOP-SEQUENTIAL falsified: postcondition of BALANCE after 38 cases; shrunk 3 → 2 commands (7 attempts, 1 ms)

  cmds =
  (let* ()
    (st:with-answers ((charge (create-charge st:_ 1) (st:make-signalled :type (quote gateway-timeout))) (receipt (send-mail))) (checkout 1))  ; => :declined
    (balance))                                                    ; => 1   ✗ postcondition

  The postcondition of balance does not hold.
    (tc:is= booked result) was false
      expected: 0
      actual:   1
  model before BALANCE: #<SHOP-MODEL :booked 0>
  The form runs as it stands inside (st:with-context (shop-model) ...).
  It reproduces the calls and their results, not the model's verdict: it checks no postcondition.
  To run the case against the model: (tc:recheck 'test.check.examples.mocking:shop-sequential) or (st:step-through tc:*last-failure*).

  (st:run-commands shop-model) was false: the postcondition of BALANCE does not hold

  seed 1, case seed 13802505617680978881, size 7
  replay: (tc:check 'test.check.examples.mocking:shop-sequential :case-seed 13802505617680978881 :size 7)

  commands: 59 in 38 sequences
   59.3% CHECKOUT
   40.7% BALANCE
```

The minimal case: one checkout of amount 1 during which the gateway timed
out, then a balance of 1 where the model has booked nothing.

A step with callouts is printed inside `st:with-answers`, which lists for
each callout its name, the call the step expected and the answer the call
was given. A signalled answer is printed as the form that makes it,
`(st:make-signalled :type 'gateway-timeout)`. The receipt has no answer
and no argument patterns, `(receipt (send-mail))`: with a timed-out charge
no receipt is expected, and the entry is there only so that `send-mail` is
mocked.

### 7.4 `st:with-answers`

`st:with-answers` is also a macro, so that the printed case runs when
pasted. Each of its entries is `(name (function pattern ...) answer ...)`:
the function is mocked while the body runs, and each answer form is
evaluated and answers one call that fits the patterns, in order. An entry
without answers only mocks its function.

```lisp
(let ((*bug* :charge-on-timeout))
  (st:with-context (shop-model)
    (st:with-answers ((charge (create-charge st:_ 1)
                              (st:make-signalled :type 'gateway-timeout))
                      (receipt (send-mail)))
      (checkout 1))
    (balance)))
;; => 1

(st:with-context (shop-model)
  (list (st:with-answers ((charge (create-charge st:_ 3) :ok)
                          (receipt (send-mail st:_ st:_ 3) :sent))
          (checkout 3))
        (balance)))
;; => (:PAID 3)
```

The form reproduces the calls and their results, not the model's verdict.
A call that fits no entry signals a `st:mock-failure`, as in a run; an
expected call that is not made goes unnoticed, and no postcondition is
checked.

Outside a run and outside `st:with-answers` nothing is mocked. Calling the
command function bare reaches the real function:

```lisp
(st:with-context (shop-model) (checkout 3))
;; signals: The real payment gateway was called: :SHOP 3.
```

### 7.5 Mock failures

The mocks check the calls a command makes against what its step expects.
Three more failures result, each named in the heading and the signature.
Each report below is the beginning of what the run of 7.3 prints with
another bug, the same seed included; the times and the address of the
mock mailer differ from run to run:

```lisp
(let ((*bug* :no-receipt))   ; or :double-receipt, :wrong-amount
  (tc:check 'shop-sequential :seed 1 :cases 500))
```

A call that was expected is not made (`*bug*` is `:no-receipt`):

```text
✗ SHOP-SEQUENTIAL failed: missing-call in CHECKOUT after 8 cases; shrunk 3 → 1 command (4 attempts, 1 ms)

  cmds =
  (let* ()
    (st:with-answers ((charge (create-charge st:_ 1) :ok) (receipt (send-mail st:_ st:_ 1) :sent)) (checkout 1)))  ; => :paid   ✗ missing-call

  CHECKOUT failed: missing-call; CHECKOUT did not call (SEND-MAIL _ _ 1), the callout RECEIPT.  It called: (CREATE-CHARGE :SHOP 1).
  model before CHECKOUT: #<SHOP-MODEL :booked 0>
  ...
```

A call that is not expected is made (`:double-receipt`):

```text
✗ SHOP-SEQUENTIAL failed: unexpected-call in CHECKOUT after 8 cases; shrunk 3 → 1 command (4 attempts, 0 ms)

  cmds =
  (let* ()
    (st:with-answers ((charge (create-charge st:_ 1) :ok) (receipt (send-mail st:_ st:_ 1) :sent)) (checkout 1)))  ; => #<signalled ST:MOCK-FAILURE>   ✗ unexpected-call

  CHECKOUT failed: unexpected-call; CHECKOUT called (SEND-MAIL #<MOCK-MAILER {1009E30FD3}> :CUSTOMER 1), a call of SEND-MAIL more than the 1 expected.
  model before CHECKOUT: #<SHOP-MODEL :booked 0>
  ...
```

A call is made with arguments that fit no pattern (`:wrong-amount`):

```text
✗ SHOP-SEQUENTIAL failed: argument-mismatch in CHECKOUT after 8 cases; shrunk 3 → 1 command (4 attempts, 0 ms)

  cmds =
  (let* ()
    (st:with-answers ((charge (create-charge st:_ 1) :ok) (receipt (send-mail st:_ st:_ 1) :sent)) (checkout 1)))  ; => #<signalled ST:MOCK-FAILURE>   ✗ argument-mismatch

  CHECKOUT failed: argument-mismatch; CHECKOUT called (CREATE-CHARGE :SHOP 2), but the callout CHARGE expects (CREATE-CHARGE _ 1).
  model before CHECKOUT: #<SHOP-MODEL :booked 0>
  ...
```

For an unexpected call and an argument mismatch the mock signals a
`st:mock-failure` from inside the mocked call, so that the command stops
there. The step fails with that class even if the system under test
handles the error.

### 7.6 Rules of mocking

- While a command of a model runs, every function that a callout of *any*
  command of that model names is mocked, from the first case on, and so is
  every function a method on `st:mocked-functions` names for the model. A
  call that the running step does not expect fails the step as an
  unexpected call, also in a command that has no `:callouts` clause.
- Outside a running command and outside `st:with-answers` the original
  function runs.
- A function without a `st:defmock` method is mocked by replacing its
  global definition. That does not reach a call compiled inline or made
  through a function object taken earlier. Macros, special operators,
  `(setf f)` names and functions in locked packages, such as
  `cl:get-universal-time`, are refused when the command is defined.
- `(st:signals 'type)` needs a condition class that can be made without
  initargs; the mock signals it with `(error type)`.
- In a parallel run, answers are served and calls are checked per thread;
  no order of calls between threads is asserted.
- A callout pattern may mention the result of an earlier command, taken
  from the state. The step then depends on that command as if the result
  were one of its arguments: in a parallel case it runs in the same branch
  or after the prefix that holds the command. The patterns of a branch
  step are computed for the state of the sequential run, so a pattern
  that reads state which another branch changes describes only one of
  the possible orders; keep such state out of the patterns of commands
  that are meant to run in parallel.

### 7.7 When to mock and when to fake

Callouts suit a service that is called and answers: charge, send, look up.
A service that keeps state the commands depend on (a store that is written
by one command and read by another) is better replaced by an in-memory
fake whose contents the model tracks in a slot. The callout answers would
otherwise have to repeat what the model already knows.

## 8. The failure database

### 8.1 What is saved

When a property with a name fails, its minimal case is saved under
`.test-check/` in the current directory. The examples of this chapter use
the property `sort-keeps-length` of
[2.2](#22-reading-a-failure-report), in the package `example`. With the
database on:

```lisp
(setf tc:*database-mode* :read-write)   ; the default
(tc:check 'sort-keeps-length :seed 42)
```

the usual report is printed, and afterwards the directory holds:

```text
.test-check/.gitignore
.test-check/example__sort-keeps-length.sexp
.test-check/example__sort-keeps-length.report
```

The entry file, one per property, named from the package and the name:

```text
;;; test-check regression cases.  Each entry is replayed by every run of the
;;; property; remove one with tc:forget or tc:recheck :prune t.
(:format 2 :property "EXAMPLE::SORT-KEEPS-LENGTH")
(:entry :case-seed 6349198060258255764 :size 3
 :signature (:falsified "(TEST.CHECK:IS= (COMMON-LISP:LENGTH EXAMPLE::XS) (COMMON-LISP:LENGTH EXAMPLE::SORTED))")
 :choices (1 0 1 0 0)
 :values ("(0 0)")
 :pins ())
```

An entry holds the seed and size of the case the failure was found in, the
failure signature, the choice sequence of the minimal case, and the printed
values of the bindings, which are used to notice when the choices no
longer mean what they meant ([8.5](#85-stale-entries)). It holds no
timestamps, durations or addresses, so the file does not change unless the
failure does.

The files use a data syntax of their own. They are read with `*read-eval*`
off, and nothing in them is evaluated. A command sequence is written as
data, too: variables as `(:var n)`, symbols with their packages. This is
the entry of the circular buffer's first bug, saved by the run of
[4.6](#46-the-first-bug), with the three steps `(new 1)`, `(put q 0)` and
`(size q)`; a step keeps the number it was generated with:

```text
(:entry :case-seed 11904322950028659555 :size 16
 :signature (:falsified (:postcondition test.check.examples.circular-buffer::size))
 :choices ()
 :values (())
 :pins ((test.check.stateful::commands (:commands test.check.examples.circular-buffer::queue ((:step 1 (:command test.check.examples.circular-buffer::new (:n 1)) () #(0)) (:step 5 (:command test.check.examples.circular-buffer::put (:q (:var 1) :x 0)) () #(0)) (:step 7 (:command test.check.examples.circular-buffer::size (:q (:var 1))) () #()))))))
```

Command arguments and callout answers must consist of numbers, characters,
strings, symbols, lists and vectors to be saved this way. Every number can
be written: a complex one as `#c(1 2)`, and a float that is infinite or
not a number by a name such as `double-float-positive-infinity` or
`single-float-nan`. A bit vector is written as `#*0110` and read back as
one. A case that holds anything else is saved as its seed and size only,
and is regenerated and shrunk again when it is replayed.

A failure that cannot be saved, because the directory cannot be written
for instance, is reported all the same; the report then ends with a
warning, "The failure could not be saved: ...".

The `.report` file holds the text of the last report, to be read by people.
Nothing is replayed from it. The library writes `.test-check/.gitignore`
with the line `*.report`, so that the entry files can be committed and the
reports are not.

Anonymous properties (`tc:for-all`) are not saved. A file holds at most
`tc:*database-max-entries*` entries, 32 by default; the oldest is dropped
to make room.

### 8.2 Entries are regression cases

An entry is not removed when its case passes. It stays, and every later
`tc:check` of the property replays it *before* generating new cases.

While the bug is there, the saved case fails at once, whatever the seed.
The run reports it and generates nothing new:

```lisp
(tc:check 'sort-keeps-length :seed 43)
```

```text
✗ SORT-KEEPS-LENGTH falsified; shrunk in 2 attempts, 0 accepted (0 ms)

  xs = (0 0)

  (tc:is= (length xs) (length sorted)) was false
    expected: 2
    actual:   1

  seed 43, case seed 6349198060258255764, size 3
  replay: (tc:check 'example::sort-keeps-length :case-seed 6349198060258255764 :size 3)
  This is a saved regression case.
```

After the bug is fixed, the entry is replayed, passes, and the run goes
on to new cases:

```text
✓ SORT-KEEPS-LENGTH passed 100 cases (seed 43); 1 saved case replayed
```

A run in which nothing fails writes nothing. If the bug comes back, the
saved case catches it immediately and deterministically, which a random
run might not.

### 8.3 `recheck` and `forget`

`tc:recheck` replays the saved entries of a property and generates no new
case. After the fix:

```lisp
(tc:recheck 'sort-keeps-length)
```

```text
SORT-KEEPS-LENGTH: 1 saved case
  1: passes; kept as a regression case
```

With the bug still there:

```text
SORT-KEEPS-LENGTH: 1 saved case
  1: still fails
✗ SORT-KEEPS-LENGTH falsified; shrunk in 2 attempts, 0 accepted (0 ms)

  xs = (0 0)

  (tc:is= (length xs) (length sorted)) was false
    expected: 2
    actual:   1

  case seed 6349198060258255764, size 3
  replay: (tc:check 'example::sort-keeps-length :case-seed 6349198060258255764 :size 3)
  This is a saved regression case.
```

`tc:result-entry-statuses` of the result lists what each replay showed:

| Status | Meaning |
|---|---|
| `:fails` | still fails with the saved signature; shrunk again, and the entry is updated if a smaller case was found |
| `:changed` | fails with another signature; reported, entry updated |
| `:passes` | passes; kept |
| `:did-not-reproduce` | a nondeterministic entry that did not fail in any replay; kept |
| `:stale` | can no longer be rebuilt, and the case from its seed passes; kept, with a warning |
| `:stale-fails` | can no longer be rebuilt, and the case from its seed fails; the entry is replaced |

Removing entries is the user's decision:

- `(tc:recheck 'p :prune t)` removes the entries that pass and the stale
  ones, and says so: `1: passes; removed`.
- `(tc:forget 'p)` removes all entries of the property and its report
  file, and returns true if there was anything to remove.

`recheck` is also how a stateful report tells you to "run the case against
the model": it replays the saved minimal command sequence with all checks.

### 8.4 Nondeterministic entries

A saved case of a parallel property, or one that failed as a timeout, may
pass when it is replayed although the bug is still there. `recheck`
replays such an entry until it fails, up to `:repeat` times (default 100).
If no replay fails, the status is "did not reproduce", and `recheck` shows
the report that was saved with the failure, since it cannot produce a new
one. `check` has no `:repeat`: it replays every saved entry once before it
generates new cases, so it can easily miss a race that is still there.
This is the dispenser's race as the run of
[6.3](#63-two-properties-from-one-model) saved it, rechecked against the
locked dispenser with `(let ((*locked* t)) (tc:recheck 'tickets-parallel))`:

```text
TICKETS-PARALLEL: 1 saved case
  1: did not reproduce; kept

The report that was saved with the failure:

  ✗ TICKETS-PARALLEL failed: no valid interleaving after 10 cases; shrunk 4 → 2 commands (9 attempts, 2 ms)
  
    cmds =
    prefix: (none)
    then, in parallel:
      branch 1       │ branch 2      
      (take)  ; => 1 │ (take)  ; => 1
  ...
```

"Did not reproduce" does not mean "fixed". For a race it means only that
100 attempts did not hit it.

### 8.5 Stale entries

An entry is *stale* when its saved case can no longer be rebuilt:

- The generators of the property changed, so that the saved choices now
  generate other values than the printed values stored beside them. The
  message says "no longer matches the generators".
- For a command sequence: a command class is gone or renamed, its
  arguments no longer fit its slots, a package is missing, or a parallel
  case has another number of branches than the generator now makes. The
  message says "no longer matches the model".

A stale entry is never reported as passing, because the case it stood for
was not run. The library falls back to the entry's case seed and size and
generates that case afresh.

If the regenerated case passes, the entry stays, and every run warns. Here
the property's generator was changed from `(gen:integer)` to `(gen:integer
5 9)` and the bug fixed:

```text
✓ SORT-KEEPS-LENGTH passed 100 cases (seed 1); 1 saved case replayed
  Warning: A saved case no longer matches the generators, and the case from its seed passes.  It is not known to pass.  Saved: signature (:FALSIFIED "(TEST.CHECK:IS= (COMMON-LISP:LENGTH EXAMPLE::XS) (COMMON-LISP:LENGTH EXAMPLE::SORTED))"), case seed 6349198060258255764, size 3, values ("(0 0)").  Remove it with (tc:recheck ... :prune t).
```

```lisp
(tc:recheck 'sort-keeps-length)
```

```text
SORT-KEEPS-LENGTH: 1 saved case
  1: is stale: it no longer matches the generators
  ...
```

No run fails because of a stale entry. If the regenerated case fails, it
is shrunk and replaces the entry; with the bug back in:

```text
SORT-KEEPS-LENGTH: 1 saved case
  1: no longer matched the generators; the case from its seed fails
✗ SORT-KEEPS-LENGTH falsified; shrunk in 4 attempts, 1 accepted (0 ms)

  xs = (5 5)
  ...
  The saved case no longer matches the generators (signature (:FALSIFIED "(TEST.CHECK:IS= (COMMON-LISP:LENGTH EXAMPLE::XS) (COMMON-LISP:LENGTH EXAMPLE::SORTED))"), case seed 6349198060258255764, size 3, values ("(0 0)")); it was generated again from its seed, and it still fails.
  This is a saved regression case.
```

What to do with a stale entry: decide whether the regression it guarded is
still worth guarding. If the regenerated case passes, the old case is
lost; remove the entry with `:prune t`. A stale entry is a reason to prefer
small, stable generators for properties whose saved cases matter.

### 8.6 Modes, location and CI

`tc:*database-mode*`, or the `:database` argument of `tc:check` and
`tc:recheck`, is one of:

| Mode | Replays entries | Writes |
|---|---|---|
| `:read-write` (default) | yes | new failures, updates |
| `:read-only` | yes | nothing |
| `:off` | no | nothing |

Under `:off`, `tc:recheck` reads nothing either: it reports "no saved
cases", whatever the directory holds.

`tc:*database-directory*` is the location, by default `.test-check/`
relative to `*default-pathname-defaults*`.

A workable arrangement:

- Commit the `.sexp` files. They are the regression cases of the project,
  and they are stable text.
- In CI, set `(setf tc:*database-mode* :read-only)`. The saved cases are
  replayed, so a regression fails the build, and a failing build leaves
  the directory untouched.
- Keep parallel properties out of the committed database, for instance by
  binding `tc:*database-directory*` to another location for the runs that
  explore with them; their entries do not replay reliably.
- A test suite that must not write into a source tree at all turns the
  database off, as this library's own suite does.

## 9. The stepper

The stepper runs a failing command sequence one command at a time against
the real system and the model, and shows both.

```lisp
(st:step-through tc:*last-failure*)                   ; the minimal case
(st:step-through tc:*last-failure* :case :original)   ; the first failing case
```

The argument is a failure, a result that has one, or a command sequence.

### 9.1 Trace mode

With `:trace t` the stepper does not stop. It prints what the stops would
show. For the circular buffer's first bug, with the file loaded and in the
package of [chapter 4](#4-worked-example-the-circular-buffer):

```lisp
(let ((*bug* :size-modulo-capacity))
  (tc:check 'queue-sequential :seed 1 :reporter nil)
  (st:step-through tc:*last-failure* :trace t))
```

```text
Tracing 3 commands of the model QUEUE.

Step 1 of 3: (new 1)
  model: #<QUEUE :ptr NIL :capacity 0 :items NIL>
  => #S(BUFFER :CELLS #(0) :INPUT 0 :OUTPUT 0 :COUNT 1)
  model:
    ptr: NIL -> #S(BUFFER :CELLS #(0) :INPUT 0 :OUTPUT 0 :COUNT 1)
    capacity: 0 -> 1
  postcondition: holds

Step 2 of 3: (put q 0)
  call:  (PUT #S(BUFFER :CELLS #(0) :INPUT 0 :OUTPUT 0 :COUNT 1) 0)
  model: #<QUEUE :ptr #S(BUFFER :CELLS #(0) :INPUT 0 :OUTPUT 0 :COUNT 1) :capacity 1 :items NIL>
  => 0
  model:
    items: NIL -> (0)
  postcondition: holds

Step 3 of 3: (size q)
  call:  (SIZE #S(BUFFER :CELLS #(0) :INPUT 0 :OUTPUT 0 :COUNT 1))
  model: #<QUEUE :ptr #S(BUFFER :CELLS #(0) :INPUT 0 :OUTPUT 0 :COUNT 1) :capacity 1 :items (0)>
  => 0
  ✗ postcondition: does not hold
    (tc:is= (length items) result) was false
      expected: 1
      actual:   0

The case fails at step 3: the postcondition of SIZE does not hold.
```

For each step: the command as the case has it, the call with its real
arguments, the model before the call, the result, the slots of the model
that changed, and the verdict of the postcondition.

The same output can be had for any run by binding `st:*step-hook*` to a
trace hook:

```lisp
(let ((st:*step-hook* (st:make-trace-hook)))
  (tc:recheck 'queue-sequential))
```

`recheck` replays saved cases, so this traces something only when a
failure of the property was saved with the database on.

### 9.2 Stepping

Without `:trace`, the stepper stops before each command. At a stop it
signals the condition `st:stepper-stop` and then enters the debugger, where
these restarts drive it:

| Restart | Effect |
|---|---|
| `st:next` | execute this command, stop before the next |
| `st:run-to-failure` | go on without stopping until a step fails or the case ends |
| `st:step-into` | execute this command under `cl:step`; what that shows depends on the implementation and on how the code was compiled |
| `st:restart-from-start` | set the system up again and replay the case up to this step, with the code as it is now |
| `st:skip` | drop this command; the stepper warns about later steps that used its result or whose precondition no longer holds |
| `st:use-arguments` | run this step with other arguments, given as a plist |
| `st:inspect-model` | open the model state in the inspector, then stop here again |
| `st:stop-stepping` | leave the stepper; the context is cleaned up |

After a step that failed the stepper stops once more, with
`st:restart-from-start`, `st:inspect-model` and `st:stop-stepping`.

`st:restart-from-start` is the one to use while fixing a bug: recompile
the function under test from the editor, choose the restart, and the case
is replayed against the new code up to the step where the stepper stood.

`st:use-arguments` on a step with callouts computes the callouts again for
the new arguments. In an image whose debugger is disabled, such as `sbcl
--non-interactive`, the stepper prints a note and goes on as with
`:interactive nil` instead of ending the image.

Each restart is also a function of the same name, so a handler can drive
the stepper without the debugger. With `:interactive nil` a stop that no
handler answers continues as with `st:next`. This run changes the argument
of the second step and stops at the failure:

```lisp
(let ((*bug* :size-modulo-capacity))
  (handler-bind
      ((st:stepper-stop
         (lambda (stop)
           (cond ((and (eq (st:stepper-stop-phase stop) :before)
                       (= 1 (st:stepper-stop-index stop)))
                  (st:use-arguments '(:x 7) stop))
                 ((eq (st:stepper-stop-phase stop) :before)
                  (st:next stop))
                 (t (st:stop-stepping stop))))))
    (st:step-through tc:*last-failure* :interactive nil)))
```

```text
Stepping through 3 commands of the model QUEUE.

Step 1 of 3: (new 1)
  model: #<QUEUE :ptr NIL :capacity 0 :items NIL>
  => #S(BUFFER :CELLS #(0) :INPUT 0 :OUTPUT 0 :COUNT 1)
  model:
    ptr: NIL -> #S(BUFFER :CELLS #(0) :INPUT 0 :OUTPUT 0 :COUNT 1)
    capacity: 0 -> 1
  postcondition: holds

Step 2 of 3: (put q 0)
  call:  (PUT #S(BUFFER :CELLS #(0) :INPUT 0 :OUTPUT 0 :COUNT 1) 0)
  model: #<QUEUE :ptr #S(BUFFER :CELLS #(0) :INPUT 0 :OUTPUT 0 :COUNT 1) :capacity 1 :items NIL>
  with:  (PUT #S(BUFFER :CELLS #(0) :INPUT 0 :OUTPUT 0 :COUNT 1) 7)
  => 7
  model:
    items: NIL -> (7)
  postcondition: holds

Step 3 of 3: (size q)
  call:  (SIZE #S(BUFFER :CELLS #(7) :INPUT 0 :OUTPUT 0 :COUNT 1))
  model: #<QUEUE :ptr #S(BUFFER :CELLS #(7) :INPUT 0 :OUTPUT 0 :COUNT 1) :capacity 1 :items (7)>
  => 0
  ✗ postcondition: does not hold
    (tc:is= (length items) result) was false
      expected: 1
      actual:   0

Stepping stopped.
```

`st:step-through` returns the execution trace of the last execution, or
`nil` after `st:stop-stepping`.

### 9.3 Parallel cases

A parallel case has no single order. The stepper runs it as one
interleaving, sequentially, without threads: by default the order that
came closest to explaining the failing run, or the order given as
`:interleaving`, a list of branch numbers from 1, each of which takes the
next step of that branch.

```lisp
(st:step-through tc:*last-failure* :trace t)   ; after the dispenser's failure
```

```text
Tracing 2 commands of the model TICKETS.
A parallel case, run sequentially as one interleaving: the prefix, then the branches in the order (1 2).
This is the order that came closest to explaining the failing run; there the model rejected step 2, which returned 1.  Run without threads, the steps may return other results.

Step 1 of 2: (take)
  model: #<TICKETS :last 0>
  => 1
  model:
    last: 0 -> 1
  postcondition: holds

Step 2 of 2: (take)
  model: #<TICKETS :last 1>
  => 2
  model:
    last: 1 -> 2
  postcondition: holds

The case passes: 2 of 2 steps ran.
```

The case passes here, as the stepper warned it might: run one after the
other, the two calls do not race. For a race the stepper shows what the
model expects of an order; the evidence of the race is the report.

## 10. Parachute integration

The system `test-check/parachute` makes properties part of a
[Parachute](https://shinmera.github.io/parachute/) suite. Its package,
`test.check.parachute`, exports three names.

`define-property-test` defines a property, as `tc:defproperty` does, and a
Parachute test of the same name that runs it. Keyword options at the head
of the body, such as `:parent`, go to `parachute:define-test`; options for
the run are written as property options. `check-property` is the form to
use inside an existing `define-test`; it takes the keyword arguments of
`tc:check`.

```lisp
(asdf:load-system "test-check/parachute")

(defpackage #:example.suite
  (:use #:cl #:parachute)
  (:local-nicknames (#:tc #:test.check)
                    (#:gen #:test.check.generators)
                    (#:st #:test.check.stateful)
                    (#:tcp #:test.check.parachute)))
(in-package #:example.suite)

(define-test lists)

(tcp:define-property-test reverse-involutive ((xs (gen:list (gen:integer))))
  :parent lists
  (:cases 500)
  (equal xs (reverse (reverse xs))))

(tcp:define-property-test reverse-is-identity ((xs (gen:list (gen:integer))))
  :parent lists
  (:seed 1)
  (equal xs (reverse xs)))

(define-test arithmetic
  (tcp:check-property (tc:for-all ((x (gen:integer))) (= x (- (- x))))
                      :cases 50))

(test 'lists :report 'plain)
```

```text
        ？ EXAMPLE.SUITE::LISTS
        ？   EXAMPLE.SUITE::REVERSE-INVOLUTIVE
  0.000 ✔     (check-property 'reverse-involutive)
  0.002 ✔   EXAMPLE.SUITE::REVERSE-INVOLUTIVE
        ？   EXAMPLE.SUITE::REVERSE-IS-IDENTITY
  0.009 ✘     (check-property 'reverse-is-identity)
  0.010 ✘   EXAMPLE.SUITE::REVERSE-IS-IDENTITY
  0.015 ✘ EXAMPLE.SUITE::LISTS

;; Summary:
Passed:     1
Failed:     1
Skipped:    0

;; Failures:
   1/   2 tests failed in EXAMPLE.SUITE::LISTS
   1/   1 tests failed in EXAMPLE.SUITE::REVERSE-IS-IDENTITY
The property REVERSE-IS-IDENTITY failed.

✗ REVERSE-IS-IDENTITY falsified after 6 cases; shrunk in 12 attempts, 4 accepted (0 ms)

  xs = (0 1)

  The body returned NIL, and no assertion ran.
  If the return value is not meant to count, end the body with T,
  or define the property with (:result nil).

  seed 1, case seed 14072917602864530048, size 5
  replay: (tc:check 'example.suite::reverse-is-identity :case-seed 14072917602864530048 :size 5)
```

A property is one Parachute result. When it fails, the description of the
result is the full test-check report. The result object is a
`property-result`; `(parachute:value result)` is the `tc:result` of the
run.

The failure database applies as in any run. A suite that should not write
into the source tree sets `tc:*database-mode*` to `:off` or `:read-only`
before it runs.

Under Parachute's `interactive` report, a failing property enters the
debugger with the restarts of [2.9](#29-failures-in-interactive-use).

Stateful properties need nothing special: a `define-property-test` whose
binding is `(st:commands 'model)` and whose body calls `st:run-commands`
is a Parachute test.

## 11. Troubleshooting

### 11.1 "Gave up"

```text
✗ RARE gave up

  1001 cases were rejected and only 0 passed.  Generate valid values directly instead of filtering them.
```

A run gives up when it has rejected ten times as many cases as it was
asked to run. Cases are rejected by `tc:assume`, by `gen:such-that` after
its retries, and by `gen:set` when its element generator does not yield
enough distinct values. The property that printed this was:

```lisp
(tc:defproperty rare ((x (gen:integer)))
  (tc:assume (= x 1000000))
  t)
```

The remedy is the one the message names: construct values that are valid,
instead of generating arbitrary ones and filtering
([3.4](#34-generators-that-shrink-well)). A precondition on the input that
holds for a small share of random values belongs in the generator. A
filter that rejects a modest share is harmless; the report of a passing
run says how many cases were rejected.

### 11.2 "Stuck" sequences

```text
✓ anonymous property passed 100 cases (seed 1)
  commands: 91 in 100 sequences
  100.0% FIRE
  Warning: 86 of 100 command sequences (86%) ended early because no command could be generated in their last state.
  Give the commands a weight of 0 or a precondition for the states they cannot run in, or generate arguments that fit.
```

Command generation is *stuck* in a state when it cannot produce a next
step there: no command has a positive weight, or ten attempts in a row
produced steps whose precondition was false or whose arguments were
rejected. The sequence then ends at that point and is still run; nothing
fails. The warning appears when more than 20% of the sequences of a run
ended this way, because it usually means that the sequences are shorter
than intended and the model less exercised than it seems. The model that
printed the warning above has one command that can run once:

```lisp
(st:defmodel once ()
  ((done :initform nil)))

(st:defcommand fire (once) ()
  (:pre (not done))
  (:run :bang)
  (:next :done t))
```

Causes and remedies:

- A command is chosen in states where its precondition is false. Give it a
  `(:weight ...)` clause that is 0 in those states, so that the generator
  does not waste its attempts on it.
- An argument generator produces values that the precondition rejects.
  Generate arguments that fit the state: the slots are bound in the
  argument forms.
- The model has a terminal state by design, as above. Then the warning is
  expected; consider a command that leaves that state.

`(st:stuck-ratio result)` returns the share for a result, and the
command-frequency table shows which commands are generated at all.

### 11.3 Flaky

```text
✗ MOODY is flaky after 20 cases; shrunk in 1 attempt, 0 accepted (0 ms)
  The case failed (:FALSIFIED :RESULT) and then passed when it was replayed.
  The property depends on something other than its generated values.

  x = -2
  ...
```

A case failed, and the same case, replayed, passed. The property is not a
function of its generated values. The one above counts its own calls:

```lisp
(defvar *n* 0)

(tc:defproperty moody ((x (gen:integer)))
  (/= (incf *n*) 20))
```

A flaky failure is not shrunk in any useful way, since shrinking relies on
replaying. Usual causes:

- State that survives from one case to the next: a global variable, a
  cache, a table in a database, a file. In a stateful test, the system
  must be made fresh in `st:setup` for every execution; remember that
  shrinking runs the case many times.
- A generator that is not a pure function of its choices: one that calls
  `cl:random`, reads the clock or uses a counter.
- The clock, or anything else that differs between two runs, in the code
  under test.
- Real nondeterminism, such as threads the code under test starts. If that
  is intended, define the property with `(:deterministic nil)`; its
  failures are then reported from the failing run and never called flaky,
  and `tc:recheck` replays its saved entries repeatedly
  ([8.4](#84-nondeterministic-entries)).

### 11.4 "Did not reproduce"

```text
TICKETS-PARALLEL: 1 saved case
  1: did not reproduce; kept
```

A saved entry of a nondeterministic property (a parallel property, a
property defined with `(:deterministic nil)`) or a saved timeout was
replayed 100 times and did not fail. See
[8.4](#84-nondeterministic-entries). It may be fixed, or it may be a race
that the replays missed. To look harder, raise the repetitions, `(tc:recheck
'p :repeat 1000)`, run the property itself with more cases, or use the
machine while it has idle cores. Remove the entry with `(tc:recheck 'p
:prune t)` or `(tc:forget 'p)` when you are satisfied.

### 11.5 Other things that go wrong

**The minimal case is larger than it could be.** Shrinking stopped at a
budget (the report says so), or the shrinker reached a case from which no
single step leads to a smaller failing one. Raise the budget with
`:shrink-attempts` and `:shrink-seconds`, or choose the `tc:shrink-more`
restart. For generators, see [3.4](#34-generators-that-shrink-well). For a
race, see [6.7](#67-why-parallel-properties-are-nondeterministic).

**The minimal command sequence fails for another reason than the original
one.** It cannot have another signature, but two bugs can share one. If it
looks meaningless (a `get` on an empty queue), a precondition is missing:
the shrinker removed the commands that made the state valid and nothing
told it that the rest may not run.

**A report shows a result that has since changed.** The values after `;
=>` were printed when the step ran. A mutable result, such as the buffer
above, is shown as it was at that moment, not as it was at the end.

**"overran the limit of N choices".** A generator drew more than
`tc:*max-choices*` choices in one case, usually a recursion without a
bound. Bound the depth with the size.

**A command function cannot be defined.** See the messages in
[4.4](#44-the-commands): shadow the symbol, rename the command, or give
the function another name with `(:function name)`.

**A command was moved to another model, or its model was renamed, and
`defcommand` refuses it.** The image still holds the command of the old
model, and `defcommand` never takes a function from another model
silently. Choose the `st:move-command` restart of the error, or evaluate
`(st:remove-command 'name)` or `(st:remove-model 'old-model)` first. To
reload a whole file: `(handler-bind ((st:command-definition-error
#'st:move-command)) (load "model.lisp"))`.

**A mocked function is not replaced.** The call was inlined, or it goes
through a reference taken before the run, such as a function object stored
in a table. Declare the function `notinline`, or put the service behind a
generic function and use `st:defmock`.

**A `.test-check/` directory appears where it should not.** Some run failed
with the database in `:read-write` mode and the current directory there.
Set `tc:*database-mode*` or `tc:*database-directory*` before running.
