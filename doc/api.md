# API reference

Every exported symbol of the packages `test.check`,
`test.check.generators`, `test.check.stateful` and `test.check.parachute`,
grouped by topic. The entries are generated from the lambda lists and
documentation strings of the loaded system, so they describe the
implementation, not the design document. Where an entry here is brief, the
documentation string in the image is the full text:
`(documentation 'tc:check 'function)`.

For an introduction and worked examples see the [guide](guide.md).

Conventions:

- Names are written with the package-local nicknames the guide uses: `tc`
  for `test.check`, `gen` for `test.check.generators`, `st` for
  `test.check.stateful`. The library defines no global nicknames; a test
  package declares them with `:local-nicknames`.
- Arguments are named in upper case in the text, as in documentation
  strings.
- A name that is both a class and a function has two entries.
- A reader of a structure or of a condition takes that object as its one
  argument, shown as `object` or `condition`.

## Contents

- [`test.check` (nickname `tc`)](#testcheck-nickname-tc)
  - [Defining and running properties](#defining-and-running-properties)
  - [Run results](#run-results)
  - [Run defaults](#run-defaults)
  - [Assertions](#assertions)
  - [The running case](#the-running-case)
  - [Statistics](#statistics)
  - [Failure objects](#failure-objects)
  - [Test cases and observations](#test-cases-and-observations)
  - [The failure condition and its restarts](#the-failure-condition-and-its-restarts)
  - [Reports](#reports)
  - [Failure database](#failure-database)
  - [Extension: sources and choices](#extension-sources-and-choices)
  - [Extension: pinned values](#extension-pinned-values)
- [`test.check.generators` (nickname `gen`)](#testcheckgenerators-nickname-gen)
  - [Protocol](#protocol)
  - [Primitive values](#primitive-values)
  - [Text](#text)
  - [Collections](#collections)
  - [Combinators](#combinators)
  - [Binding syntax](#binding-syntax)
  - [Generators from type specifiers](#generators-from-type-specifiers)
- [`test.check.stateful` (nickname `st`)](#testcheckstateful-nickname-st)
  - [The model protocol](#the-model-protocol)
  - [Context](#context)
  - [Definition macros](#definition-macros)
  - [Registration and prototypes](#registration-and-prototypes)
  - [Command instances](#command-instances)
  - [Symbolic values](#symbolic-values)
  - [Steps and environments](#steps-and-environments)
  - [Specification errors](#specification-errors)
  - [Generating command sequences](#generating-command-sequences)
  - [Sequential execution](#sequential-execution)
  - [Parallel execution](#parallel-execution)
  - [Interleavings](#interleavings)
  - [Mocking](#mocking)
  - [Stepper and tracing](#stepper-and-tracing)
  - [Reports and run statistics](#reports-and-run-statistics)
  - [Data forms and hashing](#data-forms-and-hashing)
- [`test.check.parachute`](#testcheckparachute)
  - [Parachute integration](#parachute-integration)

## `test.check` (nickname `tc`)

The engine: properties, assertions, the runner, failures, reports and
the failure database. System `test-check`.

### Defining and running properties

**`tc:defproperty`** — macro

```lisp
(tc:defproperty name bindings &body body)
```

Define the property NAME.

```lisp
(tc:defproperty reverse-involutive ((xs (gen:list (gen:integer))))
  (equal xs (reverse (reverse xs))))
```

```lisp
(tc:check 'reverse-involutive)
```

BINDINGS is a list of (VARIABLE GENERATOR-FORM).  The bindings are generated
in sequence, and a generator form may use the variables before it.  BODY may
start with a documentation string and with options, each a list that starts
with a keyword:

```text
(:result BOOLEAN)         whether the body's return value counts
(:deterministic BOOLEAN)  NIL for a body that depends on scheduling
(:cases N) (:max-size N) (:timeout SECONDS) ...
                          defaults for the arguments of `check`
```

A case passes when the body signals nothing and no assertion in it was false.
The return value counts only in boolean style: when the source of BODY names
no assertion operator (`is`, `is=`, `is<`, and what
`define-assertion-operator` registered), and then only in a case that
evaluated no assertion.  (:result t) makes it count always, (:result nil)
never.

**`(tc:for-all bindings &body body)`** — macro

An anonymous property, to be passed to `check`.  BINDINGS and BODY are those
of `defproperty`.

**`tc:check`** — function

```lisp
(tc:check property &rest options &key cases seed max-size time-budget shrink
    shrink-attempts shrink-seconds case-seed size timeout interrupt reporter
    database break-on-failure)
```

Run PROPERTY, a property or the name of one, and return a `result`.

The run first replays the property's saved regression cases (see `recheck`);
if one fails, it reports those failures and generates no new case.  Otherwise
it generates CASES cases (default `*default-cases*`) at sizes that ramp from 0
to MAX-SIZE (default `*default-max-size*`), and stops at the first that fails.
That case is shrunk and reported, and `*last-failure*` is set.

SEED seeds the run, and NIL, the default, stands for a fresh random seed;
every case has a seed of its own, derived from SEED and the case number.
CASE-SEED, with SIZE, runs that one case again and nothing else.

TIMEOUT is a number of seconds for one case.  The duration is measured, and a
case that returns late fails as `timeout`.  With INTERRUPT true a case still
running at the timeout is interrupted, which is unsafe for code that holds
locks or connections.  TIME-BUDGET is a number of seconds for the whole run,
checked between cases.

SHRINK NIL turns shrinking off; SHRINK-ATTEMPTS and SHRINK-SECONDS bound it
(defaults `*default-shrink-attempts*`, `*default-shrink-seconds*`); NIL for
either means no limit.

REPORTER writes the report (default `*reporter*`; NIL for none). DATABASE is
the mode of the failure database for this run (default `*database-mode*`).
When the property fails, `property-failed` is signalled with the restarts
DEBUG-MINIMAL, SHOW-ORIGINAL, SHRINK-MORE and CONTINUE; with BREAK-ON-FAILURE
true (default `*break-on-failure*`) the debugger is entered.

Options given in the property's definition are the defaults for a run of that
property.

**`tc:property`** — structure

A property: generators for its bindings and a body to run on the generated
values.  Made by `defproperty` and `for-all`.

**`(tc:find-property name &optional (errorp t))`** — function

The property named NAME.  When there is none, signal an error, or return NIL
if ERRORP is false.

**`(tc:property-name object)`** — function

The name of PROPERTY, a symbol; NIL for an anonymous one.

### Run results

`tc:check` and `tc:recheck` return a `tc:result`.

**`tc:result`** — structure

The result of running a property with `check` or `recheck`.

**`(tc:result-passed-p result)`** — function

True when the run that gave RESULT had no failure.

**`(tc:result-failure result)`** — function

The first failure of RESULT, or NIL when the run passed.

**`(tc:result-failures object)`** — function

The failures of the run: at most one for a newly generated case, or one for
each saved entry that failed on replay.

**`(tc:result-property object)`** — function

The property that RESULT is the result of.

**`(tc:result-seed object)`** — function

The seed of the run.

**`(tc:result-cases object)`** — function

How many cases of the run passed.

**`(tc:result-rejected object)`** — function

How many cases of the run were rejected.

**`(tc:result-statistics result)`** — function

What the run collected with `classify`, `collect` and `cover`: a property list
with the number of cases counted under :CASES and association lists from label
or value to count under :LABELS and :VALUES, most frequent first.

**`(tc:result-warnings object)`** — function

Remarks about the run that are not failures, a list of strings.

**`(tc:result-entry-statuses result)`** — function

For each saved entry the run replayed, in order, what the replay showed:
:FAILS, :CHANGED, :PASSES, :DID-NOT-REPRODUCE, :STALE or :STALE-FAILS.

**`(tc:result-datum result key &optional default)`** — function

The value the bodies of the run that gave RESULT stored under KEY with
`run-datum`, or DEFAULT.

### Run defaults

**`tc:*default-cases*`** — variable, default `100`

How many cases `check` runs when it is not told.

**`tc:*default-max-size*`** — variable, default `100`

The size the last case of a run is generated at when `check` is not told.
Sizes ramp from 0 to this across the run.

**`tc:*default-shrink-attempts*`** — variable, default `5000`

How many times shrinking runs the property before it stops.

**`tc:*default-shrink-seconds*`** — variable, default `30`

How many seconds shrinking takes before it stops.

**`tc:*signalled-condition-type*`** — variable, default `(or error stack-exhausted)`

The type of the conditions that make a case fail as `signalled` when the body
signals them and does not handle them.  Other conditions propagate.  The
runner cannot tell `error` from `signal`: a condition of this type that is
signalled with `signal` and left unhandled fails the case too, although
`signal` would have returned.

**`tc:*break-on-failure*`** — variable, default `nil`

When true, `check` enters the debugger with a `property-failed` condition when
a property fails, so that the restarts DEBUG-MINIMAL, SHOW-ORIGINAL,
SHRINK-MORE and CONTINUE can be chosen by hand.

**`tc:*reporter*`** — variable, default a `tc:terminal-reporter`

The reporter `check` and `recheck` use by default.  NIL turns reporting off.

**`tc:*max-choices*`** — variable, default `100000`

The largest number of choices one case may draw.  A case that needs more is
aborted as an overrun, which is what stops a runaway recursive generator from
filling the heap.

**`(tc:case-seed-at run-seed index)`** — function

The seed of case number INDEX (from 0) in a run seeded with RUN-SEED: the
INDEX-th output of a splitmix64 stream started from RUN-SEED.

### Assertions

**`tc:is`** — macro

```lisp
(tc:is form &optional message)
```

Assert that FORM is true.  Return T or NIL; never transfer control.

The assertion is recorded in the innermost assertion scope, and a false one
fails the case whose body is that scope.  When FORM is a call to a function,
the values of its arguments are recorded and shown in the report.  MESSAGE is
an optional string for the report.

An assertion is not a predicate: (or (is a) (is b)) fails when A is false.
Write (is (or a b)).

A scope belongs to the thread that opened it.  An assertion evaluated in
another thread, one the body started, records nowhere: it only returns its
boolean, and a false one warns.  To check something in such a thread, return
what it saw and assert in the thread of the property, or use
`with-assertion-scope` in the thread and hand its records back.

**`tc:is=`** — macro

```lisp
(tc:is= expected actual &key (test '#'equal) message)
```

Assert that EXPECTED and ACTUAL are the same under TEST, by default EQUAL.
Return T or NIL; never transfer control.  Both values are recorded and shown
in the report of a failure.

**`(tc:is< first second &rest more)`** — macro

Assert that the real numbers FIRST, SECOND and MORE are strictly increasing.
Return T or NIL; never transfer control.  The values are recorded and shown in
the report of a failure.

**`(tc:assume condition)`** — function

Reject the running case unless CONDITION is true.  A rejected case counts
neither as passed nor as failed; a run in which rejections dominate ends as
"gave up".

**`tc:with-assertion-scope`** — macro

```lisp
(tc:with-assertion-scope &body body)
```

Evaluate BODY in a nested assertion scope of its own.

Return three values: the primary value of BODY, the list of the
`assertion-record` objects of the assertions that were false in the scope, in
the order they were evaluated (at most 16; NIL when none was false), and the
number of assertions the scope evaluated.

Nothing is recorded in any enclosing scope, so a false assertion in BODY fails
nothing by itself.  Code that evaluates a check speculatively uses this and
decides itself what a false assertion means; it reports its own verdict with
`record-assertion`.

The scope is bound in the current thread only.  This is also how code in
another thread asserts: it opens a scope there, and the thread of the property
records a verdict from the records that come back.

**`(tc:define-assertion-operator name)`** — macro

Register the symbol NAME as an assertion operator.

**`(tc:assertion-operator-p name)`** — function

True when the symbol NAME is registered as an assertion operator.

**`tc:record-assertion`** — function

```lisp
(tc:record-assertion passed &key form operator arguments message detail
    (failure-class :falsified) no-shrink)
```

Record an assertion that held if PASSED is true, in the innermost assertion
scope, and return T or NIL accordingly.  Never transfers control.  This is the
function behind `is`, `is=` and `is<`, and the way a layer records a verdict
of its own.

**`tc:assertion-record`** — structure

What one false assertion recorded in its scope.

FORM is the source form of the assertion and OPERATOR its operator. ARGUMENTS
are the values the assertion compared.  MESSAGE is an optional string for the
report.  DETAIL, when non-NIL, replaces the printed form as the detail of the
failure signature.  FAILURE-CLASS is the class a case fails with when this
record is its first failing event.

**`(tc:assertion-record-form object)`** — function

The source form of the assertion, as written.

**`(tc:assertion-record-operator object)`** — function

The operator of the assertion, a symbol such as `is=`.

**`(tc:assertion-record-arguments object)`** — function

The values the assertion compared, a list.  For `is=` these are the expected
and the actual value.

**`(tc:assertion-record-message object)`** — function

A string for the report, or NIL.

**`(tc:assertion-record-detail object)`** — function

The detail a layer supplied for the failure signature, or NIL when the printed
form serves.

**`(tc:assertion-record-failure-class object)`** — function

The failure class, a keyword, of a case whose first failing event this
assertion is.

### The running case

Functions a property body, or a layer on top of the library, calls
while a case runs.

**`(tc:observe key value)`** — function

Record VALUE under KEY in the observation of the running case and return
VALUE.  The failure keeps the observation of the last failing attempt at each
case, and reports are rendered from it; see `observation-note` and
`report-note`.  Outside a case this does nothing.

**`(tc:run-datum key &optional default)`** — function, `setf`-able

The value stored under KEY for the run whose case is executing, or DEFAULT.
SETF-able.

**`(tc:mark-nondeterministic)`** — function

Mark the running property as nondeterministic for the rest of its run, as a
body does whose outcome depends on thread scheduling.

**`(tc:shrinking-p)`** — function

True while the running case is an attempt of the shrinker rather than a
freshly generated case.

**`(tc:shrinking-signature)`** — function

The failure signature that the running case is expected to fail with, or NIL
when it is a freshly generated case or no case is running.

**`(tc:current-case-seed)`** — function

The seed of the running case, an (unsigned-byte 64).  A body that needs random
numbers which are not choices derives them from this. Signals an error when no
case is running in the current thread.

**`(tc:current-size)`** — function

The size the running case was generated at.  Signals an error when no case is
running in the current thread.

### Statistics

**`(tc:classify condition label)`** — function

Count the running case under LABEL when CONDITION is true, and return
CONDITION.  The report of the run shows what share of the cases each label
took.  Labels are compared with EQUAL.

**`(tc:collect value)`** — function

Count the running case under VALUE, and return VALUE.  The report of the run
shows the distribution of the collected values, which are compared with EQUAL.

**`(tc:cover percentage condition label)`** — function

Like `classify`, and require that at least PERCENTAGE percent of the cases of
the run satisfy CONDITION.  A run in which no case fails but LABEL is
under-represented fails as `insufficient-coverage`.

### Failure objects

A failed run yields a `tc:failure`; its class is the failure class.

**`tc:failure`** — class

A failed property run.  The subclasses are the failure classes; `report`
dispatches on them.

**`tc:falsified`** — class, inherits from `tc:failure`

An assertion was false, or a boolean-style body returned false.

**`tc:signalled`** — class, inherits from `tc:failure`

The body signalled a condition.

**`tc:timeout`** — class, inherits from `tc:failure`

The case returned after its timeout, or was interrupted when it reached it.

**`tc:gave-up`** — class, inherits from `tc:failure`

Too many cases were rejected.

**`tc:flaky`** — class, inherits from `tc:failure`

A deterministic property failed and then passed when the same case was
replayed.

**`tc:overrun`** — class, inherits from `tc:failure`

A case drew more choices than `*max-choices*`.

**`tc:insufficient-coverage`** — class, inherits from `tc:failure`

No case failed, but a class required with `cover` was under-represented.

**`tc:*last-failure*`** — variable, default `nil`

The most recent failure of any property run, or NIL.

**`(tc:failure-class failure)`** — generic function

The failure class of FAILURE as a keyword: :FALSIFIED, :SIGNALLED, :TIMEOUT,
:GAVE-UP, :FLAKY, :OVERRUN or :INSUFFICIENT-COVERAGE.

**`(tc:failure-property object)`** — generic function

The property that failed.

**`(tc:failure-seed object)`** — generic function

The seed of the run, or NIL for a replayed entry.

**`(tc:failure-case-number object)`** — generic function

How many cases the run had started when this one failed.

**`(tc:failure-case-seed object)`** — generic function

The seed of the failing case.

**`(tc:failure-size object)`** — generic function

The size the failing case was generated at.

**`(tc:failure-signature object)`** — generic function

The failure signature: a list of the failure class as a keyword and the
detail.  A flaky failure keeps the signature it failed with.

**`(tc:failure-original-case object)`** — generic function

The first failing `test-case`.

**`(tc:failure-minimal-case object)`** — generic function

The smallest failing `test-case` found.

**`(tc:failure-original-observation object)`** — generic function

The observation of the first failing attempt.

**`(tc:failure-minimal-observation object)`** — generic function

The observation of the last failing attempt at the minimal case.

**`(tc:failure-secondary-failures object)`** — generic function

The failures with other signatures that shrinking met: a list of at most 8
`secondary-failure` objects.

**`(tc:failure-shrink-attempts object)`** — generic function

How many times shrinking ran the property.

**`(tc:failure-shrink-accepted object)`** — generic function

How many candidates shrinking accepted.

**`(tc:failure-shrink-seconds object)`** — generic function

How long shrinking took, in seconds.

**`(tc:failure-shrink-stopped-by object)`** — generic function

NIL when shrinking ran to its end, else what ended it: the budget :ATTEMPTS or
:TIME, or :NO-SHRINK when an attempt failed in a way after which nothing more
may be run.

**`(tc:failure-deterministic-p object)`** — generic function

False when the property was marked nondeterministic.

**`(tc:failure-notes object)`** — generic function, `setf`-able

Remarks for the report, a list of strings.

### Test cases and observations

**`tc:test-case`** — structure

A test case: the choices its generators made, and its pinned values as a
vector of `pin-entry` objects in pin order.

**`(tc:test-case-choices object)`** — function

The choice vector of TEST-CASE.

**`(tc:test-case-pins object)`** — function

The pinned values of TEST-CASE: a simple vector of `pin-entry` objects in pin
order.

**`(tc:test-case< a b)`** — function

True when the test case A is strictly simpler than B: by their choice vectors
in shortlex order first, then by their pinned values in pin order.

**`tc:pin-entry`** — structure

One pinned value of a test case: the LABEL of the pin and its VALUE. An entry
read from the failure database is unloaded: it holds the data FORM of the
value until a replay reaches its pin.

**`(tc:pin-entry-label object)`** — function

The label of the pin that PIN-ENTRY belongs to.

**`(tc:pin-entry-value object)`** — function

The pinned value that PIN-ENTRY holds.

**`tc:observation`** — structure

What one attempt at a case showed.  Reports are rendered from the observation
of the last failing attempt, never from a second run.

FAILURES holds the records of the false assertions in the order they were
evaluated (at most 16), and ASSERTION-COUNT the number of assertions
evaluated.  CONDITION is the condition the body signalled, if any, and
BACKTRACE its backtrace as a string when one was captured.  RESULT is the
value the body returned, when it returned.  VALUES holds the generated values
of the property's bindings in order; in the observations of a failure they
are generated again from the case, so that they are as the generators made
them even when the body changed them.  NOTES is a property list of what the
body recorded with `observe`.  SECONDS is how long the attempt took.
SIGNATURE is the failure signature, or NIL for an attempt that passed.

**`(tc:observation-failures object)`** — function

The records of the false assertions of the attempt, in the order they were
evaluated; at most 16 are kept.

**`(tc:observation-assertion-count object)`** — function

How many assertions the attempt evaluated in the scope of the body.

**`(tc:observation-condition object)`** — function

The condition the body signalled, or NIL.

**`(tc:observation-backtrace object)`** — function

The backtrace of the condition as a string, or NIL when none was captured.

**`(tc:observation-result object)`** — function

The value the body returned; NIL when it did not return.

**`(tc:observation-values object)`** — function

The generated values of the property's bindings, a simple vector in binding
order.  In the observations of a failure they are as the generators made
them, whatever the body did to the values it was given; only a pinned value
is the object the body saw.

**`(tc:observation-notes object)`** — function

What the body recorded with `observe`, a property list.

**`tc:observation-note`** — function

```lisp
(tc:observation-note observation key &optional default)
```

The value the body recorded under KEY with `observe`, or DEFAULT.

**`(tc:observation-seconds object)`** — function

How long the attempt took, in seconds.  A freshly generated case of a run
without a timeout is not timed, and its observation holds 0; the attempts of
the shrinker and every replay are timed.

**`(tc:observation-signature object)`** — function

The failure signature of the attempt, or NIL when it passed.

**`tc:secondary-failure`** — structure

A failure with another signature that shrinking met on the way. It is reported
after the main failure and is not shrunk further.

**`(tc:secondary-failure-signature object)`** — function

The failure signature of SECONDARY-FAILURE.

**`(tc:secondary-failure-case object)`** — function

The `test-case` that failed.

**`(tc:secondary-failure-observation object)`** — function

The observation of the attempt that failed.

### The failure condition and its restarts

**`tc:property-failed`** — condition

Signalled by `check` when a property fails.  It is not an error: an unhandled
signal returns, and `check` returns its result.  While it is signalled the
restarts DEBUG-MINIMAL, SHOW-ORIGINAL, SHRINK-MORE and CONTINUE are active.
With `*break-on-failure*` true, `check` enters the debugger with this
condition.

**`(tc:property-failed-failure condition)`** — generic function

The `failure` object of the failed run.

**`(tc:property-failed-result condition)`** — generic function

The `result` of the failed run.

**`(tc:debug-minimal &optional condition)`** — function

Invoke the DEBUG-MINIMAL restart: run the minimal case again with the debugger
enabled, so that the failing frame is live.

**`(tc:show-original &optional condition)`** — function

Invoke the SHOW-ORIGINAL restart: report the first failing case, as it was
before shrinking.

**`(tc:shrink-more &optional condition)`** — function

Invoke the SHRINK-MORE restart: go on shrinking the minimal case with a fresh
budget.

### Reports

The report protocol. A layer or a custom reporter adds methods to
these generic functions.

**`(tc:report object reporter)`** — generic function

Write the report of OBJECT, the `result` of a run or a `failure`, with
REPORTER.  The methods for failures dispatch on the failure class and on the
reporter.

**`tc:reporter`** — class

The base class of reporters.

**`(tc:reporter-stream object)`** — generic function, `setf`-able

The stream REPORTER writes to; NIL stands for the value that
`*STANDARD-OUTPUT*` has when the report is written.

**`tc:terminal-reporter`** — class, inherits from `tc:reporter`

Writes reports as plain text for a terminal.

**`(tc:report-heading failure reporter)`** — generic function

Write the heading of the report of FAILURE: which property failed, how, and
what shrinking did.

**`(tc:report-case failure which reporter)`** — generic function

Write one case of FAILURE with its observation: the generated values, the
false assertions, the condition.  WHICH is :MINIMAL or :ORIGINAL.

**`(tc:report-binding name value observation reporter)`** — generic function

Write the generated VALUE of the binding NAME of a failing case. OBSERVATION
is the observation of that case.  The default method for the terminal writes
"name = value", with a pinned value printed by `print-pinned-value`.  A layer
specialises this on the class of its values to render them from the
observation, as the stateful layer does for a command sequence and its trace.

**`(tc:report-note key value observation reporter)`** — generic function

Write what the body recorded under KEY with `observe`.  Called for every note
of the observation of a reported case.  The default method for the terminal
writes "key: value"; a layer specialises on KEY with an EQL specialiser, and
writes nothing for a note that its `report-binding` method has already
rendered.

**`(tc:report-label label)`** — function

The text a report writes for LABEL, the name of a binding or the key of a
note: "xs" for the symbol XS.

A symbol is written by the printer in lower case and without its package, so
that one whose name is not all upper case stays what it is: |Foo| is written as
"|Foo|", not as "foo".  A string is written as it is, and anything else as
PRIN1 prints it, with its symbols in lower case.

**`(tc:report-statistics statistics reporter)`** — generic function

Write the distribution of the labels and values a run collected with
`classify`, `collect` and `cover`.

**`(tc:report-run-datum key value result reporter)`** — generic function

Write what the bodies of a run stored under KEY with `run-datum`. Called once
for every stored datum when the RESULT of the run is reported, after the
statistics and before the warnings, whether the run passed or failed.  A layer
specialises on KEY with an EQL specialiser. The default method writes nothing.

**`(tc:qualified-name symbol)`** — function

The name of SYMBOL with its package, in lower case where the reader allows it:
"my-package::my-property".  This is how a report writes a symbol in a form
that is meant to be pasted, so that the form reads the same from any package.

### Failure database

**`tc:recheck`** — function

```lisp
(tc:recheck property &key prune (repeat 100) (shrink t) (shrink-attempts
    *default-shrink-attempts*) (shrink-seconds *default-shrink-seconds*)
    timeout (reporter *reporter*) (database *database-mode*) (break-on-failure
    *break-on-failure*))
```

Replay every saved regression case of PROPERTY, a property or the name of one,
and return a `result`; `result-entry-statuses` says what each replay showed.

An entry that still fails is shrunk again and reported, and the entry is
updated in place when shrinking found a smaller case.  An entry that now fails
with another signature is reported as changed and updated.  A deterministic
entry that passes is reported as passing and kept: it is a regression case.  A
nondeterministic or timeout entry is replayed up to REPEAT times; if none
fails, it "did not reproduce", the report that was saved with it is shown, and
the entry is kept.  An entry that can no longer be rebuilt is stale; the case
from its seed is run instead and replaces the entry if it fails.

PRUNE true removes the passing and the stale entries.  Under the database mode
:READ-ONLY nothing is written, and under :OFF nothing is read either: there
are then no saved cases.  The remaining arguments are those of `check`.

**`(tc:forget property)`** — function

Remove every saved entry of PROPERTY, a property or its name, from the failure
database, with its report file.  Return true when there was something to
remove.

**`tc:*database-directory*`** — variable, default `#P".test-check/"`

The directory of the failure database, merged with
`*DEFAULT-PATHNAME-DEFAULTS*` when it is relative.

**`tc:*database-mode*`** — variable, default `:read-write`

How runs use the failure database: :READ-WRITE replays the saved entries and
saves new failures, :READ-ONLY replays and writes nothing (for CI), and :OFF
ignores the database.

**`tc:*database-max-entries*`** — variable, default `32`

How many entries the file of one property holds.  The oldest entry is dropped
to make room.

### Extension: sources and choices

What a hand-written generator (`gen:make-generator`) or a new layer
uses to draw, record and replay choices.

**`tc:source`** — structure

Where generators take their choices from.

A source in record mode draws from its PRNG; a source in replay mode reads a
given choice vector, clamps each value to the range of its draw and yields 0
past the end.  In both modes the source records the choices that were actually
used, so the buffer of a replay is the canonical form of the vector that was
replayed.

**`(tc:draw-choice source max)`** — function

Draw an integer in [0, MAX] from SOURCE, uniformly in record mode. 0 is the
simplest choice; a generator must map it to its simplest value, and must map a
lower choice to a value that is no more complex.

**`tc:draw-boolean`** — function

```lisp
(tc:draw-boolean source &optional (numerator 1) (denominator 2))
```

Draw a boolean from SOURCE that is true with probability NUMERATOR/DENOMINATOR
in record mode.  False is the simpler choice.

**`(tc:with-span (source label) &body body)`** — macro

Evaluate BODY and mark the choices it draws from SOURCE as one span labelled
LABEL.  Spans tell the shrinker which regions of a choice vector are
meaningful units: it deletes, zeroes and reorders whole spans.  Spans nest.
Some labels mean something to the shrinker.  :SIGNED marks one choice whose
low bit is a sign.  The choices of a span labelled :NO-SHRINK or :FORCED are
left as they are.  :ELEMENT marks an element of a collection whose first
choice says "one more": that choice is left alone, and the element goes by
deleting its span.  :ALTERNATIVE marks a choice among alternatives, which is
its first choice, together with what the chosen alternative drew.

**`(tc:reject)`** — function

Reject the case that is being generated or run.  It counts neither as passed
nor as failed.  Must be called while a case runs, or inside `catch-rejection`.

**`(tc:catch-rejection &body body)`** — macro

Evaluate BODY.  Return its primary value and false, or NIL and true when BODY
rejected the case with `reject` (as `assume`, `gen:such-that` and the like
do).

**`(tc:make-replay-source choices &key record-spans)`** — function

A fresh source that replays the choice vector CHOICES.

**`tc:make-child-source`** — function

```lisp
(tc:make-child-source source &key replay record-spans)
```

A fresh source for choices that are kept apart from those of SOURCE, as the
choices made for a pinned value are.

**`(tc:source-choices source)`** — function

A fresh choice vector holding the choices SOURCE has recorded so far.

**`(tc:source-snapshot-spans source &optional into)`** — function

A snapshot of the spans SOURCE has recorded, for `shrink-choices`. A span
still open is closed at the current position.

**`(tc:source-replaying-p source)`** — function

True when SOURCE replays a choice vector rather than drawing from its PRNG.  A
generator may consult this to draw from the PRNG in a way that is not itself a
choice, as collections do for their length.

**`tc:replay-generator`** — function

```lisp
(tc:replay-generator generator choices size &key record-spans)
```

Replay the choice vector CHOICES through GENERATOR at SIZE.

**`(tc:choices &rest values)`** — function

A choice vector holding VALUES.

**`tc:choices`** — type

A vector of recorded choices.  Each choice is the distance of a draw from its
simplest value, so 0 means simplest and shortlex order on choice vectors means
simpler test case.

**`tc:choices<`** — function

```lisp
(tc:choices< a b &key (end-a (length a)) (end-b (length b)))
```

True when the choice vector A sorts strictly before B in shortlex order:
shorter first, then lexicographically.  END-A and END-B bound the part of each
vector that counts.

**`tc:hash-choices`** — function

```lisp
(tc:hash-choices choices &key (end (length choices)))
```

A 64-bit hash of the first END elements of the choice vector CHOICES.

**`(tc:hash-string string)`** — function

A 64-bit hash of STRING that is the same in every implementation.

**`(tc:combine-hashes hash word)`** — function

Mix the 64-bit WORD into the 64-bit HASH and return the new hash.

**`(tc:shrink-choices choices spans try)`** — function

Shrink the choice vector CHOICES with the passes of the core shrinker, and
return the smallest vector that was accepted.

### Extension: pinned values

A pinned value is stored in the test case beside the choices and is
returned on replay instead of being generated again. The stateful layer
pins command sequences; these functions are the protocol such a value
implements.

**`(tc:pin source label generate &key context)`** — function

Return a pinned value for the pin labelled LABEL, to be called from inside a
generator.

**`(tc:validate-pinned-value value context)`** — generic function

Return VALUE, repaired if need be, when a replay reaches its pin.

**`(tc:shrink-pinned-value value try)`** — generic function

Run the shrink passes of the pinned value VALUE.

**`(tc:pinned-value-less-p a b)`** — generic function

True when the pinned value A is strictly simpler than B.  A strict partial
order.  Two test cases compare by their choice vectors first and by their
pinned values, in pin order, second.  The default method returns false.

**`(tc:pinned-value-hash value)`** — generic function

A hash of the pinned value VALUE, an integer.  The shrinker uses it to find,
among the cases it remembers having tried, those that may be the same as a
candidate; it then compares them with `pinned-value-equal` before it skips the
candidate.  A weak hash therefore costs runs of the property, never a wrong
result.  Values that are `pinned-value-equal` must have the same hash.  The
default method hashes all of a value that is plain data (numbers, characters,
strings, symbols, lists, vectors), and uses `sxhash` for anything else.

**`(tc:pinned-value-equal a b)`** — generic function

True when the pinned values A and B make the same test case.  The shrinker
skips a candidate only when it has tried a case before whose choices are the
same and whose pinned values are equal under this function, so a method must
never return true for values that could make the property behave differently.
The default method holds values equal when they are EQ, or the same plain
data: numbers, characters, symbols, strings compared with case, lists and
vectors element by element.  A class whose instances are made afresh for every
candidate needs a method of its own for the shrinker to recognise a repeated
candidate.

**`(tc:print-pinned-value value stream)`** — generic function

Print the pinned value VALUE to STREAM for a failure report.  The default
method uses `prin1`.

**`(tc:pinned-value-data-form value)`** — generic function

Return the data form of the pinned value VALUE and true, or NIL and false when
VALUE cannot be saved.

The form is what the failure database stores.  It must satisfy
`plain-data-p`, and `load-pinned-value` must be able to rebuild the value from
it.  The default method returns a value that already is such data as its own
form, and refuses anything else.

**`(tc:plain-data-p form)`** — function

True when FORM consists of numbers, characters, strings, symbols with a home
package, lists and vectors only.  This is the data the failure database can
write: every number, with the complex ones and the floats that are infinite or
not a number, and every vector, with the bit vectors.  A method of
`pinned-value-data-form` can use it to decide whether a part of its value can
be saved as it is.

**`(tc:load-pinned-value label form context)`** — generic function

Rebuild a pinned value from FORM, which `pinned-value-data-form` wrote, when a
replay reaches a pin labelled LABEL.  CONTEXT is whatever the pinning
generator passed to `pin` in this run.  Methods specialise on LABEL with an
EQL specialiser.  Signal `stale-entry` when the form no longer fits.  The
value is validated afterwards like any other.  The default method returns
FORM.

**`tc:stale-entry`** — condition, inherits from `error`

Signalled by `load-pinned-value` when a saved data form can no longer be
rebuilt, for example because a class it names is gone.  REASON completes the
sentence "saved case no longer matches ...", as in "the model".

**`(tc:stale-entry-reason condition)`** — generic function

What the saved case no longer matches, a string such as "the model".

## `test.check.generators` (nickname `gen`)

The generator library. The package uses no other package, because many
of its names (`list`, `integer`, `let`) are also names of `common-lisp`;
always write the prefix. System `test-check`.

### Protocol

**`gen:generator`** — structure

A generator of test data: a closure of a source and a size.

A generator must be a pure function of the choices it draws and of the size.
It takes every random decision through the source, so that the case can be
replayed and shrunk from its recorded choices.

**`(gen:generator-p object)`** — function

True when OBJECT is a generator.

**`(gen:make-generator function)`** — function

Make a generator from FUNCTION, a function of a source and a size that returns
the generated value.  FUNCTION draws from the source with `gen:draw` on other
generators, or with `tc:draw-choice` and `tc:draw-boolean`.

**`(gen:draw generator source size)`** — function

Draw one value from GENERATOR, taking choices from SOURCE at SIZE.

**`gen:generate`** — function

```lisp
(gen:generate generator &key (size 30) (seed (fresh-seed)))
```

Generate one value from GENERATOR at SIZE, for use at the REPL.  The same SEED
gives the same value.  Signals an error when the generator rejects ten cases
in a row or overruns the choice limit.

**`gen:sample`** — function

```lisp
(gen:sample generator &key (count 10) (seed (fresh-seed)))
```

A list of COUNT values from GENERATOR at sizes 0, 1, 2 and so on.

### Primitive values

**`(gen:return value)`** — function

A generator that always yields VALUE and draws nothing.

**`(gen:boolean)`** — function

A generator of T and NIL.  Values shrink toward NIL.

**`gen:integer`** — function

```lisp
(gen:integer &optional min max)
```

A generator of integers in [MIN, MAX], bounds included.

Without bounds the range is [-size, size].  With one bound, pass NIL for the
other; the range then reaches SIZE away from the bound given. Bounds may be
bignums.  Values shrink toward zero, or toward the bound nearest zero, and a
negative value shrinks toward its positive counterpart.

**`(gen:natural)`** — function

A generator of integers in [0, size].  Values shrink toward 0.

**`(gen:ratio)`** — function

A generator of rational numbers: an integer in [-size, size] over a
denominator in [1, size + 1].  A value whose denominator divides its numerator
is an integer.  Values shrink toward 0.

**`(gen:float &key min max)`** — function

A generator of single floats within the optional bounds MIN and MAX. Values
shrink toward small non-negative integers and toward few fractional digits.
Subnormal numbers, infinities and NaNs are not generated.

**`(gen:double &key min max)`** — function

A generator of double floats within the optional bounds MIN and MAX. Values
shrink toward small non-negative integers and toward few fractional digits.
Subnormal numbers, infinities and NaNs are not generated.

**`(gen:character &optional (set :unicode))`** — function

A generator of characters from SET: :UNICODE (every character the
implementation has, except surrogates), :ASCII (printable ASCII),
:ALPHANUMERIC, :ALPHA, :DIGIT, or a string of the characters to choose from.
Values shrink toward #\a, or toward the first character of the string.

**`(gen:element sequence)`** — function

A generator of the elements of SEQUENCE, chosen uniformly.  Values shrink
toward the first element.

### Text

**`gen:string`** — function

```lisp
(gen:string &key (element (character)) min-length max-length length)
```

A generator of strings of characters drawn from the generator ELEMENT, by
default any character.  The length arguments are those of `gen:list`.

**`(gen:ascii-string &key min-length max-length length)`** — function

A generator of strings of printable ASCII characters.  The length arguments
are those of `gen:list`.

**`gen:symbol`** — function

```lisp
(gen:symbol &key (package "TEST.CHECK.SYMBOLS"))
```

A generator of symbols interned in PACKAGE.  The default package is created on
first use and holds nothing else.

The symbols come from a fixed pool of 18 278 names: A to Z, AA to ZZ and AAA
to ZZZ, each length equally often.  However long a run is, it therefore
interns no more than that many symbols in PACKAGE; names drawn at random
without a bound would fill the package for good, since an interned symbol is
never collected.  A symbol is one choice, the number of its name, and shrinks
toward A.  The size has no influence.

**`(gen:keyword)`** — function

A generator of keywords from a fixed pool of 18 278 names, :A to :ZZZ (see
`gen:symbol`).  Keywords shrink toward :A.

**`(gen:octets &key min-length max-length length)`** — function

A generator of vectors of element type (unsigned-byte 8).  The length
arguments are those of `gen:list`.

### Collections

**`(gen:list element &key min-length max-length length)`** — function

A generator of lists of values of the generator ELEMENT.  The length lies
between MIN-LENGTH and MAX-LENGTH, or is exactly LENGTH; unbounded, it grows
with the size.  Lists shrink by dropping elements and by shrinking the
elements.

**`gen:vector`** — function

```lisp
(gen:vector element &key min-length max-length length)
```

A generator of simple vectors of values of the generator ELEMENT. The length
arguments are those of `gen:list`.

**`(gen:tuple &rest generators)`** — function

A generator of lists that hold one value of each of GENERATORS, in order.

**`gen:plist`** — function

```lisp
(gen:plist key value &key min-length max-length length)
```

A generator of property lists with distinct keys (under EQL) drawn from the
generator KEY and values drawn from the generator VALUE.  The length arguments
count the properties and are otherwise those of `gen:list`.

**`gen:alist`** — function

```lisp
(gen:alist key value &key (test 'equal) min-length max-length length)
```

A generator of association lists with distinct keys (under TEST) drawn from
the generator KEY and values drawn from the generator VALUE. The length
arguments are those of `gen:list`.

**`gen:hash-table`** — function

```lisp
(gen:hash-table key value &key (test 'equal) min-length max-length length)
```

A generator of hash tables under TEST with keys drawn from the generator KEY
and values drawn from the generator VALUE.  The length arguments count the
entries and are otherwise those of `gen:list`.

**`gen:set`** — function

```lisp
(gen:set element &key (test 'equal) min-length max-length length)
```

A generator of lists of distinct values of the generator ELEMENT, compared
with TEST.  The length arguments are those of `gen:list`.  The case is
rejected when ELEMENT does not yield enough distinct values for the minimum
length.

**`(gen:shuffle sequence)`** — function

A generator of permutations of SEQUENCE, of the same type as SEQUENCE.  Values
shrink toward the original order.

**`(gen:subsequence sequence)`** — function

A generator of subsequences of SEQUENCE: lists of some of its elements in
their original order.  Values shrink toward the empty list.

### Combinators

**`(gen:fmap function generator)`** — function

A generator that yields FUNCTION applied to a value of GENERATOR.

**`(gen:bind generator function)`** — function

A generator that draws a value from GENERATOR, calls FUNCTION with it to get a
second generator, and draws from that.

**`gen:such-that`** — function

```lisp
(gen:such-that predicate generator &key (max-tries 10))
```

A generator of the values of GENERATOR that satisfy PREDICATE.

**`(gen:one-of &rest generators)`** — function

A generator that draws from one of GENERATORS, chosen uniformly. Values shrink
toward the first generator, so list the simple cases first.

**`(gen:frequency &rest clauses)`** — macro

A generator that draws from one of several generators with given odds.  Each
clause is (WEIGHT GENERATOR); both are evaluated.

**`(gen:weighted alternatives)`** — function

A generator that draws from one of ALTERNATIVES, a list of (weight .
generator) pairs, with probability proportional to the weight. An alternative
of weight 0 is never drawn.  Values shrink toward the first alternative.  This
is the function behind `gen:frequency`.

**`(gen:sized function)`** — function

A generator that calls FUNCTION with the current size to get the generator to
draw from.

**`(gen:resize size generator)`** — function

A generator that draws from GENERATOR at the fixed SIZE.

**`(gen:scale function generator)`** — function

A generator that draws from GENERATOR at the size FUNCTION returns for the
current size.

**`gen:recursive`** — function

```lisp
(gen:recursive leaf wrap &key (max-depth 4))
```

A generator of recursive data.

LEAF generates the atoms.  WRAP is a function that takes a generator of
smaller structures and returns a generator of a structure containing them:

```lisp
(gen:recursive (gen:integer) (lambda (inner) (gen:list inner)))
```

Nesting goes at most MAX-DEPTH deep and grows with the size; each level halves
the size of the level below.  Values shrink toward a leaf.

**`(gen:no-shrink generator)`** — function

A generator of the values of GENERATOR whose choices the shrinker leaves as
they are.  An enclosing collection can still drop the value as a whole.

### Binding syntax

**`gen:let`** — macro

```lisp
(gen:let bindings &body body)
```

A generator that draws BINDINGS in sequence and yields the value of BODY.

```lisp
(gen:let ((lo (gen:integer 0 10))
          (hi (gen:integer lo 20)))
  (cons lo hi))
```

Each binding is (NAME GENERATOR-FORM).  A generator form may use the names
bound before it, and such a form is evaluated at every draw.  A form that
mentions none of them is evaluated once, when the generator is made. The
expansion is one closure that draws directly; it builds no intermediate
generators.

### Generators from type specifiers

**`gen:of-type`** — function

```lisp
(gen:of-type type)
```

A generator of values of the type specifier TYPE.

```lisp
(gen:of-type '(integer 0 100))
(gen:of-type '(or null string))
(gen:of-type '(member :red :green :blue))
```

Supported are the numeric types with their bounds, BOOLEAN, NULL, CHARACTER
and its subtypes, STRING, SYMBOL, KEYWORD, LIST, CONS, VECTOR and
one-dimensional ARRAY types, HASH-TABLE, MEMBER, EQL, OR, AND, T, and types
defined with DEFTYPE that expand to these.  A binding form never takes a bare
type specifier; wrap it in this function.

**`(gen:type-generator name arguments)`** — generic function

Return a generator for the type specifier (NAME . ARGUMENTS), where a type
given as a bare symbol has no arguments.  `gen:of-type` calls this. Methods
specialise on NAME with an EQL specialiser; define one to teach `gen:of-type`
a type of your own.  The default method expands a type defined with DEFTYPE
and signals an error for anything else.

## `test.check.stateful` (nickname `st`)

Models, commands, sequential and parallel runs, mocking and the stepper.
The package shadows `step`. System `test-check/stateful`.

### The model protocol

Generic functions a model implements, directly or through
`st:defcommand`. Functions with a `model` or `command-prototype`
parameter receive the class prototype, so methods specialise on the
class.

**`st:model`** — class

The base class of every model.

An instance is one model state, a pure value: ST:NEXT-STATE returns a new
instance, usually through ST:UPDATE, and no slot value is mutated.

**`st:command`** — class

The base class of every command.

An instance is one call: the class names the command, and each slot of a
subclass holds one argument, which may be symbolic until the command is
executed.

**`(st:initial-state model)`** — generic function

The state every case of MODEL starts from.

**`(st:weight state command-prototype)`** — generic function

How likely the command is to be chosen in STATE: a non-negative real.

**`(st:arguments state command-prototype)`** — generic function

A generator of the argument plist of the command.

**`(st:precondition state command)`** — generic function

True when COMMAND may run in STATE.

**`(st:execute command context)`** — generic function

Run COMMAND against the real system and return its result.

COMMAND is a copy with its arguments resolved, CONTEXT the value ST:*CONTEXT*
is bound to.  The model state is not available.

The lists, strings, vectors, arrays and hash tables among the arguments are
fresh copies of what the case holds, so the system may modify them: the case
that is replayed, shrunk, reported and saved does not change, and neither does
what the model sees.  Results of earlier steps are passed on as the objects
they are.  Two commands that were generated with the same list therefore get
two lists that are EQUAL and not EQ.  This holds in the branches of a parallel
case as in a sequential run.

**`(st:next-state state command result)`** — generic function

The state after COMMAND ran in STATE and returned RESULT: a new instance,
usually made with ST:UPDATE.

**`(st:postcondition state command result)`** — generic function

True when RESULT is a correct answer to COMMAND in STATE, the dynamic state
before the call.

**`(st:invariant state)`** — generic function

True when the dynamic STATE is consistent, with itself and with the real
system, which the method may query through `ST:*CONTEXT*`.

**`(st:expected-condition-p state command condition)`** — generic function

True when COMMAND is allowed to signal CONDITION in STATE.

**`(st:state-equal state-1 state-2)`** — generic function

True when two model states, or two values held in them, are the same.

**`(st:callouts state command)`** — generic function

A generator of the external calls COMMAND is expected to make in STATE, with
their answers.

**`(st:command-timeout command)`** — generic function

The timeout of COMMAND in seconds, or NIL for none.  Timeouts are cooperative:
the call is measured, and a step that returns late fails as a timeout.
`st:defcommand` defines a method for (:timeout seconds).  The default is NIL.

### Context

**`(st:setup model state)`** — generic function

Build the real system for one execution and return its context.

**`(st:cleanup model context)`** — generic function

Release what ST:SETUP built.  MODEL is the class prototype, CONTEXT the value
ST:SETUP returned.  The default does nothing.

**`(st:call-with-context model state function)`** — generic function

Establish the context of one execution and call FUNCTION with it.

**`(st:call-in-worker context function)`** — generic function

Call FUNCTION, of no arguments, in a worker thread of a parallel run.

**`st:*context*`** — variable, unbound outside execution

The context of the execution in progress: the real resources that ST:SETUP or
ST:CALL-WITH-CONTEXT made for it.

Bound for the whole execution phase: around ST:EXECUTE, in worker threads too,
and around ST:POSTCONDITION, ST:INVARIANT and the dynamic ST:NEXT-STATE.
Unbound during generation and shrink validation, where reading it is a
specification error; the function ST:CONTEXT reports that directly.

**`(st:context)`** — function

The value of `ST:*CONTEXT*`.

**`st:with-context`** — macro

```lisp
(st:with-context (model &key (initial-state nil)) &body body)
```

Run BODY inside a context of the model class named MODEL, for use at the REPL:
(st:with-context (queue) (put (new 1) 0)).

### Definition macros

**`st:defmodel`** — macro

```lisp
(st:defmodel name superclasses slots &rest options)
```

Define the model class NAME: `defclass` with `st:model` added to the
superclasses.

```lisp
(st:defmodel queue ()
  ((ptr :initform nil)
   (capacity :initform 0)
   (items :initform '())))
```

The slot names are also recorded when the form is compiled, so that a
`st:defcommand` later in the same file can bind them; a `defclass` does not
provide them under `compile-file`.

**`st:defcommand`** — macro

```lisp
(st:defcommand name (model) arguments &body clauses)
```

Define the command NAME of the model class MODEL.

```lisp
(st:defcommand put (queue) ((q ptr) (x (gen:integer)))
  (:pre  (and ptr (< (length items) capacity)))
  (:run  (q-put q x))
  (:next :items (append items (list x)))
  (:post (tc:is= result x)))
```

ARGUMENTS is a list of (NAME FORM).  The forms are evaluated in order when a
step is generated, with the model's slots and the arguments before them bound;
a form that yields a generator is drawn from, and any other value is a
constant argument, for example a variable held in a slot.

The form defines a command class with one slot per argument, registers it for
MODEL, and defines an ordinary function, by default also called NAME, whose
lambda list is the arguments and whose body is the :RUN clause; the command is
executed by calling it, so a printed case runs when it is pasted.  The
clauses:

```text
(:run form ...)       the call of the real system; sees the resolved
                      arguments and `st:*context*`, but no model slot
(:pre form ...)       the precondition
(:next :slot form ... | form)
                      the next state: a plist of slot updates, or one
                      form that returns a state
(:post form ...)      the postcondition
(:weight form)        the weight, which may depend on the state
(:function name)      another name for the function
(:signals type ...)   condition types the command may signal
(:timeout seconds)    a cooperative timeout for the call
(:callouts ...)       expected external calls (mocking layer)
(:slots name ...)     the model's slot names, for a model defined with
                      plain DEFCLASS in the same file
```

A :PRE or :POST clause whose source names an assertion operator, such as
`tc:is=`, is in assertion style, as a property body is: its value is ignored,
and it holds when none of its assertions was false, so it may end in WHEN or
DOLIST.  A clause that names none is in boolean style and holds when its last
form is true.  Methods written by hand on `st:postcondition` have no such rule
and must return true.

Evaluating the form again replaces the command: the method of a clause that is
no longer there is removed.

In :PRE, :NEXT, :POST and :WEIGHT and in the argument forms the model's slots
are bound, read-only, under their names, and `st:state` is the state itself;
in :PRE, :NEXT and :POST so are the arguments; in :NEXT and :POST the symbol
RESULT of the current package is the result.  During generation slots,
arguments and the result may be variables or symbolic calls, which :PRE and
:NEXT must not inspect.

A `st:command-definition-error` is signalled when NAME or the function name is
not a symbol of the current package, when the function is already defined by
anything but a command of the same model, when an argument has the name of a
slot, or when a slot or an argument is named RESULT or `st:state`.  The
ownership of the function is checked again when the compiled form is loaded.

A command cannot silently change its model: when the function belongs to a
command of another model, the error offers the `st:move-command` restart,
which takes the command from that model and goes on.  That is the way to move
a command or to rename its model in a running image; so are
`st:remove-command` and `st:remove-model` before the form.

**`st:state`** — symbol bound by `st:defcommand`

Inside the `:pre`, `:next`, `:post` and `:weight` clauses and the argument
forms of `st:defcommand`, this symbol is bound to the model state itself,
beside the slots that are bound under their own names. It has no meaning
elsewhere.

**`(st:update state &rest slots-and-values)`** — function

Return a shallow copy of STATE with slots overridden.

**`(st:command-function-name command)`** — generic function

The name of the function that runs COMMAND, as a report prints it in the form
of a case.  `st:defcommand` defines the function and a method; the default is
the name of the command's class.

**`st:command-definition-error`** — condition, inherits from `error`

A `st:defcommand` form cannot be accepted: a name collides, or the slots of
the model are not known.  Signalled when the form is expanded.

**`(st:command-definition-error-message condition)`** — generic function

The text of the error: what is wrong, and the remedies.

### Registration and prototypes

**`(st:register-command model command &key (weight 1))`** — function

Attach the command class named COMMAND to the model class named MODEL.

**`(st:unregister-command model command)`** — function

Remove the command class named COMMAND from the model class named MODEL.

**`(st:remove-command command)`** — function

Remove the command class named COMMAND from every model and forget what
`st:defcommand` recorded about it, so that the name can be defined again for
another model without a new image.  Returns COMMAND.

The command is unregistered wherever it is registered, the methods made from
the clauses of its `st:defcommand` are removed, its callouts are forgotten,
and the function `st:defcommand` defined for it is made unbound.  A function
that `st:defcommand` did not define is left alone.  The class stays defined,
so that cases which hold instances can still be printed.  A command that is
not known is not an error.

**`(st:remove-model model)`** — function

Forget the model class named MODEL: its registrations, the commands
`st:defcommand` defined for it, see `st:remove-command`, and the slot names
`st:defmodel` recorded.  Returns MODEL.

This is for a model that was renamed or deleted in the source: afterwards its
commands can be defined for another model.  A command that was only registered
for MODEL with `st:register-command` is unregistered and otherwise kept.  The
class stays defined; subclasses keep what they registered themselves.  A model
that is not known is not an error.

**`(st:move-command &optional condition)`** — function, and the restart it invokes

Invoke the `st:move-command` restart of a `st:command-definition-error` and so
accept a `st:defcommand` form whose command belonged to another model: the
command and its function are taken from the old model and defined for the new
one.  Returns NIL when there is no such restart.

```lisp
(handler-bind ((st:command-definition-error #'st:move-command))
  (load "model.lisp"))
```

The restart is there when the function of the command belongs to a command of
another model, which is the case after the command was moved or its model
renamed in the source, and also when two models in one package have a command
of the same name, where it must not be chosen.  CONDITION, when given, is the
error the restart belongs to.

**`(st:registered-commands model)`** — function

The commands of a model class, as a fresh list of (COMMAND-NAME . WEIGHT).

**`(st:registered-weight model command)`** — function

The weight COMMAND was registered with for MODEL, or NIL.

**`(st:model-prototype model)`** — function

The prototype instance of a model class.

**`(st:command-prototype command)`** — function

The prototype instance of a command class.

### Command instances

**`(st:make-command name arguments &key answers)`** — function

Build a command from the class name NAME and the plist ARGUMENTS.

**`(st:copy-command command &rest arguments)`** — function

Return a copy of COMMAND with some arguments replaced.

**`(st:command-name command)`** — function

The name of COMMAND's class.  Steps and saved cases store it.

**`(st:command-argument-names command)`** — generic function

The names of COMMAND's argument slots, in argument order.

**`(st:command-arguments command)`** — function

The arguments of COMMAND as a fresh plist, in argument order.

**`(st:command-argument command name)`** — function

The value of COMMAND's argument NAME, a slot name or its keyword.

**`(st:command-answers object)`** — generic function

The callout answers of COMMAND, a list of (NAME ANSWER) entries in the order
of the command's callouts.  Answers are generated values and therefore real in
the symbolic phase too.

**`(st:command-with-answers command answers)`** — function

Return a copy of COMMAND whose callout answers are ANSWERS, a list of (NAME
ANSWER) entries.

**`(st:answer command name)`** — function

The answer generated for COMMAND's callout NAME.

**`st:invalid-command`** — condition, inherits from `error`

A command cannot be built from a name and an argument plist: the name is not a
command class, or the arguments do not fit the class's slots.  A saved case
that signals this is stale.

**`(st:invalid-command-name condition)`** — generic function

The command name that could not be made into a command.

**`(st:invalid-command-arguments condition)`** — generic function

The argument plist that did not fit the command.

**`(st:invalid-command-reason condition)`** — generic function

A string that says why the command could not be built.

### Symbolic values

**`st:var`** — structure

The result of step ID, not yet known: Quviq's `{var, N}`.

Variables are numbered uniquely across a case, parallel branches included. Two
variables with the same number denote the same result and are the same object:
ST:MAKE-VAR interns them, so a variable that a model stored in its state is EQ
to the one a later command carries as an argument, during generation, in every
validation of the shrinker and after a case was loaded from the failure
database.  A model may therefore look a variable up with MEMBER, REMOVE, ASSOC
or in an EQL hash table.

**`(st:make-var id)`** — function

Return the variable numbered ID, a non-negative integer.  It is the same object
every time: two variables are EQ exactly when their numbers are equal.

**`(st:var-p object)`** — function

True when OBJECT is a variable.

**`(st:var-id object)`** — function

The number of the variable VAR: that of the step whose result it stands for.

**`st:symbolic-call`** — structure

A call to make once its arguments are known: Quviq's `{call, M, F, Args}`.

FUNCTION is a symbol, never a function object, so that a case can be printed
and read back.  Made with ST:CALL, which interns: see there for when two
symbolic calls are the same object.

**`(st:symbolic-call-p object)`** — function

True when OBJECT is a symbolic call.

**`(st:symbolic-call-function object)`** — function

The symbol that names the function of a symbolic call.

**`(st:symbolic-call-arguments object)`** — function

The arguments of a symbolic call, a list whose elements may be symbolic
themselves.

**`(st:call function &rest arguments)`** — function

Return the symbolic call of FUNCTION, a symbol, on ARGUMENTS.

A symbolic call on a variable has an identity, as the variable has: the same
function on the same arguments gives the same object, so a model may look one
up with MEMBER or in an EQL hash table.  See the docstring and section 5.4 of
the guide for the precise rule.

**`(st:symbolic-p object)`** — function

True when OBJECT is a variable or a symbolic call.

**`st:resolve`** — generic function

```lisp
(st:resolve value environment)
```

Return VALUE with every variable replaced by its result in ENVIRONMENT and
every symbolic call made: Quviq's eval.

Descends lists, vectors, hash tables, command arguments and the slots of model
states, the containers the default ST:STATE-EQUAL descends.  It copies what it
changes and mutates nothing; a value that holds nothing symbolic is returned
as it is.  Symbolic calls are memoised in ENVIRONMENT on the function name and
the resolved arguments under EQUAL, so each distinct call is made once per
execution and yields the same object every time, in whichever thread and
through whichever descendant of one environment it is asked for.  An unbound
variable is a specification error.

Two keys of a hash table that resolve to the same key become one entry, the
later one winning, which is what the same insertions do to a table of real
values.  Circular structure is not supported.

A model extends it to a container of its own with a method on VALUE that
resolves the parts with ENVIRONMENT passed through unchanged, and returns
VALUE itself when no part changed.  ST:VARIABLES-OF then covers that container
too.

**`(st:variables-of value)`** — function

The numbers of the variables VALUE mentions, ascending and without duplicates.

VALUE is any value ST:RESOLVE descends: a command, a state, an argument plist,
a step.  Variables inside the arguments of symbolic calls count.  Of a step,
the variables are those of its command and those of its callouts: a pattern
computed from the state may mention a result that no argument does, and the
step needs that result as much.

**`(st:unbound-variables value bound)`** — function

The numbers of the variables VALUE mentions that BOUND does not bind.

**`(st:uses-unbound-variable-p value bound)`** — function

True when VALUE mentions a variable that BOUND does not bind; see
ST:UNBOUND-VARIABLES.  Validation drops a step for which this holds.

**`st:signalled`** — structure

The result of a command that signalled, or a callout answer that tells the
mock to signal.

It holds the class name of the condition and, for a result, the condition
itself.  ST:SIGNALLED-P and the readers refuse a variable or a symbolic call
with a specification error, because a model must not branch on a result.

**`(st:make-signalled &key condition type)`** — function

Return a ST:SIGNALLED object for CONDITION, or for the condition class named
TYPE alone, as a callout answer has it.

**`(st:signalled-p object)`** — function

True when OBJECT is a ST:SIGNALLED object: a command signalled instead of
returning.

**`(st:signalled-condition signalled)`** — function

The condition SIGNALLED was made from, or NIL when it holds a type only.

**`(st:signalled-type signalled)`** — function

The class name of the condition SIGNALLED stands for.

### Steps and environments

**`st:step`** — structure

One line of a test case: Quviq's `{set, {var, N}`, `{call, ...}}`.

VAR is the variable that stands for the result, COMMAND the command with its
possibly symbolic arguments, CALLOUTS the calls the step expects with their
answers, and BUFFER the choices that produced arguments and answers, kept as a
shrinking aid only.  STALE is a note of the shrinker and no part of the case:
NIL, or for a step whose buffer no longer generates its arguments, T or the
hash of the regenerated arguments that were last tried in its place.

**`st:make-step`** — function

```lisp
(st:make-step var command &key (callouts 'nil) buffer stale)
```

Return the step that binds the variable VAR to the result of COMMAND.
CALLOUTS and BUFFER default to NIL.

**`(st:copy-step object)`** — function

Return a shallow copy of STEP.

**`(st:step-p object)`** — function

True when OBJECT is a step.

**`(st:step-var object)`** — function

The variable that stands for the result of STEP.

**`(st:step-command object)`** — function

The command of STEP; its arguments may be symbolic.

**`(st:step-callouts object)`** — function

The calls STEP expects with their answers.

**`(st:step-buffer object)`** — function

The choices that produced the arguments and answers of STEP, or NIL.  A
shrinking aid only; nothing is reproduced from it.

**`st:environment`** — structure

The results of one execution: a map from variables to real values, and the
values of the symbolic calls made so far.

An environment may have a parent.  Variable bindings are looked up in the
parent but never written to it: each worker of a parallel run binds its
results in a child of the prefix's environment, and only that thread may use
the child.  The symbolic calls, in contrast, are shared by an environment and
all its descendants and are guarded by a lock, so that each distinct call is
made once per execution, whichever thread asks first.

**`(st:make-environment &key parent)`** — function

Return an empty environment, a child of the environment PARENT if one is
given.  A child shares the memoised symbolic calls of its parent.

**`(st:environment-p object)`** — function

True when OBJECT is an environment.

**`(st:environment-parent object)`** — function

The environment ENVIRONMENT falls back on, or NIL.

**`(st:environment-bind environment variable value)`** — function

Record VALUE as the result of VARIABLE, a ST:VAR or its number, in
ENVIRONMENT.  Returns VALUE.

**`(st:environment-lookup environment variable)`** — function

The value of VARIABLE, a ST:VAR or its number, in ENVIRONMENT or its parents.
The second value is true when the variable is bound.

**`(st:environment-bound-p environment variable)`** — function

True when VARIABLE has a value in ENVIRONMENT or its parents.

**`(st:environment-bindings environment)`** — function

The bindings of ENVIRONMENT and its parents as a fresh alist of (NUMBER .
VALUE), ascending by variable number.

**`(st:environment-absorb environment other)`** — function

Copy the variable bindings of OTHER into ENVIRONMENT.

### Specification errors

**`st:specification-error`** — function

```lisp
(st:specification-error kind format-control format-arguments &rest initargs
    &key hint datum command state phase operation cause)
```

Signal a SPECIFICATION-ERROR of KIND, a keyword.

**`st:specification-error`** — condition, inherits from `error`

The model contradicts itself or breaks a rule of the protocol.

It is the model that is wrong, not the system under test: a model function
signalled, inspected a symbolic value, read `ST:*CONTEXT*` outside execution,
or a precondition that held during generation is false at execution.

**`(st:specification-error-kind condition)`** — generic function

A keyword that classifies the specification error CONDITION, for example
:SYMBOLIC-VALUE, :UNBOUND-CONTEXT, :UNBOUND-VARIABLE or :CONDITION.

**`(st:specification-error-message condition)`** — generic function

The text of the specification error CONDITION, without its hint.

**`(st:specification-error-phase condition)`** — generic function

:SYMBOLIC or :DYNAMIC, the kind of state the model function was working on
when CONDITION arose, or NIL when that is not known.

**`(st:specification-error-operation condition)`** — generic function

The name of the model function CONDITION arose in, or NIL.

**`(st:specification-error-command condition)`** — generic function

The command at hand when CONDITION arose, or NIL.

**`(st:specification-error-state condition)`** — generic function

The model state at hand when CONDITION arose, or NIL.

**`(st:specification-error-datum condition)`** — generic function

The offending object of CONDITION, for example the variable that was
inspected, or NIL.

**`(st:specification-error-cause condition)`** — generic function

The condition the specification error CONDITION was made from, or NIL.

**`(st:specification-error-hint condition)`** — generic function

Advice for the author of the model, a string, or NIL.

**`st:call-with-specification-errors`** — function

```lisp
(st:call-with-specification-errors function &key phase operation command
    state)
```

Call FUNCTION, of no arguments, and turn an error it signals into a
ST:SPECIFICATION-ERROR.

**`st:with-specification-errors`** — macro

```lisp
(st:with-specification-errors (&key phase operation command state) &body body)
```

Evaluate BODY; an error it signals becomes a ST:SPECIFICATION-ERROR. See
ST:CALL-WITH-SPECIFICATION-ERRORS for the options.

### Generating command sequences

**`st:commands`** — function

```lisp
(st:commands model &rest options &key initial-state only except weights
    max-attempts)
```

A generator of command sequences for the model class named MODEL.

```lisp
(tc:defproperty queue-sequential ((cmds (st:commands 'queue)))
  (st:run-commands cmds))
```

A sequence starts from the model's `st:initial-state`, or from INITIAL-STATE
when it is given, for example a state built from values the property generated
before.  Before each step a choice whose odds follow the size decides whether
to go on.  A command is chosen among those whose `st:weight` is positive in
the current symbolic state; its arguments are drawn from `st:arguments`, then
its expected callouts from `st:callouts`; the step is kept if
`st:precondition` holds, and otherwise another is tried, up to MAX-ATTEMPTS
times (default 10).  When no command can be generated the sequence ends there.

ONLY and EXCEPT are lists of command names that restrict the commands for this
run.  WEIGHTS is a plist or alist from command name to weight that replaces
the model's weight wherever that is positive.

The value is pinned in the test case: it is what shrinking works on and what
the failure database saves, and a replay returns it, validated against the
model, instead of generating again.

**`(st:one-of-known collection)`** — function

A generator of one of the things created so far: an element of COLLECTION, a
list or vector taken from the symbolic state.

**`st:command-sequence`** — class

A sequential test case: a vector of steps and the state they start from.  This
is the value `st:commands` generates and pins: what `st:run-commands` runs,
what a report prints and what the failure database saves.  It is immutable;
shrinking and validation make new ones.

**`(st:sequence-model sequence)`** — function

The name of the model class of the command sequence SEQUENCE.

**`(st:sequence-steps object)`** — generic function

The steps of the command sequence, a simple vector of `st:step` objects in
execution order.

**`(st:sequence-initial-state object)`** — generic function

The model state the command sequence starts from: the model's
`st:initial-state`, or the :INITIAL-STATE given to `st:commands`.  It holds no
symbolic value.

**`(st:sequence-initial-state-given-p sequence)`** — function

True when the command sequence SEQUENCE starts from a state that was passed to
`st:commands`, not from the model's `st:initial-state`.

**`(st:sequence-stuck-p object)`** — generic function

True when the generation of the command sequence ended because no command
could be generated in its last state.

**`(st:sequence-length sequence)`** — function

The number of steps of the command sequence SEQUENCE.

**`(st:sequence-fault object)`** — generic function

The specification error the model signalled while the command sequence was
generated or validated, or NIL.

**`(st:sequence-fault-step object)`** — generic function

The step of the command sequence at which the model signalled, its last step;
NIL when there is no fault, or when the fault arose before a step could be
made, as in ST:WEIGHT or ST:ARGUMENTS.

### Sequential execution

**`st:run-commands`** — function

```lisp
(st:run-commands sequence &key (check-model t))
```

Run the command sequence SEQUENCE, a value of `st:commands`, against the real
system and judge it with the model.  Return true when every step passed, and
the `st:execution-trace` as second value.

```lisp
(tc:defproperty queue-sequential ((cmds (st:commands 'queue)))
  (st:run-commands cmds))
```

The verdict is recorded as one assertion in the enclosing assertion scope, so
forms after it in a property body cannot hide a failure, and the trace is
stored in the observation of the case, from which the report is rendered.  A
failing run fails the case with a signature that names the kind of check and
the command: a false postcondition or invariant, an unexpected condition, a
timeout, or a specification error, which is a fault of the model, not of the
system.

CHECK-MODEL NIL turns off the comparison of the symbolic with the dynamic
state after every step.

**`st:execute-sequence`** — function

```lisp
(st:execute-sequence sequence &key (check-model t) (step-hook *step-hook*))
```

Execute the command sequence SEQUENCE against the real system and return its
`st:execution-trace`.

**`(st:catching form)`** — macro

Evaluate FORM, a call of a command, and return its value; if it signals,
return the `st:signalled` object the runner would make of the condition, so
that the forms after it still run.

**`st:*step-hook*`** — variable, default `nil`

A function that is called between the commands of an execution, or NIL, as in
normal runs.  The stepper and tracing share it.

It is called as (hook :before execution step command) before a command runs,
with the arguments already resolved, and as (hook :after execution step
command entry) after the step's checks, with its trace entry. EXECUTION is the
`st:execution` in progress.  A step that fails before its command exists,
because an argument cannot be resolved, gets the :AFTER call alone, with the
command as the case stores it.  What the :BEFORE call returns decides how the
step goes on: NIL runs it; :SKIP drops it, and its variable stays unbound; a
command runs in its place, which is how a stepper supplies other arguments,
with the callouts computed again for it; a function runs the step's own
command by calling the thunk it is given, which is how a stepper runs a
command under CL:STEP.  After a skip or another command the comparison of the
symbolic with the dynamic state is off for the rest of the execution.

**`st:*resynchronise*`** — variable, default `t`

Whether the shrinker follows every accepted candidate with a resynchronisation
sweep.  The sweep replays the unedited buffer of each later step against the
changed state and, when that regenerates other arguments, runs the case with
them; if it still fails they replace the step's arguments.  With NIL a step
whose buffer no longer generates its arguments simply keeps them; it still
shrinks from edited copies of its buffer.

**`st:execution`** — structure

An execution in progress, as the step hook sees it.

SEQUENCE is the case, TRACE the trace so far, ENVIRONMENT the results so far,
STATE the dynamic and SYMBOLIC-STATE the symbolic model state before the step
at hand, and CONTEXT the value of `st:*context*`.

**`(st:execution-p object)`** — function

True when OBJECT is an `st:execution`.

**`(st:execution-sequence object)`** — function

The command sequence that is being executed.

**`(st:execution-environment object)`** — function

The environment of the execution: the results so far.

**`(st:execution-state object)`** — function

The dynamic model state before the step at hand.

**`(st:execution-symbolic-state object)`** — function

The symbolic model state before the step at hand.

**`(st:execution-context object)`** — function

The context of the execution, the value of `st:*context*`.

**`(st:execution-trace object)`** — function

The trace of the execution so far.

**`st:execution-trace`** — structure

What one execution of a command sequence showed.

SEQUENCE is the case and ENTRIES a list of `st:trace-entry` objects, one for
each step that was reached, in order.  FAILURE is the entry of the step that
failed, or NIL when every step passed.  ENVIRONMENT holds the results, and
STATE the dynamic model state after the last step that passed.

**`(st:execution-trace-p object)`** — function

True when OBJECT is an `st:execution-trace`.

**`(st:execution-trace-sequence object)`** — function

The command sequence that was executed.

**`(st:execution-trace-entries object)`** — function

The entries of the trace, a list in execution order, one for each step that
was reached.

**`(st:execution-trace-failure object)`** — function

The entry of the step that failed, or NIL when every step passed.

**`(st:execution-trace-environment object)`** — function

The environment of the execution: the results of its steps and the symbolic
calls it made.

**`(st:execution-trace-state object)`** — function

The dynamic model state after the last step that passed.

**`(st:execution-trace-passed-p trace)`** — function

True when no step of the execution TRACE failed.

**`st:trace-entry`** — structure

What one step of an execution did.

STEP is the step and COMMAND its command with the arguments resolved. RESULT
is what the system returned, a `st:signalled` object when it signalled, and
EXECUTED says whether the call was made at all.  SECONDS is how long the call
took.  VERDICT is :OK, or the kind of check that failed: :POSTCONDITION,
:INVARIANT, :UNEXPECTED-CONDITION, :TIMEOUT or :SPECIFICATION-ERROR; :SKIPPED
for a step the step hook skipped.  For a failed step, RECORDS holds the
assertion records of the check, MESSAGE says what went wrong, CONDITION is the
specification error if there was one, and STATE-BEFORE is the model state
before the step.

RESULT-TEXT and STATE-TEXT are the result and the state before a failed step
as they printed when the step ran.  A report shows these, because the objects
themselves may have been changed by later steps.

**`(st:trace-entry-p object)`** — function

True when OBJECT is a `st:trace-entry`.

**`(st:trace-entry-step object)`** — function

The step the trace entry belongs to.

**`(st:trace-entry-command object)`** — function

The command of the entry as it was executed, with its arguments resolved; the
symbolic command when they could not be.

**`(st:trace-entry-result object)`** — function

What the system returned for the step; a `st:signalled` object when it
signalled.

**`(st:trace-entry-executed object)`** — function

True when the command of the entry was called.

**`(st:trace-entry-seconds object)`** — function

How long the call of the entry took, in seconds.

**`(st:trace-entry-verdict object)`** — function

:OK, :SKIPPED, or the kind of check that failed at the entry: :POSTCONDITION,
:INVARIANT, :UNEXPECTED-CONDITION, :TIMEOUT or :SPECIFICATION-ERROR.

**`(st:trace-entry-records object)`** — function

The assertion records of the failed check of the entry, a list of
`tc:assertion-record` objects.

**`(st:trace-entry-message object)`** — function

A string that says what went wrong at the entry, or NIL.

**`(st:trace-entry-condition object)`** — function

The specification error that ended the entry, or NIL.

**`(st:trace-entry-state-before object)`** — function

The dynamic model state before the entry's step; recorded for a step that
failed.

### Parallel execution

**`st:parallel-commands`** — function

```lisp
(st:parallel-commands model &rest options &key (branches 2) initial-state only
    except weights max-attempts)
```

A generator of parallel cases for the model class named MODEL.

```lisp
(tc:defproperty queue-parallel ((cmds (st:parallel-commands 'queue)))
  (st:run-parallel-commands cmds))
```

A case is a sequential prefix followed by BRANCHES branches, 2 by default or
3, that `st:run-parallel-commands` runs in threads.  It is generated as one
command sequence, exactly as `st:commands` does and with the same options
INITIAL-STATE, ONLY, EXCEPT, WEIGHTS and MAX-ATTEMPTS.  Further choices cut
that sequence into the prefix and a tail of at most 8 commands for two
branches and 6 for three, and deal the tail's commands to the branches,
keeping their order.

A case is valid when no branch uses a result of another branch and the
precondition of every command holds in every interleaving of the branches.
When a case is not, the first command of its tail moves to the end of the
prefix until it is; a case is discarded only when that leaves nothing to run
in parallel.  See `st:discard-ratio`.

The value is a `st:parallel-case`, pinned in the test case like a command
sequence.  The search for an interleaving is exponential in the length of the
branches, hence the limits.

**`st:run-parallel-commands`** — function

```lisp
(st:run-parallel-commands case &key (repeat 10) shrink-repeat (jitter :yield)
    (sequential-check t) (check-model t) (timeout 30))
```

Run the parallel case CASE, a value of `st:parallel-commands`, against the
real system and judge it with the model.  Return true when it passed, and the
`st:parallel-execution` as second value.

```lisp
(tc:defproperty queue-parallel ((cmds (st:parallel-commands 'queue)))
  (st:run-parallel-commands cmds :repeat 10))
```

First the case runs once without concurrency, in a context of its own: the
prefix, then the commands of the branches in the order they were generated in,
judged as `st:run-commands` judges a sequence.  If that run fails the case
fails as a sequential one, reported under "fails without concurrency", and no
thread starts.  SEQUENTIAL-CHECK NIL skips it, for suites that run the
sequential property anyway.

Then the case runs REPEAT times (default 10) with threads, and fails if any
run fails; a case in which fewer than two branches have commands runs once.  A
run that passes although its threads ran one after another, as happens on a
machine without idle processors, has tested no concurrency; it is made again,
at most REPEAT times in all, and the report of the property's run warns when
that was the rule.  Every run is a complete execution in its own
`st:call-with-context`: the prefix runs as in a sequential run; then one
thread per branch starts from a barrier, inside `st:call-in-worker` and with
`st:*context*` bound, resolves its arguments from the results of the prefix
and its own, calls `st:execute` and records the results.  No function of the
model protocol runs in a thread.  A function named in a `st:call` among the
arguments of a branch command does: the thread calls it where it resolves the
arguments, and when it signals there the case fails with a specification
error.  When the threads have finished, the model is asked for an order of the
branch commands that explains what they returned, with
`st:precondition`, `st:postcondition`, `st:next-state` and `st:invariant`; if
there is none, the case fails with the signature detail (:NO-INTERLEAVING).
Any other failure of a threaded run, such as a prefix step that fails there or
a command that returns after its timeout, has a detail that starts with
:THREADED, so that it is never taken for a failure of the sequential run.  A
postcondition that is false in an order the search rejects fails nothing.
While a failure is shrunk, each candidate runs up to SHRINK-REPEAT times, by
default five times REPEAT, until a run fails with the signature that is being
shrunk.

JITTER says what a thread does before each command: :YIELD, the default,
yields the processor with probability 1/2 and then spins for a random while of
at most a few microseconds; a number sleeps for a random time up to that many
seconds; NIL does nothing.  The draws come from a generator per thread, seeded
from the case seed, the repetition and the branch; they are no choices and
make no run reproducible, so the property is marked nondeterministic.

TIMEOUT, in seconds (default 30), bounds the threaded part of one run.  A
branch that has not finished by then fails the case as a timeout; its threads
are told to stop, which they do before their next command, and are waited for,
for a second at most; a thread still inside one call is abandoned, see
`st:abandoned-threads`, and runs nothing further when that call returns.  The
context is cleaned up with errors ignored, the case is reported without
shrinking, and the run of the property ends: nothing is executed after a
branch timeout.

The verdict is recorded as one assertion in the enclosing assertion scope, and
the execution is stored in the observation of the case, from which the report
is rendered.  CHECK-MODEL NIL turns off the comparison of the symbolic with
the dynamic state in the sequential run and the prefix.

**`st:parallel-case`** — class, inherits from `st:command-sequence`

A parallel test case: a sequential prefix, then two or three branches that run
in threads.  This is the value `st:parallel-commands` generates and pins, and
what `st:run-parallel-commands` runs.

It is also a `st:command-sequence`: its `st:sequence-steps` are the prefix
followed by the branch steps by variable number, the order in which the case
runs without concurrency.

**`(st:parallel-case-prefix case)`** — function

The prefix of the parallel case CASE: a simple vector of the steps that run
before the branches.

**`(st:parallel-case-branches object)`** — generic function

The branches of the parallel case: a list of simple vectors of `st:step`
objects, each in the order its thread runs them.

**`(st:abandoned-threads)`** — function

The threads that parallel runs abandoned and that are still alive.

**`st:parallel-execution`** — structure

What running a parallel case showed; the report of a parallel failure is
rendered from this.

CASE is the case.  KIND says how the run ended: :PASSED; :SEQUENTIAL, when the
sequential run that comes first failed ("fails without concurrency"); :PREFIX,
when the prefix failed in a threaded repetition; :NO-INTERLEAVING, when the
model accepts no order of what the branches returned; :BRANCH-TIMEOUT, when a
branch did not finish; and :SPECIFICATION-ERROR, :TIMEOUT, :INVARIANT or a
mock failure kind for a fault met in a threaded run.  REPETITION is the number
of the threaded run described, from 1, or 0 when none was made, and
REPETITIONS how many were asked for.

SEQUENTIAL-TRACE is the trace of the sequential run, PREFIX-TRACE that of the
prefix in the repetition described.  BRANCHES lists, for each branch, the
`st:outcome` objects of the commands that returned.  ORDER is the interleaving
the model accepted.  REJECTIONS holds the closest orders it rejected, at most
8 `st:rejection` objects, those that got furthest first; REJECTION-COUNT says
how many orders were rejected in all. MESSAGE says what went wrong in words.

**`(st:parallel-execution-p object)`** — function

True when OBJECT is a `st:parallel-execution`.

**`(st:parallel-execution-case object)`** — function

The parallel case that was run.

**`(st:parallel-execution-kind object)`** — function

:PASSED, or how the run failed: :SEQUENTIAL, :PREFIX, :NO-INTERLEAVING,
:BRANCH-TIMEOUT, :SPECIFICATION-ERROR, :TIMEOUT or a mock failure kind.

**`(st:parallel-execution-passed-p execution)`** — function

True when the run that the parallel execution EXECUTION describes passed.

**`(st:parallel-execution-repetition object)`** — function

The number of the threaded run the execution describes, from 1; 0 when no
thread was started.

**`(st:parallel-execution-repetitions object)`** — function

How many threaded runs were asked for.

**`(st:parallel-execution-sequential-trace object)`** — function

The `st:execution-trace` of the sequential run that comes first, or NIL when
it was skipped.

**`(st:parallel-execution-prefix-trace object)`** — function

The `st:execution-trace` of the prefix in the threaded run the execution
describes, or NIL.

**`(st:parallel-execution-branches object)`** — function

For each branch, the list of `st:outcome` objects of its commands that
returned, in the order the thread ran them.

**`(st:parallel-execution-order object)`** — function

The interleaving the model accepted: a list of `st:outcome` objects, or NIL.

**`(st:parallel-execution-rejections object)`** — function

The closest orders the model rejected: at most 8 `st:rejection` objects, those
that got furthest first.

**`(st:parallel-execution-rejection-count object)`** — function

How many orders of the branch commands the verdict search tried and the model
rejected.

**`(st:parallel-execution-message object)`** — function

A string that says what went wrong, or NIL.

### Interleavings

The interleaving check that validates a parallel case and the search
that judges a parallel run. `st:parallel-commands` and
`st:run-parallel-commands` call these; they are exported for tools.

**`(st:check-interleavings state prefix branches)`** — function

Decide whether the branches of a parallel case may run concurrently.

**`(st:repair-interleavings state prefix branches)`** — function

Make a parallel case valid by moving commands from its tail into its prefix.

**`st:interleaving-failure`** — structure

Why a parallel case is not valid.

KIND is :FOREIGN-VARIABLE, when STEP uses the variable numbered VARIABLE,
which another branch binds; :UNBOUND-VARIABLE, when neither the prefix nor an
earlier step of STEP's own branch binds that variable; or :PRECONDITION, when
the precondition of STEP is false in STATE, the symbolic state reached by
running the steps in ORDER after the prefix.

**`(st:interleaving-failure-p object)`** — function

True when OBJECT is a ST:INTERLEAVING-FAILURE.

**`(st:interleaving-failure-kind object)`** — function

:FOREIGN-VARIABLE, :UNBOUND-VARIABLE or :PRECONDITION: why the parallel case
is not valid.

**`(st:interleaving-failure-step object)`** — function

The step at which the check failed.

**`(st:interleaving-failure-variable object)`** — function

The number of the variable the step must not use, when the kind is
:FOREIGN-VARIABLE or :UNBOUND-VARIABLE; otherwise NIL.

**`(st:interleaving-failure-order object)`** — function

The steps of the branches that ran before the failing step, in the order of
the interleaving that failed.

**`(st:interleaving-failure-state object)`** — function

The symbolic state in which the step's precondition is false; for a variable
failure, the state after the prefix.

**`st:outcome`** — structure

What one command of a parallel branch did: the STEP it belongs to, the COMMAND
as it was executed, with its arguments resolved, and the RESULT the system
returned, a ST:SIGNALLED object when it signalled.

**`(st:make-outcome step command result)`** — function

Return the outcome of STEP: COMMAND, with its arguments resolved, returned
RESULT.

**`(st:outcome-p object)`** — function

True when OBJECT is a ST:OUTCOME.

**`(st:outcome-step object)`** — function

The step OUTCOME belongs to.

**`(st:outcome-command object)`** — function

The command of OUTCOME as it was executed, with its arguments resolved.

**`(st:outcome-result object)`** — function

What the system returned for OUTCOME; a ST:SIGNALLED object when it signalled.

**`st:find-interleaving`** — function

```lisp
(st:find-interleaving state branches &key environment (speculate
    *speculate-function*))
```

Search for an interleaving of the commands of BRANCHES that the model accepts:
the verdict of a parallel run.

**`st:*speculate-function*`** — variable, default `speculate-in-scope`

How the verdict search evaluates a check that is allowed to be false.

A function of one argument, a thunk that calls ST:PRECONDITION,
ST:EXPECTED-CONDITION-P, ST:POSTCONDITION or ST:INVARIANT.  It returns two
values: true when the check holds, that is when the thunk returned true and no
assertion in it was false; and the assertion records, which the search stores
in the ST:REJECTION of a failed check.  The function must open an assertion
scope of its own around the thunk, so that a false assertion fails nothing
outside.  The default does so with TC:WITH-ASSERTION-SCOPE.

**`st:linearization`** — structure

The verdict of ST:FIND-INTERLEAVING.

FOUND-P is true when the model accepts some interleaving; ORDER is then that
interleaving, a list of outcomes, and FINAL-STATE the model state after it.
REJECTIONS lists the orders the search tried and the model rejected, in the
order tried, whether or not one was found in the end.

**`(st:linearization-p object)`** — function

True when OBJECT is a ST:LINEARIZATION.

**`(st:linearization-found-p object)`** — function

True when the model accepts some interleaving of the branches.

**`(st:linearization-order object)`** — function

The accepted interleaving, a list of outcomes; NIL when none was found.

**`(st:linearization-final-state object)`** — function

The model state after the accepted interleaving; NIL when none was found.

**`(st:linearization-rejections object)`** — function

The orders the search tried and the model rejected, a list of ST:REJECTION
objects in the order tried.

**`st:rejection`** — structure

One order of the branch commands that the model does not accept.

ORDER lists the outcomes the model accepted, in the order tried; OUTCOME is
the one it then rejected in STATE, the model state before it.  REASON is
:PRECONDITION, :POSTCONDITION or :UNEXPECTED-CONDITION, or :INVARIANT when
every outcome was accepted and the final state breaks the invariant; OUTCOME
is then NIL.  RECORDS holds the assertion records of the failed check; they
are kept here and nowhere else.

**`(st:rejection-p object)`** — function

True when OBJECT is a ST:REJECTION.

**`(st:rejection-order object)`** — function

The outcomes the model accepted before it rejected the order, in the order
tried.

**`(st:rejection-outcome object)`** — function

The outcome the model rejected, or NIL when the invariant failed on the final
state.

**`(st:rejection-reason object)`** — function

:PRECONDITION, :POSTCONDITION, :UNEXPECTED-CONDITION or :INVARIANT: the check
that rejected the order.

**`(st:rejection-records object)`** — function

The assertion records of the failed check, as the speculation function
returned them.

**`(st:rejection-state object)`** — function

The model state in which the check failed: the state before the rejected
outcome, or the final state for an invariant.

### Mocking

**`st:expected-calls`** — macro

```lisp
(st:expected-calls (command) &body clauses)
```

A generator of the external calls COMMAND, a command instance, is expected to
make, with their answers: the value of a hand-written `st:callouts` method.

```lisp
(defmethod st:callouts ((state shop) (command pay))
  (st:expected-calls (command)
    (charge (payments:create-charge st:_ (amount-of command))
            (gen:frequency (9 (gen:return :ok))
                           (1 (st:signals 'payments:timeout))))
    (receipt (mailer:send st:_ st:_)
             (gen:return :sent)
             (:when (eq charge :ok)))))
```

Each clause is (NAME (FUNCTION PATTERN ...) ANSWER OPTION ...), exactly as in
the (:callouts ...) clause of `st:defcommand`.  NAME names the callout;
`(st:answer command 'name)` reads its answer.  FUNCTION is the function to
mock.  A PATTERN is a form whose value the argument must equal, or `st:_` for
any argument; `&REST` before the last pattern lets it stand for all further
arguments.  ANSWER is a form: when it yields a generator the answer is drawn
from it, with the step's arguments and from the step's buffer, and kept with
the step; any other value is the answer itself, and is computed again from the
arguments whenever they change, as in (* 2 amount).  The options are (:when FORM), which makes the
call expected only when FORM is true, and (:times FORM), which expects the
call that many times and makes the answer the list of the answers in call
order.

The clauses are evaluated in order when a step is generated and again when it
is validated, and each sees the answers of the clauses before it under their
names.  The state and the arguments may be symbolic there and must not be
inspected; answers are real values.

While a command of the model runs, every function that a callout of any of the
model's commands names is mocked, so a call that no callout of the running
step expects fails the step as an unexpected call, also in a command that has
no callouts.  The functions are known before the first case runs: the form
records them when it is reached, and the library asks every `st:callouts`
method of the model once, with the class prototypes.  A method that reads the
state or the command before it reaches this form, or that builds its callouts
in another way, cannot be asked like that; name its functions with a method on
`st:mocked-functions`.

A function that has no method made by `st:defmock` is mocked by replacing its
global definition, which a call compiled inline does not see.  A stand-in
whose body only signals, such as (defun create-charge (account amount) (error
"not in tests")), tells the compiler that the function never returns, and
compiled callers in the same file then fail with "Function CREATE-CHARGE
declared to return NIL returned 1 value" when the mock does return; declaim it
first: (declaim (notinline create-charge) (ftype (function (t t) t)
create-charge)).

**`(st:mocked-functions model)`** — generic function

The names of functions that are mocked while any command of MODEL runs, in
addition to those the callouts of its commands name.  MODEL is the class
prototype; the default is the empty list.

The library finds the functions to mock by itself for the (:callouts ...)
clauses of `st:defcommand` and for an `st:callouts` method whose body is an
`st:expected-calls` form.  A method that computes its callouts in another way,
or that reads the state or the command before it reaches `st:expected-calls`,
cannot be asked before a case runs; name its functions here, so that no
command of the model reaches the real function:

```lisp
(defmethod st:mocked-functions ((model shop))
  '(payments:create-charge))
```

A call of such a function that no callout of the running step expects fails
the step as an unexpected call.

**`st:_`** — symbol macro

The wildcard of a callout pattern: it matches any argument, as in (mailer:send
st:_ st:_).  After `&REST` it matches any further arguments.  It evaluates to
itself.

**`(st:signals type)`** — function

A generator of the callout answer that makes the mock signal a condition of
the class named TYPE instead of returning:

**`st:with-answers`** — macro

```lisp
(st:with-answers callouts &body body)
```

Evaluate BODY, as a rule one call of a command, with external calls mocked and
answered as CALLOUTS says:

```lisp
(st:with-answers ((charge (create-charge st:_ 10) :ok)
                  (receipt (send-mail st:_ st:_ 10) :sent))
  (pay account 10))
```

A report prints a step with callouts this way, so that the pasted case
reproduces the mocked run; nothing but the mocked functions and, for a mock
object, its class need to be loaded.  Each of CALLOUTS is (NAME (FUNCTION
PATTERN ...) ANSWER ...).  NAME labels the callout in messages and is not
evaluated.  FUNCTION is mocked as in a run: through its mock objects, or by
replacing its global definition for the time of BODY.  The patterns are forms,
with `st:_` for any argument and `&REST` before a last pattern for all further
arguments, as in a callout clause. Each ANSWER form is evaluated and answers
one call that fits the pattern, in order; an answer made with
`st:make-signalled` makes that call signal. A callout without answers, written
without patterns as (NAME (FUNCTION)), only mocks its function: no call is
expected.  Anything else, such as an entry (NAME ANSWER) without the call, is
refused when the form is expanded.

Calls are served as in a run: by the first callout of the function that has an
answer left and whose pattern fits.  A call that fits none signals a
`st:mock-failure`.  A call that was expected and is not made goes unnoticed:
the form reproduces the calls and their results, not the model's verdict.

**`st:mock`** — class

The base class of mock objects.

A mock object stands in for a collaborator the system under test reaches
through generic functions: a mailer, a payment client.  `st:defmock` defines a
subclass whose methods on those functions hand each call to the callouts of
the running step.  The model's `st:setup` gives the system an instance in
place of the real collaborator; nothing global is replaced.

**`st:defmock`** — macro

```lisp
(st:defmock name superclasses &body clauses)
```

Define the class NAME of mock objects and its methods.

```lisp
(st:defmock mock-mailer ()
  (mailer:send (mailer address text))
  (mailer:quota (mailer &optional limit)))
```

NAME becomes a class with `st:mock` added to SUPERCLASSES.  Each clause is
(GENERIC-FUNCTION LAMBDA-LIST) and defines a method that hands the call, with
the arguments it was given, to the callouts of the running step: the method
returns the answer generated for the call, or signals when the answer says so.
An optional argument that was not supplied is not handed on.  The first
required parameter is specialised on NAME, unless the lambda list specialises
a parameter itself.  A documentation string may come before the clauses.

A callout whose function has such a method installs nothing globally; the
pattern usually has `st:_` in the place of the mock object.

**`(st:mock-call function &rest arguments)`** — function

Hand a call of FUNCTION, a symbol, with ARGUMENTS to the callouts of the
command that is being executed, and return the answer generated for it, or
signal as that answer says.

**`st:mock-failure`** — condition, inherits from `error`

A mock was called in a way its step does not expect: with a call that is not
expected at all, or with arguments that fit no expected call.  It is signalled
from the mocked call, so that the command stops there; the step fails as an
unexpected call or an argument mismatch even when the system under test
handles the error.

**`(st:mock-failure-kind condition)`** — generic function

The kind of the mock failure CONDITION: :UNEXPECTED-CALL or
:ARGUMENT-MISMATCH.

**`(st:mock-failure-message condition)`** — generic function

The text of the mock failure CONDITION: the call that was made and what the
step expected.

### Stepper and tracing

**`st:step-through`** — function

```lisp
(st:step-through failure &key (case :minimal) (stream *standard-output*)
    (interactive t) (trace nil) (interleaving nil) (check-model t) (inspector
    #'inspect) (step-function #'step-under-cl-step))
```

Run a failing case against the model one command at a time.

```text
(st:step-through tc:*last-failure*)                  ; the minimal case
(st:step-through tc:*last-failure* :case :original)  ; the first failing
```

FAILURE is a `tc:failure`, a `tc:result` that has one, or a command sequence.
The context is established as in a run.  Before each command the stepper
writes the step, its command form and the model state to STREAM and stops;
after the call it writes the result, the slots of the model that changed and
the verdict of the postcondition.  A parallel case is stepped as one
interleaving, run sequentially.

A stop signals `st:stepper-stop` and then, when INTERACTIVE is true, enters
the debugger; in an image whose debugger is disabled, as under sbcl
--non-interactive, it says so and behaves as with INTERACTIVE NIL. The stepper
is driven by these restarts, each of which is also a function of the same
name:

```text
st:next                execute this command, stop before the next
st:run-to-failure      go on to the first step that fails
st:step-into           execute this command under CL:STEP
st:restart-from-start  set up again, replay to this step with the
                       current code; it picks up a recompiled fix
st:skip                drop this command; warns about later steps that
                       no longer fit
st:use-arguments       run this step with other arguments, a plist
st:inspect-model       inspect the model state, then stop here again
st:stop-stepping       leave the stepper
```

After a step that failed the stepper stops once more, with
`st:restart-from-start`, `st:inspect-model` and `st:stop-stepping`.  A skipped
step and supplied arguments are replayed by a restart from the start, until
another choice is made at that step.  Arguments supplied to a step with
callouts get the callouts of those arguments.  With INTERACTIVE NIL a stop
that no handler answers goes on as with `st:next`, so a handler can drive the
stepper without a debugger.

A parallel case has no single order.  A failure whose threaded run the model
could not explain is stepped in the order that came closest: the first of the
rejected interleavings in its observation.  Any other parallel case is stepped
in the order in which it runs without concurrency, the prefix and then the
branch steps as they were generated. INTERLEAVING chooses another order: a
list of branch numbers, counted from 1, each of which takes the next step of
that branch, for example (1 2 2 1).  The stepper shows what the model says
about that one order; it starts no thread, so a race does not happen under it.

TRACE true runs the case without stopping and only writes what the stops would
show.  CHECK-MODEL NIL turns off the comparison of the symbolic with the
dynamic state, as for `st:run-commands`.  INSPECTOR is the function
`st:inspect-model` calls with the state, and STEP-FUNCTION the one
`st:step-into` calls with a thunk that executes the command.

Returns the `st:execution-trace` of the last execution, or NIL after
`st:stop-stepping`.

**`st:make-trace-hook`** — function

```lisp
(st:make-trace-hook &optional (stream *standard-output*))
```

A function for `st:*step-hook*` that writes every step of an execution to
STREAM as it runs: the step and its command form, the model before it, the
result, what changed in the model and the verdict.  It never stops.

**`st:stepper-stop`** — condition

`st:step-through` has stopped: before a command, or after a step that failed.
It is signalled with the stepper's restarts established: at a stop before a
command `st:next`, `st:run-to-failure`, `st:step-into`,
`st:restart-from-start`, `st:skip`, `st:use-arguments`, `st:inspect-model` and
`st:stop-stepping`; after a failed step `st:restart-from-start`,
`st:inspect-model` and `st:stop-stepping`.  A handler drives the stepper by
invoking one of them; when none does, an interactive stepper enters the
debugger, and a stepper that is not interactive goes on as with `st:next`.

**`(st:stepper-stop-phase condition)`** — generic function

:BEFORE when the stepper stopped before a command, :FAILED when it stopped
after a step that failed.

**`(st:stepper-stop-index condition)`** — generic function

The position, counted from 0, of the step the stepper stopped at.

**`(st:stepper-stop-step condition)`** — generic function

The step the stepper stopped at.

**`(st:stepper-stop-command condition)`** — generic function

The command the stepper stopped at, with its arguments resolved.

**`(st:stepper-stop-state condition)`** — generic function

The dynamic model state before the step the stepper stopped at.

**`(st:stepper-stop-entry condition)`** — generic function

The trace entry of the failed step the stepper stopped after, or NIL at a stop
before a command.

**`(st:next &optional condition)`** — function

A restart of `st:step-through`, as a function: execute the command the stepper
stopped at and stop before the next one.  CONDITION is the `st:stepper-stop`
at hand, if it is known.

**`(st:run-to-failure &optional condition)`** — function

A restart of `st:step-through`, as a function: go on without stopping until a
step fails or the case ends.

**`(st:step-into &optional condition)`** — function

A restart of `st:step-through`, as a function: execute the command under
CL:STEP, then stop before the next one.  What CL:STEP shows depends on the
implementation and on how the code was compiled.

**`(st:restart-from-start &optional condition)`** — function

A restart of `st:step-through`, as a function: leave the execution, set the
system up again and replay the case up to the step the stepper stopped at,
with the code as it is now.  This is how a recompiled fix is tried.

**`(st:skip &optional condition)`** — function

A restart of `st:step-through`, as a function: drop the command the stepper
stopped at.  The stepper warns about later steps that used its result or whose
precondition no longer holds.

**`(st:use-arguments arguments &optional condition)`** — function

A restart of `st:step-through`, as a function: run the step with other
arguments.  ARGUMENTS is a plist like that of `st:command-arguments`, complete
or partial: (st:use-arguments '(:x 7)).

**`(st:inspect-model &optional condition)`** — function

A restart of `st:step-through`, as a function: open the model state in the
inspector and stop at the same place again.

**`(st:stop-stepping &optional condition)`** — function

A restart of `st:step-through`, as a function: leave the stepper; the context
is cleaned up.

### Reports and run statistics

**`st:write-sequence-form`** — function

```lisp
(st:write-sequence-form sequence stream &key trace (indent 0) end)
```

Write the command sequence SEQUENCE to STREAM as the form that makes its
calls: each result that a later step uses is a LET* binding, and the other
steps are the body.  With TRACE, an `st:execution-trace` of the sequence, each
line ends in a comment with the result of its step and the check that failed,
if one did.  Every line is indented by INDENT.  With END only the first END
steps are written, named as the whole sequence names them; the prefix of a
parallel case is printed this way.

**`(st:stuck-ratio result)`** — function

The share of the command sequences generated in the run that gave RESULT which
ended because no command could be generated: a real from 0 to 1, or NIL when
the run generated none.

**`(st:discard-ratio result)`** — function

The share of the parallel cases generated in the run that gave RESULT which
were discarded, because repairing their branches left no command to run in
parallel: a real from 0 to 1, or NIL when the run generated none.

**`(st:concurrent-ratio result)`** — function

The share of the parallel cases generated in the run that gave RESULT in which
two branches or more have commands, the cases that test concurrency: a real
from 0 to 1, or NIL when the run generated none.  A sequence of fewer than two
commands cannot make such a case, and neither can commands of which each needs
the result of the one before.

**`(st:command-frequencies result)`** — function

How often each command occurs in the command sequences generated in the run
that gave RESULT: an alist from command name to count, most frequent first.

### Data forms and hashing

How a case is written to the failure database and read back.

**`st:data-form`** — function

```lisp
(st:data-form value)
```

Return the data form of VALUE: a form built from numbers, characters, strings,
interned symbols, lists and vectors only, which the failure database can write
and from which ST:LOAD-DATA-FORM rebuilds VALUE without evaluating anything.

```text
a variable                    (:var n)
a symbolic call               (:call name form ...)
a signalled object            (:signals type)
a list of literals            (quote list)
a list with symbolic parts    (:list form ...) or (:list* form ... tail)
a vector with symbolic parts  (:vector form ...)
anything else that is allowed itself
```

A literal list is quoted so that it cannot be mistaken for one of the tagged
forms.  An atom is allowed when the failure database of the core can save it,
which the core decides; a symbol without a home package cannot be.  Signals
ST:UNWRITABLE-VALUE for any other object; a case that holds one is not saved.

**`(st:load-data-form form)`** — function

Rebuild a value from FORM, a data form as ST:DATA-FORM writes it.

**`(st:command-data-form command)`** — function

The data form of COMMAND: (:command name (key form ...) answers), where each
form is the data form of an argument and ANSWERS that of the callout answers;
ANSWERS is left out when there are none.  Signals ST:UNWRITABLE-VALUE when an
argument or an answer has no data form.

**`(st:load-command-data-form form)`** — function

Rebuild a command from FORM, as ST:COMMAND-DATA-FORM writes it.

**`(st:step-data-form step)`** — function

The data form of STEP: (:step n command callouts buffer).

**`(st:load-step-data-form form)`** — function

Rebuild a step from FORM, as ST:STEP-DATA-FORM writes it.  The buffer comes
back as a (simple-array (unsigned-byte 64) (*)).  Signals
ST:MALFORMED-DATA-FORM or ST:INVALID-COMMAND, as ST:LOAD-COMMAND-DATA-FORM
does.

**`st:unwritable-value`** — condition, inherits from `error`

A value of a case has no data form, so the case cannot be saved.

**`(st:unwritable-value-datum condition)`** — generic function

The object that has no data form.

**`st:malformed-data-form`** — condition, inherits from `error`

A saved form is not one the writer produces; the entry is stale.

**`(st:malformed-data-form-form condition)`** — generic function

The form that is not a data form.

**`(st:symbolic-hash value)`** — generic function

A structural hash of VALUE: a non-negative integer of at most 62 bits, a
fixnum where fixnums are that wide.

## `test.check.parachute`

Properties as Parachute tests. The package has no conventional
nickname. System `test-check/parachute`.

### Parachute integration

**`test.check.parachute:define-property-test`** — macro

```lisp
(test.check.parachute:define-property-test name bindings &body body)
```

Define the property NAME as `tc:defproperty` does, and a Parachute test of the
same name that runs it.

```lisp
(define-property-test reverse-involutive ((xs (gen:list (gen:integer))))
  :parent lists
  (:cases 500)
  (equal xs (reverse (reverse xs))))
```

BINDINGS and BODY are those of `tc:defproperty`.  Keyword options at the head
of BODY, such as :PARENT or :DEPENDS-ON, go to `parachute:define-test`; a
documentation string may come before or after them.  Run options for
`tc:check` are written as property options, like (:cases 500) above.

**`test.check.parachute:check-property`** — macro

```lisp
(test.check.parachute:check-property property &rest check-arguments)
```

Run PROPERTY, a property or the name of one, as one Parachute result; for use
inside `parachute:define-test`.

```lisp
(parachute:define-test arithmetic
  (check-property 'addition-commutes :cases 500)
  (check-property (tc:for-all ((x (gen:integer))) (= x (- (- x))))))
```

CHECK-ARGUMENTS are keyword arguments for `tc:check`.  The result passes when
the property does.  When it fails, the result fails and its description is the
full test-check report.  Returns the `tc:result`.

Under Parachute's INTERACTIVE report a failing property enters the debugger
with the restarts DEBUG-MINIMAL, SHOW-ORIGINAL, SHRINK-MORE and CONTINUE;
after CONTINUE, Parachute offers its own restarts for the failed result.

**`test.check.parachute:property-result`** — class, inherits from `value-result`

The Parachute result of running a property with `tc:check`.  Its value, read
with `parachute:value`, is the `tc:result` of the run, from which the failure
object can be had with `tc:result-failure`.
