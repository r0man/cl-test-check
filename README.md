# Test Check

Property-based testing for Common Lisp, with stateful, model-based and
parallel testing in the style of Quviq QuickCheck's `eqc_statem`. It is
inspired by the Clojure libraries
[test.check](https://github.com/clojure/test.check) and
[stateful-check](https://github.com/czan/stateful-check).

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

## Documentation

The manual is at **<https://r0man.github.io/cl-test-check/>**, and as a
[PDF](https://r0man.github.io/cl-test-check/test-check.pdf). It covers
[installation and development](https://r0man.github.io/cl-test-check/#Installation-and-Development),
a user guide with three worked examples, the reference of every exported
symbol, and the results of the shrinking challenge. Its source is
[doc/test-check.texi](doc/test-check.texi); the worked examples are
loadable files under [examples/](examples/).

## Licence

MIT; see [LICENSE](LICENSE).
