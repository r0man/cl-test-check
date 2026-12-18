;;;; test-check.asd --- property-based and stateful testing for Common Lisp

(defun run-test-check-suite (package)
  "Run the Parachute suite of the package named PACKAGE with the failure
database off, so that no test writes into the directory it is run from,
and signal an error unless the suite passed.  ASDF:TEST-SYSTEM thereby
fails when a test does, as `make test` does."
  (let ((result (progv (list (uiop:find-symbol* '#:*database-mode*
                                                '#:test.check))
                    '(:off)
                  (uiop:symbol-call '#:parachute '#:test package))))
    (unless (eq :passed (uiop:symbol-call '#:parachute '#:status result))
      (error "The test suite ~A failed." package))
    result))

(defsystem "test-check"
  :description "Property-based testing with choice-sequence shrinking."
  :version "0.1.0"
  :author "Roman Scherer"
  :license "MIT"
  :homepage "https://github.com/r0man/cl-test-check"
  :bug-tracker "https://github.com/r0man/cl-test-check/issues"
  :source-control (:git "https://github.com/r0man/cl-test-check.git")
  :depends-on ("alexandria")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "impl")
               (:file "random")
               (:file "choices")
               (:file "generator")
               (:file "generators")
               (:file "types")
               (:file "failure")
               (:file "property")
               (:file "stats")
               (:file "shrink")
               (:file "report")
               (:file "database")
               (:file "runner"))
  :in-order-to ((test-op (test-op "test-check/core-tests"))))

(defsystem "test-check/stateful"
  :description "Stateful, model-based testing in the style of eqc_statem."
  :version "0.1.0"
  :author "Roman Scherer"
  :license "MIT"
  :depends-on ("test-check" "bordeaux-threads" "closer-mop")
  :pathname "src/stateful/"
  :serial t
  :components ((:file "package")
               (:file "protocol")
               (:file "symbolic")
               (:file "linearize")
               (:file "generate")
               (:file "run")
               (:file "shrink")
               (:file "defcommand")
               (:file "report")
               (:file "parallel")
               (:file "mock")
               (:file "step"))
  :in-order-to ((test-op (test-op "test-check/stateful-tests"))))

(defsystem "test-check/parachute"
  :description "test-check properties as Parachute tests."
  :version "0.1.0"
  :author "Roman Scherer"
  :license "MIT"
  :depends-on ("test-check" "parachute")
  :pathname "src/"
  :components ((:file "parachute"))
  :in-order-to ((test-op (test-op "test-check/parachute-tests"))))

;;; The library's own suite, written with Parachute.

(defsystem "test-check/core-tests"
  :depends-on ("test-check" "parachute")
  :pathname "t/"
  :serial t
  :components ((:file "package")
               (:file "util")
               (:file "package-tests")
               (:file "random")
               (:file "choices")
               (:file "pins")
               (:file "generators")
               (:file "types")
               (:file "property")
               (:file "stats")
               (:file "shrink")
               (:file "failure")
               (:file "database")
               (:file "performance")
               (:file "performance-tests")
               (:file "robustness-tests")
               (:file "self"))
  :perform (test-op (o c)
                    (run-test-check-suite '#:test.check.tests)))

(defsystem "test-check/stateful-tests"
  :depends-on ("test-check/stateful" "parachute")
  :pathname "t/stateful/"
  :serial t
  :components ((:module "fixtures"
                :components ((:file "circular-buffer")
                             (:file "dispenser")
                             (:file "kv-store")))
               (:file "package")
               (:file "util")
               (:file "models")
               (:file "queue-model")
               (:file "command-models")
               (:file "protocol-tests")
               (:file "symbolic-tests")
               (:file "linearize-tests")
               (:file "generate-tests")
               (:file "run-tests")
               (:file "shrink-tests")
               (:file "defcommand-tests")
               (:file "report-tests")
               (:file "database-tests")
               (:file "fixture-tests")
               (:file "parallel-tests")
               (:file "mock-tests")
               (:file "step-tests"))
  :perform (test-op (o c)
                    (run-test-check-suite '#:test.check.stateful.tests)))

(defsystem "test-check/parachute-tests"
  :depends-on ("test-check/parachute")
  :pathname "t/parachute/"
  :serial t
  :components ((:file "package")
               (:file "fixtures")
               (:file "tests"))
  :perform (test-op (o c)
                    (run-test-check-suite '#:test.check.parachute.tests)))

(defsystem "test-check/tests"
  :depends-on ("test-check/core-tests" "test-check/stateful-tests"
               "test-check/parachute-tests")
  :perform (test-op (o c)
                    (test-system "test-check/core-tests")
                    (test-system "test-check/stateful-tests")
                    (test-system "test-check/parachute-tests")))

;;; Benchmarks: `make bench`, `make shrinking-challenge`.  Not part of the
;;; test suite.

(defsystem "test-check/bench"
  :description "Benchmarks of test-check and the shrinking-challenge problems."
  :license "MIT"
  :depends-on ("test-check")
  :pathname "bench/"
  :serial t
  :components ((:file "package")
               (:file "engine")
               (:module "shrinking-challenge"
                :serial t
                :components ((:file "challenge")
                             (:file "bound5")
                             (:file "large-union-list")
                             (:file "reverse")
                             (:file "calculator")
                             (:file "lengthlist")
                             (:file "difference")
                             (:file "binheap")
                             (:file "coupling")
                             (:file "deletion")
                             (:file "distinct")
                             (:file "nestedlists")))))
