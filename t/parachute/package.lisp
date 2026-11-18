;;;; package.lisp --- the packages of the Parachute integration suite

(defpackage #:test.check.parachute.fixtures
  (:documentation
   "Parachute tests that the suite runs on purpose, some of which fail.
They live in a package of their own so that running the suite's package
does not run them.")
  (:use #:common-lisp)
  (:local-nicknames (#:tc #:test.check)
                    (#:gen #:test.check.generators)
                    (#:tcp #:test.check.parachute)))

(defpackage #:test.check.parachute.tests
  (:documentation "The tests of the Parachute integration.")
  (:use #:common-lisp)
  (:local-nicknames (#:tc #:test.check)
                    (#:gen #:test.check.generators)
                    (#:tcp #:test.check.parachute)
                    (#:fixtures #:test.check.parachute.fixtures)
                    (#:p #:parachute))
  (:import-from #:parachute #:define-test #:true #:false)
  (:export #:run-suite))
