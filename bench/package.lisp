;;;; package.lisp --- the package of the benchmarks

(defpackage #:test.check.bench
  (:documentation
   "Benchmarks of the core engine and the shrinking-challenge problems.
Run with `make bench` and `make shrinking-challenge`; not part of the test
suite.")
  (:use #:common-lisp)
  (:local-nicknames (#:tc #:test.check)
                    (#:gen #:test.check.generators))
  (:export #:run
           #:measurements
           #:run-shrinking-challenge
           #:write-shrinking-challenge-report))
