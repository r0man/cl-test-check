;;;; package.lisp --- the package of the core suite

(defpackage #:test.check.tests
  (:documentation "The tests of the core system, written with Parachute.")
  (:use #:common-lisp)
  (:local-nicknames (#:tc #:test.check)
                    (#:gen #:test.check.generators)
                    (#:p #:parachute))
  (:import-from #:parachute #:define-test #:true #:false #:fail))
