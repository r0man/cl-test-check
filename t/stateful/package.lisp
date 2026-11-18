;;;; package.lisp --- the package of the stateful layer's suite

(defpackage #:test.check.stateful.tests
  (:use #:common-lisp #:parachute)
  (:local-nicknames (#:st #:test.check.stateful)
                    (#:tc #:test.check)
                    (#:gen #:test.check.generators)
                    (#:buffer #:test.check.fixtures.circular-buffer)
                    (#:dispenser #:test.check.fixtures.dispenser)
                    (#:kv #:test.check.fixtures.kv-store)
                    (#:bt #:bordeaux-threads)))
