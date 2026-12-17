;;;; fixtures.lisp --- Parachute tests for the suite to run and inspect

(in-package #:test.check.parachute.fixtures)

(defvar *runs* 0
  "How many cases the properties below have run.")

(tcp:define-property-test passing-property ((xs (gen:list (gen:integer))))
  "Reversing twice gives the original list."
  (:cases 25)
  (incf *runs*)
  (equal xs (reverse (reverse xs))))

(tcp:define-property-test failing-property ((x (gen:integer)))
  (:seed 7)
  (tc:is (< x 10)))

(parachute:define-test group)

(tcp:define-property-test child-property ((x (gen:integer)))
  :parent group
  (:cases 5)
  (integerp x))

(tcp:define-property-test documented-child-property ((x (gen:integer)))
  "A documentation string before the options of the test."
  :parent group
  (:cases 6)
  (incf *runs*)
  (integerp x))

(tc:defproperty plain-property ((x (gen:integer)))
  (tc:is (< x 10)))

(parachute:define-test inside-an-existing-test
  (tcp:check-property 'passing-property :cases 3)
  (tcp:check-property 'plain-property :seed 3)
  (tcp:check-property (tc:for-all ((x (gen:integer))) (integerp x)) :cases 4))

(parachute:define-test plain-check-in-a-result-form
  ;; Without the integration: `tc:check` signals no error, so an ordinary
  ;; tester sees its result.
  (parachute:false (tc:result-passed-p (tc:check 'plain-property
                                                 :reporter nil)))
  (parachute:true (tc:result-passed-p (tc:check 'passing-property
                                                :reporter nil :cases 2))))
