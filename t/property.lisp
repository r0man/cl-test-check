;;;; property.lisp --- tests of properties, assertions and the runner
;;;; (plan 4.4)

(in-package #:test.check.tests)

(define-test properties)

;;; Styles (D19)

(tc:defproperty reverse-involutive ((xs (gen:list (gen:integer))))
  "Reversing twice gives the original list."
  (equal xs (reverse (reverse xs))))

(define-test a-true-property-passes
  :parent properties
  (let ((result (quiet-check 'reverse-involutive :cases 150 :seed 42)))
    (true (tc:result-passed-p result))
    (false (tc:result-failure result))
    (p:is = 150 (tc:result-cases result))
    (p:is = 42 (tc:result-seed result))
    (p:is eq 'reverse-involutive
          (tc:property-name (tc:result-property result)))
    (true (contains-p "REVERSE-INVOLUTIVE passed 150 cases"
                      (report-text result))))
  (p:fail (tc:check 'no-such-property)))

(define-test assertion-style-ignores-the-return-value
  :parent properties
  ;; DOLIST returns NIL, and on the empty list no assertion runs at all.
  (true (tc:result-passed-p
         (quiet-check (tc:for-all ((xs (gen:list (gen:integer))))
                        (dolist (x xs)
                          (tc:is (integerp x)))))))
  (true (tc:result-passed-p
         (quiet-check (tc:for-all ((xs (gen:return '())))
                        (dolist (x xs)
                          (tc:is (integerp x))))
                      :cases 1))))

(define-test boolean-style-false-fails-with-a-hint
  :parent properties
  (let* ((result (quiet-check (tc:for-all ((x (gen:integer)))
                                (< x 10))))
         (failure (tc:result-failure result))
         (text (report-text result)))
    (p:is eq :falsified (tc:failure-class failure))
    (p:is equal '(:falsified :result) (tc:failure-signature failure))
    (p:is equal '(10) (minimal-values result))
    (true (contains-p "no assertion ran" text))
    (true (contains-p "end the body with T" text))
    (true (contains-p "(:result nil)" text))))

(defun helper-asserting-integer (x)
  "An assertion made outside the source of any property body."
  (tc:is (integerp x)))

(defun call-helper (function x)
  "Call FUNCTION with X and return NIL, like a body that ends in WHEN."
  (funcall function x)
  nil)

(define-test assertions-in-a-helper-make-the-return-value-not-count
  :parent properties
  ;; The body names no assertion operator, so it is in boolean style; but
  ;; the case evaluated an assertion, so its NIL does not count.
  (true (tc:result-passed-p
         (quiet-check (tc:for-all ((x (gen:integer)))
                        (call-helper #'helper-asserting-integer x)))))
  ;; A false assertion in the helper still fails the case.
  (p:is eq :falsified
        (failure-class-of
         (quiet-check (tc:for-all ((x (gen:integer)))
                        (call-helper (lambda (x) (tc:is (< x 5))) x)
                        t)))))

(define-test the-result-option-overrides-the-style
  :parent properties
  (true (tc:result-passed-p
         (quiet-check (tc:for-all ((x (gen:integer)))
                        (:result nil)
                        (evenp (* 2 x))
                        nil))))
  (p:is equal '(:falsified :result)
        (tc:failure-signature
         (tc:result-failure
          (quiet-check (tc:for-all ((x (gen:integer)))
                         (:result t)
                         (tc:is (integerp x))
                         nil))))))

(define-test an-assertion-is-not-a-predicate
  :parent properties
  ;; The first assertion is false and recorded, whatever OR returns.
  (p:is eq :falsified
        (failure-class-of
         (quiet-check (tc:for-all ((a (gen:return 2)))
                        (or (tc:is= a 1) (tc:is= a 2)))
                      :cases 1)))
  (true (tc:result-passed-p
         (quiet-check (tc:for-all ((a (gen:return 2)))
                        (tc:is (or (= a 1) (= a 2))))
                      :cases 1))))

(define-test assertions-return-booleans-and-work-outside-a-run
  :parent properties
  (p:is eq t (tc:is (= 1 1)))
  (p:is eq nil (tc:is (= 1 2)))
  (p:is eq t (tc:is= '(1 "a") (list 1 "a")))
  (p:is eq nil (tc:is= 1 2))
  (p:is eq t (tc:is= 1 1.0 :test #'=))
  (p:is eq t (tc:is< 1 2 3))
  (p:is eq nil (tc:is< 1 3 2))
  (p:is eq t (tc:record-assertion 5))
  (p:is eq nil (tc:record-assertion nil :form '(mine))))

(define-test assertion-values-are-recorded
  :parent properties
  (let* ((result (quiet-check (tc:for-all ((x (gen:integer 5 9)))
                                (tc:is= 4 x)
                                (tc:is< x 3)
                                (tc:is (evenp (* 2 x))))
                              :cases 1))
         (observation (tc:failure-minimal-observation
                       (tc:result-failure result)))
         (records (tc:observation-failures observation))
         (text (report-text result)))
    (p:is = 2 (length records))
    (p:is = 3 (tc:observation-assertion-count observation))
    (p:is equal '(4 5) (tc:assertion-record-arguments (first records)))
    (p:is eq 'tc:is= (tc:assertion-record-operator (first records)))
    (p:is equal '(tc:is= 4 x) (tc:assertion-record-form (first records)))
    (p:is equal '(5 3) (tc:assertion-record-arguments (second records)))
    (true (contains-p "expected: 4" text))
    (true (contains-p "actual:   5" text))))

;;; The first failing event (D21)

(define-test a-false-assertion-then-an-error-is-falsified
  :parent properties
  (let* ((result (quiet-check (tc:for-all ((x (gen:integer)))
                                (tc:is (< x 10))
                                (when (>= x 10)
                                  (error "after the assertion: ~D" x)))))
         (failure (tc:result-failure result))
         (observation (tc:failure-minimal-observation failure))
         (text (report-text result)))
    (p:is eq :falsified (tc:failure-class failure))
    (p:is eq :falsified (first (tc:failure-signature failure)))
    (true (typep (tc:observation-condition observation) 'simple-error))
    (p:is equal '(10) (minimal-values result))
    ;; The report shows the condition after the assertion.
    (let ((assertion (search "was false" text))
          (condition (search "after the assertion: 10" text)))
      (true (and assertion condition (< assertion condition)))
      (true (contains-p "Then the body signalled" text)))))

(define-condition test-condition (error) ())

(define-test a-signalled-condition-fails-with-its-class
  :parent properties
  (let* ((result (quiet-check (tc:for-all ((x (gen:integer)))
                                (when (> x 20)
                                  (error 'test-condition))
                                t)))
         (failure (tc:result-failure result))
         (observation (tc:failure-minimal-observation failure)))
    (p:is eq :signalled (tc:failure-class failure))
    (p:is equal '(:signalled test-condition) (tc:failure-signature failure))
    (p:is equal '(21) (minimal-values result))
    (true (typep failure 'tc:signalled))
    ;; The one replay of the minimal case captured the backtrace, where
    ;; the Lisp gives one.
    (if (test.check.impl:backtrace-string)
        (true (stringp (tc:observation-backtrace observation)))
        (false (tc:observation-backtrace observation)))
    (false (tc:observation-backtrace
            (tc:failure-original-observation failure)))))

(define-test other-conditions-propagate
  :parent properties
  ;; A warning is not an error; a non-error serious condition propagates.
  (true (tc:result-passed-p
         (quiet-check (tc:for-all ((x (gen:integer)))
                        (handler-bind ((warning #'muffle-warning))
                          (warn "only a warning ~D" x))
                        t)
                      :cases 5)))
  (p:is eq :thrown
        (catch 'out
          (handler-bind ((serious-condition
                           (lambda (condition)
                             (declare (ignore condition))
                             (throw 'out :thrown))))
            (quiet-check (tc:for-all ((x (gen:integer)))
                           (signal 'storage-condition)
                           x)
                         :cases 1))))
  (let ((tc:*signalled-condition-type* 'serious-condition))
    (p:is eq :signalled
          (failure-class-of
           (quiet-check (tc:for-all ((x (gen:integer)))
                          (signal 'storage-condition)
                          x)
                        :cases 1)))))

#+(or sbcl ecl)
(defun recurse-forever (n)
  "Exhaust the control stack."
  (declare (optimize (debug 3) (speed 0)))
  (1+ (recurse-forever (1+ n))))

#+(or sbcl ecl)
(define-test control-stack-exhaustion-is-signalled
  :parent properties
  (let ((failure (tc:result-failure
                  (quiet-check (tc:for-all ((x (gen:integer)))
                                 (when (> x 5)
                                   (recurse-forever x))
                                 t)))))
    (p:is eq :signalled (tc:failure-class failure))
    (p:is equal '(6) (minimal-values
                      (quiet-check (tc:for-all ((x (gen:integer)))
                                     (when (> x 5)
                                       (recurse-forever x))
                                     t))))))

;;; Scopes (D15)

(define-test a-nested-scope-fails-nothing
  :parent properties
  (let (seen)
    (true (tc:result-passed-p
           (quiet-check
            (tc:for-all ((x (gen:integer 1 9)))
              (setf seen
                    (multiple-value-list
                     (tc:with-assertion-scope
                       (tc:is= x 0)
                       (tc:is (plusp x))
                       (tc:is (minusp x))
                       :value)))
              t)
            :cases 1)))
    (destructuring-bind (value records count) seen
      (p:is eq :value value)
      (p:is = 3 count)
      (p:is = 2 (length records))
      (p:is equal '(tc:is= x 0) (tc:assertion-record-form (first records)))
      (p:is equal '(tc:is (minusp x))
            (tc:assertion-record-form (second records)))))
  (p:is equal '(t nil 1)
        (multiple-value-list (tc:with-assertion-scope (tc:is t)))))

(defun verdict-of (records)
  "Record one verdict for a speculative check that left RECORDS."
  (tc:record-assertion (null records)
                       :form '(verdict)
                       :detail '(:postcondition put)
                       :arguments (mapcar #'tc:assertion-record-form records)
                       :message "the model disagrees"))

(tc:define-assertion-operator verdict-of)

(define-test a-layer-records-its-own-verdict
  :parent properties
  ;; The layer evaluates a check in a scope of its own, decides, and
  ;; records one assertion whose detail becomes the signature (D18).
  (let* ((result (quiet-check
                  (tc:for-all ((x (gen:integer)))
                    (verdict-of
                     (nth-value 1 (tc:with-assertion-scope
                                    (tc:is (< x 3)))))
                    nil)))
         (failure (tc:result-failure result)))
    (true (tc:assertion-operator-p 'verdict-of))
    (false (tc:assertion-operator-p 'car))
    (p:is equal '(:falsified (:postcondition put))
          (tc:failure-signature failure))
    (p:is equal '(3) (minimal-values result))
    (true (contains-p "the model disagrees" (report-text result)))))

(define-test a-registered-operator-makes-assertion-style
  :parent properties
  ;; The body ends in NIL, but it names VERDICT-OF, so NIL does not count
  ;; even in a case where the operator was never reached.
  (true (tc:result-passed-p
         (quiet-check (tc:for-all ((x (gen:integer)))
                        (when (> x 1000000)
                          (verdict-of '()))
                        nil)))))

(define-test a-record-may-set-the-class-and-stop-the-run
  :parent properties
  (let* ((runs 0)
         (result (quiet-check
                  (tc:for-all ((x (gen:integer)))
                    (incf runs)
                    (tc:record-assertion (< x 5)
                                         :form '(branch-finished)
                                         :failure-class :timeout
                                         :no-shrink t))))
         (failure (tc:result-failure result)))
    (p:is eq :timeout (tc:failure-class failure))
    ;; Not shrunk and not replayed: the failing run was the last one.
    (p:is = 0 (tc:failure-shrink-attempts failure))
    (p:is = runs (tc:failure-case-number failure))
    (true (>= (first (minimal-values result)) 5))))

;;; Observations (D13)

(define-test the-body-records-into-the-observation
  :parent properties
  (let* ((result (quiet-check (tc:for-all ((x (gen:integer)))
                                (tc:observe :double (* 2 x))
                                (tc:observe :trace (list :step x))
                                (tc:is (< x 4)))))
         (failure (tc:result-failure result))
         (observation (tc:failure-minimal-observation failure)))
    (p:is = 8 (tc:observation-note observation :double))
    (p:is equal '(:step 4) (tc:observation-note observation :trace))
    (p:is eq :none (tc:observation-note observation :missing :none))
    (p:is equal '(:falsified "(TEST.CHECK:IS (COMMON-LISP:< TEST.CHECK.TESTS::X 4))")
          (tc:observation-signature observation))
    (true (>= (tc:observation-note (tc:failure-original-observation failure)
                                   :double)
              8))
    (true (contains-p "double: 8" (report-text result)))))

(define-test a-report-writes-names-and-keys-as-they-are
  :parent properties
  ;; Symbols in lower case through the printer; nothing else is case
  ;; converted.
  (p:is equal "xs" (tc:report-label 'xs))
  (p:is equal "trace" (tc:report-label :trace))
  (p:is equal "|Foo|" (tc:report-label '|Foo|))
  (p:is equal "|two words|" (tc:report-label '#:|two words|))
  (p:is equal "Request ID" (tc:report-label "Request ID"))
  (p:is equal "(:step \"A\" 2)" (tc:report-label '(:step "A" 2)))
  (p:is equal "7" (tc:report-label 7))
  (let ((text (report-text
               (quiet-check (tc:for-all ((|Mixed| (gen:integer)))
                              (tc:observe "Request ID" (* 2 |Mixed|))
                              (tc:observe '(:step "A") :here)
                              (tc:observe :plain t)
                              (tc:is (< |Mixed| 4)))))))
    (true (contains-p "  |Mixed| = 4" text))
    (true (contains-p "  Request ID: 8" text))
    (true (contains-p "  (:step \"A\"): :HERE" text))
    (true (contains-p "  plain: T" text))))

(defmethod tc:report-run-datum ((key (eql :commands)) value result
                                (reporter tc:terminal-reporter))
  (format (tc:reporter-stream reporter) "~&<~D commands in ~D cases>~%"
          value (tc:result-cases result)))

(define-test a-body-keeps-data-for-the-whole-run
  :parent properties
  (flet ((body (x)
           (unless (tc:shrinking-p)
             (incf (tc:run-datum :commands 0) 2))
           (tc:is (< x 1000))))
    (let ((result (quiet-check (tc:for-all ((x (gen:integer))) (body x))
                               :cases 30)))
      (p:is = 60 (tc:result-datum result :commands))
      (p:is eq :none (tc:result-datum result :missing :none))
      (true (contains-p "<60 commands in 30 cases>" (report-text result))))
    ;; A failing run reports its data too.
    (let ((result (quiet-check (tc:for-all ((x (gen:integer)))
                                 (body (+ x 995))))))
      (false (tc:result-passed-p result))
      (true (contains-p "commands in" (report-text result)))))
  ;; Outside a run there is nothing to read or write.
  (p:is eq :default (tc:run-datum :commands :default))
  (p:is = 5 (setf (tc:run-datum :commands) 5))
  (p:is eq :default (tc:run-datum :commands :default)))

;;; Rejection

(define-test assume-rejects-a-case
  :parent properties
  (let ((result (quiet-check (tc:for-all ((x (gen:integer)))
                               (tc:assume (evenp x))
                               (tc:is (evenp x)))
                             :cases 50)))
    (true (tc:result-passed-p result))
    (p:is = 50 (tc:result-cases result))
    (true (plusp (tc:result-rejected result)))))

(define-test a-run-gives-up-when-rejections-dominate
  :parent properties
  (let* ((result (quiet-check (tc:for-all ((x (gen:integer)))
                                (tc:assume (> x 1000000))
                                t)
                              :cases 20))
         (failure (tc:result-failure result)))
    (p:is eq :gave-up (tc:failure-class failure))
    (p:is equal '(:gave-up) (tc:failure-signature failure))
    (false (tc:failure-minimal-case failure))
    (true (contains-p "gave up" (report-text result)))
    (true (contains-p "rejected" (report-text result)))))

;;; Options

(tc:defproperty option-defaults ((x (gen:integer)))
  (:cases 7)
  (:max-size 3)
  (<= -3 x 3))

(define-test options-in-the-definition-are-defaults
  :parent properties
  (p:is = 7 (tc:result-cases (quiet-check 'option-defaults)))
  (p:is = 9 (tc:result-cases (quiet-check 'option-defaults :cases 9)))
  (false (tc:result-passed-p (quiet-check 'option-defaults :max-size 50))))

(define-test sizes-ramp-to-the-maximum
  :parent properties
  (let ((sizes '()))
    (quiet-check (tc:for-all ((x (gen:integer)))
                   (push (tc:current-size) sizes)
                   (integerp x))
                 :cases 11 :max-size 50)
    (p:is equal '(0 5 10 15 20 25 30 35 40 45 50) (reverse sizes))))

(define-test a-failing-case-is-reproduced-from-its-seed-and-size
  :parent properties
  ;; D12: the case seed and the size are enough; no predecessor is
  ;; generated again.
  (let* ((property (tc:for-all ((xs (gen:list (gen:integer)))
                                (y (gen:integer)))
                     (< (+ y (length xs)) 25)))
         (first-run (quiet-check property :seed 2024 :shrink nil))
         (failure (tc:result-failure first-run))
         (runs 0)
         (again (quiet-check (tc:for-all ((xs (gen:list (gen:integer)))
                                          (y (gen:integer)))
                               (incf runs)
                               (< (+ y (length xs)) 25))
                             :case-seed (tc:failure-case-seed failure)
                             :size (tc:failure-size failure)
                             :shrink nil)))
    (true (> (tc:failure-case-number failure) 1))
    (p:is = 2 runs)                     ; the case, and its replay
    (p:is equalp
          (tc:observation-values (tc:failure-original-observation failure))
          (tc:observation-values (tc:failure-original-observation
                                  (tc:result-failure again))))
    (p:is = (tc:failure-case-seed failure)
          (tc:failure-case-seed (tc:result-failure again)))
    ;; The report of a named property says how.
    (let* ((result (quiet-check 'option-defaults :max-size 50))
           (failure (tc:result-failure result)))
      (true (contains-p (format nil "(tc:check '~A ~
                                     :case-seed ~D :size ~D)"
                                "test.check.tests::option-defaults"
                                (tc:failure-case-seed failure)
                                (tc:failure-size failure))
                        (report-text result))))))

(define-test the-same-seed-gives-the-same-run
  :parent properties
  (flet ((run ()
           (let ((seen '()))
             (quiet-check (tc:for-all ((x (gen:integer))
                                       (s (gen:string)))
                            (push (cons x s) seen)
                            t)
                          :seed 77 :cases 30)
             seen)))
    (p:is equal (run) (run))))

(define-test the-time-budget-ends-a-run-between-cases
  :parent properties
  (let ((result (quiet-check (tc:for-all ((x (gen:integer)))
                               (sleep 0.02)
                               (integerp x))
                             :cases 1000 :time-budget 0.1)))
    (true (tc:result-passed-p result))
    (true (< 0 (tc:result-cases result) 50))
    (true (contains-p "time budget" (first (tc:result-warnings result))))))

;;; Timeouts (D11)

(define-test a-slow-case-fails-as-timeout
  :parent properties
  (let* ((result (quiet-check (tc:for-all ((x (gen:integer)))
                                (sleep 0.03)
                                (integerp x))
                              :timeout 0.01 :cases 5))
         (failure (tc:result-failure result)))
    (p:is eq :timeout (tc:failure-class failure))
    (p:is equal '(:timeout) (tc:failure-signature failure))
    (true (>= (tc:observation-seconds (tc:failure-minimal-observation failure))
              0.01))
    (true (contains-p "timed out" (report-text result)))))

(define-test a-timeout-is-never-flaky
  :parent properties
  ;; Only the first run is slow.  A deterministic property that failed
  ;; and then passed would be flaky; a timeout depends on the clock, so it
  ;; is not replayed for the report and stays a timeout.
  (let* ((slow t)
         (result (quiet-check (tc:for-all ((x (gen:integer)))
                                (when slow
                                  (setf slow nil)
                                  (sleep 0.05))
                                (integerp x))
                              :timeout 0.01))
         (failure (tc:result-failure result)))
    (p:is eq :timeout (tc:failure-class failure))
    (false (typep failure 'tc:flaky))))

(define-test a-case-that-fails-otherwise-and-is-late-is-not-a-timeout
  :parent properties
  (p:is eq :falsified
        (failure-class-of
         (quiet-check (tc:for-all ((x (gen:integer)))
                        (sleep 0.02)
                        (tc:is (null x)))
                      :timeout 0.01 :shrink-attempts 3))))

#+(or (and sbcl sb-thread) (and ecl threads))
(define-test interrupt-stops-a-running-case
  :parent properties
  (let* ((start (get-internal-real-time))
         (result (quiet-check (tc:for-all ((x (gen:integer)))
                                (sleep 30)
                                (integerp x))
                              :timeout 0.05 :interrupt t :shrink nil)))
    (p:is eq :timeout (failure-class-of result))
    (true (< (/ (- (get-internal-real-time) start)
                internal-time-units-per-second)
             5))))

;;; Determinism (D13)

(define-test a-deterministic-property-that-passes-on-replay-is-flaky
  :parent properties
  (let* ((calls 0)
         (result (quiet-check (tc:for-all ((x (gen:integer)))
                                (tc:is (/= 3 (incf calls))))))
         (failure (tc:result-failure result)))
    (p:is eq :flaky (tc:failure-class failure))
    (true (tc:failure-deterministic-p failure))
    (true (contains-p "is flaky" (report-text result)))))

(define-test a-nondeterministic-property-is-never-flaky
  :parent properties
  (flet ((failure-of (property)
           (tc:result-failure (quiet-check property))))
    ;; Marked in the definition.
    (let* ((calls 0)
           (failure (failure-of (tc:for-all ((x (gen:integer)))
                                  (:deterministic nil)
                                  (tc:is (/= 3 (incf calls)))))))
      (p:is eq :falsified (tc:failure-class failure))
      (false (tc:failure-deterministic-p failure))
      ;; Reported from the observation of the attempt that failed.
      (p:is = 1 (length (tc:observation-failures
                         (tc:failure-minimal-observation failure)))))
    ;; Marked by the body, as st:run-parallel-commands does.
    (let* ((calls 0)
           (failure (failure-of (tc:for-all ((x (gen:integer)))
                                  (tc:mark-nondeterministic)
                                  (when (= 3 (incf calls))
                                    (error 'test-condition))
                                  t))))
      (p:is eq :signalled (tc:failure-class failure))
      (false (tc:failure-deterministic-p failure))
      ;; The backtrace was captured on the failing attempt itself.
      #+sbcl (true (stringp (tc:observation-backtrace
                             (tc:failure-original-observation failure)))))))

(define-test the-running-case-can-be-inspected
  :parent properties
  (let (seed shrinking)
    (quiet-check (tc:for-all ((x (gen:integer)))
                   (setf seed (tc:current-case-seed))
                   (push (tc:shrinking-p) shrinking)
                   (tc:is (< x 5))))
    (true (typep seed '(unsigned-byte 64)))
    (true (member t shrinking))
    (true (member nil shrinking))
    (false (tc:shrinking-p))))

;;; Regressions from the review of the core

(define-test boolean-options-are-literal
  :parent properties
  ;; L1: these options are read when the definition is expanded.
  (p:fail (macroexpand '(tc:for-all ((x (gen:integer))) (:result (not t)) x)))
  (p:fail (macroexpand '(tc:for-all ((x (gen:integer)))
                         (:deterministic *some-flag*)
                         x)))
  (true (macroexpand '(tc:for-all ((x (gen:integer))) (:result nil) x))))

(define-test the-case-seed-needs-a-running-case
  :parent properties
  (p:fail (tc:current-case-seed) 'simple-error))

(define-test the-size-needs-a-running-case
  :parent properties
  ;; Outside a run there is no size, and the error says so.
  (p:fail (tc:current-size) 'simple-error)
  (true (contains-p "No case is running"
                    (handler-case (tc:current-size)
                      (error (condition) (princ-to-string condition))))))

(define-test a-nil-seed-is-a-fresh-seed
  :parent properties
  (let ((result (quiet-check 'reverse-involutive :cases 5 :seed nil)))
    (true (tc:result-passed-p result))
    (true (typep (tc:result-seed result) '(unsigned-byte 64)))))

(define-test a-case-left-early-is-no-longer-running
  :parent properties
  ;; A body that leaves through `check` ends its case all the same: a
  ;; false assertion made afterwards, outside every case, is in no thread
  ;; that lost its scope, and warns of nothing.
  (p:is eql 3
        (catch 'out
          (quiet-check (tc:for-all ((x (gen:return 3)))
                         (throw 'out x)))))
  (false tc::*case-running*)
  (p:is eq :quiet
        (handler-case (progn (tc:is (= 1 2)) :quiet)
          (warning () :warned))))

;;; The values of a failure are those the generators made

(tc:defproperty sorting-in-place ((xs (gen:list (gen:integer))))
  "Fails for a list of two different numbers, after it has sorted the
list it was given in place."
  (let ((sorted (sort xs #'>)))
    (tc:is (or (null (rest sorted))
               (= (first sorted) (second sorted))))))

(define-test a-failure-shows-the-values-as-they-were-generated
  :parent properties
  (let* ((result (quiet-check 'sorting-in-place :seed 1))
         (failure (tc:result-failure result))
         (original (svref (tc:observation-values
                           (tc:failure-original-observation failure))
                          0)))
    ;; The body sorted (0 1) into (1 0); the report shows what it got.
    (p:is equal '((0 1)) (minimal-values result))
    (true (contains-p "xs = (0 1)" (report-text result)))
    ;; The first failing case is shown as it was generated as well.
    (p:is equal original
          (first (tc:replay-generator
                  (gen:tuple (gen:list (gen:integer)))
                  (tc:test-case-choices (tc:failure-original-case failure))
                  (tc:failure-size failure)))))
  ;; A vector that the body fills, and a second binding it leaves alone.
  (let ((result (quiet-check
                 (tc:for-all ((xs (gen:vector (gen:integer) :min-length 1))
                              (y (gen:integer)))
                   (fill xs 7)
                   (tc:is (< y 3)))
                 :seed 1)))
    (p:is equalp '(#(0) 3) (minimal-values result)))
  ;; SHRINK-MORE keeps to it.
  (let ((result (quiet-check 'sorting-in-place :seed 1 :shrink nil)))
    (tc::shrink-failure-more (tc:result-failure result))
    (p:is equal '((0 1)) (minimal-values result))))

(define-test an-entry-saves-the-values-as-they-were-generated
  :parent properties
  (with-temporary-database ()
    (false (tc:result-passed-p
            (tc:check 'sorting-in-place :seed 1 :reporter nil)))
    (let ((entry (cdr (assoc "test.check.tests__sorting-in-place.sexp"
                             (database-files) :test #'equal))))
      (true (contains-p ":values (\"(0 1)\")" entry)))
    ;; The entry matches the case it saved when it is replayed.
    (let ((result (tc:check 'sorting-in-place :seed 2 :reporter nil)))
      (p:is equal '(:fails) (tc:result-entry-statuses result))
      (p:is equal '((0 1)) (minimal-values result)))))

(define-test report-forms-keep-their-literals
  :parent properties
  ;; Symbols are shown in lower case; strings and characters are not
  ;; changed.
  (let ((text (report-text
               (quiet-check (tc:for-all ((x (gen:return "ABC")))
                              (tc:is (string= x "ABd")))
                            :cases 1))))
    (true (contains-p (as-printed "(tc:is (string= x \"ABd\")) was false")
                      text))))

#+(or (and sbcl sb-thread) (and ecl threads))
(defun value-in-new-thread (function)
  "The value FUNCTION, of no arguments, returns in a thread of its own.
The core does not depend on a threads library, so neither does its suite."
  #+sbcl (sb-thread:join-thread (sb-thread:make-thread function))
  #+ecl (values (mp:process-join
                 (mp:process-run-function "test-check test" function))))

#+(or (and sbcl sb-thread) (and ecl threads))
(define-test assertions-belong-to-the-thread-of-their-scope
  :parent properties
  ;; M6.  A false assertion in a thread the body started fails nothing,
  ;; and says so with a warning ...
  (let* ((warnings '())
         (result
           (quiet-check
            (tc:for-all ((x (gen:integer)))
              (:result nil)
              (value-in-new-thread
               (lambda ()
                 (handler-bind ((warning
                                  (lambda (warning)
                                    (push (princ-to-string warning) warnings)
                                    (muffle-warning warning))))
                   (tc:is (and x nil))))))
            :cases 3)))
    (true (tc:result-passed-p result))
    (p:is = 3 (length warnings))
    (true (contains-p "no assertion scope" (first warnings))))
  ;; ... and the way to assert there is a scope in that thread, whose
  ;; records the thread of the property turns into a verdict.
  (let ((result
          (quiet-check
           (tc:for-all ((x (gen:integer)))
             (let ((records
                     (value-in-new-thread
                      (lambda ()
                        (nth-value 1 (tc:with-assertion-scope
                                       (tc:is (< x 7))))))))
               (tc:record-assertion (null records)
                                    :form '(worker-verdict)
                                    :arguments records))))))
    (p:is equal '(7) (minimal-values result)))
  ;; Outside any run a false assertion in a fresh thread is silent.
  (p:is eq nil (value-in-new-thread (lambda () (tc:is nil)))))
