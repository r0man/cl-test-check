;;;; failure.lisp --- tests of failure objects, restarts and reports
;;;; (plan 4.6)

(in-package #:test.check.tests)

(define-test failures)

(defun failing-result (&rest arguments)
  "The result of a run that fails for integers of at least 10."
  (apply #'quiet-check
         (tc:for-all ((x (gen:integer)))
           (tc:is (< x 10)))
         arguments))

(define-test a-failure-holds-what-the-plan-lists
  :parent failures
  (let* ((result (failing-result :seed 9))
         (failure (tc:result-failure result)))
    (true (typep failure 'tc:falsified))
    (p:is eq (tc:result-property result) (tc:failure-property failure))
    (p:is = 9 (tc:failure-seed failure))
    (true (plusp (tc:failure-case-number failure)))
    (p:is = (tc:case-seed-at 9 (1- (tc:failure-case-number failure)))
          (tc:failure-case-seed failure))
    (true (integerp (tc:failure-size failure)))
    (p:is equalp (tc:choices 20)
          (tc:test-case-choices (tc:failure-minimal-case failure)))
    (true (>= (aref (tc:test-case-choices (tc:failure-original-case failure))
                    0)
              20))
    (p:is equal (tc:failure-signature failure)
          (tc:observation-signature (tc:failure-minimal-observation failure)))
    (true (plusp (tc:failure-shrink-attempts failure)))
    (true (<= (tc:failure-shrink-accepted failure)
              (tc:failure-shrink-attempts failure)))
    (true (realp (tc:failure-shrink-seconds failure)))
    (false (tc:failure-shrink-stopped-by failure))
    (p:is equal '() (tc:failure-secondary-failures failure))
    (p:is eq failure tc:*last-failure*)
    (p:is equal (list failure) (tc:result-failures result))))

(define-test the-failure-is-signalled-with-restarts
  :parent failures
  (let ((seen '()))
    (handler-bind ((tc:property-failed
                     (lambda (condition)
                       (push (list (tc:property-failed-failure condition)
                                   (tc:result-passed-p
                                    (tc:property-failed-result condition))
                                   (mapcar (lambda (name)
                                             (and (find-restart name condition)
                                                  t))
                                           '(tc:debug-minimal tc:show-original
                                             tc:shrink-more continue)))
                             seen))))
      (let ((result (failing-result)))
        ;; An unhandled signal returns; CHECK returns its result.
        (false (tc:result-passed-p result))
        (p:is equal (list (list (tc:result-failure result) nil '(t t t t)))
              seen)))))

(define-test show-original-reports-the-first-failing-case
  :parent failures
  (let* ((stream (make-string-output-stream))
         (reporter (make-instance 'tc:terminal-reporter :stream stream))
         (result (handler-bind ((tc:property-failed #'tc:show-original))
                   (tc:check (tc:for-all ((x (gen:integer)))
                               (tc:is (< x 10)))
                             :seed 4 :reporter reporter :database :off
                             :max-size 1000)))
         (text (get-output-stream-string stream))
         (original (svref (tc:observation-values
                           (tc:failure-original-observation
                            (tc:result-failure result)))
                          0)))
    (true (> original 10))
    (true (contains-p "The first failing case" text))
    (true (contains-p (format nil "x = ~D" original) text))))

(define-test debug-minimal-runs-the-minimal-case-unhandled
  :parent failures
  ;; With the debugger enabled the condition of the body is not handled
  ;; by the runner, so it reaches the frame that signalled it.
  (let ((seen nil))
    (handler-bind ((tc:property-failed #'tc:debug-minimal))
      (handler-case
          (quiet-check (tc:for-all ((x (gen:integer)))
                         (when (> x 20)
                           (error "live frame for ~D" x))
                         t))
        (simple-error (condition)
          (setf seen (princ-to-string condition)))))
    (p:is equal "live frame for 21" seen))
  ;; A false assertion enters the debugger at the assertion.
  (let ((entered nil))
    (with-debugger-hook ((lambda (condition)
                           (setf entered (princ-to-string condition))
                           (continue condition)))
      (handler-bind ((tc:property-failed #'tc:debug-minimal))
        (failing-result)))
    (true (contains-p "was false with 10, 10" entered))))

(define-test shrink-more-continues-with-a-fresh-budget
  :parent failures
  (let* ((before nil)
         (result
           (handler-bind ((tc:property-failed
                            (lambda (condition)
                              (let ((failure (tc:property-failed-failure
                                              condition)))
                                (setf before
                                      (list (tc:failure-shrink-stopped-by
                                             failure)
                                            (tc:failure-shrink-attempts
                                             failure)))
                                (tc:shrink-more condition)))))
             (quiet-check (tc:for-all ((xs (gen:list (gen:integer 0 1000))))
                            (< (reduce #'+ xs) 1000))
                          :seed 1 :shrink-attempts 3)))
         (failure (tc:result-failure result)))
    (p:is equal '(:attempts 3) before)
    (false (tc:failure-shrink-stopped-by failure))
    (true (> (tc:failure-shrink-attempts failure) 3))
    (p:is equal '((1000)) (minimal-values result))))

(define-test break-on-failure-enters-the-debugger
  :parent failures
  (let ((entered nil))
    (with-debugger-hook ((lambda (condition)
                           (setf entered (typep condition 'tc:property-failed))
                           (continue condition)))
      (false (tc:result-passed-p (failing-result :break-on-failure t))))
    (true entered)))

(define-test the-report-of-a-failure
  :parent failures
  (let ((text (report-text (failing-result :seed 9))))
    (true (contains-p "falsified after" text))
    (true (contains-p "shrunk in" text))
    (true (contains-p "x = 10" text))
    ;; The form is printed in the package of the property, so it reads as
    ;; it was written.
    (true (contains-p (as-printed "(tc:is (< x 10)) was false") text))
    (true (contains-p "seed 9, case seed" text))))

(define-test the-report-protocol-is-extensible
  :parent failures
  ;; A layer renders its own values and notes.
  (let ((reporter (make-instance 'quiet-reporter
                                 :stream (make-string-output-stream))))
    (tc:check (tc:for-all ((x (gen:integer)))
                (tc:observe :trace (list :saw x))
                (tc:is (< x 10)))
              :reporter reporter :database :off)
    (let ((text (get-output-stream-string (tc:reporter-stream reporter))))
      (true (contains-p "<x is ten>" text))
      (true (contains-p "<trace of 10>" text))
      (false (contains-p "x = 10" text)))))

(defclass quiet-reporter (tc:terminal-reporter) ())

(defmethod tc:report-binding (name (value integer) observation
                              (reporter quiet-reporter))
  (declare (ignore observation))
  (format (tc:reporter-stream reporter) "~&<~(~A~) is ~R>~%" name value))

(defmethod tc:report-note ((key (eql :trace)) value observation
                           (reporter quiet-reporter))
  (declare (ignore observation))
  (format (tc:reporter-stream reporter) "~&<trace of ~D>~%" (second value)))
