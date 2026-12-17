;;;; tests.lisp --- tests of the Parachute integration (plan 6)

(in-package #:test.check.parachute.tests)

(defun run-suite (&rest arguments)
  "Run this suite with the failure database off, so that no test writes
into the directory it is run from.  ARGUMENTS go to `parachute:test`."
  (let ((tc:*database-mode* :off))
    (apply #'parachute:test '#:test.check.parachute.tests arguments)))

(defun run-fixture (name &rest arguments)
  "Run the fixture test NAME in a Parachute run of its own and return
Parachute's report.  ARGUMENTS go to `parachute:test`; the report is
quiet unless they say otherwise."
  (let ((tc:*database-mode* :off)
        ;; Keep the inner run and its results out of the run and the
        ;; test that are running it.
        (p:*parent* nil)
        (p:*context* nil))
    (apply #'p:test name (append arguments (list :report 'p:quiet)))))

(defun property-results (report)
  "The property results in Parachute's REPORT, in order."
  (remove-if-not (lambda (result) (typep result 'tcp:property-result))
                 (coerce (p:results report) 'list)))

(define-test a-passing-property-is-a-passing-test
  (setf fixtures::*runs* 0)
  (let* ((report (run-fixture 'fixtures::passing-property))
         (result (first (property-results report))))
    (p:is eq :passed (p:status report))
    (p:is eq :passed (p:status result))
    ;; The options of the property were used.
    (p:is = 25 fixtures::*runs*)
    (true (tc:result-passed-p (p:value result)))
    (true (tc:find-property 'fixtures::passing-property))))

(define-test a-failing-property-fails-with-the-full-report
  (let* ((report (run-fixture 'fixtures::failing-property))
         (result (first (property-results report)))
         (text (p:format-result result :extensive)))
    (p:is eq :failed (p:status report))
    (p:is eq :failed (p:status result))
    ;; The failure object is at hand.
    (p:is eq :falsified
          (tc:failure-class (tc:result-failure (p:value result))))
    ;; The description is the report test-check would have printed.
    (true (search "FAILING-PROPERTY falsified after" (p:description result)))
    (true (search "x = 10" text))
    ;; The form as the printer shows it in the package of the property:
    ;; with the local nickname of its package on SBCL, and with the name
    ;; of the package on ECL.
    (true (search (let ((*package* (find-package
                                    '#:test.check.parachute.fixtures))
                        (*print-case* :downcase))
                    (format nil "(~S (< x 10)) was false" 'tc:is))
                  text))
    (true (search ":case-seed" text))
    (true (search "The property" text))))

(define-test the-failure-shows-in-the-plain-report
  (let ((output (with-output-to-string (*standard-output*)
                  (run-fixture 'fixtures::failing-property
                               :report 'p:plain
                               :stream *standard-output*))))
    (true (search "x = 10" output))
    ;; The run itself printed no second report.
    (p:is = 1 (count-occurrences "falsified after" output))))

(defun count-occurrences (needle text)
  "How often the string NEEDLE occurs in TEXT."
  (loop for start = (search needle text)
          then (search needle text :start2 (1+ start))
        while start
        count t))

(define-test test-options-reach-parachute
  (let ((test (p:find-test 'fixtures::child-property)))
    (p:is eq (p:find-test 'fixtures::group) (p:parent test)))
  (p:is eq :passed (p:status (run-fixture 'fixtures::group))))

(define-test a-documentation-string-may-precede-the-test-options
  ;; The options after the string still go to Parachute, and the string
  ;; and the property options to the property.
  (let ((test (p:find-test 'fixtures::documented-child-property))
        (property (tc:find-property 'fixtures::documented-child-property)))
    (p:is eq (p:find-test 'fixtures::group) (p:parent test))
    (p:is equal "A documentation string before the options of the test."
          (tc::property-documentation property))
    (setf fixtures::*runs* 0)
    (p:is eq :passed
          (p:status (run-fixture 'fixtures::documented-child-property)))
    (p:is = 6 fixtures::*runs*)))

(define-test check-property-works-inside-an-existing-test
  (let* ((report (run-fixture 'fixtures::inside-an-existing-test))
         (results (property-results report)))
    (p:is eq :failed (p:status report))
    (p:is equal '(:passed :failed :passed) (mapcar #'p:status results))
    (p:is = 3 (tc:result-cases (p:value (first results))))
    (p:is = 4 (tc:result-cases (p:value (third results))))
    (true (search "PLAIN-PROPERTY falsified"
                  (p:description (second results))))))

(define-test a-plain-check-works-in-a-result-form
  (p:is eq :passed
        (p:status (run-fixture 'fixtures::plain-check-in-a-result-form))))

(define-test the-restarts-are-available-under-the-interactive-report
  ;; Under Parachute's interactive report test-check enters the debugger
  ;; with its own restarts.  After CONTINUE, Parachute signals its error
  ;; for the failed result, with the report in it and its own restarts.
  (let* ((entries '())
         (hook (lambda (condition hook)
                 (declare (ignore hook))
                 (push (list :test-check
                             (typep condition 'tc:property-failed)
                             (and (find-restart 'tc:debug-minimal condition)
                                  (find-restart 'tc:show-original condition)
                                  (find-restart 'tc:shrink-more condition)
                                  t))
                       entries)
                 (continue condition)))
         (report
           (handler-bind
               ((error (lambda (condition)
                         (push (list :parachute
                                     (and (search "x = 10"
                                                  (princ-to-string condition))
                                          t))
                               entries)
                         ;; "Continue, failing" the result.
                         (invoke-restart (find-restart 'abort condition)))))
             (let ((*debugger-hook* hook)
                   #+sbcl (sb-ext:*invoke-debugger-hook* hook))
               (run-fixture 'fixtures::failing-property
                            :report 'p:interactive)))))
    (p:is equal '(:test-check t t) (first (last entries)))
    (true (member '(:parachute t) entries :test #'equal))
    (p:is eq :failed (p:status report)))
  ;; A passing property enters no debugger.
  (p:is eq :passed
        (p:status (run-fixture 'fixtures::passing-property
                               :report 'p:interactive))))

(define-test the-exported-symbols-are-documented
  (do-external-symbols (symbol '#:test.check.parachute)
    (true (or (documentation symbol 'function)
              (and (find-class symbol nil)
                   (documentation (find-class symbol) t)))
          "~S has no documentation." symbol)))
