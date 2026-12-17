;;;; mock-tests.lisp --- callouts and mocks (PLAN 5.8, D24, phase 5)

(in-package #:test.check.stateful.tests)

;;; ------------------------------------------------------------------
;;; The external services
;;; ------------------------------------------------------------------

(define-condition gateway-timeout (error)
  ()
  (:documentation "The payment gateway did not answer."))

;; A stand-in whose body only signals is known never to return: without
;; the declarations a compiled caller in this file fails with "declared to
;; return NIL returned 1 value" when the mock answers, at the latest under
;; (debug 3), where the call is no tail call.
;;
;; The declarations stand before the first caller in the file.  ECL calls
;; a function of the file it compiles directly, without its name, unless
;; the function is known to be NOTINLINE by then; FETCH-RATE, defined
;; further down, is called in a test above its definition.
(declaim (notinline create-charge)
         (ftype (function (t t) t) create-charge))
(declaim (notinline fetch-rate)
         (ftype (function (t) t) fetch-rate))
(defun create-charge (account amount)
  "The real payment gateway.  No test may reach it."
  (error "The real payment gateway was called: ~S ~S." account amount))

(defgeneric send-mail (mailer address text)
  (:documentation "Send TEXT to ADDRESS through MAILER."))

(st:defmock mock-mailer ()
  "A mailer that answers from the callouts of the running step."
  (send-mail (mailer address text)))

;;; ------------------------------------------------------------------
;;; A shop: the system under test, and its model
;;; ------------------------------------------------------------------

(defvar *shop-bug* nil
  "NIL, or the bug the shop has:
:BIG-AMOUNT         an amount of 5 or more is booked one too high
:CHARGE-ON-TIMEOUT  a charge that timed out is booked all the same
:NO-RECEIPT         no receipt is mailed
:DOUBLE-RECEIPT     the receipt is mailed twice
:WRONG-AMOUNT       the gateway is asked for one more than the amount")

(defstruct (shop (:constructor make-shop (mailer)))
  mailer
  (balance 0))

(defun shop-checkout (shop amount)
  "Charge AMOUNT, book it and mail a receipt.  Returns :PAID, or :DECLINED
when the gateway timed out."
  (handler-case
      (progn
        (create-charge :shop (if (eq *shop-bug* :wrong-amount)
                                 (1+ amount)
                                 amount))
        (incf (shop-balance shop)
              (if (and (eq *shop-bug* :big-amount) (>= amount 5))
                  (1+ amount)
                  amount))
        (unless (eq *shop-bug* :no-receipt)
          (send-mail (shop-mailer shop) :customer amount))
        (when (eq *shop-bug* :double-receipt)
          (send-mail (shop-mailer shop) :customer amount))
        :paid)
    (gateway-timeout ()
      (when (eq *shop-bug* :charge-on-timeout)
        (incf (shop-balance shop) amount))
      :declined)))

(st:defmodel shop-model ()
  ((booked :initform 0)))

(defmethod st:setup ((model shop-model) state)
  (declare (ignore state))
  (make-shop (make-instance 'mock-mailer)))

(st:defcommand checkout (shop-model) ((amount (gen:integer 1 9)))
  (:callouts
   (charge (create-charge st:_ amount)
           (gen:frequency (9 (gen:return :ok))
                          (1 (st:signals 'gateway-timeout))))
   (receipt (send-mail st:_ st:_ amount)
            (gen:return :sent)
            (:when (eq charge :ok))))
  (:run  (shop-checkout (st:context) amount))
  (:next :booked (if (eq charge :ok) (+ booked amount) booked))
  (:post (tc:is= (if (eq charge :ok) :paid :declined) result)))

(st:defcommand check-balance (shop-model) ()
  (:run  (shop-balance (st:context)))
  (:post (tc:is= booked result)))

(tc:defproperty shop-sequential ((cmds (st:commands 'shop-model)))
  (st:run-commands cmds))

(defun failing-shop-result (bug &rest arguments)
  (let ((*shop-bug* bug))
    (apply #'quiet-check 'shop-sequential
           (append arguments (list :seed 1 :cases 500)))))

(defun step-answers (sequence)
  "The callout answers of the steps of SEQUENCE, one list per step, with
a signalled answer shown as (:signals type)."
  (map 'list
       (lambda (step)
         (loop for (name answer) in (st:command-answers (st:step-command step))
               collect (list name (st:data-form answer))))
       (st:sequence-steps sequence)))

(defun mock-kinds (result)
  "The mock failure kinds among the signatures of RESULT's failure and its
secondary failures."
  (let ((failure (tc:result-failure result)))
    (loop for signature in (cons (tc:failure-signature failure)
                                 (mapcar #'tc:secondary-failure-signature
                                         (tc:failure-secondary-failures
                                          failure)))
          for detail = (second signature)
          when (and (consp detail)
                    (member (first detail)
                            '(:unexpected-call :missing-call
                              :argument-mismatch)))
            collect (first detail))))

;;; ------------------------------------------------------------------
;;; Generation
;;; ------------------------------------------------------------------

(define-test callouts-are-generated-with-the-step
  (let ((sequences (sample-sequences (st:commands 'shop-model) :count 60))
        (timeouts 0)
        (charges 0))
    (dolist (sequence sequences)
      (loop for step across (st:sequence-steps sequence)
            for command = (st:step-command step)
            do (when (eq 'checkout (st:command-name command))
                 (incf charges)
                 (destructuring-bind (charge receipt) (st:step-callouts step)
                   ;; The stored expectation: name, call pattern, kind,
                   ;; answers.
                   (is eq 'charge (first charge))
                   (is equal (list 'create-charge 'st:_
                                   (st:command-argument command 'amount))
                       (second charge))
                   (is eq :once (third charge))
                   (let ((answer (first (fourth charge))))
                     ;; The command carries the answers under their names.
                     (is eq answer (st:answer command 'charge))
                     (cond ((eq answer :ok)
                            (is eq :once (third receipt))
                            (is eq :sent (st:answer command 'receipt)))
                           (t
                            (incf timeouts)
                            (true (st:signalled-p answer))
                            (is eq 'gateway-timeout (st:signalled-type answer))
                            ;; The receipt is not expected, but its
                            ;; function stays mocked.
                            (is equal '(receipt (send-mail) :never ())
                                receipt)
                            (is-values (st:answer command 'receipt)
                              (eq nil) (eq nil)))))))))
    (true (plusp timeouts))
    (true (< (* 3 timeouts) charges))))

(define-test a-passing-run-serves-the-answers
  (let ((result (quiet-check 'shop-sequential :seed 3 :cases 200)))
    (true (tc:result-passed-p result))
    ;; The global definition is back.
    (fail (create-charge :shop 1))))

;;; ------------------------------------------------------------------
;;; Phase 5: an external failure is in the minimal case only when it
;;; matters
;;; ------------------------------------------------------------------

(define-test an-external-failure-shrinks-away-when-it-does-not-matter
  (let* ((result (failing-shop-result :big-amount))
         (minimal (minimal-sequence result)))
    (false (tc:result-passed-p result))
    (is equal '(:postcondition check-balance) (failure-detail result))
    (is equal '((checkout 5) (check-balance)) (calls minimal))
    ;; Every answer is the first alternative.
    (is equal '(((charge :ok) (receipt :sent)) ())
        (step-answers minimal))
    ;; The original case had more to it.
    (true (< 2 (st:sequence-length (original-sequence result))))
    (is equal '() (mock-kinds result))))

(define-test an-external-failure-stays-when-it-matters
  (let* ((result (failing-shop-result :charge-on-timeout))
         (minimal (minimal-sequence result)))
    (false (tc:result-passed-p result))
    (is equal '(:postcondition check-balance) (failure-detail result))
    (is equal '((checkout 1) (check-balance)) (calls minimal))
    (is equal '(((charge (:signals gateway-timeout))) ())
        (step-answers minimal))
    (is equal '() (mock-kinds result))))

;;; ------------------------------------------------------------------
;;; The three failure classes
;;; ------------------------------------------------------------------

(define-test a-missing-call-fails-the-step
  (let* ((result (failing-shop-result :no-receipt))
         (failure (tc:result-failure result))
         (text (report-text failure)))
    (is eq :falsified (tc:failure-class failure))
    (is equal '(:missing-call checkout) (failure-detail result))
    (is equal '((checkout 1)) (calls (minimal-sequence result)))
    (true (contains-p "missing-call" text))
    (true (contains-p "did not call (SEND-MAIL _ _ 1), the callout RECEIPT"
                      text))
    ;; What it did call is listed.
    (true (contains-p "It called: (CREATE-CHARGE :SHOP 1)." text))))

(define-test an-unexpected-call-fails-the-step
  (let* ((result (failing-shop-result :double-receipt))
         (text (report-text (tc:result-failure result))))
    (is equal '(:unexpected-call checkout) (failure-detail result))
    (is equal '((checkout 1)) (calls (minimal-sequence result)))
    (true (contains-p "unexpected-call" text))
    (true (contains-p "a call of SEND-MAIL more than the 1 expected" text))))

(define-test an-argument-mismatch-fails-the-step
  (let* ((result (failing-shop-result :wrong-amount))
         (text (report-text (tc:result-failure result))))
    ;; The shop handles no MOCK-FAILURE, so the command signalled it; the
    ;; step fails as the mismatch all the same, not as that condition.
    (is equal '(:argument-mismatch checkout) (failure-detail result))
    (is equal '((checkout 1)) (calls (minimal-sequence result)))
    (true (contains-p (format nil "CHECKOUT called (CREATE-CHARGE :SHOP 2), ~
but the callout CHARGE expects (CREATE-CHARGE _ 1).") text))))

(st:defcommand mock-shop-remind (shop-model) ()
  ;; No callouts: the reminder must not mail anybody.  The system
  ;; swallows whatever the mailer signals.
  (:run  (ignore-errors (send-mail (shop-mailer (st:context)) :customer 0))
         :reminded)
  (:weight 0))

(define-test a-mock-failure-the-system-swallows-still-fails
  ;; A system that handles every error cannot hide a refused call.
  (let* ((sequence (sequence-from-buffers 'shop-model '(mock-shop-remind)))
         (trace (st:execute-sequence sequence))
         (entry (st:execution-trace-failure trace)))
    (true entry)
    (is eq :unexpected-call (st:trace-entry-verdict entry))
    ;; The command returned normally; the mock remembered the call.
    (is eq :reminded (st:trace-entry-result entry))
    (true (contains-p "no call of SEND-MAIL is expected here"
                      (let ((*package* (find-package
                                        '#:test.check.stateful.tests)))
                        (st:trace-entry-message entry))))))

;;; ------------------------------------------------------------------
;;; Phase 5: a saved failure rechecks with the same answers, and its
;;; printed form reproduces it
;;; ------------------------------------------------------------------

(define-test a-saved-failure-rechecks-with-the-same-answers
  (with-temporary-database ()
    (let* ((first-run (let ((*shop-bug* :charge-on-timeout))
                        (database-check 'shop-sequential :seed 1 :cases 500)))
           (minimal (minimal-sequence first-run)))
      (false (tc:result-passed-p first-run))
      (is equal '(((charge (:signals gateway-timeout))) ())
          (step-answers minimal))
      ;; The entry holds the answer as data.
      (true (contains-p "(:SIGNALS" (entry-file-text)))
      (let ((*shop-bug* :charge-on-timeout))
        (let ((result (database-recheck 'shop-sequential)))
          (is equal '(:fails) (tc:result-entry-statuses result))
          (is equal '(:postcondition check-balance) (failure-detail result))
          (is equal (calls minimal) (calls (minimal-sequence result)))
          (is equal (step-answers minimal)
              (step-answers (minimal-sequence result)))))
      ;; Without the bug the same answers are served and the case passes.
      (let ((result (database-recheck 'shop-sequential)))
        (is equal '(:passes) (tc:result-entry-statuses result))))))

(defmacro without-callout-registry (&body body)
  "Evaluate BODY as in an image that has generated nothing and knows no
callouts of any command."
  `(let ((st::*command-callouts* (make-hash-table :test 'eq))
         ;; A version of its own, so that nothing computed before or
         ;; inside is taken for current.
         (st::*callouts-version* (+ 1000000 st::*callouts-version*)))
     ,@body))

(define-test the-printed-case-reproduces-the-mocked-run
  (let* ((*package* (find-package '#:test.check.stateful.tests))
         (result (failing-shop-result :charge-on-timeout))
         (text (report-text (tc:result-failure result)))
         (form (printed-form text)))
    ;; Each answer is printed with the call it answers; the receipt, which
    ;; is not expected, is named too, so that it stays mocked.
    (true (contains-p (as-printed (format nil "(st:with-answers ((charge (create-charge ~
st:_ 1) (st:make-signalled :type (quote gateway-timeout))) (receipt ~
(send-mail))) (checkout 1))"))
                      text))
    ;; Read and evaluated, the form makes the same calls with the same
    ;; answers: the charge times out, and the buggy shop books it.  It
    ;; needs nothing that a run has left behind in the image.
    (without-callout-registry
      (is eql 1 (let ((*shop-bug* :charge-on-timeout))
                  (st:with-context (shop-model)
                    (eval form))))
      (is eql 0 (st:with-context (shop-model)
                  (eval form))))
    ;; The same for a case whose answers are ordinary values.
    (let* ((result (failing-shop-result :big-amount))
           (text (report-text (tc:result-failure result)))
           (form (printed-form text)))
      (true (contains-p (as-printed (format nil "(st:with-answers ((charge (create-charge ~
st:_ 5) :ok) (receipt (send-mail st:_ st:_ 5) :sent)) (checkout 5))"))
                        text))
      (without-callout-registry
        (is eql 6 (let ((*shop-bug* :big-amount))
                    (st:with-context (shop-model)
                      (eval form))))
        (is eql 5 (st:with-context (shop-model)
                    (eval form)))))
    (fail (create-charge :shop 1))))

(define-test with-answers
  (st:with-context (shop-model)
    (is eq :paid (st:with-answers ((charge (create-charge st:_ 3) :ok)
                                   (receipt (send-mail st:_ st:_ 3) :sent))
                   (checkout 3)))
    (is eq :declined
        (st:with-answers ((charge (create-charge st:_ 3)
                                  (st:make-signalled :type 'gateway-timeout))
                          (receipt (send-mail)))
          (checkout 3)))
    (is eql 3 (check-balance))
    ;; A call that no callout answers is refused, and so is one whose
    ;; arguments fit no pattern.
    (fail (st:with-answers ((charge (create-charge st:_ 3) :ok)
                            (receipt (send-mail)))
            (checkout 3))
        'st:mock-failure)
    (fail (st:with-answers ((charge (create-charge st:_ 4) :ok))
            (checkout 3))
        'st:mock-failure)
    ;; &REST stands for all further arguments; a callout may be answered
    ;; several times.
    (is equal '(:paid :paid)
        (st:with-answers ((charge (create-charge &rest st:_) :ok :ok)
                          (receipt (send-mail st:_ &rest st:_) :sent :sent))
          (list (checkout 1) (checkout 2))))
    ;; The body may be wrapped in ST:CATCHING.
    (true (st:signalled-p
           (st:with-answers ((charge (create-charge st:_ 3) :ok)
                             (receipt (send-mail)))
             (st:catching (checkout 3))))))
  ;; Calls of one function are served by pattern, not by position.
  (is equal '(2 1)
      (st:with-answers ((a (fetch-rate :a) 1)
                        (b (fetch-rate :b) 2))
        (list (fetch-rate :b) (fetch-rate :a))))
  ;; A callout is (name (function pattern ...) answer ...).  An entry
  ;; without the call, as an older form of the macro had it, is refused
  ;; when the form is expanded; it never lets the real function run.
  (flet ((refusal (form)
           (handler-case (progn (macroexpand-1 form) nil)
             (error (condition) (princ-to-string condition)))))
    (dolist (form '((st:with-answers
                        ((charge (st:make-signalled :type 'gateway-timeout)))
                      (checkout 3))
                    (st:with-answers ((notice '(:delivered :dropped)))
                      (checkout 3))
                    (st:with-answers ((charge (list :ok 1)))
                      (checkout 3))
                    (st:with-answers ((charge :ok)) (checkout 3))))
      (true (contains-p "(name (function pattern ...) answer ...)"
                        (or (refusal form) ""))))
    ;; The two forms that are meant.
    (false (refusal '(st:with-answers ((receipt (send-mail))) (checkout 3))))
    (false (refusal '(st:with-answers ((charge (create-charge st:_ 3) :ok))
                      (checkout 3)))))
  (fail (macroexpand-1 '(st:with-answers ((charge :ok)) (checkout 3))))
  (fail (macroexpand-1 '(st:with-answers (charge) (checkout 3))))
  (fail (macroexpand-1
         '(st:with-answers ((charge (create-charge &rest 1 2) :ok))
           (checkout 3))))
  ;; Outside a step and outside WITH-ANSWERS a mock object refuses to
  ;; answer, and the real function is the real function.
  (fail (send-mail (make-instance 'mock-mailer) :customer 1))
  (fail (create-charge :shop 1)))

;;; ------------------------------------------------------------------
;;; Phase 5: (:when ...) follows the state
;;; ------------------------------------------------------------------

(defvar *guest-bug* nil
  "NIL, or the bug the guest list has:
:MISCOUNT     the roster is one too long once :C is enrolled
:ALWAYS-MAIL  a known address is welcomed again")

(defstruct (guest-list (:constructor make-guest-list (mailer)))
  mailer
  (addresses '()))

(defun guest-list-enroll (guests address)
  "Enroll ADDRESS and welcome it if it is new.  Returns what the mailer
said, or :KNOWN."
  (cond ((member address (guest-list-addresses guests))
         (if (eq *guest-bug* :always-mail)
             (send-mail (guest-list-mailer guests) address :welcome)
             :known))
        (t
         (push address (guest-list-addresses guests))
         (send-mail (guest-list-mailer guests) address :welcome))))

(defun guest-list-roster (guests)
  (let ((count (length (guest-list-addresses guests))))
    (if (and (eq *guest-bug* :miscount)
             (member :c (guest-list-addresses guests)))
        (1+ count)
        count)))

(st:defmodel guest-model ()
  ((known :initform '())))

(defmethod st:setup ((model guest-model) state)
  (declare (ignore state))
  (make-guest-list (make-instance 'mock-mailer)))

(st:defcommand enroll (guest-model) ((address (gen:element '(:a :b :c))))
  (:callouts
   (welcome (send-mail st:_ address :welcome)
            (gen:element '(:sent :queued))
            (:when (not (member address known)))))
  (:run  (guest-list-enroll (st:context) address))
  (:next :known (adjoin address known))
  (:post (tc:is= (or welcome :known) result)))

(st:defcommand roster (guest-model) ()
  (:run  (guest-list-roster (st:context)))
  (:post (tc:is= (length known) result)))

(tc:defproperty guest-sequential ((cmds (st:commands 'guest-model)))
  (st:run-commands cmds))

(defun welcome-entries (sequence)
  "For each ENROLL step of SEQUENCE: its address, the kind of its WELCOME
callout and the answers."
  (loop for step across (st:sequence-steps sequence)
        for command = (st:step-command step)
        when (eq 'enroll (st:command-name command))
          collect (destructuring-bind ((name call kind answers))
                      (st:step-callouts step)
                    (declare (ignore name call))
                    (list (st:command-argument command 'address)
                          kind answers))))

(define-test a-when-callout-is-expected-only-in-its-states
  (let ((expected 0)
        (unexpected 0))
    (dolist (sequence (sample-sequences (st:commands 'guest-model)
                                        :count 60))
      (let ((known '()))
        (loop for (address kind answers) in (welcome-entries sequence)
              do (cond ((member address known)
                        (incf unexpected)
                        (is eq :never kind)
                        (is equal '() answers))
                       (t
                        (incf expected)
                        (is eq :once kind)
                        (true (member (first answers) '(:sent :queued)))))
                 (pushnew address known))))
    (true (plusp expected))
    (true (plusp unexpected)))
  (true (tc:result-passed-p
         (quiet-check 'guest-sequential :seed 5 :cases 300))))

(define-test a-deletion-changes-the-expectation
  ;; ENROLL :C twice: the second one expects no mail.  Choice 2 picks :C,
  ;; choice 1 the answer :QUEUED.
  (let* ((sequence (sequence-from-buffers 'guest-model
                                          '(enroll 2 1) '(enroll 2) '(roster)))
         (steps (st:sequence-steps sequence)))
    (is equal '((:c :once (:queued)) (:c :never ())) (welcome-entries sequence))
    (true (st:execution-trace-passed-p (st:execute-sequence sequence)))
    ;; Without the first step the second one is the first enrolment of :C:
    ;; validation computes its expectation again, and the newly expected
    ;; call takes its simplest answer.
    (let ((candidate (st::valid-candidate sequence (subseq steps 1))))
      (is equal '((enroll :c) (roster)) (calls candidate))
      (is equal '((:c :once (:sent))) (welcome-entries candidate))
      (is equal '(((welcome :sent)) ()) (step-answers candidate))
      ;; So the run reports no missing and no unexpected call.
      (let ((trace (st:execute-sequence candidate)))
        (true (st:execution-trace-passed-p trace))
        (is eq :sent (st:trace-entry-result
                      (first (st:execution-trace-entries trace)))))
      ;; Unvalidated, the step would have run with the stale expectation.
      (let* ((stale (st::sequence-with-steps sequence (subseq steps 1)))
             (trace (st:execute-sequence stale)))
        (is eq :unexpected-call
            (st:trace-entry-verdict (st:execution-trace-failure trace)))))
    ;; An answer whose call is still expected is kept, and one whose call
    ;; is no longer expected is dropped.
    (let ((candidate (st::valid-candidate sequence (subseq steps 0 1))))
      (is equal '((:c :once (:queued))) (welcome-entries candidate))
      (is eq (svref steps 0) (svref (st:sequence-steps candidate) 0)))
    (let* ((swapped (st::valid-candidate
                     sequence
                     (vector (svref steps 1) (svref steps 0) (svref steps 2)))))
      (is equal '((:c :once (:sent)) (:c :never ()))
          (welcome-entries swapped)))))

(define-test shrinking-reports-no-spurious-mock-failure
  (let* ((result (let ((*guest-bug* :miscount))
                   (quiet-check 'guest-sequential :seed 1 :cases 500)))
         (minimal (minimal-sequence result)))
    (false (tc:result-passed-p result))
    (is equal '(:postcondition roster) (failure-detail result))
    (is equal '((enroll :c) (roster)) (calls minimal))
    (is equal '(((welcome :sent)) ()) (step-answers minimal))
    ;; Deletions changed which ENROLL is the first one of its address; no
    ;; candidate failed as a missing or an unexpected call on the way.
    (true (< 2 (st:sequence-length (original-sequence result))))
    (is equal '() (mock-kinds result)))
  ;; A real unexpected call is found, and shrinks to the two enrolments.
  (let ((result (let ((*guest-bug* :always-mail))
                  (quiet-check 'guest-sequential :seed 1 :cases 500))))
    (is equal '(:unexpected-call enroll) (failure-detail result))
    (destructuring-bind ((first-name first-address)
                         (second-name second-address))
        (calls (minimal-sequence result))
      (is equal '(enroll enroll) (list first-name second-name))
      (is eq first-address second-address))))

(define-test the-printed-case-of-a-mock-failure-fails-when-pasted
  (let ((*package* (find-package '#:test.check.stateful.tests)))
    ;; An argument mismatch: the pasted form stops at the refused call.
    (let* ((result (failing-shop-result :wrong-amount))
           (form (printed-form (report-text (tc:result-failure result)))))
      (is equal '(:argument-mismatch checkout) (failure-detail result))
      (without-callout-registry
        (let ((condition
                (let ((*shop-bug* :wrong-amount))
                  (handler-case (st:with-context (shop-model) (eval form))
                    (st:mock-failure (condition) condition)))))
          (true (typep condition 'st:mock-failure))
          (is eq :argument-mismatch (st:mock-failure-kind condition)))
        ;; Without the bug the same form runs through.
        (is eq :paid (st:with-context (shop-model) (eval form)))))
    ;; A call where none is expected: the step's callouts are all
    ;; unexpected, and the form still mocks their function.
    (let* ((result (let ((*guest-bug* :always-mail))
                     (quiet-check 'guest-sequential :seed 1 :cases 500)))
           (text (report-text (tc:result-failure result)))
           (form (printed-form text)))
      (is equal '(:unexpected-call enroll) (failure-detail result))
      (true (contains-p (as-printed "(st:with-answers ((welcome (send-mail))) (enroll ")
                        text))
      (without-callout-registry
        (let ((condition
                (let ((*guest-bug* :always-mail))
                  (handler-case (st:with-context (guest-model) (eval form))
                    (st:mock-failure (condition) condition)))))
          (true (typep condition 'st:mock-failure))
          (is eq :unexpected-call (st:mock-failure-kind condition)))))))

;;; ------------------------------------------------------------------
;;; Data forms
;;; ------------------------------------------------------------------

(define-test callouts-are-saved-with-the-step
  (let* ((sequence (sequence-from-buffers 'shop-model '(checkout 3 1)))
         (step (svref (st:sequence-steps sequence) 0))
         (form (st:step-data-form step))
         (loaded (st:load-step-data-form form)))
    (is equal '(((charge (:signals gateway-timeout)))) (step-answers sequence))
    (true (st:state-equal (st:step-callouts step) (st:step-callouts loaded)))
    (true (st:state-equal (st:step-command step) (st:step-command loaded)))
    (is eql (st:symbolic-hash step) (st:symbolic-hash loaded))
    ;; Reading the printed data form back changes nothing.
    (is equalp form
        (let ((*package* (find-package '#:test.check.stateful.tests)))
          (read-from-string (prin1-to-string form))))))

;;; ------------------------------------------------------------------
;;; Hand-written callouts, (:times ...), keyword arguments
;;; ------------------------------------------------------------------

(defgeneric push-notice (channel topic &key urgent)
  (:documentation "Push a notice about TOPIC to CHANNEL."))

(st:defmock mock-channel ()
  (push-notice (channel topic &key urgent)))

(defvar *broadcast-bug* nil
  "NIL, or :ONE-SHORT: the last notice is not pushed.")

(defclass broadcasting (st:model)
  ((log :initarg :log :initform '())))

(defclass broadcast (st:command)
  ((copies :initarg :copies)))

(st:register-command 'broadcasting 'broadcast)

(defmethod st:setup ((model broadcasting) state)
  (declare (ignore state))
  (make-instance 'mock-channel))

(defmethod st:arguments ((state broadcasting) (command broadcast))
  (list :copies (gen:integer 0 3)))

(defmethod st:callouts ((state broadcasting) (command broadcast))
  (st:expected-calls (command)
    (notice (push-notice st:_ :news &rest st:_)
            (gen:element '(:delivered :dropped))
            (:times (st:command-argument command 'copies)))
    (summary (push-notice st:_ :summary :urgent t)
             :noted
             (:when (member :dropped notice)))))

(defmethod st:execute ((command broadcast) channel)
  (let* ((copies (st:command-argument command 'copies))
         (results (loop repeat (if (eq *broadcast-bug* :one-short)
                                   (max 0 (1- copies))
                                   copies)
                        collect (push-notice channel :news))))
    (if (member :dropped results)
        (list results (push-notice channel :summary :urgent t))
        (list results))))

(defmethod st:next-state ((state broadcasting) (command broadcast) result)
  (st:update state :log (append (slot-value state 'log)
                                (st:answer command 'notice))))

(defmethod st:postcondition and ((state broadcasting) (command broadcast)
                                 result)
  (tc:is= (list* (st:answer command 'notice)
                 (and (st:answer command 'summary) (list :noted)))
          result))

(tc:defproperty broadcasting-sequential ((cmds (st:commands 'broadcasting)))
  (st:run-commands cmds))

(define-test hand-written-callouts-and-times
  (true (tc:result-passed-p
         (quiet-check 'broadcasting-sequential :seed 2 :cases 300)))
  ;; The answers of a (:times ...) callout are a list in call order.
  (let ((seen '()))
    (dolist (sequence (sample-sequences (st:commands 'broadcasting) :count 40))
      (loop for step across (st:sequence-steps sequence)
            for command = (st:step-command step)
            do (let ((notices (st:answer command 'notice)))
                 (is eql (st:command-argument command 'copies)
                     (length notices))
                 (pushnew (length notices) seen)
                 (is eq (and (member :dropped notices) :noted)
                     (st:answer command 'summary)))))
    (is equal '(0 1 2 3) (sort seen #'<)))
  (let ((result (let ((*broadcast-bug* :one-short))
                  (quiet-check 'broadcasting-sequential :seed 2 :cases 300))))
    (is equal '(:missing-call broadcast) (failure-detail result))
    (is equal '((broadcast 1)) (calls (minimal-sequence result)))
    (is equal '(((notice (quote (:delivered)))))
        (step-answers (minimal-sequence result))))
  ;; WITH-ANSWERS takes the list as the command has it.
  (let ((channel (make-instance 'mock-channel)))
    (is equal '((:delivered :dropped) :noted)
        (st:with-answers ((notice (push-notice st:_ :news &rest st:_)
                                  :delivered :dropped)
                          (summary (push-notice st:_ :summary :urgent t)
                                   :noted))
          (broadcast channel 2))))
  ;; The printed form of such a step lists the answers in call order and
  ;; needs no callouts that generation registered.
  (let* ((*package* (find-package '#:test.check.stateful.tests))
         (sequence (sequence-from-buffers 'broadcasting '(broadcast 2 1 0)))
         (text (with-output-to-string (stream)
                 (st:write-sequence-form sequence stream))))
    (is equal '((broadcast 2)) (calls sequence))
    (true (contains-p (as-printed (format nil "(st:with-answers ((notice (push-notice ~
st:_ :news &rest st:_) :dropped :delivered) (summary (push-notice st:_ ~
:summary :urgent t) :noted)) (broadcast 2))"))
                      text))))

(defun broadcast (channel copies)
  "The function of the BROADCAST command, written by hand."
  (st:execute (make-instance 'broadcast :copies copies) channel))

;;; ------------------------------------------------------------------
;;; Replacing a global function
;;; ------------------------------------------------------------------

(declaim (notinline fetch-rate)
         (ftype (function (t) t) fetch-rate))
(defun fetch-rate (currency)
  (error "The real rate service was called for ~S." currency))

(declaim (inline fetch-fee))
(defun fetch-fee (currency)
  (declare (ignore currency))
  -1)

(defvar *exchange-mode* :rate
  "Which service the exchange asks: :RATE, :FEE or :NEITHER.")

(st:defmodel exchange-model ()
  ())

(st:defcommand quote-rate (exchange-model)
    ((currency (gen:element '(:eur :usd))))
  (:callouts
   (rate (fetch-rate currency) (gen:integer 1 3)))
  (:run  (ecase *exchange-mode*
           (:rate (fetch-rate currency))
           (:neither 0)))
  (:post (tc:is= rate result)))

(st:defcommand quote-fee (exchange-model)
    ((currency (gen:element '(:eur :usd))))
  (:callouts
   (fee (fetch-fee currency) (gen:integer 1 3)))
  (:run  (fetch-fee currency))
  (:post (tc:is= fee result)))

(define-test a-global-function-is-replaced-and-restored
  (let ((original #'fetch-rate)
        (sequence (sequence-from-buffers 'exchange-model '(quote-rate 1 2))))
    (is equal '((quote-rate :usd)) (calls sequence))
    (let ((trace (st:execute-sequence sequence)))
      (true (st:execution-trace-passed-p trace))
      (is eql 3 (st:trace-entry-result
                 (first (st:execution-trace-entries trace)))))
    (is eq original #'fetch-rate)
    ;; Restored after a non-local exit too.
    (let ((st:*step-hook* nil))
      (catch 'out
        (st::call-with-callouts
         (st:step-callouts (svref (st:sequence-steps sequence) 0))
         (st:step-command (svref (st:sequence-steps sequence) 0))
         (st:make-environment)
         (lambda ()
           (false (eq original #'fetch-rate))
           (throw 'out nil)))))
    (is eq original #'fetch-rate)
    (fail (fetch-rate :eur))))

(define-test an-uncalled-or-inlined-mock-is-reported
  ;; The command never reaches the mocked function: the report says that
  ;; the replacement has never been called at all.
  (let* ((sequence (sequence-from-buffers 'exchange-model '(quote-rate 0 0)))
         (trace (let ((*exchange-mode* :neither)
                      (mock (gethash 'fetch-rate st::*global-mocks*)))
                  ;; As in an image in which nothing has reached the mock.
                  (when mock
                    (setf (st::global-mock-calls mock) 0))
                  (st:execute-sequence sequence)))
         (entry (st:execution-trace-failure trace)))
    (is eq :missing-call (st:trace-entry-verdict entry))
    (true (contains-p "did not call (FETCH-RATE :EUR), the callout RATE"
                      (st:trace-entry-message entry)))
    (true (contains-p "has never been called"
                      (st:trace-entry-message entry))))
  ;; Once the replacement has been reached, a missing call is only that.
  (st:execute-sequence
   (sequence-from-buffers 'exchange-model '(quote-rate 0 0)))
  (let* ((sequence (sequence-from-buffers 'exchange-model '(quote-rate 0 0)))
         (trace (let ((*exchange-mode* :neither))
                  (st:execute-sequence sequence)))
         (entry (st:execution-trace-failure trace)))
    (is eq :missing-call (st:trace-entry-verdict entry))
    (false (contains-p "never been called" (st:trace-entry-message entry))))
  ;; A function that is declaimed INLINE was compiled into its caller.
  #+sbcl
  (let* ((sequence (sequence-from-buffers 'exchange-model '(quote-fee 0 0)))
         (trace (st:execute-sequence sequence))
         (entry (st:execution-trace-failure trace)))
    (is eq :missing-call (st:trace-entry-verdict entry))
    (is eql -1 (st:trace-entry-result entry))
    (true (contains-p "FETCH-FEE is declaimed INLINE"
                      (st:trace-entry-message entry)))))

(define-test mocks-serve-each-thread-on-its-own
  ;; Two workers execute steps that mock the same global function with
  ;; different answers, as the branches of a parallel run do.
  (let* ((original #'fetch-rate)
         (steps (list (svref (st:sequence-steps
                              (sequence-from-buffers 'exchange-model
                                                     '(quote-rate 0 0)))
                             0)
                      (svref (st:sequence-steps
                              (sequence-from-buffers 'exchange-model
                                                     '(quote-rate 1 2)))
                             0)))
         (results (make-array 2 :initial-element nil))
         (threads
           (loop for step in steps
                 for index from 0
                 collect (let ((step step)
                               (index index))
                           (bt:make-thread
                            (lambda ()
                              ;; An error in a worker must fail the test,
                              ;; not end the image.
                              (setf (aref results index)
                                    (handler-case
                                        (loop repeat 300
                                              collect
                                              (multiple-value-list
                                               (st::call-with-callouts
                                                (st:step-callouts step)
                                                (st:step-command step)
                                                (st:make-environment)
                                                (lambda ()
                                                  (bt:thread-yield)
                                                  (st:execute
                                                   (st:step-command step)
                                                   nil)))))
                                      (error (condition)
                                        (list condition))))))))))
    (mapc #'bt:join-thread threads)
    (is equal '((1 nil)) (remove-duplicates (aref results 0) :test #'equal))
    (is equal '((3 nil)) (remove-duplicates (aref results 1) :test #'equal))
    (is eq original #'fetch-rate)))

;;; ------------------------------------------------------------------
;;; Mocks in the branches of a parallel run
;;; ------------------------------------------------------------------

;; A function that only signals is known to the compiler never to return,
;; and compiled callers in this file rely on that.  A function that is to
;; be replaced must not make such a promise.
(declaim (notinline mock-desk-rate) (ftype (function (t) t) mock-desk-rate))
(defun mock-desk-rate (currency)
  (error "The real rate desk was called for ~S." currency))

(defvar *mock-desk-mode* :quote
  "What the desk does, read by the worker threads, so it is set globally:
:QUOTE   asks for the rate and mails it
:SILENT  asks for the rate and mails nothing
:TWICE   asks for the rate twice")

(defvar *mock-desk-seen* '()
  "The parallel cases the desk property ran.")

(st:defmodel mock-desk-model ()
  ())

(defmethod st:setup ((model mock-desk-model) state)
  (declare (ignore state))
  (make-instance 'mock-mailer))

(st:defcommand mock-desk-quote (mock-desk-model)
    ((currency (gen:element '(:eur :usd :gbp))))
  (:callouts
   ;; One function is replaced globally, the other belongs to a mock
   ;; object; the second call must carry the answer to the first.
   (rate (mock-desk-rate currency) (gen:integer 1 1000))
   (sent (send-mail st:_ currency rate) (gen:integer 1 1000)))
  (:run  (let ((rate (mock-desk-rate currency)))
           (bt:thread-yield)
           (ecase *mock-desk-mode*
             (:quote (list rate (send-mail (st:context) currency rate)))
             (:silent (list rate nil))
             (:twice (list rate (mock-desk-rate currency))))))
  (:post (tc:is= (list rate sent) result)))

(defvar *mock-desk-options* '(:repeat 5)
  "The options of the desk property's parallel run.")

(tc:defproperty mock-desk-parallel
    ((cmds (st:parallel-commands 'mock-desk-model)))
  (push cmds *mock-desk-seen*)
  (apply #'st:run-parallel-commands cmds *mock-desk-options*))

(defun mock-desk-case ()
  "A parallel case without a prefix: two branches of one quote each, with
different answers."
  (let ((steps (st:sequence-steps
                (sequence-from-buffers 'mock-desk-model
                                       '(mock-desk-quote 0 10 20)
                                       '(mock-desk-quote 1 30 40)))))
    (st::make-parallel-case (st::make-commands-spec 'mock-desk-model) 30
                            '()
                            (list (list (svref steps 0))
                                  (list (svref steps 1)))
                            :validated t)))

(defmacro with-mock-desk-mode ((mode) &body body)
  "Evaluate BODY with the desk in MODE in every thread."
  `(unwind-protect (progn (setf *mock-desk-mode* ,mode) ,@body)
     (setf *mock-desk-mode* :quote)))

(define-test mocks-serve-the-branches-of-a-parallel-run
  (let ((original #'mock-desk-rate))
    ;; Every command gets the answers of its own step, in whichever
    ;; thread it runs: the postconditions and the argument patterns hold.
    (setf *mock-desk-seen* '())
    (let ((result (quiet-check 'mock-desk-parallel :seed 4 :cases 60)))
      (true (tc:result-passed-p result))
      ;; Many of those cases mocked the same functions in two threads at
      ;; once, with different answers.
      (true (< 20 (count-if
                   (lambda (case)
                     (let ((answers
                             (loop for branch
                                     in (st::parallel-case-branches case)
                                   when (plusp (length branch))
                                     collect (st:command-answers
                                              (st:step-command
                                               (svref branch 0))))))
                       (and (= 2 (length answers))
                            (not (equal (first answers) (second answers))))))
                   *mock-desk-seen*))))
    (setf *mock-desk-seen* '())
    ;; The handmade case: both branches return their own answers.
    (let* ((case (mock-desk-case))
           (execution (st::execute-parallel-case case :sequential-check nil
                                                      :repeat 20)))
      (is equal '(((rate 11) (sent 21)) ((rate 31) (sent 41)))
          (mapcar (lambda (branch)
                    (st:command-answers (st:step-command (svref branch 0))))
                  (st::parallel-case-branches case)))
      (is eq :passed (st::parallel-execution-kind execution))
      (is equal '(((11 21)) ((31 41)))
          (mapcar (lambda (branch) (mapcar #'st:outcome-result branch))
                  (st::parallel-execution-branches execution))))
    (is eq original #'mock-desk-rate)))

(define-test a-mock-failure-in-a-branch-fails-the-parallel-case
  (let ((original #'mock-desk-rate))
    ;; A call that is missing in a branch.
    (with-mock-desk-mode (:silent)
      (let ((execution (st::execute-parallel-case
                        (mock-desk-case) :sequential-check nil :repeat 3)))
        (is eq :missing-call (st::parallel-execution-kind execution))
        (is equal '(:threaded :missing-call mock-desk-quote)
            (st::parallel-execution-detail execution))
        ;; The message was printed in the worker thread, whose package
        ;; is not this one.
        (true (contains-p "SEND-MAIL _ "
                          (st::parallel-execution-message execution)))
        (true (contains-p "the callout "
                          (st::parallel-execution-message execution)))))
    ;; A call that is not expected in a branch.
    (with-mock-desk-mode (:twice)
      (let ((execution (st::execute-parallel-case
                        (mock-desk-case) :sequential-check nil :repeat 3)))
        (is eq :unexpected-call (st::parallel-execution-kind execution))
        (is equal '(:threaded :unexpected-call mock-desk-quote)
            (st::parallel-execution-detail execution))
        (true (contains-p "more than the 1 expected"
                          (st::parallel-execution-message execution)))))
    ;; The same through the property, with the threads deciding: the
    ;; sequential run that comes first is off.
    (with-mock-desk-mode (:silent)
      (let* ((*mock-desk-options* '(:repeat 3 :sequential-check nil))
             (result (quiet-check 'mock-desk-parallel :seed 4 :cases 60)))
        (false (tc:result-passed-p result))
        (is eq :falsified (tc:failure-class (tc:result-failure result)))
        (is equal '(:threaded :missing-call mock-desk-quote) (failure-detail result))))
    (with-mock-desk-mode (:twice)
      (let* ((*mock-desk-options* '(:repeat 3 :sequential-check nil))
             (result (quiet-check 'mock-desk-parallel :seed 4 :cases 60)))
        (is equal '(:threaded :unexpected-call mock-desk-quote)
            (failure-detail result))))
    ;; With the sequential run on, the same bug fails without concurrency,
    ;; with the detail of a sequential failure: a failure met in threads
    ;; carries :THREADED in front (D18).
    (with-mock-desk-mode (:silent)
      (let ((result (quiet-check 'mock-desk-parallel :seed 4 :cases 60)))
        (is equal '(:missing-call mock-desk-quote) (failure-detail result))))
    (setf *mock-desk-seen* '())
    (is eq original #'mock-desk-rate)))

;;; ------------------------------------------------------------------
;;; Who a mocked call belongs to
;;; ------------------------------------------------------------------

(defvar *mock-wire-real-calls* 0
  "How often the real wire service was reached.")

(declaim (notinline mock-wire-send) (ftype (function (t) t) mock-wire-send))
(defun mock-wire-send (amount)
  "The real wire service."
  (incf *mock-wire-real-calls*)
  (list :real amount))

(defvar *mock-wire-kept* nil
  "The function object a command kept while it was mocked.")

(st:defmodel mock-wire-model ()
  ())

(st:defcommand mock-wire-pay (mock-wire-model) ((amount (gen:integer 1 9)))
  (:callouts
   (wired (mock-wire-send amount) (gen:element '(:wired :queued))))
  (:run  (setf *mock-wire-kept* #'mock-wire-send)
         (mock-wire-send amount))
  (:post (tc:is= wired result)))

(st:defcommand mock-wire-pay-in-thread (mock-wire-model)
    ((amount (gen:integer 1 9)))
  ;; The system makes the call from a thread of its own.
  (:callouts
   (wired (mock-wire-send amount) (gen:element '(:wired :queued))))
  (:run  (bt:join-thread
          (bt:make-thread (lambda () (mock-wire-send amount)))))
  (:post (tc:is= wired result))
  (:weight 0))

(st:defcommand mock-wire-peek (mock-wire-model) ()
  ;; No callouts, and yet it calls the wire service.
  (:run  (mock-wire-send 0))
  (:weight 0))

(defun mock-wire-step (name &rest choices)
  "One step of the wire model, generated from CHOICES."
  (svref (st:sequence-steps
          (sequence-from-buffers 'mock-wire-model (cons name choices)))
         0))

(define-test a-function-object-kept-from-a-mocked-step-calls-the-original
  (let ((original #'mock-wire-send))
    (setf *mock-wire-real-calls* 0
          *mock-wire-kept* nil)
    (true (st:execution-trace-passed-p
           (st:execute-sequence
            (sequence-from-buffers 'mock-wire-model '(mock-wire-pay 0 1)))))
    (is eql 0 *mock-wire-real-calls*)
    ;; The step kept the replacement; called after the step it is the
    ;; original function, not an undefined one.
    (isnt eq original *mock-wire-kept*)
    (is equal '(:real 7) (funcall *mock-wire-kept* 7))
    (is eq original #'mock-wire-send)
    ;; Under installations and removals in another thread a call by name
    ;; outside every step always reaches the original.
    (let* ((step (mock-wire-step 'mock-wire-pay 0 0))
           (stop nil)
           (churn (bt:make-thread
                   (lambda ()
                     (loop until stop
                           do (st::call-with-callouts
                               (st:step-callouts step) (st:step-command step)
                               (st:make-environment) (lambda () nil))))))
           (results (unwind-protect
                         (loop repeat 20000
                               collect (handler-case (mock-wire-send 0)
                                         (error (condition)
                                           (type-of condition))))
                      (setf stop t)
                      (bt:join-thread churn))))
      ;; While the other thread's step is running the call is attributed
      ;; to it and refused; it is never an undefined function.
      (is equal '()
          (set-difference (remove-duplicates results :test #'equal)
                          '((:real 0) st:mock-failure)
                          :test #'equal)))
    (is eq original #'mock-wire-send)))

(define-test a-call-from-a-thread-the-command-started-is-the-commands-call
  (setf *mock-wire-real-calls* 0)
  ;; Sequential: one command is running, so the call is its call.
  (let ((trace (st:execute-sequence
                (sequence-from-buffers 'mock-wire-model
                                       '(mock-wire-pay-in-thread 2 1)))))
    (true (st:execution-trace-passed-p trace))
    (is eq :queued (st:trace-entry-result
                    (first (st:execution-trace-entries trace))))
    (is eql 0 *mock-wire-real-calls*))
  ;; Two commands that mock the function run at once, as in the branches
  ;; of a parallel run, and a third thread calls it: nobody can tell whose
  ;; call that is.  It is refused, and both commands fail.
  (let* ((step (mock-wire-step 'mock-wire-pay 0 0))
         (stray nil)
         (inner nil)
         (outer
           (multiple-value-list
            (st::call-with-callouts
             (st:step-callouts step) (st:step-command step)
             (st:make-environment)
             (lambda ()
               (bt:join-thread
                (bt:make-thread
                 (lambda ()
                   (setf inner
                         (multiple-value-list
                          (st::call-with-callouts
                           (st:step-callouts step) (st:step-command step)
                           (st:make-environment)
                           (lambda ()
                             (bt:join-thread
                              (bt:make-thread
                               (lambda ()
                                 (setf stray
                                       (handler-case (mock-wire-send 1)
                                         (st:mock-failure (condition)
                                           condition))))))
                             :inner)))))))
               :outer)))))
    (true (typep stray 'st:mock-failure))
    (is eq :unexpected-call (st:mock-failure-kind stray))
    (is eq :outer (first outer))
    (is eq :unexpected-call (first (second outer)))
    (is eq :inner (first inner))
    (is eq :unexpected-call (first (second inner)))
    (true (contains-p "cannot be attributed" (second (second outer))))
    (is eql 0 *mock-wire-real-calls*))
  ;; Outside any mocked command the original runs.
  (is equal '(:real 3) (mock-wire-send 3))
  (is eql 1 *mock-wire-real-calls*))

(define-test the-mocks-of-a-thread-that-is-gone-are-given-back
  ;; A worker that a parallel run abandoned, or a thread that died, never
  ;; unwinds: its session would stay active and its mock installed.
  (let* ((original #'mock-wire-send)
         (dead (bt:make-thread (lambda () nil)))
         (session (progn
                    (bt:join-thread dead)
                    (st::make-session 'mock-wire-pay '() '(mock-wire-send)))))
    (setf (st::session-thread session) dead)
    (st::install-global-mock 'mock-wire-send)
    (push 'mock-wire-send (st::session-installed session))
    (bt:with-lock-held (st::*mock-lock*)
      (push session st::*active-sessions*))
    (isnt eq original #'mock-wire-send)
    ;; The next mocked command clears it away, and its own call is served
    ;; as usual instead of being ambiguous.
    (true (st:execution-trace-passed-p
           (st:execute-sequence
            (sequence-from-buffers 'mock-wire-model
                                   '(mock-wire-pay-in-thread 0 0)))))
    (false (member session st::*active-sessions*))
    (true (st::session-released session))
    (is eq original #'mock-wire-send)))

(define-test mock-calls-from-several-threads-are-counted-exactly
  ;; Four threads execute mocked commands at once, each command calling
  ;; the mocked function once.  No call is lost from the count.
  (let* ((steps (list (mock-wire-step 'mock-wire-pay 0 0)
                      (mock-wire-step 'mock-wire-pay 1 1)))
         (rounds 500)
         (before (progn
                   ;; Make sure the mock exists before it is read.
                   (st:execute-sequence
                    (sequence-from-buffers 'mock-wire-model
                                           '(mock-wire-pay 0 0)))
                   (st::global-mock-calls
                    (gethash 'mock-wire-send st::*global-mocks*))))
         (errors (make-array 4 :initial-element nil))
         (threads
           (loop for index below 4
                 collect
                 (let ((index index)
                       (step (nth (mod index 2) steps)))
                   (bt:make-thread
                    (lambda ()
                      (handler-case
                          (dotimes (round rounds)
                            (st::call-with-callouts
                             (st:step-callouts step) (st:step-command step)
                             (st:make-environment)
                             (lambda ()
                               (st:execute (st:step-command step) nil))))
                        (error (condition)
                          (setf (aref errors index) condition)))))))))
    (mapc #'bt:join-thread threads)
    (is equalp #(nil nil nil nil) errors)
    (is eql (+ before (* 4 rounds))
        (st::global-mock-calls (gethash 'mock-wire-send st::*global-mocks*)))))

(define-test a-command-without-callouts-makes-an-unexpected-call
  (setf *mock-wire-real-calls* 0)
  (let* ((trace (st:execute-sequence
                 (sequence-from-buffers 'mock-wire-model '(mock-wire-peek))))
         (entry (st:execution-trace-failure trace)))
    (true entry)
    (is eq :unexpected-call (st:trace-entry-verdict entry))
    (is eql 0 *mock-wire-real-calls*)
    (is equal '(mock-wire-send)
        (st::guarded-functions (st:make-command 'mock-wire-peek '()))))
  ;; A command of a model without callouts pays nothing and mocks
  ;; nothing.
  (is equal '()
      (st::guarded-functions
       (st:make-command 'test.check.stateful.tests.queue:new '(:n 1)))))

;;; ------------------------------------------------------------------
;;; Validation when the answer generator rejects its simplest choices
;;; ------------------------------------------------------------------

(defvar *mock-picky-answers* nil
  "NIL; :NOT-FIRST when the greeting may not be the first alternative;
:NONE when no greeting is acceptable.")

(st:defmodel mock-picky-model ()
  ((greeted :initform '())))

(defmethod st:setup ((model mock-picky-model) state)
  (declare (ignore state))
  (make-instance 'mock-mailer))

(st:defcommand mock-picky-greet (mock-picky-model)
    ((address (gen:element '(:a :b))))
  (:callouts
   (greeting (send-mail st:_ address :hello)
             (gen:such-that (lambda (answer)
                              (ecase *mock-picky-answers*
                                ((nil) t)
                                (:not-first (not (eq answer :sent)))
                                (:none nil)))
                            (gen:element '(:sent :queued)))
             (:when (not (member address greeted)))))
  (:run  (send-mail (st:context) address :hello))
  (:next :greeted (adjoin address greeted)))

(define-test a-rejected-recomputation-never-keeps-the-stale-expectation
  (let* ((sequence (sequence-from-buffers 'mock-picky-model
                                          '(mock-picky-greet 0 0)
                                          '(mock-picky-greet 0)))
         (steps (st:sequence-steps sequence)))
    (is equal '(:once :never)
        (map 'list (lambda (step) (third (first (st:step-callouts step))))
             steps))
    ;; The generator rejects the empty buffer but accepts another fixed
    ;; one: the newly expected call takes that answer.
    (let* ((*mock-picky-answers* :not-first)
           (candidate (st::valid-candidate sequence (subseq steps 1))))
      (is equal '(((greeting (send-mail st:_ :a :hello) :once (:queued))))
          (map 'list #'st:step-callouts (st:sequence-steps candidate))))
    ;; It rejects everything: the candidate is invalid, and validating the
    ;; case says why.  The step never keeps "no call expected".
    (let ((*mock-picky-answers* :none))
      (false (st::valid-candidate sequence (subseq steps 1)))
      (let ((condition
              (handler-case
                  (st::validate-steps (st:sequence-initial-state sequence)
                                      (subseq steps 1))
                (st:specification-error (condition) condition))))
        (true (typep condition 'st:specification-error))
        (is eq :invalid-callouts (st:specification-error-kind condition))))))

;;; ------------------------------------------------------------------
;;; Mock objects with optional arguments; answers that cannot be signalled
;;; ------------------------------------------------------------------

(defgeneric mock-quota (mailer &optional limit unit)
  (:documentation "The quota of MAILER."))

(st:defmock mock-quota-mailer ()
  (mock-quota (mailer &optional (limit 10) unit)))

(define-test a-mock-object-hands-on-the-arguments-it-was-given
  (let ((mailer (make-instance 'mock-quota-mailer)))
    ;; An optional argument that was not supplied is no argument.
    (is equal '(:none :one :two)
        (st:with-answers ((none (mock-quota st:_) :none)
                          (one (mock-quota st:_ 5) :one)
                          (two (mock-quota st:_ 5 :mb) :two))
          (list (mock-quota mailer)
                (mock-quota mailer 5)
                (mock-quota mailer 5 :mb))))
    (fail (st:with-answers ((none (mock-quota st:_ nil) :none))
            (mock-quota mailer))
        'st:mock-failure)))

(define-test an-answer-that-cannot-be-signalled-is-the-models-fault
  ;; A class that is no condition class is refused when it is named.
  (fail (st:signals 'shop))
  (fail (st:signals nil))
  ;; A name without a class may be defined later; when the mock is to
  ;; signal it and cannot, that is a specification error, not a failure
  ;; of the system.
  (let* ((sequence (sequence-from-buffers 'shop-model '(checkout 0 0)))
         (step (svref (st:sequence-steps sequence) 0))
         (trace (st:execute-sequence
                 (st::sequence-with-steps
                  sequence
                  (list (st::update-step
                         step
                         :callouts
                         (list (list 'charge '(create-charge st:_ 1) :once
                                     (list (st:make-signalled
                                            :type 'mock-no-such-condition)))
                               '(receipt (send-mail) :never ())))))))
         (entry (st:execution-trace-failure trace)))
    (is eq :specification-error (st:trace-entry-verdict entry))
    (true (contains-p "cannot be signalled" (st:trace-entry-message entry)))
    (true (contains-p "does not name a condition class"
                      (st:trace-entry-message entry)))))

;;; ------------------------------------------------------------------
;;; Functions that cannot be mocked; names that cannot be bound
;;; ------------------------------------------------------------------

(defmacro mock-some-macro (x)
  x)

(define-test what-cannot-be-replaced-is-refused
  (flet ((refused (callouts)
           (handler-case
               (progn (macroexpand-1
                       `(st:defcommand mock-refused (shop-model) ((amount 1))
                          (:callouts ,@callouts)
                          (:run nil)))
                      nil)
             (st:command-definition-error (condition)
               (st:command-definition-error-message condition)))))
    ;; At definition time: a function of a locked package, a macro, a
    ;; special operator, a (setf f) name.
    (true (contains-p "its package COMMON-LISP is locked"
                      (refused '((now (get-universal-time) 0)))))
    (true (contains-p "it is a macro"
                      (refused '((x (mock-some-macro st:_) 0)))))
    (true (contains-p "it is a special operator"
                      (refused '((x (progn st:_) 0)))))
    (true (contains-p "named by a symbol"
                      (refused '((x ((setf shop-balance) st:_ st:_) 0))))))
  ;; ST:WITH-ANSWERS refuses the same when it is expanded.
  (fail (macroexpand-1 '(st:with-answers ((now (get-universal-time) 0))
                         (get-universal-time))))
  (fail (macroexpand-1 '(st:with-answers ((x (mock-some-macro st:_) 0)) 1)))
  ;; And at installation time, for a call that no macro saw: before
  ;; anything is touched, as a specification error.
  (let ((original #'get-universal-time))
    (fail (st::call-with-answers 'test '((now get-universal-time () (0)))
                                 #'get-universal-time)
        'st:specification-error)
    (is eq original #'get-universal-time)
    (true (plusp (get-universal-time))))
  (fail (st::call-with-answers 'test '((x mock-some-macro st:_ (0)))
                               (lambda () 1))
      'st:specification-error)
  ;; The lock of the mock tables is free afterwards.
  (is eql 2 (st:with-answers ((a (fetch-rate :a) 2)) (fetch-rate :a))))

(define-test a-redefinition-without-callouts-forgets-them
  (let ((*package* (find-package '#:test.check.stateful.tests)))
    (handler-bind ((warning #'muffle-warning))
      (eval '(st:defcommand mock-forgetful (mock-wire-model) ()
              (:callouts (a (fetch-rate :a) 1)
                         (b (fetch-fee :b) 2))
              (:run nil)
              (:weight 0)))
      (is equal '((a fetch-rate :once) (b fetch-fee :once))
          (st::command-callouts 'mock-forgetful))
      (true (member 'fetch-rate
                    (st::guarded-functions
                     (st:make-command 'mock-wire-peek '()))))
      ;; Fewer callouts, then none.
      (eval '(st:defcommand mock-forgetful (mock-wire-model) ()
              (:callouts (a (fetch-rate :a) 1))
              (:run nil)
              (:weight 0)))
      (is equal '((a fetch-rate :once)) (st::command-callouts 'mock-forgetful))
      (eval '(st:defcommand mock-forgetful (mock-wire-model) ()
              (:run nil)
              (:weight 0)))
      (is equal '() (st::command-callouts 'mock-forgetful))
      (is equal '(mock-wire-send)
          (st::guarded-functions (st:make-command 'mock-wire-peek '())))
      (is equal '() (st:callouts (make-instance 'mock-wire-model)
                                 (st:make-command 'mock-forgetful '()))))))

;;; ------------------------------------------------------------------
;;; Hand-written callouts are mocked from the first case on
;;; ------------------------------------------------------------------

(defvar *mock-gate-real-calls* 0
  "Counts the calls that reached the real MOCK-GATE.")

(declaim (notinline mock-gate) (ftype (function (t) t) mock-gate))
(defun mock-gate (request)
  "The real gate.  No test may reach it."
  (declare (ignore request))
  (incf *mock-gate-real-calls*)
  :real)

(defclass mock-gate-model (st:model)
  ())

(defclass mock-gate-pass (st:command)
  ()
  (:documentation "Calls the gate, and expects the call."))

(defclass mock-gate-sneak (st:command)
  ()
  (:documentation "Calls the gate without a callout."))

(st:register-command 'mock-gate-model 'mock-gate-pass)
(st:register-command 'mock-gate-model 'mock-gate-sneak)

(defmethod st:callouts ((state mock-gate-model) (command mock-gate-pass))
  (st:expected-calls (command)
    (passed (mock-gate st:_) (gen:return :mocked))))

(defmethod st:execute ((command mock-gate-pass) context)
  (declare (ignore context))
  (mock-gate :pass))

(defmethod st:execute ((command mock-gate-sneak) context)
  (declare (ignore context))
  (handler-case (mock-gate :sneak)
    (st:mock-failure () :refused)))

(tc:defproperty mock-gate-sequential ((cmds (st:commands 'mock-gate-model)))
  (st:run-commands cmds))

(define-test hand-written-callouts-are-mocked-before-they-are-first-drawn
  ;; The functions of an ST:EXPECTED-CALLS form are known before the
  ;; callouts of any step were generated: a case that starts with the
  ;; command without callouts must not reach the real function.
  (st::note-callouts-changed)
  (setf *mock-gate-real-calls* 0)
  (let ((st::*command-callouts* (make-hash-table :test 'eq)))
    (is equal '(mock-gate)
        (st::guarded-functions (st:make-command 'mock-gate-sneak '())))
    (let ((trace (st:execute-sequence
                  (sequence-from-buffers 'mock-gate-model
                                         '(mock-gate-sneak)))))
      (is eq :unexpected-call
          (st:trace-entry-verdict (st:execution-trace-failure trace)))))
  (is eql 0 *mock-gate-real-calls*)
  (loop for seed from 1 to 6
        do (false (tc:result-passed-p
                   (quiet-check 'mock-gate-sequential :seed seed :cases 30))))
  (is eql 0 *mock-gate-real-calls*))

(define-test registering-a-command-changes-what-a-model-mocks
  (is equal '(mock-gate)
      (st::guarded-functions (st:make-command 'mock-gate-sneak '())))
  (unwind-protect
       (progn
         (st:unregister-command 'mock-gate-model 'mock-gate-pass)
         (is equal '()
             (st::guarded-functions (st:make-command 'mock-gate-sneak '()))))
    (st:register-command 'mock-gate-model 'mock-gate-pass))
  (is equal '(mock-gate)
      (st::guarded-functions (st:make-command 'mock-gate-sneak '()))))

;;; A callouts method that cannot be asked ahead: the model names the
;;; functions.

(defclass mock-gate-opaque-model (st:model)
  ((open :initarg :open :initform t)))

(defclass mock-gate-opaque-pass (st:command)
  ())

(defclass mock-gate-opaque-sneak (mock-gate-sneak)
  ())

(st:register-command 'mock-gate-opaque-model 'mock-gate-opaque-pass)
(st:register-command 'mock-gate-opaque-model 'mock-gate-opaque-sneak)

(defmethod st:callouts ((state mock-gate-opaque-model)
                        (command mock-gate-opaque-pass))
  ;; Reads the state first, and builds the entries by hand.
  (when (slot-value state 'open)
    (gen:return (list (list 'passed (list 'mock-gate 'st:_) :once
                            (list :mocked))))))

(defmethod st:execute ((command mock-gate-opaque-pass) context)
  (declare (ignore context))
  (mock-gate :pass))

(defmethod st:mocked-functions ((model mock-gate-opaque-model))
  '(mock-gate))

(define-test a-model-names-the-functions-it-mocks
  (setf *mock-gate-real-calls* 0)
  (is equal '(mock-gate)
      (st::guarded-functions (st:make-command 'mock-gate-opaque-sneak '())))
  (let ((trace (st:execute-sequence
                (sequence-from-buffers 'mock-gate-opaque-model
                                       '(mock-gate-opaque-sneak)))))
    (is eq :unexpected-call
        (st:trace-entry-verdict (st:execution-trace-failure trace))))
  (let ((trace (st:execute-sequence
                (sequence-from-buffers 'mock-gate-opaque-model
                                       '(mock-gate-opaque-pass)))))
    (true (st:execution-trace-passed-p trace))
    (is equal '(:mocked)
        (mapcar #'st:trace-entry-result (st:execution-trace-entries trace))))
  (is eql 0 *mock-gate-real-calls*)
  ;; The default: a model names nothing.
  (is equal '() (st:mocked-functions (st:model-prototype 'shop-model))))

;;; ------------------------------------------------------------------
;;; An answer that is no generator follows the arguments
;;; ------------------------------------------------------------------

(st:defmodel mock-double-model ()
  ())

(st:defcommand mock-double-pay (mock-double-model)
    ((amount (gen:integer 1 100)))
  (:callouts
   (charge (mock-gate amount) (* 2 amount))
   (stamps (mock-gate :stamp) (list amount) (:times 2))
   (note (mock-gate :note) (gen:element '(:a :b))))
  (:run  (list (mock-gate amount) (mock-gate :stamp) (mock-gate :stamp)
               (mock-gate :note)))
  (:post (tc:is= (list (* 2 amount) (list amount) (list amount) note)
                 result)))

(tc:defproperty mock-double-sequential
    ((cmds (st:commands 'mock-double-model)))
  (st:run-commands cmds))

(define-test a-constant-answer-is-computed-from-the-current-arguments
  ;; The step held the answers for an amount of 52; with an amount of 7,
  ;; as after shrinking or ST:USE-ARGUMENTS, the constant answers are
  ;; those of 7, and the generated one is kept.
  (let ((held '((charge (mock-gate 52) :once (104))
                (stamps (mock-gate :stamp) :times ((52) (52)))
                (note (mock-gate :note) :once (:b)))))
    (is equal '((charge (mock-gate 7) :once (14))
                (stamps (mock-gate :stamp) :times ((7) (7)))
                (note (mock-gate :note) :once (:b)))
        (st::validated-callouts (make-instance 'mock-double-model)
                                (st:make-command 'mock-double-pay
                                                 '(:amount 7))
                                held))
    ;; Unchanged arguments keep the very list.
    (is eq held
        (st::validated-callouts (make-instance 'mock-double-model)
                                (st:make-command 'mock-double-pay
                                                 '(:amount 52))
                                held)))
  ;; Shrinking the amount never leaves a stale answer behind: the model's
  ;; postcondition, which computes the answer anew, holds in every case.
  (true (tc:result-passed-p
         (quiet-check 'mock-double-sequential :seed 1 :cases 100))))

;;; ------------------------------------------------------------------
;;; A variable that only a callout mentions
;;; ------------------------------------------------------------------

(defvar *mock-latch-counter* 0)

(st:defmodel mock-latch-model ()
  ((handle :initform nil)))

(defmethod st:setup ((model mock-latch-model) state)
  (declare (ignore state))
  (setf *mock-latch-counter* 0)
  nil)

(st:defcommand mock-latch-open (mock-latch-model) ()
  (:pre  (null handle))
  (:run  (list :handle (incf *mock-latch-counter*)))
  (:next :handle result))

(st:defcommand mock-latch-ping (mock-latch-model) ()
  (:pre  handle)
  (:callouts (sent (mock-gate handle) :ok))
  (:run  (mock-gate (list :handle *mock-latch-counter*))))

(define-test a-variable-that-only-a-callout-mentions-is-bound-in-the-printed-case
  (let* ((*package* (find-package '#:test.check.stateful.tests))
         (sequence (sequence-from-buffers 'mock-latch-model
                                          '(mock-latch-open)
                                          '(mock-latch-ping)))
         (text (with-output-to-string (stream)
                 (st:write-sequence-form sequence stream))))
    (false (contains-p "#<" text))
    (true (contains-p "(let* ((v1 (mock-latch-open)))" text))
    (true (contains-p (as-printed (format nil "(st:with-answers ((sent (mock-gate v1) ~
:ok)) (mock-latch-ping))"))
                      text))
    ;; The text reads, and the form runs as it stands.
    (is eq :ok (st:with-context (mock-latch-model)
                 (eval (read-from-string text))))))

;;; ------------------------------------------------------------------
;;; Definitions that are refused
;;; ------------------------------------------------------------------

(define-test malformed-callouts-are-refused
  (flet ((refused (callouts &optional (arguments '((amount 1))))
           (handler-case
               (progn (macroexpand-1
                       `(st:defcommand refused-callouts (shop-model) ,arguments
                          (:callouts ,@callouts)
                          (:run nil)))
                      nil)
             (st:command-definition-error (condition)
               (st:command-definition-error-message condition)))))
    (true (refused '((charge))))
    (true (refused '((charge create-charge :ok))))
    (true (refused '((charge (create-charge st:_) :ok (:unless t)))))
    (true (refused '((charge (create-charge st:_) :ok (:when t) (:when t)))))
    (true (refused '((charge (create-charge st:_) :ok)
                     (charge (create-charge st:_) :ok))))
    (true (refused '((charge (create-charge &rest st:_ st:_) :ok))))
    ;; A name that cannot be bound to the answer.
    (true (contains-p "cannot name a callout"
                      (refused '((:charge (create-charge st:_) :ok)))))
    (true (contains-p "cannot name a callout"
                      (refused '((t (create-charge st:_) :ok)))))
    (true (contains-p "cannot name a callout"
                      (refused '((pi (create-charge st:_) :ok)))))
    ;; Nothing is shadowed silently (5.3).
    (true (contains-p "argument and a callout named AMOUNT"
                      (refused '((amount (create-charge st:_) :ok)))))
    (true (contains-p "name of a slot"
                      (refused '((booked (create-charge st:_) :ok)))))
    (true (contains-p "named RESULT"
                      (refused '((result (create-charge st:_) :ok)))))
    (false (refused '((charge (create-charge st:_ &rest st:_) :ok
                       (:when t) (:times 2))))))
  ;; A generator that yields something else is a specification error.
  (fail (st::validated-callouts (make-instance 'shop-model)
                                (st:make-command 'checkout '(:amount 1))
                                '((not an entry)))
      'st:specification-error))
