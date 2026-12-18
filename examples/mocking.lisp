;;;; mocking.lisp --- a command whose external calls are mocked
;;;;
;;;; The third worked example of the manual (doc/test-check.texi): a shop
;;;; whose checkout calls a payment gateway and a mailer.  Neither exists in
;;;; the test.  The model says which calls a checkout is expected to make
;;;; and generates their answers, a gateway timeout among them.
;;;;
;;;; The two services show the two ways a mock is installed:
;;;;
;;;; - CREATE-CHARGE is an ordinary function.  Its global definition is
;;;;   replaced while a command runs and restored afterwards.
;;;; - SEND-MAIL is a generic function.  ST:DEFMOCK defines a class of mock
;;;;   mailers with a method on it, and ST:SETUP hands the shop an instance;
;;;;   nothing global is replaced.
;;;;
;;;; Load it after the system "test-check/stateful":
;;;;
;;;;   (asdf:load-system "test-check/stateful")
;;;;   (load "examples/mocking.lisp")
;;;;   (in-package #:test.check.examples.mocking)
;;;;
;;;;   (tc:check 'shop-sequential)                      ; passes
;;;;   (let ((*bug* :charge-on-timeout))
;;;;     (tc:check 'shop-sequential :seed 1 :cases 500)) ; fails, 2 commands

(defpackage #:test.check.examples.mocking
  (:use #:common-lisp)
  (:local-nicknames (#:tc #:test.check)
                    (#:gen #:test.check.generators)
                    (#:st #:test.check.stateful))
  (:export #:*bug* #:shop-model #:checkout #:balance #:shop-sequential))

(in-package #:test.check.examples.mocking)

;;; ------------------------------------------------------------------
;;; The external services
;;; ------------------------------------------------------------------

(define-condition gateway-timeout (error)
  ()
  (:documentation "The payment gateway did not answer."))

;;; A function that is mocked by replacing its global definition must not
;;; be inlined into its callers.  This stand-in only signals, from which the
;;; compiler would conclude that it never returns; the FTYPE declaration
;;; says that it may, as the mock does.
(declaim (notinline create-charge)
         (ftype (function (t t) t) create-charge))
(defun create-charge (account amount)
  "Charge AMOUNT to ACCOUNT at the payment gateway.  No test may get here."
  (error "The real payment gateway was called: ~S ~S." account amount))

(defgeneric send-mail (mailer address text)
  (:documentation "Send TEXT to ADDRESS through MAILER."))

(st:defmock mock-mailer ()
  "A mailer that answers from the callouts of the running step."
  (send-mail (mailer address text)))

;;; ------------------------------------------------------------------
;;; The system under test
;;; ------------------------------------------------------------------

(defvar *bug* nil
  "Which bug the shop has; NIL for the correct one.

:CHARGE-ON-TIMEOUT  a charge that timed out is booked all the same
:NO-RECEIPT         no receipt is mailed
:DOUBLE-RECEIPT     the receipt is mailed twice
:WRONG-AMOUNT       the gateway is asked for one more than the amount")

(defstruct (shop (:constructor make-shop (mailer)))
  "A shop that books what it charged and mails receipts through MAILER."
  mailer
  (balance 0))

(defun shop-checkout (shop amount)
  "Charge AMOUNT, book it and mail a receipt.  Returns :PAID, or :DECLINED
when the gateway timed out."
  (handler-case
      (progn
        (create-charge :shop (if (eq *bug* :wrong-amount) (1+ amount) amount))
        (incf (shop-balance shop) amount)
        (unless (eq *bug* :no-receipt)
          (send-mail (shop-mailer shop) :customer amount))
        (when (eq *bug* :double-receipt)
          (send-mail (shop-mailer shop) :customer amount))
        :paid)
    (gateway-timeout ()
      (when (eq *bug* :charge-on-timeout)
        (incf (shop-balance shop) amount))
      :declined)))

;;; ------------------------------------------------------------------
;;; The model
;;; ------------------------------------------------------------------

(st:defmodel shop-model ()
  ((booked :initform 0)))

;;; The context is the shop, built around a mock mailer.

(defmethod st:setup ((model shop-model) state)
  (declare (ignore state))
  (make-shop (make-instance 'mock-mailer)))

;;; A checkout is expected to call the gateway once, with any account
;;; (ST:_) and this amount.  The answer is generated with the step: usually
;;; :OK, sometimes a timeout.  The receipt is expected only when the charge
;;; succeeded.  CHARGE and RECEIPT are bound to the answers in :NEXT and
;;; :POST; being generated, they are real values in every phase, so :NEXT
;;; may branch on them, which it may never do on RESULT.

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

(st:defcommand balance (shop-model) ()
  (:run  (shop-balance (st:context)))
  (:post (tc:is= booked result)))

;;; ------------------------------------------------------------------
;;; The property
;;; ------------------------------------------------------------------

(tc:defproperty shop-sequential ((cmds (st:commands 'shop-model)))
  (st:run-commands cmds))
