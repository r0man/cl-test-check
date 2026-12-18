;;;; ticket-dispenser.lisp --- a race condition found by a parallel property
;;;;
;;;; The second worked example of the manual (doc/test-check.texi): a
;;;; ticket dispenser whose TAKE-TICKET reads a counter and writes it back
;;;; without a lock.  One model serves a sequential property, which
;;;; passes, and a parallel property, which finds two threads that were
;;;; handed the same ticket.
;;;;
;;;; Load it after the system "test-check/stateful":
;;;;
;;;;   (asdf:load-system "test-check/stateful")
;;;;   (load "examples/ticket-dispenser.lisp")
;;;;   (in-package #:test.check.examples.ticket-dispenser)
;;;;
;;;;   (tc:check 'tickets-sequential)          ; passes
;;;;   (tc:check 'tickets-parallel)            ; fails: no valid interleaving
;;;;   (let ((*locked* t))
;;;;     (tc:check 'tickets-parallel))         ; passes

(defpackage #:test.check.examples.ticket-dispenser
  (:use #:common-lisp)
  (:local-nicknames (#:tc #:test.check)
                    (#:gen #:test.check.generators)
                    (#:st #:test.check.stateful)
                    (#:bt #:bordeaux-threads))
  (:export #:*locked* #:tickets #:take #:reset
           #:tickets-sequential #:tickets-parallel))

(in-package #:test.check.examples.ticket-dispenser)

;;; ------------------------------------------------------------------
;;; The system under test
;;; ------------------------------------------------------------------

(defclass dispenser ()
  ((last-ticket :initform 0 :accessor last-ticket)
   (lock :initform nil :initarg :lock :reader dispenser-lock))
  (:documentation
   "A ticket dispenser.  Without a lock, two threads that take a ticket at
the same time can be handed the same number."))

(defmacro with-dispenser-lock ((dispenser) &body body)
  "Evaluate BODY holding the lock of DISPENSER, when it has one."
  (let ((thunk (gensym "THUNK")) (lock (gensym "LOCK")))
    `(let ((,lock (dispenser-lock ,dispenser))
           (,thunk (lambda () ,@body)))
       (if ,lock
           (bt:with-lock-held (,lock) (funcall ,thunk))
           (funcall ,thunk)))))

(defun take-ticket (dispenser)
  "The next ticket number: 1 for the first call, then 2, and so on."
  (with-dispenser-lock (dispenser)
    (let ((ticket (1+ (last-ticket dispenser))))
      ;; Yielding between the read and the write widens the race, so that
      ;; it shows on every machine.  The bug is there without it.
      (bt:thread-yield)
      (setf (last-ticket dispenser) ticket))))

(defun reset-dispenser (dispenser)
  "Start numbering from 1 again.  Returns NIL."
  (with-dispenser-lock (dispenser)
    (setf (last-ticket dispenser) 0)
    nil))

;;; ------------------------------------------------------------------
;;; The model
;;; ------------------------------------------------------------------

(defvar *locked* nil
  "When true, the dispenser under test takes a lock around each call.")

(st:defmodel tickets ()
  ((last :initform 0)))

;;; The context of an execution is the real dispenser.  SETUP runs in the
;;; thread of the property, once for every execution of a case, so it may
;;; read the special variable; the worker threads of a parallel run see
;;; global values only.

(defmethod st:setup ((model tickets) state)
  (declare (ignore state))
  (make-instance 'dispenser
                 :lock (and *locked* (bt:make-lock "dispenser"))))

;;; A command sees no model state when it runs (a parallel branch has
;;; none), only its arguments and the context.

(st:defcommand take (tickets) ()
  (:weight 4)
  (:run  (take-ticket (st:context)))
  (:next :last (1+ last))
  (:post (tc:is= (1+ last) result)))

(st:defcommand reset (tickets) ()
  (:run  (reset-dispenser (st:context)))
  (:next :last 0))

;;; ------------------------------------------------------------------
;;; The properties
;;; ------------------------------------------------------------------

(tc:defproperty tickets-sequential ((cmds (st:commands 'tickets)))
  (st:run-commands cmds))

(tc:defproperty tickets-parallel ((cmds (st:parallel-commands 'tickets)))
  (st:run-parallel-commands cmds))
