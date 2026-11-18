;;;; dispenser.lisp --- the ticket dispenser, racy and locked
;;;;
;;;; A system under test for the library's own suite (PLAN 8, phase 6).
;;;; It does not depend on the library.

(defpackage #:test.check.fixtures.dispenser
  (:use #:common-lisp)
  (:export #:dispenser
           #:locked-dispenser
           #:make-dispenser
           #:take-ticket
           #:reset-dispenser
           #:*between-read-and-write*))

(in-package #:test.check.fixtures.dispenser)

(defvar *between-read-and-write* 'bordeaux-threads:thread-yield
  "A function of no arguments that the unsynchronised dispenser calls
between reading its counter and writing it back.  The default yields the
processor to widen the race; a test can put a deterministic interleaving
here.  Worker threads see the global value only: a LET binding made by the
thread that starts them does not reach them, so set it with SETF for a
threaded test.")

(defclass dispenser ()
  ((last-ticket :initform 0 :accessor last-ticket))
  (:documentation
   "A ticket dispenser without synchronisation: two threads that take a
ticket at the same time can be handed the same number."))

(defclass locked-dispenser (dispenser)
  ((lock :initform (bordeaux-threads:make-lock "dispenser") :reader lock))
  (:documentation "A ticket dispenser that takes a lock around each call."))

(defun make-dispenser (&key locked)
  "Return a new dispenser; a correctly locked one when LOCKED is true."
  (make-instance (if locked 'locked-dispenser 'dispenser)))

(defgeneric take-ticket (dispenser)
  (:documentation
   "Return the next ticket number: 1 for the first call, then 2, and so
on.")
  (:method ((dispenser dispenser))
    (let ((ticket (1+ (last-ticket dispenser))))
      (funcall *between-read-and-write*)
      (setf (last-ticket dispenser) ticket)))
  (:method :around ((dispenser locked-dispenser))
    (bordeaux-threads:with-lock-held ((lock dispenser))
      (call-next-method))))

(defgeneric reset-dispenser (dispenser)
  (:documentation "Start numbering from 1 again.  Returns NIL.")
  (:method ((dispenser dispenser))
    (setf (last-ticket dispenser) 0)
    nil)
  (:method :around ((dispenser locked-dispenser))
    (bordeaux-threads:with-lock-held ((lock dispenser))
      (call-next-method))))
