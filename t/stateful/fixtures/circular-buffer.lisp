;;;; circular-buffer.lisp --- John Hughes's circular buffer, with its bugs
;;;;
;;;; A system under test for the library's own suite (PLAN 8).  It is the
;;;; C queue of "Testing the Hard Stuff and Staying Sane", transcribed, and
;;;; does not depend on the library.

(defpackage #:test.check.fixtures.circular-buffer
  (:use #:common-lisp)
  (:export #:*bug*
           #:*bugs*
           #:queue
           #:q-new
           #:q-put
           #:q-get
           #:q-size))

(in-package #:test.check.fixtures.circular-buffer)

(defparameter *bugs*
  '(:size-modulo-capacity :negative-remainder :absolute-value)
  "The bugs *BUG* selects, in the order the talk meets them.")

(defvar *bug* nil
  "Which bug the queue has; NIL for the correct queue.

:SIZE-MODULO-CAPACITY  Q-NEW allocates N cells instead of N + 1, so the
                       size is counted modulo the capacity and a full queue
                       looks empty:  (q-new 1) (q-put q 0) (q-size q) => 0.
:NEGATIVE-REMAINDER    Q-SIZE takes the remainder as C's % does, which is
                       negative once the input index has wrapped around.
:ABSOLUTE-VALUE        Q-SIZE repairs that with ABS, which is wrong
                       whenever the difference was negative and not half
                       the cell count.

The variable is read by Q-NEW and Q-SIZE in the calling thread.")

(defstruct (queue (:constructor make-queue (buffer size)))
  "A bounded queue of integers in a ring of SIZE cells."
  (buffer nil :type simple-vector)
  (input 0 :type fixnum)
  (output 0 :type fixnum)
  (size 0 :type fixnum))

(defun q-new (n)
  "Return an empty queue with room for N elements, N at least 1.  Like
the C original, a queue made with N = 0 is not usable; under
:SIZE-MODULO-CAPACITY its Q-SIZE divides by zero."
  (let ((cells (if (eq *bug* :size-modulo-capacity) n (1+ n))))
    (make-queue (make-array cells :initial-element 0) cells)))

(defun q-put (queue x)
  "Add X at the end of QUEUE and return X.  Like the C original, it does
not check for overflow; the model's precondition keeps callers honest."
  (setf (svref (queue-buffer queue) (queue-input queue)) x
        (queue-input queue) (mod (1+ (queue-input queue)) (queue-size queue)))
  x)

(defun q-get (queue)
  "Remove the first element of QUEUE and return it.  It does not check for
underflow."
  (prog1 (svref (queue-buffer queue) (queue-output queue))
    (setf (queue-output queue)
          (mod (1+ (queue-output queue)) (queue-size queue)))))

(defun q-size (queue)
  "The number of elements in QUEUE."
  (let ((difference (- (queue-input queue) (queue-output queue)))
        (size (queue-size queue)))
    (case *bug*
      (:negative-remainder (rem difference size))
      (:absolute-value (rem (abs difference) size))
      (t (mod difference size)))))
