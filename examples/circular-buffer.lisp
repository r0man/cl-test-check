;;;; circular-buffer.lisp --- a bounded queue tested against a model
;;;;
;;;; The first worked example of the manual (doc/test-check.texi): John
;;;; Hughes's circular buffer from "Testing the Hard Stuff and Staying
;;;; Sane", with its three bugs, and a sequential model written with
;;;; ST:DEFMODEL and ST:DEFCOMMAND.
;;;;
;;;; Load it after the system "test-check/stateful":
;;;;
;;;;   (asdf:load-system "test-check/stateful")
;;;;   (load "examples/circular-buffer.lisp")
;;;;   (in-package #:test.check.examples.circular-buffer)
;;;;
;;;;   (tc:check 'queue-sequential)                     ; passes
;;;;   (let ((*bug* :size-modulo-capacity))
;;;;     (tc:check 'queue-sequential :seed 1))          ; fails, 3 commands

(defpackage #:test.check.examples.circular-buffer
  (:use #:common-lisp)
  ;; GET names a command below, and a command names a class and a function,
  ;; so the symbol must not be CL:GET.
  (:shadow #:get)
  (:local-nicknames (#:tc #:test.check)
                    (#:gen #:test.check.generators)
                    (#:st #:test.check.stateful))
  (:export #:*bug* #:queue #:new #:put #:get #:size #:queue-sequential))

(in-package #:test.check.examples.circular-buffer)

;;; ------------------------------------------------------------------
;;; The system under test
;;; ------------------------------------------------------------------

(defvar *bug* nil
  "Which bug the buffer has; NIL for the correct one.

:SIZE-MODULO-CAPACITY  MAKE-BUFFER allocates N cells instead of N + 1, so
                       a full buffer looks empty.
:NEGATIVE-REMAINDER    BUFFER-SIZE takes the remainder as C's % does,
                       which is negative once the input index has wrapped.
:ABSOLUTE-VALUE        BUFFER-SIZE repairs that with ABS, which is wrong
                       for most negative differences.")

(defstruct (buffer (:constructor %make-buffer (cells count)))
  "A bounded queue of integers in a ring of COUNT cells."
  (cells nil :type simple-vector)
  (input 0 :type fixnum)
  (output 0 :type fixnum)
  (count 0 :type fixnum))

(defun make-buffer (n)
  "An empty buffer with room for N elements."
  (let ((count (if (eq *bug* :size-modulo-capacity) n (1+ n))))
    (%make-buffer (make-array count :initial-element 0) count)))

(defun buffer-put (buffer x)
  "Add X at the end of BUFFER and return X.  Does not check for overflow."
  (setf (svref (buffer-cells buffer) (buffer-input buffer)) x
        (buffer-input buffer) (mod (1+ (buffer-input buffer))
                                   (buffer-count buffer)))
  x)

(defun buffer-get (buffer)
  "Remove the first element of BUFFER and return it.  Does not check for
underflow."
  (prog1 (svref (buffer-cells buffer) (buffer-output buffer))
    (setf (buffer-output buffer) (mod (1+ (buffer-output buffer))
                                      (buffer-count buffer)))))

(defun buffer-size (buffer)
  "The number of elements in BUFFER."
  (let ((difference (- (buffer-input buffer) (buffer-output buffer)))
        (count (buffer-count buffer)))
    (case *bug*
      (:negative-remainder (rem difference count))
      (:absolute-value (rem (abs difference) count))
      (t (mod difference count)))))

;;; ------------------------------------------------------------------
;;; The model
;;; ------------------------------------------------------------------

;;; A model state is a pure value.  PTR holds the buffer the system made,
;;; CAPACITY its capacity and ITEMS what it should contain, oldest first.

(st:defmodel queue ()
  ((ptr :initform nil)
   (capacity :initform 0)
   (items :initform '())))

;;; NEW runs once, while there is no buffer yet.  In :NEXT, RESULT is the
;;; value MAKE-BUFFER returned; while a case is generated it is a variable
;;; that stands for that value, so :NEXT stores it and does not look at it.

(st:defcommand new (queue) ((n (gen:integer 1 4)))
  (:pre  (null ptr))
  (:run  (make-buffer n))
  (:next :ptr result :capacity n :items '()))

;;; The argument form PTR is no generator: its value, the buffer that NEW
;;; stored in the model, is passed as it is.

(st:defcommand put (queue) ((q ptr) (x (gen:integer 0 9)))
  (:pre  (and ptr (< (length items) capacity)))
  (:run  (buffer-put q x))
  (:next :items (append items (list x)))
  (:post (tc:is= x result)))

(st:defcommand get (queue) ((q ptr))
  (:pre  (and ptr items t))
  (:run  (buffer-get q))
  (:next :items (rest items))
  (:post (tc:is= (first items) result)))

(st:defcommand size (queue) ((q ptr))
  (:pre  (and ptr t))
  (:run  (buffer-size q))
  (:post (tc:is= (length items) result)))

;;; ------------------------------------------------------------------
;;; The property
;;; ------------------------------------------------------------------

(tc:defproperty queue-sequential ((cmds (st:commands 'queue)))
  (st:run-commands cmds))
