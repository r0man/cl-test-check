;;;; models.lisp --- small models the tests of the stateful layer share
;;;;
;;;; Written with plain CLOS, as a user without ST:DEFCOMMAND would.

(in-package #:test.check.stateful.tests)

;;; The ticket dispenser: TAKE returns the next number.

(defclass counter (st:model)
  ((count :initarg :count :initform 0 :reader counter-count)))

(defclass take (st:command) ())
(defclass reset (st:command) ())

(st:register-command 'counter 'take :weight 3)
(st:register-command 'counter 'reset)

(defmethod st:next-state ((state counter) (command take) result)
  (declare (ignore result))
  (st:update state :count (1+ (counter-count state))))

(defmethod st:postcondition and ((state counter) (command take) result)
  (eql result (1+ (counter-count state))))

(defmethod st:next-state ((state counter) (command reset) result)
  (declare (ignore result))
  (st:update state :count 0))

;;; Hughes's queue.

(defclass queue (st:model)
  ((ptr :initform nil :reader queue-ptr)
   (capacity :initform 0 :reader queue-capacity)
   (items :initform '() :reader queue-items)))

(defclass q-new (st:command) ((n :initarg :n :reader arg-n)))
(defclass q-put (st:command) ((q :initarg :q :reader arg-q)
                              (x :initarg :x :reader arg-x)))
(defclass q-get (st:command) ((q :initarg :q :reader arg-q)))
(defclass q-size (st:command) ((q :initarg :q :reader arg-q)))

(st:register-command 'queue 'q-new)
(st:register-command 'queue 'q-put :weight 4)
(st:register-command 'queue 'q-get :weight 2)
(st:register-command 'queue 'q-size)

(defmethod st:precondition and ((state queue) (command q-new))
  (null (queue-ptr state)))

(defmethod st:next-state ((state queue) (command q-new) result)
  (st:update state :ptr result :capacity (arg-n command) :items '()))

(defmethod st:precondition and ((state queue) (command q-put))
  (and (queue-ptr state)
       (< (length (queue-items state)) (queue-capacity state))))

(defmethod st:next-state ((state queue) (command q-put) result)
  (declare (ignore result))
  (st:update state :items (append (queue-items state)
                                  (list (arg-x command)))))

(defmethod st:postcondition and ((state queue) (command q-put) result)
  (eql result (arg-x command)))

(defmethod st:precondition and ((state queue) (command q-get))
  (and (queue-ptr state) (queue-items state) t))

(defmethod st:next-state ((state queue) (command q-get) result)
  (declare (ignore result))
  (st:update state :items (rest (queue-items state))))

(defmethod st:postcondition and ((state queue) (command q-get) result)
  (eql result (first (queue-items state))))

(defmethod st:precondition and ((state queue) (command q-size))
  (and (queue-ptr state) t))

(defmethod st:postcondition and ((state queue) (command q-size) result)
  (eql result (length (queue-items state))))

;;; Helpers.

(declaim (notinline opaque))
(defun opaque (object)
  "OBJECT, with its type hidden from the compiler."
  object)

(defun make-test-step (id name &rest arguments)
  "The step numbered ID that runs the command NAME on ARGUMENTS."
  (st:make-step (st:make-var id) (st:make-command name arguments)))

(defun step-ids (steps)
  (map 'list (lambda (step) (st:var-id (st:step-var step))) steps))

(defun signals-specification-error (kind thunk)
  "True when THUNK signals a specification error of KIND."
  (handler-case (progn (funcall thunk) nil)
    (st:specification-error (condition)
      (eq kind (st:specification-error-kind condition)))))
