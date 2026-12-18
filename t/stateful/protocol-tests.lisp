;;;; protocol-tests.lisp --- the model and command protocol

(in-package #:test.check.stateful.tests)

;;; Classes used by these tests only.

(defclass sub-counter (counter) ())

(defclass audited (st:model)
  ((log :initform '() :initarg :log :reader audited-log)))
(defclass audit (st:command) ())
(st:register-command 'audited 'audit :weight 5)

(defclass audited-counter (sub-counter audited) ())

(defclass bare-model (st:model) ())
(defclass bare-command (st:command) ())

;;; Prototypes and defaults

(define-test prototypes
  (of-type counter (st:model-prototype 'counter))
  (is eq (st:model-prototype 'counter)
      (st:model-prototype (find-class 'counter)))
  (is eq (st:model-prototype 'counter)
      (st:model-prototype (make-instance 'counter)))
  (of-type take (st:command-prototype 'take))
  (true (signals-specification-error
         :unknown-class (lambda () (st:model-prototype 'no-such-class))))
  (true (signals-specification-error
         :invalid-class (lambda () (st:model-prototype 'take))))
  (true (signals-specification-error
         :invalid-class (lambda () (st:command-prototype 'counter)))))

(define-test initial-state
  (let ((state (st:initial-state (st:model-prototype 'counter))))
    (of-type counter state)
    (is = 0 (counter-count state))
    (isnt eq state (st:model-prototype 'counter)))
  ;; Inherited by a subclass, and it makes an instance of the subclass.
  (of-type sub-counter (st:initial-state (st:model-prototype 'sub-counter))))

(define-test defaults
  (let ((state (make-instance 'bare-model))
        (command (make-instance 'bare-command)))
    (true (st:precondition state command))
    (true (st:postcondition state command 42))
    (true (st:invariant state))
    (is eq state (st:next-state state command 42))
    (false (st:expected-condition-p state command
                                    (make-condition 'simple-error)))
    (is equal '() (st:arguments state (st:command-prototype 'bare-command)))
    (is equal '() (st:callouts state command))
    (is eql nil (st:setup (st:model-prototype 'bare-model) state))
    (is eql nil (st:cleanup (st:model-prototype 'bare-model) nil))
    (is eql 7 (st:call-in-worker nil (lambda () 7)))
    (true (signals-specification-error
           :no-execute (lambda () (st:execute command nil))))))

;;; AND method combination

(defclass limited (st:model)
  ((limit :initarg :limit :initform 2 :reader limit)))
(defclass limited-counter (counter limited) ())

(defmethod st:precondition and ((state limited) (command take))
  (< (counter-count state) (limit state)))

(defmethod st:precondition and ((state counter) (command take))
  (>= (counter-count state) 0))

(defmethod st:invariant and ((state limited))
  (<= (counter-count state) (limit state)))

(define-test and-combination
  (let ((take (make-instance 'take)))
    ;; Both the mixin's and the model's method must hold.
    (true (st:precondition (make-instance 'limited-counter :count 1) take))
    (false (st:precondition (make-instance 'limited-counter :count 2) take))
    (false (st:precondition (make-instance 'limited-counter :count -1) take))
    ;; The mixin does not constrain other commands.
    (true (st:precondition (make-instance 'limited-counter :count 2)
                           (make-instance 'reset)))
    (true (st:invariant (make-instance 'limited-counter :count 2)))
    (false (st:invariant (make-instance 'limited-counter :count 3)))))

(defvar *trace* '())

(defmethod st:precondition :around ((state limited-counter) (command reset))
  (push :around *trace*)
  (call-next-method))

(define-test around-methods
  (let ((*trace* '()))
    (true (st:precondition (make-instance 'limited-counter)
                           (make-instance 'reset)))
    (is equal '(:around) *trace*)))

(define-test unqualified-methods-are-rejected
  ;; The AND method combination admits no unqualified primary method.  The
  ;; library refuses one when it is defined, with an error that shows the
  ;; qualified form, and the method is not added.
  (flet ((unqualified (function &rest classes)
           (find-method function '() (mapcar #'find-class classes) nil)))
    (unwind-protect
         (progn
           (fail (eval '(defmethod st:precondition ((state bare-model)
                                                    (command bare-command))
                         nil))
               'st:specification-error)
           (fail (eval '(defmethod st:postcondition ((state bare-model)
                                                     (command bare-command)
                                                     result)
                         (declare (ignore result))
                         nil))
               'st:specification-error)
           (fail (eval '(defmethod st:invariant ((state bare-model))
                         nil))
               'st:specification-error)
           (fail (eval '(defmethod st:precondition or ((state bare-model)
                                                       (command bare-command))
                         nil))
               'st:specification-error)
           (false (unqualified #'st:precondition 'bare-model 'bare-command))
           (false (unqualified #'st:postcondition 'bare-model 'bare-command 't))
           (false (unqualified #'st:invariant 'bare-model))
           (true (search "precondition and (...)"
                         (handler-case
                             (eval '(defmethod st:precondition
                                     ((state bare-model)
                                      (command bare-command))
                                     nil))
                           (st:specification-error (condition)
                             (string-downcase
                              (princ-to-string condition)))))))
      (dolist (method (list (unqualified #'st:precondition
                                         'bare-model 'bare-command)
                            (unqualified #'st:postcondition
                                         'bare-model 'bare-command 't)
                            (unqualified #'st:invariant 'bare-model)))
        (when method
          (remove-method (closer-mop:method-generic-function method)
                         method))))
    (true (st:precondition (make-instance 'bare-model)
                           (make-instance 'bare-command)))
    (true (st:postcondition (make-instance 'bare-model)
                            (make-instance 'bare-command) 1))
    (true (st:invariant (make-instance 'bare-model)))))

;;; Registration

(define-test registration
  (is equal '((take . 3) (reset . 1)) (st:registered-commands 'counter))
  (is equal '((take . 3) (reset . 1))
      (st:registered-commands (make-instance 'counter)))
  (is eql 3 (st:registered-weight 'counter 'take))
  (is eql 3 (st:registered-weight (make-instance 'counter)
                                  (make-instance 'take)))
  (is eql nil (st:registered-weight 'counter 'audit))
  (is equal '() (st:registered-commands 'bare-model)))

(define-test registration-inheritance
  ;; A subclass inherits; a mixin contributes its own commands.
  (is equal '((take . 3) (reset . 1)) (st:registered-commands 'sub-counter))
  (is equal '(audit take reset)
      (mapcar #'car (st:registered-commands 'audited-counter)))
  (unwind-protect
       (progn
         ;; Re-weighting in a subclass keeps the position and leaves the
         ;; superclass alone.
         (st:register-command 'sub-counter 'take :weight 7)
         (is equal '((take . 7) (reset . 1))
             (st:registered-commands 'sub-counter))
         (is equal '((take . 3) (reset . 1)) (st:registered-commands 'counter))
         (is eql 7 (st:registered-weight 'audited-counter 'take))
         ;; Removal in a subclass.
         (st:unregister-command 'sub-counter 'reset)
         (is equal '((take . 7)) (st:registered-commands 'sub-counter))
         (is eql nil (st:registered-weight 'sub-counter 'reset))
         (is eql 1 (st:registered-weight 'counter 'reset))
         ;; A removed command can be registered again.
         (st:register-command 'sub-counter 'reset :weight 2)
         (is equal '((take . 7) (reset . 2))
             (st:registered-commands 'sub-counter))
         ;; Weight 0 keeps the command registered.
         (st:register-command 'sub-counter 'reset :weight 0)
         (is eql 0 (st:registered-weight 'sub-counter 'reset)))
    (remhash 'sub-counter test.check.stateful::*registrations*))
  (is equal '((take . 3) (reset . 1)) (st:registered-commands 'sub-counter))
  (fail (st:register-command 'counter 'take :weight -1)))

(defmethod st:weight ((state limited-counter) (command take))
  (if (< (counter-count state) (limit state)) (call-next-method) 0))

(define-test weight
  (is eql 3 (st:weight (make-instance 'counter) (st:command-prototype 'take)))
  (is eql 1 (st:weight (make-instance 'counter) (st:command-prototype 'reset)))
  ;; Not registered for the model: 0.
  (is eql 0 (st:weight (make-instance 'counter) (st:command-prototype 'audit)))
  ;; A method makes the weight depend on the state.
  (is eql 3 (st:weight (make-instance 'limited-counter :count 0)
                       (st:command-prototype 'take)))
  (is eql 0 (st:weight (make-instance 'limited-counter :count 2)
                       (st:command-prototype 'take))))

;;; Keywords that are also options of the error

(define-test specification-errors-about-keywords
  ;; The offending datum may be any keyword, :STATE and :HINT included.
  (true (signals-specification-error
         :unknown-slot
         (lambda () (st:update (make-instance 'counter) :state 1))))
  (true (signals-specification-error
         :invalid-call (lambda () (st:call :hint 1))))
  (true (signals-specification-error
         :unknown-class (lambda () (st:model-prototype :state))))
  (let ((condition (handler-case (st:update (make-instance 'counter) :state 1)
                     (st:specification-error (condition) condition))))
    (is eq :state (st:specification-error-datum condition))
    (true (search ":STATE" (princ-to-string condition)))))

;;; UPDATE

(defclass crossed (st:model)
  ((a :initarg :b :initform 0 :reader crossed-a)
   (b :initform 0 :reader crossed-b)))

(define-test update-prefers-the-slot-name
  ;; :B is an initarg of slot A and the name of slot B: the name wins.
  (let ((new (st:update (make-instance 'crossed) :b 9)))
    (is eql 0 (crossed-a new))
    (is eql 9 (crossed-b new)))
  (is eql 9 (crossed-a (st:update (make-instance 'crossed) :a 9)))
  ;; An initarg still works when no slot has that name.
  (is eql 4 (counter-count (st:update (make-instance 'counter) :count 4))))

(define-test update
  (let* ((state (make-instance 'queue))
         (items (list 1 2))
         (new (st:update state :items items :capacity 2)))
    (isnt eq state new)
    (of-type queue new)
    (is eq items (queue-items new))
    (is eql 2 (queue-capacity new))
    (is eql nil (queue-ptr new))
    ;; The original is untouched.
    (is equal '() (queue-items state))
    (is eql 0 (queue-capacity state))
    ;; A slot name works as a key too.
    (is eql 9 (queue-capacity (st:update state 'capacity 9)))
    (true (signals-specification-error
           :unknown-slot (lambda () (st:update state :no-such-slot 1))))))

;;; Context

(defclass resourceful (st:model)
  ((seed :initarg :seed :initform 1 :reader seed)))

(defvar *events* '())

(defmethod st:setup ((model resourceful) state)
  (push (list :setup (seed state)) *events*)
  (list :context (seed state)))

(defmethod st:cleanup ((model resourceful) context)
  (push (list :cleanup context) *events*))

(defclass failing-setup (st:model) ())

(defmethod st:setup ((model failing-setup) state)
  (declare (ignore state))
  (error "no database"))

(defmethod st:cleanup ((model failing-setup) context)
  (declare (ignore context))
  (push :cleanup *events*))

(define-test context-is-unbound-outside-execution
  (false (boundp 'st:*context*))
  (true (signals-specification-error :unbound-context #'st:context))
  (is eql 5 (let ((st:*context* 5)) (st:context))))

(define-test call-with-context
  (let ((*events* '())
        (model (st:model-prototype 'resourceful)))
    (is equal '(:result (:context 4))
        (st:call-with-context model (make-instance 'resourceful :seed 4)
                              (lambda (context)
                                (push :body *events*)
                                (list :result context))))
    (is equal '((:setup 4) :body (:cleanup (:context 4))) (reverse *events*)))
  ;; Cleanup runs when the function exits abnormally.
  (let ((*events* '()))
    (fail (st:call-with-context (st:model-prototype 'resourceful)
                                (make-instance 'resourceful)
                                (lambda (context)
                                  (declare (ignore context))
                                  (error "boom"))))
    (is equal '((:setup 1) (:cleanup (:context 1))) (reverse *events*)))
  ;; No cleanup when setup itself failed.
  (let ((*events* '()))
    (fail (st:call-with-context (st:model-prototype 'failing-setup)
                                (make-instance 'failing-setup)
                                #'identity))
    (is equal '() *events*)))

(define-test with-context
  (let ((*events* '()))
    (is equal '(:context 1)
        (st:with-context (resourceful) (st:context)))
    (is equal '((:setup 1) (:cleanup (:context 1))) (reverse *events*))
    (false (boundp 'st:*context*)))
  (is equal '(:context 8)
      (st:with-context (resourceful
                        :initial-state (make-instance 'resourceful :seed 8))
        st:*context*)))

;;; Command instances

(defclass tagged (st:command)
  ((tag :initarg :tag)))
(defclass tagged-put (q-put tagged)
  ((extra :initform :none)))

(define-test command-instances
  (let ((put (make-instance 'q-put :q (st:make-var 1) :x 5)))
    (is eq 'q-put (st:command-name put))
    (is equal '(q x) (st:command-argument-names put))
    (is equal '(q x) (st:command-argument-names (st:command-prototype 'q-put)))
    (is equalp (list :q (st:make-var 1) :x 5) (st:command-arguments put))
    (is eql 5 (st:command-argument put :x))
    (is eql 5 (st:command-argument put 'x))
    (fail (st:command-argument put :y))
    (is equal '() (st:command-arguments (make-instance 'take)))
    ;; Unbound argument slots are left out.
    (is equal '(:x 1) (st:command-arguments (make-instance 'q-put :x 1)))))

(define-test command-argument-order-with-mixins
  ;; Least specific class first, then definition order.
  (is equal '(tag q x extra)
      (st:command-argument-names (st:command-prototype 'tagged-put))))

(defclass with-user ()
  ((user :initarg :user)))
(defclass login (with-user st:command)
  ((password :initarg :password)))

(define-test plain-mixins-contribute-arguments
  ;; A mixin need not inherit from ST:COMMAND.
  (is equal '(user password)
      (st:command-argument-names (st:command-prototype 'login)))
  (let ((login (make-instance 'login :user 1 :password "x")))
    (is equal '(:user 1 :password "x") (st:command-arguments login))
    (is equal '(:command login (:user 1 :password "x"))
        (st:command-data-form login))
    (true (st:state-equal login (st:load-command-data-form
                                 (st:command-data-form login))))
    (is eql 2 (st:command-argument (st:copy-command login :user 2) :user)))
  (is equal '(:user 1 :password "x")
      (st:command-arguments
       (st:make-command 'login '(:user 1 :password "x"))))
  (fail (st:make-command 'login '(:password "x")) 'st:invalid-command)
  ;; The slots of ST:COMMAND itself are never arguments.
  (is equal '() (st:command-argument-names (st:command-prototype 'take))))

(define-test copy-command
  (let* ((put (make-instance 'q-put :q (st:make-var 1) :x 5))
         (copy (st:copy-command put :x 6)))
    (isnt eq put copy)
    (of-type q-put copy)
    (is eql 6 (arg-x copy))
    (is eq (arg-q put) (arg-q copy))
    (is eql 5 (arg-x put))
    (of-type q-put (st:copy-command put))
    (fail (st:copy-command put :y 1) 'st:invalid-command)))

(define-test make-command
  (let ((put (st:make-command 'q-put '(:q 1 :x 2))))
    (of-type q-put put)
    (is equal '(:q 1 :x 2) (st:command-arguments put))
    ;; Round trip through name and plist.
    (true (st:state-equal put (st:make-command (st:command-name put)
                                               (st:command-arguments put)))))
  (of-type take (st:make-command 'take '()))
  ;; An initform fills an argument that is not given.
  (is equal '(:tag 1 :q 2 :x 3 :extra :none)
      (st:command-arguments
       (st:make-command 'tagged-put '(:x 3 :q 2 :tag 1))))
  (fail (st:make-command 'no-such-command '()) 'st:invalid-command)
  (fail (st:make-command 'counter '()) 'st:invalid-command)
  (fail (st:make-command 'st:command '()) 'st:invalid-command)
  (fail (st:make-command 'q-put '(:q 1)) 'st:invalid-command)
  (fail (st:make-command 'q-put '(:q 1 :x 2 :y 3)) 'st:invalid-command)
  (fail (st:make-command 'q-put '(:q 1 :x 2 :x 3)) 'st:invalid-command)
  (fail (st:make-command 'q-put '(:q 1 :x)) 'st:invalid-command))

(define-test command-answers
  (let* ((put (st:make-command 'q-put '(:q 1 :x 2)))
         (answered (st:command-with-answers put '((charge :ok) (receipt nil)))))
    (is equal '() (st:command-answers put))
    (is equal '(nil nil) (multiple-value-list (st:answer put 'charge)))
    (is equal '(:ok t) (multiple-value-list (st:answer answered 'charge)))
    (is equal '(nil t) (multiple-value-list (st:answer answered 'receipt)))
    ;; Answers are no arguments, and survive a copy.
    (is equal '(:q 1 :x 2) (st:command-arguments answered))
    (is eq :ok (st:answer (st:copy-command answered :x 3) 'charge))
    (is eq :ok (st:answer (st:make-command 'take '() :answers '((charge :ok)))
                          'charge))
    (false (st:state-equal put answered))))

;;; STATE-EQUAL

(defun table (test &rest keys-and-values)
  (let ((table (make-hash-table :test test)))
    (loop for (key value) on keys-and-values by #'cddr
          do (setf (gethash key table) value))
    table))

(define-test state-equal-values
  (true (st:state-equal 1 1))
  (false (st:state-equal 1 1.0))
  (true (st:state-equal "abc" (copy-seq "abc")))
  ;; EQUALP would merge these.
  (false (st:state-equal "abc" "ABC"))
  (false (st:state-equal '("abc") '("ABC")))
  (false (st:state-equal #\a #\A))
  (true (st:state-equal '(1 (2 "x") . 3) (list* 1 (list 2 "x") 3)))
  (false (st:state-equal '(1 2) '(1 2 3)))
  (false (st:state-equal '(1 2 3) '(1 2)))
  ;; Vectors descend, which EQUAL does not do.
  (true (st:state-equal (vector 1 "a" (list 2)) (vector 1 "a" (list 2))))
  (false (st:state-equal (vector 1 "a") (vector 1 "A")))
  (false (st:state-equal (vector 1 2) (vector 1 2 3)))
  (false (st:state-equal (vector 1 2) (list 1 2)))
  (true (st:state-equal (list (vector 1 2)) (list (vector 1 2))))
  (true (st:state-equal #*101 (copy-seq #*101)))
  ;; Hash tables descend.
  (true (st:state-equal (table 'equal "k" (vector 1) :b 2)
                        (table 'equal :b 2 "k" (vector 1))))
  (false (st:state-equal (table 'equal "k" 1) (table 'equal "k" 2)))
  (false (st:state-equal (table 'equal "k" 1) (table 'equal "K" 1)))
  (false (st:state-equal (table 'equal "k" 1) (table 'equal "k" 1 :b 2)))
  (false (st:state-equal (table 'eql 1 1) (table 'equal 1 1))))

(define-test state-equal-states
  (let ((a (st:update (make-instance 'queue) :items (list "a" (vector 1))))
        (b (st:update (make-instance 'queue) :items (list "a" (vector 1)))))
    (true (st:state-equal a a))
    (true (st:state-equal a b))
    (false (st:state-equal a (st:update b :items (list "A" (vector 1)))))
    (false (st:state-equal a (st:update b :capacity 1))))
  (false (st:state-equal (make-instance 'counter)
                         (make-instance 'sub-counter)))
  ;; Unbound slots: equal only when unbound on both sides.
  (true (st:state-equal (make-instance 'q-put :q 1) (make-instance 'q-put :q 1)))
  (false (st:state-equal (make-instance 'q-put :q 1)
                         (make-instance 'q-put :q 1 :x 2)))
  ;; A state may hold another state.
  (true (st:state-equal (list (make-instance 'counter :count 1))
                        (list (make-instance 'counter :count 1)))))

(defclass fuzzy (st:model)
  ((value :initarg :value :reader fuzzy-value)))

(defmethod st:state-equal ((a fuzzy) (b fuzzy))
  (= (round (fuzzy-value a)) (round (fuzzy-value b))))

(define-test state-equal-is-extensible
  (true (st:state-equal (make-instance 'fuzzy :value 1.1)
                        (make-instance 'fuzzy :value 0.9)))
  (true (st:state-equal (list (make-instance 'fuzzy :value 1.1))
                        (list (make-instance 'fuzzy :value 0.9)))))
