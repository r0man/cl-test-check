;;;; symbolic.lisp --- variables, symbolic calls, resolution, data forms
;;;;
;;;; PLAN 5.2, the data forms of 5.4 and the case hash of 5.6.

(in-package #:test.check.stateful)

;;; ------------------------------------------------------------------
;;; Variables and symbolic calls
;;; ------------------------------------------------------------------

(defstruct (var (:constructor %make-var (id))
                (:copier nil))
  "The result of step ID, not yet known: Quviq's {var, N}.

Variables are numbered uniquely across a case, parallel branches included.
Two variables with the same number denote the same result and are the same
object: ST:MAKE-VAR interns them, so a variable that a model stored in its
state is EQ to the one a later command carries as an argument, during
generation, in every validation of the shrinker and after a case was
loaded from the failure database.  A model may therefore look a variable up
with MEMBER, REMOVE, ASSOC or in an EQL hash table."
  (id 0 :type (integer 0) :read-only t))

(defvar *intern-lock* (bordeaux-threads:make-lock "test-check symbolic values")
  "Guards the tables of interned variables and symbolic calls.")

(defvar *interned-vars* (make-hash-table :test 'eql)
  "Variable number -> the variable.  A variable is immutable and tiny, and
a case numbers its variables from 1, so the table stays as small as the
longest case.")

(defun make-var (id)
  "Return the variable numbered ID, a non-negative integer.  It is the same
object every time: two variables are EQ exactly when their numbers are
equal."
  (check-type id (integer 0))
  (bordeaux-threads:with-lock-held (*intern-lock*)
    (or (gethash id *interned-vars*)
        (setf (gethash id *interned-vars*) (%make-var id)))))

(document-functions
  (var-p "True when OBJECT is a variable.")
  (var-id "The number of the variable VAR: that of the step whose result it
stands for."))

(defmethod print-object ((var var) stream)
  (if *print-readably*
      (call-next-method)
      (print-unreadable-object (var stream)
        (format stream "var ~D" (var-id var)))))

(defstruct (symbolic-call (:constructor %make-symbolic-call
                              (function arguments))
                          (:copier nil))
  "A call to make once its arguments are known: Quviq's {call, M, F, Args}.

FUNCTION is a symbol, never a function object, so that a case can be
printed and read back.  Made with ST:CALL, which interns: see there for
when two symbolic calls are the same object."
  (function nil :type symbol :read-only t)
  (arguments '() :type list :read-only t))

(document-functions
  (symbolic-call-p "True when OBJECT is a symbolic call.")
  (symbolic-call-function "The symbol that names the function of a symbolic
call.")
  (symbolic-call-arguments "The arguments of a symbolic call, a list whose
elements may be symbolic themselves."))

(defmethod print-object ((call symbolic-call) stream)
  (if *print-readably*
      (call-next-method)
      (print-unreadable-object (call stream)
        (format stream "call ~S~{ ~S~}"
                (symbolic-call-function call)
                (symbolic-call-arguments call)))))

(defvar *interned-calls* (make-hash-table :test 'equal)
  "(FUNCTION . ARGUMENTS) -> the symbolic call, compared with EQUAL.

Only calls that mention a variable or another symbolic call and otherwise
hold plain data are kept here, see `internable-arguments-p`: these are the
calls a model stores in a symbolic state, and there are about as many of
them as a case has steps, because variables are interned by number.  A
call on real values, as ST:NEXT-STATE makes it at execution, is never
entered, so the table keeps no result of the system under test alive.")

(defun internable-arguments-p (arguments)
  "True when a symbolic call on the list ARGUMENTS has an identity: when
ARGUMENTS mention a variable or a symbolic call, and hold nothing but
those, numbers, characters, symbols, strings and lists of these."
  (let ((symbolicp nil))
    (labels ((plainp (object)
               (typecase object
                 ((or var symbolic-call) (setf symbolicp t))
                 ((or number character symbol string) t)
                 (cons (loop for tail = object then (cdr tail)
                             while (consp tail)
                             always (plainp (car tail))
                             finally (return (plainp tail))))
                 (t nil))))
      (and (every #'plainp arguments) symbolicp))))

(defun intern-symbolic-call (function arguments)
  "The symbolic call of FUNCTION on the list ARGUMENTS, which the call
keeps.  See ST:CALL for when it is an existing object."
  (if (internable-arguments-p arguments)
      (let ((key (cons function arguments)))
        (bordeaux-threads:with-lock-held (*intern-lock*)
          (or (gethash key *interned-calls*)
              (setf (gethash key *interned-calls*)
                    (%make-symbolic-call function arguments)))))
      (%make-symbolic-call function arguments)))

(defun call (function &rest arguments)
  "Return the symbolic call of FUNCTION, a symbol, on ARGUMENTS.

ST:NEXT-STATE uses it to store part of a result that is still a variable:
(st:call 'token-id result).  ST:RESOLVE makes the call once the arguments
are known.  FUNCTION must depend on its arguments only and have no side
effect, because each distinct call is made once per execution and its value
is reused.

A symbolic call on a variable has an identity, as the variable has: the
same function on the same arguments gives the same object, wherever and
whenever the call is made.  (st:call 'token-id result) is therefore EQ to
itself in generation, in every validation of the shrinker and after a case
was loaded from the failure database, and a model may look it up with
MEMBER, REMOVE or in an EQL hash table.  Precisely: a call is interned when
its arguments mention a variable or another symbolic call and hold, besides
those, only numbers, characters, symbols, strings and lists of these; two
such calls are EQ when their functions are and their arguments are pairwise
EQUAL.  Any other call is a new object every time: one on real values, as
at execution, or one with a vector, a hash table or an instance among its
arguments.  ST:STATE-EQUAL compares all of them by structure.  The
arguments of a call must not be modified afterwards."
  (unless (and function (symbolp function) (not (keywordp function)))
    (specification-error
     :invalid-call
     "~S cannot be the function of a symbolic call." (list function)
     :datum function :operation 'call
     :hint (format nil "ST:CALL names its function by symbol, as in ~
(st:call 'car x), so that a case can be printed and read back.")))
  (intern-symbolic-call function (copy-list arguments)))

(defun symbolic-p (object)
  "True when OBJECT is a variable or a symbolic call.

Such a value can be stored and passed on, but not inspected.  The test is
shallow: a list that holds a variable is not itself symbolic; see
ST:VARIABLES-OF."
  (or (var-p object) (symbolic-call-p object)))

(defmethod state-equal ((a var) (b var))
  (= (var-id a) (var-id b)))

(defmethod state-equal ((a symbolic-call) (b symbolic-call))
  (or (eq a b)
      (and (eq (symbolic-call-function a) (symbolic-call-function b))
           (state-equal (symbolic-call-arguments a)
                        (symbolic-call-arguments b)))))

;;; ------------------------------------------------------------------
;;; Signalled results
;;; ------------------------------------------------------------------

(defstruct (signalled (:constructor %make-signalled (type condition))
                      (:conc-name %signalled-)
                      (:predicate %signalled-p)
                      (:copier nil))
  "The result of a command that signalled, or a callout answer that tells
the mock to signal.

It holds the class name of the condition and, for a result, the condition
itself.  ST:SIGNALLED-P and the readers refuse a variable or a symbolic
call with a specification error, because a model must not branch on a
result (D16)."
  (type nil :type symbol :read-only t)
  (condition nil :read-only t))

(defun make-signalled (&key condition type)
  "Return a ST:SIGNALLED object for CONDITION, or for the condition class
named TYPE alone, as a callout answer has it."
  (unless (or condition type)
    (error "A signalled object needs a :CONDITION or a :TYPE."))
  (%make-signalled (or type (class-name (class-of condition))) condition))

(defmethod print-object ((signalled signalled) stream)
  (if *print-readably*
      (call-next-method)
      (print-unreadable-object (signalled stream)
        (format stream "signalled ~S" (%signalled-type signalled)))))

(defun refuse-symbolic (object operation)
  "Signal a specification error when OBJECT is a variable or a symbolic
call that OPERATION is about to inspect."
  (when (symbolic-p object)
    (specification-error
     :symbolic-value
     "~S was called on ~S, a result that is not known yet."
     (list operation object)
     :datum object :operation operation
     :hint (symbolic-value-hint))))

(defun symbolic-value-hint ()
  "The hint attached to an inspection of a variable or a symbolic call."
  (format nil "ST:PRECONDITION and ST:NEXT-STATE also run before the ~
system does, on variables and symbolic calls; they may store such a value ~
or wrap it in ST:CALL, but must not inspect it (D16).  Predict the outcome ~
from the state and the arguments, and judge the real result in ~
ST:POSTCONDITION."))

(defun signalled-p (object)
  "True when OBJECT is a ST:SIGNALLED object: a command signalled instead
of returning.

Signals a specification error when OBJECT is a variable or a symbolic call;
it does not return false for a result that is not known yet."
  (refuse-symbolic object 'signalled-p)
  (%signalled-p object))

(defun signalled-condition (signalled)
  "The condition SIGNALLED was made from, or NIL when it holds a type only.

Signals a specification error on a variable or a symbolic call."
  (refuse-symbolic signalled 'signalled-condition)
  (%signalled-condition signalled))

(defun signalled-type (signalled)
  "The class name of the condition SIGNALLED stands for.

Signals a specification error on a variable or a symbolic call."
  (refuse-symbolic signalled 'signalled-type)
  (%signalled-type signalled))

(defmethod state-equal ((a signalled) (b signalled))
  (and (eq (%signalled-type a) (%signalled-type b))
       (eq (%signalled-condition a) (%signalled-condition b))))

;;; ------------------------------------------------------------------
;;; Steps
;;; ------------------------------------------------------------------

(defstruct (step (:constructor make-step
                     (var command &key callouts buffer stale)))
  "One line of a test case: Quviq's {set, {var, N}, {call, ...}}.

VAR is the variable that stands for the result, COMMAND the command with
its possibly symbolic arguments, CALLOUTS the calls the step expects with
their answers (5.8), and BUFFER the choices that produced arguments and
answers, kept as a shrinking aid only (D10).  STALE is a note of the
shrinker (5.6) and no part of the case: NIL, or for a step whose buffer no
longer generates its arguments, T or the hash of the regenerated arguments
that were last tried in its place."
  (var nil :type var :read-only t)
  (command nil :read-only t)
  (callouts '() :read-only t)
  (buffer nil :read-only t)
  (stale nil))

(defun update-step (step &key (command (step-command step))
                              (callouts (step-callouts step))
                              (buffer (step-buffer step))
                              (stale (step-stale step)))
  "A copy of STEP with the given parts replaced; the variable stays."
  (make-step (step-var step) command
             :callouts callouts :buffer buffer :stale stale))

(document-functions
  (make-step "Return the step that binds the variable VAR to the result of
COMMAND.  CALLOUTS and BUFFER default to NIL.")
  (copy-step "Return a shallow copy of STEP.")
  (step-p "True when OBJECT is a step.")
  (step-var "The variable that stands for the result of STEP.")
  (step-command "The command of STEP; its arguments may be symbolic.")
  (step-callouts "The calls STEP expects with their answers (5.8).")
  (step-buffer "The choices that produced the arguments and answers of
STEP, or NIL.  A shrinking aid only; nothing is reproduced from it (D10)."))

(defmethod print-object ((step step) stream)
  (if *print-readably*
      (call-next-method)
      (print-unreadable-object (step stream)
        (format stream "step ~D ~S"
                (var-id (step-var step)) (step-command step)))))

;;; ------------------------------------------------------------------
;;; Environments
;;; ------------------------------------------------------------------

(defstruct (environment (:constructor %make-environment (parent calls lock))
                        (:copier nil))
  "The results of one execution: a map from variables to real values, and
the values of the symbolic calls made so far.

An environment may have a parent.  Variable bindings are looked up in the
parent but never written to it: each worker of a parallel run binds its
results in a child of the prefix's environment, and only that thread may
use the child.  The symbolic calls, in contrast, are shared by an
environment and all its descendants and are guarded by a lock, so that each
distinct call is made once per execution, whichever thread asks first."
  (parent nil :type (or null environment) :read-only t)
  (table (make-hash-table :test 'eql) :type hash-table :read-only t)
  (calls nil :type hash-table :read-only t)
  (lock nil :read-only t))

(document-functions
  (environment-p "True when OBJECT is an environment.")
  (environment-parent "The environment ENVIRONMENT falls back on, or NIL."))

(defun make-environment (&key parent)
  "Return an empty environment, a child of the environment PARENT if one
is given.  A child shares the memoised symbolic calls of its parent."
  (if parent
      (%make-environment parent
                         (environment-calls parent)
                         (environment-lock parent))
      (%make-environment nil
                         (make-hash-table :test 'equal)
                         (bordeaux-threads:make-recursive-lock
                          "test-check environment"))))

(defmethod print-object ((environment environment) stream)
  (print-unreadable-object (environment stream :type t :identity t)
    (format stream "~D binding~:P"
            (length (environment-bindings environment)))))

(defun variable-id (variable)
  (etypecase variable
    (var (var-id variable))
    ((integer 0) variable)))

(defun environment-bind (environment variable value)
  "Record VALUE as the result of VARIABLE, a ST:VAR or its number, in
ENVIRONMENT.  Returns VALUE."
  (setf (gethash (variable-id variable) (environment-table environment))
        value))

(defun environment-lookup (environment variable)
  "The value of VARIABLE, a ST:VAR or its number, in ENVIRONMENT or its
parents.  The second value is true when the variable is bound."
  (loop with id = (variable-id variable)
        for scope = environment then (environment-parent scope)
        while scope
        do (multiple-value-bind (value boundp)
               (gethash id (environment-table scope))
             (when boundp
               (return (values value t))))
        finally (return (values nil nil))))

(defun environment-bound-p (environment variable)
  "True when VARIABLE has a value in ENVIRONMENT or its parents."
  (nth-value 1 (environment-lookup environment variable)))

(defun environment-bindings (environment)
  "The bindings of ENVIRONMENT and its parents as a fresh alist of
(NUMBER . VALUE), ascending by variable number."
  (let ((seen (make-hash-table :test 'eql))
        (bindings '()))
    (loop for scope = environment then (environment-parent scope)
          while scope
          do (maphash (lambda (id value)
                        (unless (gethash id seen)
                          (setf (gethash id seen) t)
                          (push (cons id value) bindings)))
                      (environment-table scope)))
    (sort bindings #'< :key #'car)))

(defun environment-absorb (environment other)
  "Copy the variable bindings of OTHER into ENVIRONMENT.

Only OTHER's own bindings are copied, not its parents'.  After a parallel
run the workers' environments are absorbed into one, so that the verdict
search sees every result.  The memoised calls need no copying when both
environments descend from one root, as a worker's and the prefix's do;
otherwise the calls of OTHER that ENVIRONMENT has not made are copied too.
Call it when no other thread uses either environment.  Returns
ENVIRONMENT."
  (maphash (lambda (id value)
             (setf (gethash id (environment-table environment)) value))
           (environment-table other))
  (let ((calls (environment-calls environment)))
    (unless (eq calls (environment-calls other))
      (bordeaux-threads:with-recursive-lock-held ((environment-lock
                                                   environment))
        (maphash (lambda (key value)
                   (unless (nth-value 1 (gethash key calls))
                     (setf (gethash key calls) value)))
                 (environment-calls other)))))
  environment)

(defstruct (variable-collector (:constructor make-variable-collector ())
                               (:copier nil))
  "Stands in for an environment when ST:RESOLVE is used to list the
variables a value mentions: nothing is replaced and no call is made."
  (ids (make-hash-table :test 'eql) :type hash-table :read-only t))

;;; ------------------------------------------------------------------
;;; Resolution
;;; ------------------------------------------------------------------

(defgeneric resolve (value environment)
  (:documentation
   "Return VALUE with every variable replaced by its result in ENVIRONMENT
and every symbolic call made: Quviq's eval.

Descends lists, vectors, hash tables, command arguments and the slots of
model states, the containers the default ST:STATE-EQUAL descends.  It
copies what it changes and mutates nothing; a value that holds nothing
symbolic is returned as it is.  Symbolic calls are memoised in ENVIRONMENT
on the function name and the resolved arguments under EQUAL, so each
distinct call is made once per execution and yields the same object every
time, in whichever thread and through whichever descendant of one
environment it is asked for.  An unbound variable is a specification error.

Two keys of a hash table that resolve to the same key become one entry,
the later one winning, which is what the same insertions do to a table of
real values.  Circular structure is not supported.

A model extends it to a container of its own with a method on VALUE that
resolves the parts with ENVIRONMENT passed through unchanged, and returns
VALUE itself when no part changed.  ST:VARIABLES-OF then covers that
container too.")
  (:method (value environment)
    (declare (ignore environment))
    value))

(defmethod resolve ((value var) (environment environment))
  (multiple-value-bind (result boundp) (environment-lookup environment value)
    (unless boundp
      (specification-error
       :unbound-variable "~S has no value yet." (list value)
       :datum value :operation 'resolve
       :hint (format nil "A step used the result of a step that has not ~
run, or that ran in another branch of a parallel case.")))
    result))

(defmethod resolve ((value var) (collector variable-collector))
  (setf (gethash (var-id value) (variable-collector-ids collector)) t)
  value)

(defmethod resolve ((value symbolic-call) (environment environment))
  (let* ((name (symbolic-call-function value))
         (arguments (loop for argument in (symbolic-call-arguments value)
                          collect (resolve argument environment)))
         (key (cons name arguments))
         (calls (environment-calls environment)))
    ;; The function runs under the lock: a second thread that wants the
    ;; same call must wait for the first one's object, not make its own.
    (bordeaux-threads:with-recursive-lock-held ((environment-lock
                                                 environment))
      (multiple-value-bind (result foundp) (gethash key calls)
        (cond (foundp result)
              ((not (fboundp name))
               (specification-error
                :undefined-function
                "The symbolic call ~S names an undefined function."
                (list value)
                :datum value :operation 'resolve))
              (t
               (setf (gethash key calls)
                     (apply (fdefinition name) arguments))))))))

(defmethod resolve ((value symbolic-call) (collector variable-collector))
  (dolist (argument (symbolic-call-arguments value) value)
    (resolve argument collector)))

(defmethod resolve ((value cons) environment)
  ;; Walk the spine iteratively, so that a long list needs no deep stack.
  ;; A list in which nothing changed is returned as it is; otherwise the
  ;; whole spine is rebuilt.
  (let ((items '())
        (changedp nil)
        (tail value))
    (loop while (consp tail)
          do (let* ((old (car tail))
                    (new (resolve old environment)))
               (unless (eq old new)
                 (setf changedp t))
               (push new items)
               (setf tail (cdr tail))))
    (let ((new-tail (if (null tail) nil (resolve tail environment))))
      (if (or changedp (not (eq new-tail tail)))
          (let ((result new-tail))
            (dolist (item items result)
              (push item result)))
          value))))

(defmethod resolve ((value vector) environment)
  (if (eq t (array-element-type value))
      (let ((copy nil))
        (dotimes (index (length value))
          (let* ((old (aref value index))
                 (new (resolve old environment)))
            (unless (eq old new)
              (unless copy
                (setf copy (copy-seq value)))
              (setf (aref copy index) new))))
        (or copy value))
      ;; Strings and other specialised vectors cannot hold a symbolic value.
      value))

(defmethod resolve ((value hash-table) environment)
  (let ((changedp nil)
        (entries '()))
    (maphash (lambda (key item)
               (let ((new-key (resolve key environment))
                     (new-item (resolve item environment)))
                 (unless (and (eq key new-key) (eq item new-item))
                   (setf changedp t))
                 (push (cons new-key new-item) entries)))
             value)
    (if changedp
        (let ((copy (make-hash-table :test (hash-table-test value)
                                     :size (max 1 (hash-table-count value)))))
          (loop for (key . item) in (nreverse entries)
                do (setf (gethash key copy) item))
          copy)
        value)))

(defun resolve-slots (object environment)
  "OBJECT, or a shallow copy of it in which the slots that hold symbolic
values are resolved."
  (let ((copy nil))
    (dolist (name (instance-slot-names (class-of object)))
      (when (slot-boundp object name)
        (let* ((old (slot-value object name))
               (new (resolve old environment)))
          (unless (eq old new)
            (unless copy
              (setf copy (copy-instance object)))
            (setf (slot-value copy name) new)))))
    (or copy object)))

(defmethod resolve ((value model) environment)
  (resolve-slots value environment))

(defmethod resolve ((value command) environment)
  (resolve-slots value environment))

;;; ------------------------------------------------------------------
;;; Which variables does a value mention?
;;; ------------------------------------------------------------------

(defun variables-of (value)
  "The numbers of the variables VALUE mentions, ascending and without
duplicates.

VALUE is any value ST:RESOLVE descends: a command, a state, an argument
plist, a step.  Variables inside the arguments of symbolic calls count.
Of a step, the variables are those of its command and those of its
callouts: a pattern computed from the state may mention a result that no
argument does, and the step needs that result as much."
  (let ((collector (make-variable-collector)))
    (cond ((step-p value)
           (resolve (step-command value) collector)
           (resolve (step-callouts value) collector))
          (t
           (resolve value collector)))
    (sort (loop for id being the hash-keys of (variable-collector-ids
                                               collector)
                collect id)
          #'<)))

(defun unbound-variables (value bound)
  "The numbers of the variables VALUE mentions that BOUND does not bind.

BOUND is a list of variable numbers, an environment, a hash table keyed on
variable numbers, or a predicate on a variable number."
  (let ((boundp (etypecase bound
                  (list (lambda (id) (member id bound)))
                  (environment (lambda (id) (environment-bound-p bound id)))
                  (hash-table (lambda (id) (nth-value 1 (gethash id bound))))
                  (function bound))))
    (remove-if boundp (variables-of value))))

(defun uses-unbound-variable-p (value bound)
  "True when VALUE mentions a variable that BOUND does not bind; see
ST:UNBOUND-VARIABLES.  Validation drops a step for which this holds (5.4)."
  (and (unbound-variables value bound) t))

;;; ------------------------------------------------------------------
;;; Turning errors of the model into specification errors
;;; ------------------------------------------------------------------

(defun condition-symbolic-datum (condition)
  "The variable or symbolic call that caused CONDITION, if it can be told."
  (typecase condition
    (type-error
     (let ((datum (type-error-datum condition)))
       (and (symbolic-p datum) datum)))
    (t nil)))

(defun call-with-specification-errors (function
                                       &key phase operation command state)
  "Call FUNCTION, of no arguments, and turn an error it signals into a
ST:SPECIFICATION-ERROR.

The model functions run under it: an error from ST:PRECONDITION or
ST:NEXT-STATE is the model's fault, not the system's.  PHASE is :SYMBOLIC
or :DYNAMIC; OPERATION names the model function; COMMAND and STATE are
recorded in the error.  The new error is signalled from the frame of the
original one, which it keeps as its cause, and carries a hint when the
offending datum is a variable or a symbolic call, or when ST:*CONTEXT* was
read while unbound.  A specification error passes through unchanged."
  (handler-bind
      ((error
         (lambda (condition)
           (unless (typep condition 'specification-error)
             (let* ((datum (condition-symbolic-datum condition))
                    (contextp (and (typep condition 'unbound-variable)
                                   (eq '*context*
                                       (cell-error-name condition)))))
               (error 'specification-error
                      :kind (cond (datum :symbolic-value)
                                  (contextp :unbound-context)
                                  (t :condition))
                      :message (format nil "~A signalled ~S: ~A"
                                       (or operation "A model function")
                                       (type-of condition) condition)
                      :phase phase :operation operation
                      :command command :state state
                      :datum datum :cause condition
                      :hint (cond (datum (symbolic-value-hint))
                                  (contextp (unbound-context-hint)))))))))
    (funcall function)))

(defmacro with-specification-errors ((&key phase operation command state)
                                     &body body)
  "Evaluate BODY; an error it signals becomes a ST:SPECIFICATION-ERROR.
See ST:CALL-WITH-SPECIFICATION-ERRORS for the options."
  `(call-with-specification-errors
    (lambda () ,@body)
    :phase ,phase :operation ,operation :command ,command :state ,state))

;;; ------------------------------------------------------------------
;;; Data forms (5.4, 4.6)
;;; ------------------------------------------------------------------

(define-condition unwritable-value (error)
  ((datum :initarg :datum :reader unwritable-value-datum
          :documentation "The object that has no data form."))
  (:report (lambda (condition stream)
             (format stream "~S cannot be written as a data form: only ~
numbers, characters, strings, interned symbols, lists and vectors can."
                     (unwritable-value-datum condition))))
  (:documentation
   "A value of a case has no data form, so the case cannot be saved."))

(define-condition malformed-data-form (error)
  ((form :initarg :form :reader malformed-data-form-form
         :documentation "The form that could not be loaded."))
  (:report (lambda (condition stream)
             (format stream "~S is not a data form."
                     (malformed-data-form-form condition))))
  (:documentation
   "A saved form is not one the writer produces; the entry is stale."))

(document-functions
  (unwritable-value-datum "The object that has no data form.")
  (malformed-data-form-form "The form that is not a data form."))

(defun proper-list-p (object)
  "True when OBJECT is a list that ends in NIL."
  (and (listp object)
       (ignore-errors (list-length object))
       t))

(defun unwritable (datum)
  (error 'unwritable-value :datum datum))

(defun writable-symbol (symbol)
  "SYMBOL, if it reads back as itself; otherwise signal
ST:UNWRITABLE-VALUE.  A symbol without a home package does not."
  (if (symbol-package symbol)
      symbol
      (unwritable symbol)))

(defun general-vector-p (value)
  (and (vectorp value) (eq t (array-element-type value))))

(defun writable-atom-p (value)
  "True when VALUE, which is neither a cons nor a general vector, can be
written verbatim: when the failure database of the core can save it.  The
core decides, with its own predicate, so that this layer accepts nothing
the core cannot write.  Of the specialised vectors only strings and bit
vectors pass, the ones that are read back as what they were."
  (and (or (not (arrayp value)) (stringp value) (bit-vector-p value))
       (tc:plain-data-p value)))

(defun literal-p (value)
  "True when VALUE holds no symbolic value and can be written verbatim.
False when it holds a variable, a symbolic call or a signalled object.
Signals ST:UNWRITABLE-VALUE when it holds anything that has no data form.

What can be written verbatim is what the failure database of the core can
save, and the core decides that: this function descends lists and general
vectors, which may hold symbolic values, and asks the core about everything
else."
  (cond ((or (symbolic-p value) (%signalled-p value)) nil)
        ((consp value)
         (let ((literalp t))
           (loop for tail = value then (cdr tail)
                 while (consp tail)
                 do (unless (literal-p (car tail))
                      (setf literalp nil))
                 finally (unless (literal-p tail)
                           (setf literalp nil)))
           literalp))
        ((general-vector-p value)
         (let ((literalp t))
           (loop for item across value
                 do (unless (literal-p item)
                      (setf literalp nil)))
           literalp))
        ((writable-atom-p value) t)
        (t (unwritable value))))

(defun data-form (value)
  "Return the data form of VALUE: a form built from numbers, characters,
strings, interned symbols, lists and vectors only, which the failure
database can write and from which ST:LOAD-DATA-FORM rebuilds VALUE without
evaluating anything.

  a variable                    (:var n)
  a symbolic call               (:call name form ...)
  a signalled object            (:signals type)
  a list of literals            (quote list)
  a list with symbolic parts    (:list form ...) or (:list* form ... tail)
  a vector with symbolic parts  (:vector form ...)
  anything else that is allowed itself

A literal list is quoted so that it cannot be mistaken for one of the
tagged forms.  An atom is allowed when the failure database of the core
can save it, which the core decides; a symbol without a home package cannot
be.  Signals ST:UNWRITABLE-VALUE for any other object; a case that holds
one is not saved."
  (cond ((var-p value)
         (list :var (var-id value)))
        ((symbolic-call-p value)
         (list* :call (writable-symbol (symbolic-call-function value))
                (mapcar #'data-form (symbolic-call-arguments value))))
        ((%signalled-p value)
         (list :signals (writable-symbol (%signalled-type value))))
        ((consp value)
         (cond ((literal-p value)
                (list 'quote value))
               (t
                (let ((forms '())
                      (tail value))
                  (loop while (consp tail)
                        do (push (data-form (pop tail)) forms))
                  (if (null tail)
                      (cons :list (nreverse forms))
                      (cons :list* (nreverse (cons (data-form tail)
                                                   forms))))))))
        ((general-vector-p value)
         (if (literal-p value)
             value
             (cons :vector (map 'list #'data-form value))))
        ((writable-atom-p value)
         value)
        (t (unwritable value))))

(defun load-data-form (form)
  "Rebuild a value from FORM, a data form as ST:DATA-FORM writes it.

Nothing is evaluated.  Signals ST:MALFORMED-DATA-FORM when FORM is not a
data form."
  (labels ((malformed ()
             (error 'malformed-data-form :form form))
           (proper-list (object)
             (unless (proper-list-p object)
               (malformed))
             object)
           (load-form (form)
             (cond ((consp form)
                    (let ((rest (proper-list (rest form))))
                      (case (first form)
                        (quote
                         (unless (= 1 (length rest)) (malformed))
                         (first rest))
                        (:var
                         (unless (and (= 1 (length rest))
                                      (typep (first rest) '(integer 0)))
                           (malformed))
                         (make-var (first rest)))
                        (:call
                         (unless (and rest
                                      (first rest)
                                      (symbolp (first rest))
                                      (not (keywordp (first rest))))
                           (malformed))
                         (intern-symbolic-call (first rest)
                                               (mapcar #'load-form
                                                       (rest rest))))
                        (:signals
                         (unless (and (= 1 (length rest))
                                      (first rest)
                                      (symbolp (first rest)))
                           (malformed))
                         (make-signalled :type (first rest)))
                        (:list
                         (mapcar #'load-form rest))
                        (:list*
                         (unless rest (malformed))
                         (apply #'list* (mapcar #'load-form rest)))
                        (:vector
                         (map 'vector #'load-form rest))
                        (t (malformed)))))
                   ((typep form '(or number character symbol vector))
                    form)
                   (t (malformed)))))
    (load-form form)))

(defun command-data-form (command)
  "The data form of COMMAND: (:command name (key form ...) answers), where
each form is the data form of an argument and ANSWERS that of the callout
answers; ANSWERS is left out when there are none.  Signals
ST:UNWRITABLE-VALUE when an argument or an answer has no data form."
  (let ((arguments (loop for (key value) on (command-arguments command)
                           by #'cddr
                         collect key
                         collect (data-form value)))
        (answers (command-answers command)))
    (list* :command (writable-symbol (command-name command)) arguments
           (when answers
             (list (data-form answers))))))

(defun load-command-data-form (form)
  "Rebuild a command from FORM, as ST:COMMAND-DATA-FORM writes it.

Signals ST:MALFORMED-DATA-FORM when FORM has another shape, and
ST:INVALID-COMMAND when the class is gone or the arguments no longer fit
its slots; either makes a saved entry stale (4.6)."
  (unless (and (consp form)
               (eq :command (first form))
               (proper-list-p form)
               (<= 3 (length form) 4)
               (symbolp (second form))
               (proper-list-p (third form))
               (evenp (length (third form))))
    (error 'malformed-data-form :form form))
  (destructuring-bind (name arguments &optional answers) (rest form)
    (make-command name
                  (loop for (key value) on arguments by #'cddr
                        collect key
                        collect (load-data-form value))
                  :answers (load-data-form answers))))

(defun step-data-form (step)
  "The data form of STEP: (:step n command callouts buffer).

COMMAND is the command's data form, CALLOUTS the data form of the step's
callouts, and BUFFER the step's choice buffer as a vector of integers, or
NIL.  Signals ST:UNWRITABLE-VALUE when a part has no data form."
  (list :step
        (var-id (step-var step))
        (command-data-form (step-command step))
        (data-form (step-callouts step))
        (let ((buffer (step-buffer step)))
          (and buffer (coerce buffer 'simple-vector)))))

(defun load-step-data-form (form)
  "Rebuild a step from FORM, as ST:STEP-DATA-FORM writes it.  The buffer
comes back as a (simple-array (unsigned-byte 64) (*)).  Signals
ST:MALFORMED-DATA-FORM or ST:INVALID-COMMAND, as
ST:LOAD-COMMAND-DATA-FORM does."
  (unless (and (consp form)
               (eq :step (first form))
               (proper-list-p form)
               (= 5 (length form))
               (typep (second form) '(integer 0))
               (typep (fifth form) '(or null vector))
               (every (lambda (choice) (typep choice '(unsigned-byte 64)))
                      (fifth form)))
    (error 'malformed-data-form :form form))
  (destructuring-bind (id command callouts buffer) (rest form)
    (make-step (make-var id)
               (load-command-data-form command)
               :callouts (load-data-form callouts)
               :buffer (and buffer
                            (coerce buffer
                                    '(simple-array (unsigned-byte 64) (*)))))))

;;; ------------------------------------------------------------------
;;; Structural hash (5.6)
;;; ------------------------------------------------------------------

(deftype hash-value ()
  "The range of ST:SYMBOLIC-HASH."
  '(unsigned-byte 62))

(declaim (inline mix-hash))
(defun mix-hash (hash value)
  "Combine two hash values; the order of the arguments matters."
  (declare (type hash-value hash value))
  ;; FNV-1a on whole words, kept to 62 bits.
  (ldb (byte 62 0) (* (logxor hash value) 1099511628211)))

(defun tag-hash (tag)
  (ldb (byte 62 0) (sxhash tag)))

(defgeneric symbolic-hash (value)
  (:documentation
   "A structural hash of VALUE: a non-negative integer of at most 62 bits,
a fixnum where fixnums are that wide.

Values that are equal as symbolic values hash alike, except hash tables
whose test is EQUALP, which may hash differently when their keys differ in
case or numeric type: variables by number,
symbolic calls by function and arguments, lists, vectors and hash tables by
their elements, commands and model states by class and slots, steps by
variable, command and callouts, and everything else as SXHASH has it.  The
shrinker's cache of tried cases is keyed on it (5.6): two cases with equal
buffers and different arguments hash differently.  The value is stable
within one image only and is never saved.")
  (:method (value)
    (ldb (byte 62 0) (sxhash value))))

(defmethod symbolic-hash ((value var))
  (mix-hash (tag-hash 'var) (var-id value)))

(defmethod symbolic-hash ((value symbolic-call))
  (mix-hash (mix-hash (tag-hash 'symbolic-call)
                      (tag-hash (symbolic-call-function value)))
            (symbolic-hash (symbolic-call-arguments value))))

(defmethod symbolic-hash ((value signalled))
  (mix-hash (tag-hash 'signalled) (tag-hash (%signalled-type value))))

(defmethod symbolic-hash ((value cons))
  (let ((hash (tag-hash 'cons)))
    (loop while (consp value)
          do (setf hash (mix-hash hash (symbolic-hash (pop value)))))
    (if (null value)
        hash
        (mix-hash (mix-hash hash (tag-hash 'dotted))
                  (symbolic-hash value)))))

(defmethod symbolic-hash ((value vector))
  (if (or (stringp value) (bit-vector-p value))
      (call-next-method)
      (let ((hash (tag-hash 'vector)))
        (loop for item across value
              do (setf hash (mix-hash hash (symbolic-hash item))))
        hash)))

(defmethod symbolic-hash ((value hash-table))
  ;; The order of a table's entries is not part of its value.
  (let ((sum 0))
    (declare (type hash-value sum))
    (maphash (lambda (key item)
               (setf sum (ldb (byte 62 0)
                              (+ sum (mix-hash (symbolic-hash key)
                                               (symbolic-hash item))))))
             value)
    (mix-hash (tag-hash 'hash-table) sum)))

(defun slots-hash (object)
  (let ((hash (tag-hash (class-name (class-of object)))))
    (dolist (name (instance-slot-names (class-of object)) hash)
      (setf hash (mix-hash hash
                           (if (slot-boundp object name)
                               (symbolic-hash (slot-value object name))
                               (tag-hash 'unbound)))))))

(defmethod symbolic-hash ((value model))
  (slots-hash value))

(defmethod symbolic-hash ((value command))
  (slots-hash value))

(defmethod symbolic-hash ((value step))
  (mix-hash (mix-hash (mix-hash (tag-hash 'step)
                                (symbolic-hash (step-var value)))
                      (symbolic-hash (step-command value)))
            (symbolic-hash (step-callouts value))))
