;;;; protocol.lisp --- models, commands and the generic functions between them
;;;;
;;;; PLAN 5.1.  Everything here depends on CLOSER-MOP only.

(in-package #:test.check.stateful)

;;; ------------------------------------------------------------------
;;; Documentation of accessors
;;; ------------------------------------------------------------------

(defmacro document-functions (&body names-and-docstrings)
  "Attach docstrings to functions that a DEFSTRUCT or a condition slot
defined: each clause is (NAME DOCSTRING)."
  `(progn
     ,@(loop for (name docstring) in names-and-docstrings
             collect `(test.check.impl:set-function-documentation
                        ',name ,docstring))))

;;; ------------------------------------------------------------------
;;; Specification errors
;;; ------------------------------------------------------------------

(define-condition specification-error (error)
  ((kind :initarg :kind :initform :specification
         :reader specification-error-kind
         :documentation "A keyword that classifies the error, for example
:UNBOUND-CONTEXT, :SYMBOLIC-VALUE, :UNBOUND-VARIABLE or :CONDITION.")
   (message :initarg :message :initform "The model is inconsistent."
            :reader specification-error-message
            :documentation "The text of the error, without the hint.")
   (phase :initarg :phase :initform nil
          :reader specification-error-phase
          :documentation ":SYMBOLIC, :DYNAMIC or NIL: which kind of state
the model function was working on.")
   (operation :initarg :operation :initform nil
              :reader specification-error-operation
              :documentation "The name of the model function that failed,
for example ST:NEXT-STATE, or NIL.")
   (command :initarg :command :initform nil
            :reader specification-error-command
            :documentation "The command at hand, or NIL.")
   (state :initarg :state :initform nil
          :reader specification-error-state
          :documentation "The model state at hand, or NIL.")
   (datum :initarg :datum :initform nil
          :reader specification-error-datum
          :documentation "The offending object, when there is one.")
   (cause :initarg :cause :initform nil
          :reader specification-error-cause
          :documentation "The condition this error was made from, or NIL.")
   (hint :initarg :hint :initform nil
         :reader specification-error-hint
         :documentation "Advice for the author of the model, or NIL."))
  (:report
   (lambda (condition stream)
     (format stream "Specification error~@[ in ~S~]~@[ (~(~A~) state)~]: ~A"
             (specification-error-operation condition)
             (specification-error-phase condition)
             (specification-error-message condition))
     (let ((command (specification-error-command condition)))
       (when command
         (format stream "~%  command: ~S" command)))
     (let ((hint (specification-error-hint condition)))
       (when hint
         (format stream "~%  hint: ~A" hint)))))
  (:documentation
   "The model contradicts itself or breaks a rule of the protocol.

It is the model that is wrong, not the system under test: a model function
signalled, inspected a symbolic value, read ST:*CONTEXT* outside execution,
or a precondition that held during generation is false at execution."))

(defun specification-error (kind format-control format-arguments
                            &rest initargs
                            &key hint datum command state phase operation
                                 cause)
  "Signal a SPECIFICATION-ERROR of KIND, a keyword.

The message is FORMAT-CONTROL applied to the list FORMAT-ARGUMENTS.  The
keyword arguments fill the slots of the same names."
  (declare (ignore hint datum command state phase operation cause))
  (apply #'error 'specification-error
         :kind kind
         :message (apply #'format nil format-control format-arguments)
         initargs))

(document-functions
  (specification-error-kind
   "A keyword that classifies the specification error CONDITION, for
example :SYMBOLIC-VALUE, :UNBOUND-CONTEXT, :UNBOUND-VARIABLE or :CONDITION.")
  (specification-error-message
   "The text of the specification error CONDITION, without its hint.")
  (specification-error-phase
   ":SYMBOLIC or :DYNAMIC, the kind of state the model function was working
on when CONDITION arose, or NIL when that is not known.")
  (specification-error-operation
   "The name of the model function CONDITION arose in, or NIL.")
  (specification-error-command
   "The command at hand when CONDITION arose, or NIL.")
  (specification-error-state
   "The model state at hand when CONDITION arose, or NIL.")
  (specification-error-datum
   "The offending object of CONDITION, for example the variable that was
inspected, or NIL.")
  (specification-error-cause
   "The condition the specification error CONDITION was made from, or NIL.")
  (specification-error-hint
   "Advice for the author of the model, a string, or NIL."))

;;; ------------------------------------------------------------------
;;; Classes
;;; ------------------------------------------------------------------

(defclass model ()
  ()
  (:documentation
   "The base class of every model.

An instance is one model state, a pure value (D4): ST:NEXT-STATE returns a
new instance, usually through ST:UPDATE, and no slot value is mutated."))

(defclass command ()
  ((%answers :initarg :answers :initform '() :reader command-answers
             :documentation "The answers generated for the command's
callouts, a list of (NAME ANSWER) entries (5.8)."))
  (:documentation
   "The base class of every command.

An instance is one call: the class names the command, and each slot of a
subclass holds one argument, which may be symbolic until the command is
executed."))

(test.check.impl:set-function-documentation
 'command-answers
 "The callout answers of COMMAND, a list of (NAME ANSWER) entries in
the order of the command's callouts.  Answers are generated values and
therefore real in the symbolic phase too.")

;;; ------------------------------------------------------------------
;;; Slots
;;; ------------------------------------------------------------------

(defun finalized-class (class)
  "CLASS, finalised."
  (closer-mop:ensure-finalized class))

(defun instance-slot-names (class)
  "The names of the instance-allocated slots of CLASS."
  (loop for slot in (closer-mop:class-slots (finalized-class class))
        when (eq :instance (closer-mop:slot-definition-allocation slot))
          collect (closer-mop:slot-definition-name slot)))

(defun slot-key (slot-name)
  "The keyword that names the slot SLOT-NAME in a plist."
  (intern (symbol-name slot-name) '#:keyword))

(defun copy-instance (object)
  "A shallow copy of the standard object OBJECT; no initialisation runs."
  (let* ((class (class-of object))
         (copy (allocate-instance class)))
    (dolist (name (instance-slot-names class) copy)
      (when (slot-boundp object name)
        (setf (slot-value copy name) (slot-value object name))))))

(defun find-slot-for-key (class key)
  "The name of the slot of CLASS that KEY designates, or NIL.

KEY is the slot's name, the keyword of the same name, or one of the slot's
initargs.  A slot that KEY names is preferred to one that merely accepts it
as an initarg."
  (let ((slots (remove :instance
                       (closer-mop:class-slots (finalized-class class))
                       :test-not #'eq
                       :key #'closer-mop:slot-definition-allocation)))
    (flet ((find-slot (test)
             (let ((slot (find-if test slots)))
               (and slot (closer-mop:slot-definition-name slot)))))
      (or (find-slot (lambda (slot)
                       (let ((name (closer-mop:slot-definition-name slot)))
                         (or (eq key name)
                             (and (keywordp key) (eq key (slot-key name)))))))
          (find-slot (lambda (slot)
                       (member key (closer-mop:slot-definition-initargs
                                    slot))))))))

(defun update (state &rest slots-and-values)
  "Return a shallow copy of STATE with slots overridden (D4).

SLOTS-AND-VALUES is a plist.  A key is a slot's name, the keyword of that
name, or one of the slot's initargs: (st:update state :items '(1 2)).  When
a key is the name of one slot and an initarg of another, the name wins.
STATE itself is not changed.  Slot values are shared with the copy, so they
must be treated as immutable.  A key that names no slot is a specification
error."
  (let ((copy (copy-instance state))
        (class (class-of state)))
    (loop for (key value) on slots-and-values by #'cddr
          for name = (find-slot-for-key class key)
          do (unless name
               (specification-error
                :unknown-slot "~S names no slot of ~S."
                (list key (class-name class))
                :datum key :state state :operation 'update))
             (setf (slot-value copy name) value))
    copy))

;;; ------------------------------------------------------------------
;;; Prototypes (D14)
;;; ------------------------------------------------------------------

(defun class-designator-prototype (designator base what)
  "The prototype instance of the class DESIGNATOR, a subclass of BASE."
  (let ((class (etypecase designator
                 (symbol (or (find-class designator nil)
                             (specification-error
                              :unknown-class "~S does not name a class."
                              (list designator) :datum designator)))
                 (class designator)
                 (standard-object (class-of designator)))))
    (unless (subtypep class base)
      (specification-error
       :invalid-class "~S is not a ~A class: it does not inherit from ~S."
       (list (class-name class) what base) :datum designator))
    (closer-mop:class-prototype (finalized-class class))))

(defun model-prototype (model)
  "The prototype instance of a model class.

MODEL is a class name, a class or any instance of the class.  The functions
of the protocol with a MODEL parameter receive this object, so that their
methods specialise on the class and are inherited (D14).  The prototype's
slots are not initialised and must not be read."
  (class-designator-prototype model 'model "model"))

(defun command-prototype (command)
  "The prototype instance of a command class.

COMMAND is a class name, a class or any instance of the class.  ST:WEIGHT
and ST:ARGUMENTS receive this object (D14); its slots are not initialised."
  (class-designator-prototype command 'command "command"))

;;; ------------------------------------------------------------------
;;; Registration
;;; ------------------------------------------------------------------

(defvar *registrations* (make-hash-table :test 'eq)
  "Model class name -> list of (COMMAND-NAME . WEIGHT) in registration
order.  A weight of NIL records that the model removes an inherited
command.")

(defun register-command (model command &key (weight 1))
  "Attach the command class named COMMAND to the model class named MODEL.

WEIGHT is a non-negative real, the default value of ST:WEIGHT for the
command.  Subclasses of MODEL inherit the registration; registering the
command again for a subclass gives it another weight there.  Registering a
command twice for one model replaces the weight and keeps the command's
position.  Returns COMMAND."
  (check-type model symbol)
  (check-type command symbol)
  (check-type weight (real 0))
  (record-registration model command weight)
  command)

(defun unregister-command (model command)
  "Remove the command class named COMMAND from the model class named MODEL.

The removal is recorded for MODEL, so it also hides a registration that
MODEL would inherit from a superclass; the superclass keeps the command.
Returns COMMAND."
  (check-type model symbol)
  (check-type command symbol)
  (record-registration model command nil)
  command)

(defvar *registrations-version* 0
  "Counts the changes to `*registrations*`.  What is computed from the
registrations and kept, such as the functions a model mocks, is computed
again when it changes.")

(defun record-registration (model command weight)
  (incf *registrations-version*)
  (let ((entry (assoc command (gethash model *registrations*))))
    (if entry
        (setf (cdr entry) weight)
        (setf (gethash model *registrations*)
              (append (gethash model *registrations*)
                      (list (cons command weight)))))))

(defun forget-registration (model command)
  "Drop what is recorded about the command class named COMMAND for the
model class named MODEL: a registration, a weight or a removal.  Unlike
`st:unregister-command` nothing is left behind that hides an inherited
registration."
  (incf *registrations-version*)
  (let ((entries (remove command (gethash model *registrations*)
                         :key #'car)))
    (if entries
        (setf (gethash model *registrations*) entries)
        (remhash model *registrations*)))
  command)

(defun registered-commands (model)
  "The commands of a model class, as a fresh list of (COMMAND-NAME . WEIGHT).

MODEL is a class name, a class or a model instance.  Lookup follows the
class precedence list: the weight comes from the most specific class that
registers, re-weights or removes the command.  The order is stable: the
least specific class first, each class's commands in the order they were
first registered.  Removed commands are absent; a command registered with
weight 0 is present."
  (let* ((class (class-of (model-prototype model)))
         (classes (closer-mop:class-precedence-list class))
         (result '()))
    ;; Least specific first fixes the order; a more specific record
    ;; overrides the weight in place.
    (dolist (class (reverse classes))
      (loop for (command . weight) in (gethash (class-name class)
                                               *registrations*)
            for entry = (assoc command result)
            do (if entry
                   (setf (cdr entry) weight)
                   (push (cons command weight) result))))
    (delete nil (nreverse result) :key #'cdr)))

(defun registered-weight (model command)
  "The weight COMMAND was registered with for MODEL, or NIL.

MODEL is a class name, a class or a model instance; COMMAND is a class
name, a class or a command instance.  NIL means the command is not
registered for the model, or was removed from it."
  (let ((name (etypecase command
                (symbol command)
                (class (class-name command))
                (command (class-name (class-of command))))))
    (cdr (assoc name (registered-commands model)))))

;;; ------------------------------------------------------------------
;;; Command instances
;;; ------------------------------------------------------------------

(define-condition invalid-command (error)
  ((name :initarg :name :reader invalid-command-name
         :documentation "The command name that was given.")
   (arguments :initarg :arguments :initform '()
              :reader invalid-command-arguments
              :documentation "The argument plist that was given.")
   (reason :initarg :reason :reader invalid-command-reason
           :documentation "A string that says what does not fit."))
  (:report (lambda (condition stream)
             (format stream "Cannot build the command ~S from ~S: ~A"
                     (invalid-command-name condition)
                     (invalid-command-arguments condition)
                     (invalid-command-reason condition))))
  (:documentation
   "A command cannot be built from a name and an argument plist: the name
is not a command class, or the arguments do not fit the class's slots.  A
saved case that signals this is stale (4.6)."))

(document-functions
  (invalid-command-name
   "The command name that could not be made into a command.")
  (invalid-command-arguments
   "The argument plist that did not fit the command.")
  (invalid-command-reason
   "A string that says why the command could not be built."))

(defun command-name (command)
  "The name of COMMAND's class.  Steps and saved cases store it (D10)."
  (class-name (class-of command)))

(defgeneric command-argument-names (command)
  (:documentation
   "The names of COMMAND's argument slots, in argument order.

COMMAND is a command or a command prototype.  The default lists the direct
slots of the classes on the class precedence list, least specific class
first, each in definition order.  Only ST:COMMAND itself and its
superclasses are left out, so a mixin contributes arguments whether or not
it inherits from ST:COMMAND.  ST:DEFCOMMAND relies on this order for the
lambda list of its function.")
  (:method ((command command))
    (let ((base (find-class 'command))
          (names '()))
      (dolist (class (reverse (closer-mop:class-precedence-list
                               (finalized-class (class-of command)))))
        (unless (subtypep base class)
          (dolist (slot (closer-mop:class-direct-slots class))
            (when (eq :instance (closer-mop:slot-definition-allocation slot))
              (pushnew (closer-mop:slot-definition-name slot) names)))))
      (nreverse names))))

(defun command-arguments (command)
  "The arguments of COMMAND as a fresh plist, in argument order.

Each key is the keyword of an argument slot's name; unbound slots are left
out.  This is the plist ST:ARGUMENTS generates (D20)."
  (loop for name in (command-argument-names command)
        when (slot-boundp command name)
          collect (slot-key name)
          and collect (slot-value command name)))

(defun command-argument (command name)
  "The value of COMMAND's argument NAME, a slot name or its keyword."
  (let ((slot (find-argument-slot command name)))
    (unless slot
      (error "~S names no argument of the command ~S."
             name (command-name command)))
    (slot-value command slot)))

(defun find-argument-slot (command key)
  (find-if (lambda (name) (or (eq key name) (eq key (slot-key name))))
           (command-argument-names command)))

(defun copy-command (command &rest arguments)
  "Return a copy of COMMAND with some arguments replaced.

ARGUMENTS is a plist as returned by ST:COMMAND-ARGUMENTS, complete or
partial.  COMMAND is not changed; the copy keeps its callout answers.
Signals ST:INVALID-COMMAND when a key names no argument."
  (let ((copy (copy-instance command)))
    (loop for (key value) on arguments by #'cddr
          for slot = (find-argument-slot command key)
          do (unless slot
               (error 'invalid-command
                      :name (command-name command) :arguments arguments
                      :reason (format nil "~S names no argument slot." key)))
             (setf (slot-value copy slot) value))
    copy))

(defun command-with-answers (command answers)
  "Return a copy of COMMAND whose callout answers are ANSWERS, a list of
(NAME ANSWER) entries."
  (let ((copy (copy-instance command)))
    (setf (slot-value copy '%answers) answers)
    copy))

(defun answer (command name)
  "The answer generated for COMMAND's callout NAME (5.8).

The second value is true when the command has an answer under that name.
An answer is a real value in every phase, so ST:NEXT-STATE may inspect it."
  (let ((entry (assoc name (command-answers command))))
    (values (second entry) (and entry t))))

(defun make-command (name arguments &key answers)
  "Build a command from the class name NAME and the plist ARGUMENTS.

This is the inverse of ST:COMMAND-NAME with ST:COMMAND-ARGUMENTS, and how a
generated plist or a saved case becomes a command.  Slots are set directly,
so the class needs no initargs.  Signals ST:INVALID-COMMAND when NAME does
not name a command class, when a key names no argument slot or occurs
twice, or when an argument slot would be left unbound."
  (flet ((invalid (control &rest format-arguments)
           (error 'invalid-command
                  :name name :arguments arguments
                  :reason (apply #'format nil control format-arguments))))
    (let ((class (and (symbolp name) (find-class name nil))))
      (unless (and class
                   (subtypep class 'command)
                   (not (eq class (find-class 'command))))
        (invalid "~S does not name a command class." name))
      (let ((command (make-instance class :answers answers))
            (seen '()))
        (unless (evenp (length arguments))
          (invalid "the argument list is not a plist."))
        (loop for (key value) on arguments by #'cddr
              for slot = (find-argument-slot command key)
              do (cond ((null slot)
                        (invalid "~S names no argument slot." key))
                       ((member slot seen)
                        (invalid "the argument ~S is given twice." key)))
                 (push slot seen)
                 (setf (slot-value command slot) value))
        (dolist (slot (command-argument-names command))
          (unless (slot-boundp command slot)
            (invalid "the argument ~S is missing." (slot-key slot))))
        command))))

(defmethod print-object ((command command) stream)
  (if *print-readably*
      (call-next-method)
      (print-unreadable-object (command stream)
        (format stream "~S~{ ~S~}"
                (command-name command)
                (ignore-errors (command-arguments command))))))

;;; ------------------------------------------------------------------
;;; The context
;;; ------------------------------------------------------------------

(defvar *context*)

(setf (documentation '*context* 'variable)
      "The context of the execution in progress: the real resources that
ST:SETUP or ST:CALL-WITH-CONTEXT made for it.

Bound for the whole execution phase: around ST:EXECUTE, in worker threads
too, and around ST:POSTCONDITION, ST:INVARIANT and the dynamic
ST:NEXT-STATE.  Unbound during generation and shrink validation, where
reading it is a specification error; the function ST:CONTEXT reports that
directly.")

(defun context ()
  "The value of ST:*CONTEXT*.

Signals a ST:SPECIFICATION-ERROR when no execution is in progress, that is
during generation and shrink validation, where no real system exists."
  (if (boundp '*context*)
      *context*
      (specification-error
       :unbound-context
       "ST:*CONTEXT* was read outside the execution phase." '()
       :hint (unbound-context-hint))))

(defmacro without-context (&body body)
  "Evaluate BODY with ST:*CONTEXT* unbound, whatever the caller bound it
to.  Generation, validation and the replays of the shrinker run under it,
so that a model function that reads the context there fails in the same
way inside ST:WITH-CONTEXT as outside (5.1)."
  `(progv '(*context*) '()
     ,@body))

(defun unbound-context-hint ()
  "The hint attached to a read of ST:*CONTEXT* outside execution."
  (format nil "The context exists during execution only.  ST:WEIGHT, ~
ST:ARGUMENTS, ST:CALLOUTS, ST:PRECONDITION and ST:NEXT-STATE also run ~
during generation and shrink validation and must not use it; pass what a ~
call needs as an argument (D9)."))

;;; ------------------------------------------------------------------
;;; Generic functions
;;; ------------------------------------------------------------------

(defclass and-generic-function (closer-mop:standard-generic-function)
  ()
  (:metaclass closer-mop:funcallable-standard-class)
  (:documentation
   "The class of ST:PRECONDITION, ST:POSTCONDITION and ST:INVARIANT.

Their methods are combined with AND, which admits the qualifiers AND and
:AROUND only.  Implementations notice a method without a qualifier late, at
the first call, and then every call fails; this class refuses it when it is
defined."))

(defmethod add-method :before ((function and-generic-function) method)
  (let ((qualifiers (method-qualifiers method)))
    (unless (member qualifiers '((and) (:around)) :test #'equal)
      (let ((name (closer-mop:generic-function-name function)))
        (specification-error
         :invalid-qualifiers
         "A method on ~S needs the qualifier AND, but ~:[has none~;~:*has ~
~{~S~^ ~}~]." (list name qualifiers)
         :datum method :operation name
         :hint (format nil "Write (defmethod ~S and (...) ...).  The ~
methods of ~:*~S are combined with AND, so that a mixin can add a ~
condition; the only other qualifier allowed is :AROUND." name))))))

(defgeneric initial-state (model)
  (:documentation
   "The state every case of MODEL starts from.

MODEL is the class prototype.  The default makes an instance of the model
class, so a model with initforms needs no method.")
  (:method ((model model))
    (make-instance (class-of model))))

(defgeneric weight (state command-prototype)
  (:documentation
   "How likely the command is to be chosen in STATE: a non-negative real.

Called during generation with a symbolic STATE and the command's class
prototype.  The default is the weight the command was registered with for
the model, or 0 when it is not registered.  0 excludes the command in that
state.")
  (:method ((state model) (command command))
    (or (registered-weight state command) 0)))

(defgeneric arguments (state command-prototype)
  (:documentation
   "A generator of the argument plist of the command (D20).

Called during generation and argument shrinking with a symbolic STATE and
the command's class prototype.  The keys are the keywords of the command's
argument slots, as in ST:COMMAND-ARGUMENTS.  A plist of generators and
constants is accepted as shorthand for independent arguments, drawn in
plist order.  An argument may be a variable or a symbolic call taken from
STATE; it can be passed on but not inspected.  The default is the empty
plist, for a command without arguments.")
  (:method ((state model) (command command))
    '()))

(defgeneric precondition (state command)
  (:generic-function-class and-generic-function)
  (:method-combination and)
  (:documentation
   "True when COMMAND may run in STATE.

Called during generation, shrink validation and the interleaving check on a
symbolic state, and again at execution on the dynamic state; it must not
inspect a variable or a symbolic call.  Methods are combined with AND and
carry that qualifier:

  (defmethod st:precondition and ((state queue) (command put)) ...)

A method without the qualifier is refused with a specification error when
it is defined.  The default holds.")
  (:method and ((state model) (command command))
    t))

(defgeneric execute (command context)
  (:documentation
   "Run COMMAND against the real system and return its result.

COMMAND is a copy with its arguments resolved, CONTEXT the value
ST:*CONTEXT* is bound to.  The model state is not available (D9).

The lists, strings, vectors, arrays and hash tables among the arguments are
fresh copies of what the case holds, so the system may modify them: the
case that is replayed, shrunk, reported and saved does not change, and
neither does what the model sees.  Results of earlier steps are passed on
as the objects they are.  Two commands that were generated with the same
list therefore get two lists that are EQUAL and not EQ.  This holds in the
branches of a parallel case as in a sequential run.")
  (:method ((command command) context)
    (declare (ignore context))
    (specification-error
     :no-execute "The command ~S has no ST:EXECUTE method."
     (list (command-name command)) :command command :operation 'execute)))

(defgeneric next-state (state command result)
  (:documentation
   "The state after COMMAND ran in STATE and returned RESULT: a new
instance, usually made with ST:UPDATE (D4).

Called in every phase.  During generation RESULT is a variable and STATE
and the arguments may be symbolic.  The method may store RESULT or wrap it
in ST:CALL; it must never branch on it (D16).  The default returns STATE.")
  (:method ((state model) (command command) result)
    (declare (ignore result))
    state))

(defgeneric postcondition (state command result)
  (:generic-function-class and-generic-function)
  (:method-combination and)
  (:documentation
   "True when RESULT is a correct answer to COMMAND in STATE, the dynamic
state before the call.

Called at execution and in the verdict search of a parallel run; all values
are real.  Methods carry the AND qualifier, as for ST:PRECONDITION.  The
default holds.

The check holds when every method returned true and no assertion in it was
false: the runner evaluates it in an assertion scope of its own.  A
hand-written method must therefore return true itself; one that ends in
WHEN or DOLIST returns NIL and fails.  The :POST clause of ST:DEFCOMMAND
takes care of that for a clause that names an assertion operator.")
  (:method and ((state model) (command command) result)
    (declare (ignore result))
    t))

(defgeneric invariant (state)
  (:generic-function-class and-generic-function)
  (:method-combination and)
  (:documentation
   "True when the dynamic STATE is consistent, with itself and with the
real system, which the method may query through ST:*CONTEXT*.

Called at execution after every step.  Methods carry the AND qualifier.
The default holds.")
  (:method and ((state model))
    t))

(defgeneric expected-condition-p (state command condition)
  (:documentation
   "True when COMMAND is allowed to signal CONDITION in STATE.

The condition then becomes the step's result, wrapped in a ST:SIGNALLED
object, and goes to ST:NEXT-STATE and ST:POSTCONDITION like any result.
The default is false: a condition fails the step.")
  (:method ((state model) (command command) condition)
    (declare (ignore condition))
    nil))

(defgeneric callouts (state command)
  (:documentation
   "A generator of the external calls COMMAND is expected to make in
STATE, with their answers (5.8, D24).

Called during generation, argument shrinking and validation with a
symbolic STATE.  The default expects no call.")
  (:method ((state model) (command command))
    '()))

(defgeneric setup (model state)
  (:documentation
   "Build the real system for one execution and return its context.

MODEL is the class prototype, STATE the initial state of the case (D23),
which holds no symbolic value.  The default returns NIL.

When the method signals, nothing was set up as far as the library can
tell: ST:CLEANUP is not called, because there is no context to pass it,
and the case fails with that condition.  A method that acquires several
resources releases the ones it has when a later one fails.")
  (:method ((model model) state)
    (declare (ignore state))
    nil))

(defgeneric cleanup (model context)
  (:documentation
   "Release what ST:SETUP built.  MODEL is the class prototype, CONTEXT the
value ST:SETUP returned.  The default does nothing.")
  (:method ((model model) context)
    (declare (ignore context))
    nil))

(defgeneric call-with-context (model state function)
  (:documentation
   "Establish the context of one execution and call FUNCTION with it.

MODEL is the class prototype, STATE the initial state of the case (D23).
Returns what FUNCTION returns.  The default calls ST:SETUP, then FUNCTION,
then ST:CLEANUP under UNWIND-PROTECT.  A model that relies on WITH-...
macros specialises this function instead of ST:SETUP and ST:CLEANUP.")
  (:method ((model model) state function)
    (let ((context (setup model state)))
      (unwind-protect (funcall function context)
        (cleanup model context)))))

(defgeneric call-in-worker (context function)
  (:documentation
   "Call FUNCTION, of no arguments, in a worker thread of a parallel run.

It wraps the whole body of each thread, so a method can rebind special
variables or take a connection of its own there.  The default calls
FUNCTION.")
  (:method (context function)
    (declare (ignore context))
    (funcall function)))

;;; ------------------------------------------------------------------
;;; State equality (5.7)
;;; ------------------------------------------------------------------

(defgeneric state-equal (state-1 state-2)
  (:documentation
   "True when two model states, or two values held in them, are the same.

The interleaving check, the verdict search and the comparison of the
symbolic with the dynamic state (D16) use it.  The default compares
instances of one model or command class slot by slot, and values with
EQUAL extended to descend into lists, vectors and hash tables; variables
and symbolic calls compare by structure.  EQUALP is not used: strings that
differ in case are different.")
  (:method (a b)
    (equal a b))
  (:method ((a cons) (b cons))
    ;; Iterate along the spine so that long lists need no deep stack.
    (loop
      (unless (state-equal (car a) (car b))
        (return nil))
      (setf a (cdr a)
            b (cdr b))
      (unless (and (consp a) (consp b))
        (return (state-equal a b)))))
  (:method ((a vector) (b vector))
    (cond ((or (stringp a) (stringp b) (bit-vector-p a) (bit-vector-p b))
           (equal a b))
          (t
           (and (= (length a) (length b))
                (every #'state-equal a b)))))
  (:method ((a hash-table) (b hash-table))
    (and (eq (hash-table-test a) (hash-table-test b))
         (= (hash-table-count a) (hash-table-count b))
         (loop for key being the hash-keys of a using (hash-value value-a)
               always (multiple-value-bind (value-b presentp) (gethash key b)
                        (and presentp (state-equal value-a value-b))))))
  (:method ((a model) (b model))
    (slots-equal a b))
  (:method ((a command) (b command))
    (slots-equal a b)))

(defun slots-equal (a b)
  "True when A and B are of one class and agree in every slot."
  (or (eq a b)
      (and (eq (class-of a) (class-of b))
           (loop for name in (instance-slot-names (class-of a))
                 always (let ((bound-a (slot-boundp a name))
                              (bound-b (slot-boundp b name)))
                          (if (and bound-a bound-b)
                              (state-equal (slot-value a name)
                                           (slot-value b name))
                              (eq bound-a bound-b)))))))

;;; ------------------------------------------------------------------
;;; WITH-CONTEXT
;;; ------------------------------------------------------------------

(defun call-with-bound-context (model function
                                &key (initial-state nil initial-state-p))
  "Call FUNCTION, of no arguments, inside a context of the model class
MODEL, with ST:*CONTEXT* bound to it."
  (let* ((prototype (model-prototype model))
         (state (if initial-state-p
                    initial-state
                    (initial-state prototype))))
    (call-with-context prototype state
                       (lambda (context)
                         (let ((*context* context))
                           (funcall function))))))

(defmacro with-context ((model &key (initial-state nil initial-state-p))
                        &body body)
  "Run BODY inside a context of the model class named MODEL, for use at
the REPL: (st:with-context (queue) (put (new 1) 0)).

MODEL is a class name and is not evaluated.  The context is established
with ST:CALL-WITH-CONTEXT and ST:*CONTEXT* is bound to it, so a case pasted
from a report runs as it stands.  The context is built from the model's
ST:INITIAL-STATE unless :INITIAL-STATE gives another state (D23)."
  `(call-with-bound-context
    ',model (lambda () ,@body)
    ,@(when initial-state-p `(:initial-state ,initial-state))))
