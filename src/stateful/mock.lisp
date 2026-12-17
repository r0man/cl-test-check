;;;; mock.lisp --- callouts: expected external calls and their answers
;;;;
;;;; PLAN 5.8, D24.  A step stores the external calls its command is
;;;; expected to make, each with a pattern for the arguments and the
;;;; generated answers.  While the command runs, the functions it may call
;;;; are mocked: the answers are served, and a call that is not expected, a
;;;; call with other arguments and a call that never came fail the step.
;;;;
;;;; The value stored in `st:step-callouts` is plain data, so that it is
;;;; saved with the case (5.4): a list of entries
;;;;
;;;;   (NAME (FUNCTION . PATTERN) KIND ANSWERS)
;;;;
;;;; in the order of the callout clauses.  KIND is :ONCE for a call that is
;;;; expected once, :TIMES for a callout with a (:times ...) clause, whose
;;;; ANSWERS are in call order, and :NEVER for a callout that is not
;;;; expected in this state: its function is mocked all the same, so that a
;;;; call is noticed.

(in-package #:test.check.stateful)

;;; ------------------------------------------------------------------
;;; The wildcard, and answers that signal
;;; ------------------------------------------------------------------

(define-symbol-macro _ '_)

(setf (documentation '_ 'variable)
      "The wildcard of a callout pattern (5.8): it matches any argument,
as in (mailer:send st:_ st:_).  After &REST it matches any further
arguments.  It evaluates to itself.")

(defun signals (type)
  "A generator of the callout answer that makes the mock signal a
condition of the class named TYPE instead of returning:

  (gen:frequency (9 (gen:return :ok))
                 (1 (st:signals 'payments:timeout)))

The answer is a `st:signalled` object that holds the type only.  It is
saved as (:signals TYPE), and the mock makes the condition with
\(error TYPE), so the class must not need initargs.  A TYPE that names a
class which is no condition class is an error here; one that names no
class when the mock is to signal it is a specification error then."
  (check-type type (and symbol (not null)))
  (let ((class (find-class type nil)))
    (when (and class (not (subtypep class 'condition)))
      (error "~S cannot be the type of ST:SIGNALS: it names a class that ~
is not a condition class."
             type)))
  (gen:return (make-signalled :type type)))

;;; ------------------------------------------------------------------
;;; Entries
;;; ------------------------------------------------------------------

(defun callout-entry-p (object)
  "True when OBJECT has the shape of an entry of a step's callouts."
  (and (proper-list-p object)
       (= 4 (length object))
       (symbolp (first object))
       (consp (second object))
       (symbolp (first (second object)))
       (member (third object) '(:once :times :never))
       (proper-list-p (fourth object))))

(defun check-callout-entries (callouts command)
  "CALLOUTS, if it is a list of callout entries; otherwise signal a
specification error that names COMMAND."
  (unless (and (proper-list-p callouts) (every #'callout-entry-p callouts))
    (specification-error
     :invalid-callouts
     "ST:CALLOUTS generated ~S for the command ~S, which is not a list of ~
expected calls."
     (list callouts (and command (command-name command)))
     :datum callouts :operation 'callouts :command command
     :hint (format nil "Build the generator with ST:EXPECTED-CALLS, or ~
with a (:callouts ...) clause of ST:DEFCOMMAND.")))
  callouts)

(defmethod callout-answers ((callouts cons))
  (loop for (name nil kind answers) in callouts
        unless (eq kind :never)
          collect (list name (if (eq kind :once) (first answers) answers))))

(defun pattern-matches-p (pattern value)
  "True when VALUE fits PATTERN: the wildcard fits anything, a cons fits
a cons whose parts fit, and anything else must be `st:state-equal`."
  (cond ((eq pattern '_) t)
        ((and (consp pattern) (consp value))
         (and (pattern-matches-p (car pattern) (car value))
              (pattern-matches-p (cdr pattern) (cdr value))))
        (t (state-equal pattern value))))

;;; ------------------------------------------------------------------
;;; What is known about the callouts of a command
;;; ------------------------------------------------------------------

(defvar *mock-lock* (bordeaux-threads:make-lock "test-check mocks")
  "Guards the tables of this file.")

(defvar *command-callouts* (make-hash-table :test 'eq)
  "Command name -> list of (CALLOUT-NAME FUNCTION KIND), the callouts the
command declares.  The functions a model mocks are found here.")

(defvar *callouts-version* 0
  "Counts the changes to `*command-callouts*`; `guarded-functions` keeps
its answers until it changes.")

(defun register-callout (command name function kind)
  "Record that the command class named COMMAND has the callout NAME, a
call of FUNCTION that is expected once (KIND :ONCE) or a number of times
\(:TIMES)."
  (bordeaux-threads:with-lock-held (*mock-lock*)
    (let* ((known (gethash command *command-callouts*))
           (entry (assoc name known)))
      (cond ((null entry)
             (incf *callouts-version*)
             (setf (gethash command *command-callouts*)
                   (append known (list (list name function kind)))))
            ((not (and (eq function (second entry)) (eq kind (third entry))))
             (incf *callouts-version*)
             (setf (rest entry) (list function kind))))))
  name)

(defun register-callouts (command callouts)
  "Record CALLOUTS, a list of (NAME FUNCTION KIND), as all the callouts
of the command class named COMMAND; the empty list forgets the command."
  (bordeaux-threads:with-lock-held (*mock-lock*)
    ;; Always a new version: the command may have been registered for a
    ;; model just now, which changes what that model mocks.
    (incf *callouts-version*)
    (if callouts
        (setf (gethash command *command-callouts*) (copy-tree callouts))
        (remhash command *command-callouts*)))
  command)

(defun command-callouts (command)
  "The callouts known for the command class named COMMAND, a fresh list
of (NAME FUNCTION KIND)."
  (bordeaux-threads:with-lock-held (*mock-lock*)
    (copy-tree (gethash command *command-callouts*))))

(defun note-callouts (command callouts)
  "Add CALLOUTS, a list of (NAME FUNCTION KIND), to what is known about
the command class named COMMAND.  Unlike `register-callouts` nothing is
forgotten: a hand-written `st:callouts` method may return one of several
`st:expected-calls` forms, and every function any of them names is mocked."
  (dolist (callout callouts)
    (destructuring-bind (name function kind) callout
      (register-callout command name function kind)))
  command)

(defun note-callouts-changed ()
  "Make `guarded-functions` compute its answers again.  An
`st:expected-calls` form calls this when its code is loaded, so that a
`st:callouts` method that was written again is asked anew."
  (bordeaux-threads:with-lock-held (*mock-lock*)
    (incf *callouts-version*))
  nil)

(defgeneric mocked-functions (model)
  (:documentation
   "The names of functions that are mocked while any command of MODEL
runs, in addition to those the callouts of its commands name (5.8).  MODEL
is the class prototype; the default is the empty list.

The library finds the functions to mock by itself for the (:callouts ...)
clauses of `st:defcommand` and for an `st:callouts` method whose body is an
`st:expected-calls` form.  A method that computes its callouts in another
way, or that reads the state or the command before it reaches
`st:expected-calls`, cannot be asked before a case runs; name its functions
here, so that no command of the model reaches the real function:

  (defmethod st:mocked-functions ((model shop))
    '(payments:create-charge))

A call of such a function that no callout of the running step expects
fails the step as an unexpected call.")
  (:method ((model model))
    '()))

(defun command-models (name)
  "The names of the model classes the command class named NAME is
registered for."
  (loop for model being the hash-keys of *registrations*
        when (and (find-class model nil)
                  (assoc name (ignore-errors (registered-commands model))))
          collect model))

(defun probe-callouts (model command)
  "Ask the `st:callouts` method of the command class named COMMAND of the
model class named MODEL for its generator, with the class prototypes, and
drop the answer.  An `st:expected-calls` form records the functions it
names when it is reached, before anything is drawn; that is what the call
is made for.  A method that inspects the state or the command first
signals for the prototypes, whose slots are unbound, and is left alone."
  (ignore-errors
   (callouts (model-prototype model) (command-prototype command)))
  nil)

(defun compute-guarded-functions (name)
  "The entry `guarded-functions` keeps for the command class named NAME:
a list (CALLOUTS-VERSION REGISTRATIONS-VERSION FUNCTIONS MODELS)."
  (let* ((models (command-models name))
         (commands (remove-duplicates
                    (loop for model in models
                          append (mapcar #'car (ignore-errors
                                                (registered-commands
                                                 model)))))))
    ;; Outside the lock: a method that is asked registers its callouts.
    (dolist (model models)
      (loop for (other) in (ignore-errors (registered-commands model))
            do (probe-callouts model other)))
    (let ((callouts-version *callouts-version*)
          (registrations-version *registrations-version*))
      (bordeaux-threads:with-lock-held (*mock-lock*)
        (let ((functions '()))
          (dolist (other commands)
            (loop for (nil function) in (gethash other *command-callouts*)
                  do (pushnew function functions)))
          (setf (get name 'guarded-functions)
                (list callouts-version registrations-version functions
                      models)))))))

(defun guarded-functions (command)
  "The functions that are mocked while COMMAND runs, whatever its step
expects: those named by a callout of any command of a model that COMMAND
is registered for, and those the model names with `st:mocked-functions`
\(5.8).  A command of such a model that calls one of them without a callout
of its own makes an unexpected call.

The set is complete before the first command of a model runs: the callouts
of `st:defcommand` are recorded when the form is loaded, and the
`st:callouts` methods written by hand are asked once, see `probe-callouts`.

The answer is kept on the command's name and computed again when a callout
or a command was registered or removed since.  Reading it takes no lock:
the workers of a parallel run ask before every command, and must not be
lined up by it."
  (let* ((name (command-name command))
         (cached (get name 'guarded-functions)))
    (unless (and cached
                 (eql (first cached) *callouts-version*)
                 (eql (second cached) *registrations-version*))
      (setf cached (compute-guarded-functions name)))
    (let ((functions (third cached)))
      ;; Asked every time: a method may be defined at any moment.
      (dolist (model (fourth cached) functions)
        (dolist (function (mocked-functions (model-prototype model)))
          (unless (member function functions)
            (push function functions)))))))

;;; ------------------------------------------------------------------
;;; The generator of a step's callouts
;;; ------------------------------------------------------------------

(defvar *given-answers* nil
  "During validation: an alist from callout name to the answers the step
held, which are used up before anything is drawn (D24).")

(defun make-callouts-generator (command body &optional declared)
  "The generator of the callouts of COMMAND.  BODY is called with a
function that it calls once for each callout clause, in order:
\(expect name function kind when times pattern answer), where the last four
are thunks, TIMES possibly NIL.  That function returns the answer the
clause's name is bound to.

DECLARED is the list of (NAME FUNCTION KIND) of all the clauses.  It is
recorded for the command's class now, before anything is drawn, so that
the functions are mocked for every command of the model from the first
case on.

An answer form that yields a generator is drawn from once; validation
keeps the answer the step holds.  Any other value is the answer itself and
is taken as it is now: it may depend on the arguments, which shrinking and
`st:use-arguments` change."
  (note-callouts (command-name command) declared)
  (gen:make-generator
   (lambda (source size)
     (let ((entries '())
           (command-name (command-name command)))
       (flet ((expect (name function kind when times pattern answer)
                (declare (ignorable kind))
                (cond ((not (funcall when))
                       (push (list name (list function) :never '()) entries)
                       nil)
                      (t
                       (let ((count (if times (funcall times) 1)))
                         (unless (typep count '(integer 0))
                           (specification-error
                            :invalid-callouts
                            "The (:times ...) clause of the callout ~S of ~
~S gave ~S, which is not a number of calls."
                            (list name command-name count)
                            :datum count :operation 'callouts
                            :command command))
                         (let* ((pattern (funcall pattern))
                                (generator (funcall answer))
                                (given (assoc name *given-answers*))
                                (answers
                                  (loop repeat count
                                        collect
                                        (let* ((heldp (and (rest given) t))
                                               (held (and heldp
                                                          (pop (rest
                                                                given)))))
                                          (cond ((not (gen:generator-p
                                                       generator))
                                                 ;; A constant: never the
                                                 ;; value of other
                                                 ;; arguments.
                                                 generator)
                                                (heldp held)
                                                (t (gen:draw generator
                                                             source
                                                             size)))))))
                           (push (list name (cons function pattern) kind
                                       answers)
                                 entries)
                           (if (eq kind :once) (first answers) answers)))))))
         (with-specification-errors (:phase :symbolic :operation 'callouts
                                     :command command)
           (funcall body #'expect)))
       (nreverse entries)))))

(defun unmockable-reason (name)
  "Why the function named NAME cannot be mocked, a string that completes
\"... because \", or NIL when nothing speaks against it."
  (cond ((special-operator-p name) "it is a special operator")
        ((macro-function name) "it is a macro")
        ((and (symbol-package name)
              (test.check.impl:package-locked-p (symbol-package name)))
         (format nil "its package ~A is locked: a function of the language ~
or of the implementation cannot be replaced.  Call it through a function ~
of the system under test and mock that"
                 (package-name (symbol-package name))))
        (t nil)))

(defun parse-callout-clause (clause fail)
  "The parts of the callout CLAUSE as a list (name function pattern-form
answer-form when-form times-form timesp).  FAIL is called with a format
control and arguments when the clause is malformed."
  (when (and (proper-list-p clause)
             (consp (second clause))
             (consp (first (second clause))))
    (funcall fail "The callout ~S names the function ~S.  Only a function ~
that is named by a symbol can be mocked."
             (first clause) (first (second clause))))
  (unless (and (proper-list-p clause)
               (<= 3 (length clause))
               (symbolp (first clause))
               (first clause)
               (consp (second clause))
               (proper-list-p (second clause))
               (symbolp (first (second clause)))
               (first (second clause)))
    (funcall fail "~S is not a callout.  A callout is (name (function ~
pattern ...) answer-generator [(:when form)] [(:times form)])." clause))
  (let ((name (first clause))
        (function (first (second clause))))
    (when (or (keywordp name) (constantp name))
      (funcall fail "~S cannot name a callout: the name is bound as a ~
variable to the callout's answer, and this one is a constant."
               name))
    (let ((reason (unmockable-reason function)))
      (when reason
        (funcall fail "The callout ~S cannot mock ~S because ~A."
                 name function reason))))
  (destructuring-bind (name (function &rest patterns) answer &rest options)
      clause
    (let ((when-form t)
          (times-form nil)
          (timesp nil)
          (seen '()))
      (dolist (option options)
        (unless (and (proper-list-p option)
                     (= 2 (length option))
                     (member (first option) '(:when :times)))
          (funcall fail "~S is not an option of the callout ~S; the ~
options are (:when form) and (:times form)." option name))
        (when (member (first option) seen)
          (funcall fail "The callout ~S has two ~S options."
                   name (first option)))
        (push (first option) seen)
        (ecase (first option)
          (:when (setf when-form (second option)))
          (:times (setf times-form (second option)
                        timesp t))))
      (let* ((rest (member '&rest patterns))
             (pattern-form
               (cond ((null rest) `(list ,@patterns))
                     ((= 2 (length rest))
                      `(list* ,@(ldiff patterns rest) ,(second rest)))
                     (t (funcall fail "In the pattern of the callout ~S, ~
&REST is followed by one pattern for the remaining arguments." name)))))
        (list name function pattern-form answer when-form times-form
              timesp)))))

(defun expected-calls-form (command clauses fail)
  "The form that makes the callouts generator of the command the form
COMMAND evaluates to, and the list of (NAME FUNCTION KIND) of CLAUSES."
  (let ((parsed (mapcar (lambda (clause) (parse-callout-clause clause fail))
                        clauses))
        (expect (gensym "EXPECT")))
    (loop for (name . rest) on (mapcar #'first parsed)
          do (when (member name rest)
               (funcall fail "Two callouts are named ~S." name)))
    (let ((declared (loop for (name function nil nil nil nil timesp)
                            in parsed
                          collect (list name function
                                        (if timesp :times :once)))))
      (values
       `(progn
          ;; When this code is loaded: what the model mocks may have
          ;; changed.
          (load-time-value (note-callouts-changed))
          (make-callouts-generator
           ,command
           (lambda (,expect)
             (let* ,(loop for (name function pattern answer when times timesp)
                            in parsed
                          collect `(,name
                                    (funcall ,expect ',name ',function
                                             ,(if timesp :times :once)
                                             (lambda () ,when)
                                             ,(and timesp `(lambda () ,times))
                                             (lambda () ,pattern)
                                             (lambda () ,answer))))
               (declare (ignorable ,@(mapcar #'first parsed)))
               nil))
           ',declared))
       declared))))

(defmacro expected-calls ((command) &body clauses)
  "A generator of the external calls COMMAND, a command instance, is
expected to make, with their answers: the value of a hand-written
`st:callouts` method (5.8).

  (defmethod st:callouts ((state shop) (command pay))
    (st:expected-calls (command)
      (charge (payments:create-charge st:_ (amount-of command))
              (gen:frequency (9 (gen:return :ok))
                             (1 (st:signals 'payments:timeout))))
      (receipt (mailer:send st:_ st:_)
               (gen:return :sent)
               (:when (eq charge :ok)))))

Each clause is (NAME (FUNCTION PATTERN ...) ANSWER OPTION ...), exactly as
in the (:callouts ...) clause of `st:defcommand`.  NAME names the callout;
`(st:answer command 'name)` reads its answer.  FUNCTION is the function to
mock.  A PATTERN is a form whose value the argument must equal, or `st:_`
for any argument; &REST before the last pattern lets it stand for all
further arguments.  ANSWER is a form: when it yields a generator the answer
is drawn from it, with the step's arguments and from the step's buffer, and
kept with the step; any other value is the answer itself, and is computed
again from the arguments whenever they change, as in (* 2 amount).  The
options are (:when FORM), which
makes the call expected only when FORM is true, and (:times FORM), which
expects the call that many times and makes the answer the list of the
answers in call order.

The clauses are evaluated in order when a step is generated and again when
it is validated (D24), and each sees the answers of the clauses before it
under their names.  The state and the arguments may be symbolic there and
must not be inspected; answers are real values.

While a command of the model runs, every function that a callout of any
of the model's commands names is mocked, so a call that no callout of the
running step expects fails the step as an unexpected call, also in a
command that has no callouts.  The functions are known before the first
case runs: the form records them when it is reached, and the library asks
every `st:callouts` method of the model once, with the class prototypes.  A
method that reads the state or the command before it reaches this form, or
that builds its callouts in another way, cannot be asked like that; name
its functions with a method on `st:mocked-functions`.

A function that has no method made by `st:defmock` is mocked by replacing
its global definition, which a call compiled inline does not see.  A
stand-in whose body only signals, such as
\(defun create-charge (account amount) (error \"not in tests\")), tells the
compiler that the function never returns, and compiled callers in the same
file then fail with \"Function CREATE-CHARGE declared to return NIL returned
1 value\" when the mock does return; declaim it first:
\(declaim (notinline create-charge) (ftype (function (t t) t) create-charge))."
  (values (expected-calls-form command clauses #'error)))

(defun expand-defcommand-callouts (model command slots arguments clauses)
  "The value of `*callouts-expander*`: the forms and the callout names of
the (:callouts ...) clauses of the command COMMAND of MODEL."
  (when (null clauses)
    ;; A command without callouts: forget those of an earlier definition.
    (return-from expand-defcommand-callouts
      (values `((register-callouts ',command '())) '())))
  (let ((state-variable (gensym "STATE"))
        (command-variable (gensym "COMMAND")))
    (multiple-value-bind (form callouts)
        (expected-calls-form command-variable clauses
                             (lambda (control &rest format-arguments)
                               (definition-error
                                "The command ~S: ~?"
                                command control format-arguments)))
      (dolist (name (mapcar #'first callouts))
        (when (member name arguments)
          (definition-error
           "The command ~S has an argument and a callout named ~S.  ~
ST:DEFCOMMAND binds both by name and shadows nothing silently: rename the ~
callout."
           command name)))
      (values
       `((register-callouts ',command ',callouts)
         (defmethod callouts ((,state-variable ,model)
                              (,command-variable ,command))
           (let ((state ,state-variable)
                 ,@(loop for slot in slots
                         collect `(,slot (slot-value ,state-variable
                                                     ',slot))))
             (declare (ignorable state ,@slots))
             (let ,(loop for argument in arguments
                         collect `(,argument (slot-value ,command-variable
                                                         ',argument)))
               (declare (ignorable ,@arguments))
               ,form))))
       (mapcar #'first callouts)))))

(setf *callouts-expander* 'expand-defcommand-callouts)

;;; ------------------------------------------------------------------
;;; Validation (D24)
;;; ------------------------------------------------------------------

(defun replay-callouts (generator)
  "The value of the callouts generator GENERATOR for its simplest
choices.  The empty buffer comes first; a generator that rejects it, as
one built with GEN:SUCH-THAT may, is tried with a few other fixed buffers.
The second value is false when none of them was accepted."
  (flet ((attempt (choices)
           (multiple-value-bind (value canonical spans status)
               (tc:replay-generator generator choices 30)
             (declare (ignore canonical spans))
             (when (eq status :ok)
               (return-from replay-callouts (values value t))))))
    (attempt (tc:choices))
    (loop for choice from 1 to 7
          do (attempt (apply #'tc:choices
                             (make-list 16 :initial-element choice))))
    (values nil nil)))

(defmethod validated-callouts ((state model) (command command) callouts)
  (let ((generator (with-specification-errors
                       (:phase :symbolic :operation 'callouts
                        :command command :state state)
                     (callouts state command))))
    (cond ((and (null generator) (null callouts))
           callouts)
          (t
           (let ((new
                   (if (gen:generator-p generator)
                       ;; The answers the step holds are used first; a
                       ;; newly expected call takes its simplest answer.
                       (let ((held (loop for (name nil nil answers)
                                           in (check-callout-entries callouts
                                                                     command)
                                         collect (cons name answers))))
                         (multiple-value-bind (value foundp)
                             (let ((*given-answers* (copy-tree held)))
                               ;; COPY-TREE, because every attempt uses
                               ;; the answers up.
                               (replay-callouts
                                (gen:make-generator
                                 (lambda (source size)
                                   (setf *given-answers* (copy-tree held))
                                   (gen:draw generator source size)))))
                           (unless foundp
                             ;; An expectation computed for another state
                             ;; must not be kept (D24).
                             (specification-error
                              :invalid-callouts
                              "The callouts of ~S cannot be computed again ~
for a changed state: the answer generators reject their simplest choices."
                              (list (command-name command))
                              :operation 'callouts :command command
                              :state state
                              :hint (format nil "Validation gives a newly ~
expected call the simplest answer of its generator.  Write the answer ~
generator so that its first alternative is acceptable, for example with ~
GEN:ELEMENT over the allowed answers instead of GEN:SUCH-THAT.")))
                           (check-callout-entries value command)))
                       (check-callout-entries generator command))))
             (if (state-equal new callouts) callouts new))))))

;;; ------------------------------------------------------------------
;;; Mock objects: the preferred installation route
;;; ------------------------------------------------------------------

(defclass mock ()
  ()
  (:documentation
   "The base class of mock objects (5.8).

A mock object stands in for a collaborator the system under test reaches
through generic functions: a mailer, a payment client.  `st:defmock`
defines a subclass whose methods on those functions hand each call to the
callouts of the running step.  The model's `st:setup` gives the system an
instance in place of the real collaborator; nothing global is replaced."))

(defvar *mock-functions* (make-hash-table :test 'eq)
  "The names of the generic functions that have a method made by
`st:defmock`.  A callout of such a function installs nothing.")

(defun register-mock-function (name)
  "Record that the generic function NAME has a method for a mock object."
  (bordeaux-threads:with-lock-held (*mock-lock*)
    (setf (gethash name *mock-functions*) t))
  name)

(defun mock-function-p (name)
  "True when the function NAME is mocked through mock objects."
  (bordeaux-threads:with-lock-held (*mock-lock*)
    (values (gethash name *mock-functions*))))

(defun mock-method-form (class clause)
  "The method that the clause CLAUSE of `st:defmock` defines for CLASS."
  (unless (and (proper-list-p clause)
               (= 2 (length clause))
               (symbolp (first clause))
               (proper-list-p (second clause)))
    (error "~S is not a clause of ST:DEFMOCK ~S; a clause is ~
\(generic-function lambda-list)." clause class))
  (destructuring-bind (function lambda-list) clause
    (let* ((tail (member-if (lambda (item) (member item lambda-list-keywords))
                            lambda-list))
           (required (ldiff lambda-list tail))
           (names (mapcar (lambda (parameter)
                            (if (consp parameter) (first parameter) parameter))
                          required))
           (after-optional (member-if
                            (lambda (item) (member item lambda-list-keywords))
                            (rest (member '&optional tail))))
           ;; Each optional parameter as (variable default supplied-p), so
           ;; that only the arguments that were given are handed on.
           (optional (loop for item in (ldiff (rest (member '&optional tail))
                                              after-optional)
                           collect (destructuring-bind
                                       (variable &optional default supplied)
                                       (if (consp item) item (list item))
                                     (list variable default
                                           (or supplied
                                               (gensym "SUPPLIED"))))))
           (keys (loop for item in (rest (member '&key tail))
                       until (member item lambda-list-keywords)
                       collect (cond ((symbolp item) item)
                                     ((consp (first item))
                                      (second (first item)))
                                     (t (first item)))))
           (rest-variable (second (member '&rest tail)))
           (restp (or rest-variable (member '&key tail))))
      (when (null required)
        (error "The method of ~S for the mock ~S needs a required ~
parameter to specialise." function class))
      (when (and restp (null rest-variable))
        ;; Keyword arguments are passed on as they were given.
        (setf rest-variable (gensym "REST")
              after-optional (let ((key (member '&key after-optional)))
                               (append (ldiff after-optional key)
                                       (list '&rest rest-variable)
                                       key))))
      `(progn
         (register-mock-function ',function)
         (defmethod ,function
             (,@(if (some #'consp required)
                    required
                    (cons (list (first required) class) (rest required)))
              ,@(when optional `(&optional ,@optional))
              ,@(if (member '&optional tail)
                    after-optional
                    (if (and restp (not (member '&rest tail)))
                        (let ((key (member '&key tail)))
                          (append (ldiff tail key)
                                  (list '&rest rest-variable)
                                  key))
                        tail)))
           ,@(when keys `((declare (ignorable ,@keys))))
           (apply #'mock-call ',function ,@names
                  (nconc ,@(loop for (variable nil supplied) in optional
                                 collect `(when ,supplied (list ,variable)))
                         ,(and restp `(copy-list ,rest-variable)))))))))

(defmacro defmock (name superclasses &body clauses)
  "Define the class NAME of mock objects and its methods (5.8).

  (st:defmock mock-mailer ()
    (mailer:send (mailer address text))
    (mailer:quota (mailer &optional limit)))

NAME becomes a class with `st:mock` added to SUPERCLASSES.  Each clause is
\(GENERIC-FUNCTION LAMBDA-LIST) and defines a method that hands the call,
with the arguments it was given, to the callouts of the running step: the
method returns the answer generated for the call, or signals when the
answer says so.  An optional argument that was not supplied is not handed
on.  The first required parameter is specialised on NAME, unless the
lambda list specialises a parameter itself.  A documentation string may
come before the clauses.

A callout whose function has such a method installs nothing globally; the
pattern usually has `st:_` in the place of the mock object."
  (let ((documentation (and (stringp (first clauses)) (pop clauses))))
    `(progn
       (defclass ,name (,@superclasses
                        ,@(unless (member 'mock superclasses) '(mock)))
         ()
         ,@(when documentation `((:documentation ,documentation))))
       ,@(mapcar (lambda (clause) (mock-method-form name clause)) clauses)
       ',name)))

;;; ------------------------------------------------------------------
;;; The calls of one command
;;; ------------------------------------------------------------------

(define-condition mock-failure (error)
  ((kind :initarg :kind :reader mock-failure-kind
         :documentation ":UNEXPECTED-CALL or :ARGUMENT-MISMATCH.")
   (message :initarg :message :reader mock-failure-message
            :documentation "What the mock was called with, and what the
step expected."))
  (:report (lambda (condition stream)
             (write-string (mock-failure-message condition) stream)))
  (:documentation
   "A mock was called in a way its step does not expect: with a call that
is not expected at all, or with arguments that fit no expected call.  It is
signalled from the mocked call, so that the command stops there; the step
fails as an unexpected call or an argument mismatch even when the system
under test handles the error."))

(document-functions
  (mock-failure-kind
   "The kind of the mock failure CONDITION: :UNEXPECTED-CALL or
:ARGUMENT-MISMATCH.")
  (mock-failure-message
   "The text of the mock failure CONDITION: the call that was made and
what the step expected."))

(defstruct (expectation (:constructor make-expectation
                            (name function pattern answers))
                        (:copier nil))
  "One callout of a running command: ANSWERS are those not yet served."
  (name nil :type symbol :read-only t)
  (function nil :type symbol :read-only t)
  (pattern nil :read-only t)
  (answers '() :type list)
  (served 0 :type (integer 0)))

(defstruct (session (:constructor make-session
                        (command-name expectations functions))
                    (:copier nil))
  "The callouts of one command while it runs.  FUNCTIONS are the names of
the mocked functions, INSTALLED those whose global definition the session
has replaced.  FAILURE is the first call the mock refused, a list (KIND
MESSAGE).  THREAD is the thread that executes the command.  A session that
was RELEASED belonged to a thread that died or was abandoned; its mocks
have been given back.  LOCK guards the expectations: a thread the command
started may call a mock too."
  (command-name nil :type symbol :read-only t)
  (expectations '() :type list :read-only t)
  (functions '() :type list :read-only t)
  (lock (bordeaux-threads:make-lock "test-check mock session") :read-only t)
  (thread (bordeaux-threads:current-thread))
  (installed '() :type list)
  (released nil)
  (failure nil)
  (calls '() :type list))

(defvar *mock-session* nil
  "The session of the command that the current thread is executing, or
NIL.  It is bound per thread, so the mocks serve and check each worker of
a parallel run on its own (5.8).")

(defvar *active-sessions* '()
  "The sessions of the commands that are being executed, in any thread.
A mocked call from a thread without a session of its own is attributed
through this list.  Guarded by `*mock-lock*`.")

(defun pattern-string (object)
  "OBJECT, a call or a pattern, on one line, with the wildcard as _."
  (cond ((eq object '_) "_")
        ((and (consp object) (proper-list-p object))
         (format nil "(~{~A~^ ~})" (mapcar #'pattern-string object)))
        (t (one-line object 120))))

(defun call-text (function arguments)
  "The call of FUNCTION with ARGUMENTS on one line."
  (pattern-string (cons function arguments)))

(defun pattern-text (expectation)
  "The call EXPECTATION expects, on one line."
  (call-text (expectation-function expectation)
             (expectation-pattern expectation)))

(defun record-failure (session kind message)
  "Make (KIND MESSAGE) the failure of SESSION unless it has one.  The
caller holds the session's lock."
  (unless (session-failure session)
    (setf (session-failure session) (list kind message))))

(defun serve-call (session function arguments)
  "Answer a call of the mocked FUNCTION with ARGUMENTS from SESSION: the
first callout of that function that still has an answer and whose pattern
fits takes the call.  Calls of different functions are served in any
order.  A call that is refused is recorded in the session and signalled."
  (multiple-value-bind (outcome value)
      (bordeaux-threads:with-lock-held ((session-lock session))
        (push (cons function arguments) (session-calls session))
        (let* ((command (session-command-name session))
               (declared (remove function (session-expectations session)
                                 :key #'expectation-function :test-not #'eq))
               (open (remove-if-not #'expectation-answers declared))
               (match (find-if (lambda (expectation)
                                 (pattern-matches-p
                                  (expectation-pattern expectation)
                                  arguments))
                               open))
               (*print-pretty* nil))
          (flet ((refuse (kind control &rest format-arguments)
                   (let ((message (apply #'format nil control
                                         format-arguments)))
                     (record-failure session kind message)
                     (values kind message))))
            (cond (match
                   (incf (expectation-served match))
                   (values :answer (pop (expectation-answers match))))
                  (open
                   (refuse :argument-mismatch
                           "~S called ~A, but the callout ~S expects ~A."
                           command (call-text function arguments)
                           (expectation-name (first open))
                           (pattern-text (first open))))
                  ((some (lambda (expectation)
                           (plusp (expectation-served expectation)))
                         declared)
                   (refuse :unexpected-call
                           "~S called ~A, a call of ~S more than the ~D ~
expected."
                           command (call-text function arguments) function
                           (reduce #'+ declared :key #'expectation-served)))
                  (t
                   (refuse :unexpected-call
                           "~S called ~A; no call of ~S is expected here."
                           command (call-text function arguments)
                           function))))))
    ;; Signalled outside the lock.
    (cond ((not (eq outcome :answer))
           (error 'mock-failure :kind outcome :message value))
          ((%signalled-p value)
           (signal-answer session function (%signalled-type value)))
          (t value))))

(defun signal-answer (session function type)
  "Signal the condition of the class named TYPE, the answer to a call of
FUNCTION.  A type that cannot be signalled is the model's fault."
  (let ((condition
          (handler-case
              (progn
                (unless (and (find-class type nil)
                             (subtypep type 'condition))
                  (error "~S does not name a condition class." type))
                (make-condition type))
            (error (cause)
              (let ((message
                      (format nil "The answer (ST:SIGNALS '~S) to the call ~
of ~S cannot be signalled: ~A"
                              type function cause)))
                (bordeaux-threads:with-lock-held ((session-lock session))
                  (record-failure session :specification-error message))
                (specification-error
                 :invalid-callouts "~A" (list message)
                 :datum type :operation 'callouts :cause cause
                 :hint (format nil "ST:SIGNALS takes the name of a ~
condition class that can be made without initargs.")))))))
    (error condition)))

(defun prune-sessions ()
  "Drop the active sessions whose thread has died or was abandoned by a
parallel run, and give their mocks back.  The caller holds `*mock-lock*`."
  (let ((abandoned (abandoned-threads)))
    (setf *active-sessions*
          (remove-if
           (lambda (session)
             (let ((thread (session-thread session)))
               (when (or (not (bordeaux-threads:thread-alive-p thread))
                         (member thread abandoned))
                 (setf (session-released session) t)
                 (dolist (name (session-installed session))
                   (release-global-mock name session))
                 (setf (session-installed session) '())
                 t)))
           *active-sessions*))))

(defun session-for-call (function arguments)
  "The session that is to answer a call of the mocked FUNCTION with
ARGUMENTS in the current thread, or NIL when the call belongs to no
mocked command.

The session of the thread's own command takes the call.  A thread without
one, such as a thread the command started, is attributed to the command
that is running, when exactly one running command mocks FUNCTION.  When
several do, as in the branches of a parallel run, nobody can tell whose
call it is: it is refused, and every one of those commands fails with an
unexpected call."
  (let ((own *mock-session*))
    (if own
        (and (member function (session-functions own)) own)
        (let ((candidates
                (bordeaux-threads:with-lock-held (*mock-lock*)
                  (when *active-sessions*
                    (prune-sessions)
                    (remove-if-not (lambda (session)
                                     (member function
                                             (session-functions session)))
                                   *active-sessions*)))))
          (cond ((null candidates) nil)
                ((null (rest candidates)) (first candidates))
                (t
                 (let ((message
                         (let ((*print-pretty* nil))
                           (format nil "~A was called from a thread that ~
executes no command, while ~D commands that mock ~S were running (~{~S~^, ~
~}); the call cannot be attributed to one of them."
                                   (call-text function arguments)
                                   (length candidates) function
                                   (mapcar #'session-command-name
                                           candidates)))))
                   (dolist (session candidates)
                     (bordeaux-threads:with-lock-held ((session-lock session))
                       (record-failure session :unexpected-call message)))
                   (error 'mock-failure :kind :unexpected-call
                                        :message message))))))))

(defun mock-call (function &rest arguments)
  "Hand a call of FUNCTION, a symbol, with ARGUMENTS to the callouts of
the command that is being executed, and return the answer generated for
it, or signal as that answer says.

This is the body of a method that `st:defmock` defines; a hand-written
method of a mock object calls it the same way.  The call goes to the
command the current thread executes, and from a thread the command
started to the one command that is running.  A `st:mock-failure` is
signalled when that command does not expect the call, and an error when no
command is running."
  (let ((session
          (or *mock-session*
              (session-for-call function arguments)
              ;; No running command mocks FUNCTION; if one command runs
              ;; at all, the call is its unexpected call.
              (let ((active (bordeaux-threads:with-lock-held (*mock-lock*)
                              (copy-list *active-sessions*))))
                (and active (null (rest active)) (first active))))))
    (unless session
      (error "The mock of ~S was called outside the execution of a ~
command: ~A.  A mock answers only while a step of a model with callouts ~
runs, or inside ST:WITH-ANSWERS."
             function (call-text function arguments)))
    (serve-call session function arguments)))

;;; ------------------------------------------------------------------
;;; Replacing a global function: the other route
;;; ------------------------------------------------------------------

(defstruct (global-mock (:constructor make-global-mock (name))
                        (:copier nil))
  "A function whose global definition is replaced while commands that
mock it run.  COUNT is the number of sessions that have it installed,
which may belong to threads of a parallel run; CALLS counts the calls the
replacement has handed to a session, added up when each session ends.
ORIGINAL is the definition that was replaced at the last installation; it
is never cleared, because the replacement may be called after the mock was
uninstalled, through a function object that somebody kept."
  (name nil :type symbol :read-only t)
  (original nil)
  (replacement nil)
  (count 0 :type (integer 0))
  (calls 0 :type (integer 0)))

(defvar *global-mocks* (make-hash-table :test 'eq)
  "Function name -> `global-mock`.")

(defun declaimed-inline-p (name)
  "True when the function NAME is known to be declaimed INLINE, in which
case compiled callers do not see a replaced global definition."
  (values (test.check.impl:function-declaimed-inline-p name)))

(defun global-mock-function (mock)
  "The function that stands in for the global definition of MOCK's
function.  A call that belongs to a running command which mocks the
function is served from that command's callouts, see `session-for-call`;
any other call goes to the original definition."
  (let ((name (global-mock-name mock)))
    (lambda (&rest arguments)
      (let ((session (session-for-call name arguments)))
        (if session
            ;; The call is counted by its session, under the session's
            ;; lock, and added to the mock's count when the session ends:
            ;; the workers of a parallel run share no counter here.
            (serve-call session name arguments)
            ;; Read once: an installation in another thread may replace it.
            (let ((original (global-mock-original mock)))
              (if original
                  (apply original arguments)
                  (error 'undefined-function :name name))))))))

(defun install-global-mock (name)
  "Replace the global definition of the function NAME, unless a running
command already has.  A function that cannot be replaced is refused with
a specification error before anything is touched."
  (let ((reason (unmockable-reason name)))
    (when reason
      (specification-error
       :invalid-callouts "~S cannot be mocked because ~A."
       (list name reason) :datum name :operation 'callouts)))
  (bordeaux-threads:with-lock-held (*mock-lock*)
    (let ((mock (or (gethash name *global-mocks*)
                    (setf (gethash name *global-mocks*)
                          (make-global-mock name)))))
      (when (zerop (global-mock-count mock))
        (unless (global-mock-replacement mock)
          (setf (global-mock-replacement mock) (global-mock-function mock)))
        (let ((current (and (fboundp name) (fdefinition name))))
          ;; A mock that an abandoned thread left installed is still in
          ;; place; its original stays the original.
          (unless (eq current (global-mock-replacement mock))
            (setf (global-mock-original mock) current)))
        (setf (fdefinition name) (global-mock-replacement mock)))
      (incf (global-mock-count mock))
      mock)))

(defun release-global-mock (name &optional session)
  "Undo one installation of the mock of NAME; the last one restores the
original definition.  The calls of NAME that SESSION, the session that
held the installation, received are added to the mock's count.  The
caller holds `*mock-lock*`."
  (let ((mock (gethash name *global-mocks*)))
    (when (and mock session)
      (incf (global-mock-calls mock)
            (bordeaux-threads:with-lock-held ((session-lock session))
              (count name (session-calls session) :key #'car))))
    (when (and mock (plusp (global-mock-count mock)))
      (when (zerop (decf (global-mock-count mock)))
        ;; Restore only what is still ours: a definition made while the
        ;; mock was installed, for example by recompiling the function,
        ;; stays.
        (when (and (fboundp name)
                   (eq (fdefinition name) (global-mock-replacement mock)))
          (if (global-mock-original mock)
              (setf (fdefinition name) (global-mock-original mock))
              (fmakunbound name)))))))

(defun mock-never-called-p (name)
  "True when the function NAME is mocked by replacing its global
definition and the replacement has never served a call."
  (bordeaux-threads:with-lock-held (*mock-lock*)
    (let ((mock (gethash name *global-mocks*)))
      (and mock (zerop (global-mock-calls mock))))))

(defun call-with-session (session function)
  "Call FUNCTION, of no arguments, as the command of SESSION: the session
is bound for the current thread and listed as active, and the functions it
mocks globally are replaced; all of this is undone under UNWIND-PROTECT."
  (unwind-protect
       (progn
         (bordeaux-threads:with-lock-held (*mock-lock*)
           (prune-sessions)
           (push session *active-sessions*))
         (dolist (name (remove-if #'mock-function-p
                                  (session-functions session)))
           (install-global-mock name)
           (push name (session-installed session)))
         (let ((*mock-session* session))
           (funcall function)))
    (bordeaux-threads:with-lock-held (*mock-lock*)
      (unless (session-released session)
        (setf *active-sessions* (remove session *active-sessions*))
        (dolist (name (session-installed session))
          (release-global-mock name session))
        (setf (session-installed session) '())))))

(defun missing-call-failure (session)
  "The failure of SESSION's command for the calls it did not make, a
list (:MISSING-CALL message), or NIL when every expected call was made."
  (let ((open (remove-if-not #'expectation-answers
                             (session-expectations session))))
    (when open
      (let* ((first (first open))
             (function (expectation-function first))
             (*print-pretty* nil))
        (list :missing-call
              (format nil "~S did not call ~A, the callout ~S~@[ (~A)~].~
~@[  It called: ~{~A~^, ~}.~]~@[~A~]"
                      (session-command-name session)
                      (pattern-text first)
                      (expectation-name first)
                      (missing-count-text open)
                      (loop for (name . arguments)
                              in (reverse (session-calls session))
                            collect (call-text name arguments))
                      (uncalled-mock-hint function)))))))

(defun missing-count-text (open)
  "A note on how many calls the expectations OPEN still wait for, or NIL
when it is the one call of the first of them."
  (let ((total (reduce #'+ open :key (lambda (expectation)
                                       (length (expectation-answers
                                                expectation))))))
    (unless (= 1 total)
      (format nil "~D expected calls were not made" total))))

(defun uncalled-mock-hint (function)
  "What to say when the mock of FUNCTION, installed by replacing the
global definition, may never have been reached: NIL, or a sentence."
  (cond ((mock-function-p function) nil)
        ((declaimed-inline-p function)
         (format nil "~%  ~S is declaimed INLINE: its compiled callers do ~
not see the mock.  Declaim it NOTINLINE for the tests, or mock it through ~
a mock object (ST:DEFMOCK)."
                 function))
        ((compiler-macro-function function)
         (format nil "~%  ~S has a compiler macro: compiled callers may ~
not call the function by its name, and then do not see the mock.  Mock it ~
through a mock object (ST:DEFMOCK)."
                 function))
        ((mock-never-called-p function)
         (format nil "~%  The mock of ~S replaces the global definition ~
and has never been called.  If the system does call ~:*~S here, the call ~
was compiled inline or bypasses the function's name.  Declaim the function ~
NOTINLINE before its callers are compiled, or use a mock object ~
(ST:DEFMOCK)."
                 function))
        (t nil)))

(defmethod call-with-callouts (callouts (command command) environment
                               function)
  (let ((guarded (guarded-functions command)))
    (if (and (null callouts) (null guarded))
        (values (funcall function) nil)
        (let* ((entries (resolve (check-callout-entries callouts command)
                                 environment))
               (session
                 (make-session
                  (command-name command)
                  (loop for (name call kind answers) in entries
                        unless (eq kind :never)
                          collect (make-expectation name (first call)
                                                    (rest call)
                                                    (copy-list answers)))
                  (union guarded
                         (remove-duplicates
                          (loop for (nil call) in entries
                                collect (first call)))))))
          ;; A function that only this step names came from a generator
          ;; built by hand; from now on the model's other commands mock it
          ;; too.
          (loop for (name call kind) in entries
                unless (member (first call) guarded)
                  do (register-callout (command-name command) name
                                       (first call)
                                       (if (eq kind :times) :times :once)))
          (let ((result (call-with-session session function)))
            (values result
                    (bordeaux-threads:with-lock-held ((session-lock session))
                      (or (session-failure session)
                          (missing-call-failure session)))))))))

(defmethod step-failure-class ((kind (eql :unexpected-call))) :falsified)
(defmethod step-failure-class ((kind (eql :missing-call))) :falsified)
(defmethod step-failure-class ((kind (eql :argument-mismatch))) :falsified)

;;; ------------------------------------------------------------------
;;; WITH-ANSWERS
;;; ------------------------------------------------------------------

(defun pattern-forms (pattern value-form)
  "The forms of the argument patterns PATTERN, a list that may end in a
pattern for the remaining arguments, as a callout clause writes them.
VALUE-FORM makes the form of a value."
  (flet ((form (value)
           (if (eq value '_) '_ (funcall value-form value))))
    (let ((forms '()))
      (loop while (consp pattern)
            do (push (form (pop pattern)) forms))
      (when pattern
        (push '&rest forms)
        (push (form pattern) forms))
      (nreverse forms))))

(defun callout-binding-forms (callouts value-form)
  "The bindings of `st:with-answers` for CALLOUTS, the callouts of a
step: for each callout its name, the call it expects and the forms of its
answers in call order.  VALUE-FORM makes the form of a value.  A callout
that is expected not to be called is listed with its function alone, so
that the form mocks it too."
  (when (and (proper-list-p callouts) (every #'callout-entry-p callouts))
    (loop for (name call nil answers) in callouts
          collect (if answers
                      `(,name (,(first call)
                               ,@(pattern-forms (rest call) value-form))
                              ,@(mapcar value-form answers))
                      ;; No call is expected: the function alone.
                      `(,name (,(first call)))))))

(defun call-with-answers (label callouts function)
  "Call FUNCTION, of no arguments, with the functions of CALLOUTS mocked:
a list of (NAME FUNCTION PATTERN ANSWERS).  LABEL names the caller in the
messages of the mock."
  (let ((session
          (make-session
           label
           (loop for (name function pattern answers) in callouts
                 when answers
                   collect (make-expectation name function pattern
                                             (copy-list answers)))
           (remove-duplicates (mapcar #'second callouts)))))
    (call-with-session session function)))

(defmacro with-answers (callouts &body body)
  "Evaluate BODY, as a rule one call of a command, with external calls
mocked and answered as CALLOUTS says (5.8):

  (st:with-answers ((charge (create-charge st:_ 10) :ok)
                    (receipt (send-mail st:_ st:_ 10) :sent))
    (pay account 10))

A report prints a step with callouts this way, so that the pasted case
reproduces the mocked run; nothing but the mocked functions and, for a
mock object, its class need to be loaded.  Each of CALLOUTS is
\(NAME (FUNCTION PATTERN ...) ANSWER ...).  NAME labels the callout in
messages and is not evaluated.  FUNCTION is mocked as in a run: through
its mock objects, or by replacing its global definition for the time of
BODY.  The patterns are forms, with `st:_` for any argument and &REST
before a last pattern for all further arguments, as in a callout clause.
Each ANSWER form is evaluated and answers one call that fits the pattern,
in order; an answer made with `st:make-signalled` makes that call signal.
A callout without answers, written without patterns as (NAME (FUNCTION)),
only mocks its function: no call is expected.  Anything else, such as an
entry (NAME ANSWER) without the call, is refused when the form is
expanded.

Calls are served as in a run: by the first callout of the function that
has an answer left and whose pattern fits.  A call that fits none signals
a `st:mock-failure`.  A call that was expected and is not made goes
unnoticed: the form reproduces the calls and their results, not the
model's verdict."
  (let ((label (let ((form (first body)))
                 (when (and (consp form) (eq 'catching (first form)))
                   (setf form (second form)))
                 (if (and (consp form) (symbolp (first form)))
                     (first form)
                     'with-answers))))
    `(call-with-answers
      ',label
      (list ,@(loop for callout in callouts
                    collect
                    (progn
                      (unless (and (proper-list-p callout)
                                   (<= 2 (length callout))
                                   (symbolp (first callout))
                                   (consp (second callout))
                                   (proper-list-p (second callout))
                                   (symbolp (first (second callout)))
                                   (first (second callout)))
                        (error "~S is not a callout of ST:WITH-ANSWERS; a ~
callout is (name (function pattern ...) answer ...)." callout))
                      (destructuring-bind (name (function &rest patterns)
                                           &rest answers)
                          callout
                        ;; An entry of the older form (name answer-form)
                        ;; would read as "mock the answer's operator" and
                        ;; let the real function be called.
                        (when (and patterns (null answers))
                          (error "The callout ~S of ST:WITH-ANSWERS has a ~
call with argument patterns and no answer.  A callout is (name (function ~
pattern ...) answer ...): the call that is answered comes first, then one ~
answer form for each time it is made, as in (charge (create-charge st:_ ~
10) :ok).  A function that is mocked without any call being expected is ~
written without patterns: (~S (~S))."
                                 callout name function))
                        (let ((reason (unmockable-reason function)))
                          (when reason
                            (error "The callout ~S of ST:WITH-ANSWERS ~
cannot mock ~S because ~A.  A callout is (name (function pattern ...) ~
answer ...)."
                                   callout function reason)))
                        (let* ((rest (member '&rest patterns))
                               (pattern
                                 (cond ((null rest) `(list ,@patterns))
                                       ((= 2 (length rest))
                                        `(list* ,@(ldiff patterns rest)
                                                ,(second rest)))
                                       (t (error "In the callout ~S, &REST ~
is followed by one pattern for the remaining arguments." name)))))
                          `(list ',name ',function ,pattern
                                 (list ,@answers)))))))
      (lambda () ,@body))))
