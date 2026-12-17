;;;; defcommand.lisp --- DEFMODEL and DEFCOMMAND
;;;;
;;;; PLAN 5.3.  Sugar over the generic functions of protocol.lisp: nothing
;;;; here can be done only through a macro.
;;;;
;;;; SEAM FOR THE MOCKING LAYER (5.8).  The (:callouts ...) clause is parsed
;;;; here and handed to *CALLOUTS-EXPANDER*, which mock.lisp is to set; see
;;;; that variable.  Without it the clause is refused with an error.

(in-package #:test.check.stateful)

(define-condition command-definition-error (error)
  ((message :initarg :message :reader command-definition-error-message
            :documentation "What is wrong with the definition, with the
remedies."))
  (:report (lambda (condition stream)
             (write-string (command-definition-error-message condition)
                           stream)))
  (:documentation
   "A `st:defcommand` form cannot be accepted: a name collides, or the
slots of the model are not known.  Signalled when the form is expanded."))

(document-functions
  (command-definition-error-message
   "The text of the error: what is wrong, and the remedies."))

(defun definition-error (control &rest arguments)
  (error 'command-definition-error
         :message (apply #'format nil control arguments)))

;;; ------------------------------------------------------------------
;;; DEFMODEL and the slot names of a model
;;; ------------------------------------------------------------------

(defvar *model-records* (make-hash-table :test 'eq)
  "Model class name -> (DIRECT-SLOT-NAMES . SUPERCLASS-NAMES), recorded by
`st:defmodel` when it is compiled and when it is loaded.")

(defun record-model (name slot-names superclasses)
  "Record what `st:defmodel` knows about the model class NAME."
  (setf (gethash name *model-records*) (cons slot-names superclasses))
  name)

(defun loaded-class-slot-names (name)
  "The slot names of the class named NAME when it is loaded and can be
finalised; the second value says whether it was."
  (let ((class (find-class name nil)))
    (if class
        (handler-case
            (values (mapcar #'closer-mop:slot-definition-name
                            (closer-mop:class-slots (finalized-class class)))
                    t)
          (error () (values nil nil)))
        (values nil nil))))

(defun recorded-slot-names (name)
  "The slot names of the model NAME from the records of `st:defmodel`,
its superclasses included.  The second value says whether NAME has a
record, and the third whether the names are complete: a superclass that
has neither a record nor a loaded class contributes nothing, and its slots
are then not known."
  (let ((record (gethash name *model-records*)))
    (if record
        (let ((names (copy-list (car record)))
              (completep t))
          (dolist (superclass (cdr record))
            (multiple-value-bind (slots recordedp super-complete-p)
                (recorded-slot-names superclass)
              (unless (and recordedp super-complete-p)
                (multiple-value-bind (loaded loadedp)
                    (loaded-class-slot-names superclass)
                  (if loadedp
                      (setf slots loaded)
                      (setf completep nil))))
              (dolist (slot slots)
                (pushnew slot names))))
          (values names t completep))
        (values nil nil nil))))

(defun model-slot-names (model command slots-option slots-option-p)
  "The slot names of MODEL for the expansion of the command COMMAND, from
the first source that has them all (5.3): the records of `st:defmodel`,
the loaded class, the (:slots ...) option.  A record that lacks the slots
of a superclass is completed from the option."
  (multiple-value-bind (recorded recordedp completep)
      (recorded-slot-names model)
    (multiple-value-bind (loaded loadedp) (loaded-class-slot-names model)
      (cond ((and recordedp completep) recorded)
            (loadedp loaded)
            (slots-option-p (union recorded slots-option))
            (t
             (definition-error
              "ST:DEFCOMMAND ~S cannot tell the slots of the model ~S, ~
which it binds by name~:[~;: a superclass of the model is a plain DEFCLASS ~
that is not loaded yet~].  Do one of these:~%  ~
1. define the model~:*~:[~; and its superclasses~] with ST:DEFMODEL, which ~
records its slots when the file is compiled;~%  ~
2. load the model's DEFCLASS before this form is compiled, for example ~
from an earlier file;~%  ~
3. name the slots in the command: (:slots name ...)."
              command model recordedp))))))

(defmacro defmodel (name superclasses slots &rest options)
  "Define the model class NAME: `defclass` with `st:model` added to the
superclasses.

  (st:defmodel queue ()
    ((ptr :initform nil)
     (capacity :initform 0)
     (items :initform '())))

The slot names are also recorded when the form is compiled, so that a
`st:defcommand` later in the same file can bind them; a `defclass` does
not provide them under `compile-file`."
  (let ((slot-names (mapcar (lambda (slot) (if (consp slot) (first slot) slot))
                            slots)))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (record-model ',name ',slot-names ',superclasses))
       (defclass ,name (,@superclasses
                        ,@(unless (member 'model superclasses) '(model)))
         ,slots
         ,@options))))

;;; ------------------------------------------------------------------
;;; Names
;;; ------------------------------------------------------------------

(defgeneric command-function-name (command)
  (:documentation
   "The name of the function that runs COMMAND, as a report prints it in
the form of a case.  `st:defcommand` defines the function and a method;
the default is the name of the command's class.")
  (:method ((command command))
    (command-name command)))

(defvar *command-functions* (make-hash-table :test 'eq)
  "Function name -> model name, for the functions of the commands that
`st:defcommand` has expanded, noted when the form is compiled as well as
when it is loaded.")

(defun check-home-package (symbol what command model)
  "Signal an error unless SYMBOL, which is to name WHAT of the command
COMMAND of MODEL, has the current package as its home."
  (unless (eq (symbol-package symbol) *package*)
    (let ((common-lisp-p (eq (symbol-package symbol)
                             (find-package '#:common-lisp)))
          (package-name (if (symbol-package symbol)
                            (package-name (symbol-package symbol))
                            "no package")))
      (definition-error
       "~A cannot name ~A in the package ~A: it is a symbol of ~:[the ~
package ~A~;COMMON-LISP~*~], and a command name names a class and, by ~
default, a function.  ST:DEFCOMMAND never defines a name that another ~
package owns.  Do one of these:~%  ~
1. shadow the symbol in the test package: (:shadow #:~(~A~)) in its ~
DEFPACKAGE;~%  ~
2. choose another name, such as ~(~A-~A~)~:[~;, or keep the command name ~
and give the function another with (:function name)~]."
       symbol what (package-name *package*)
       common-lisp-p package-name
       (symbol-name symbol)
       (symbol-name model) (symbol-name symbol)
       (not (eq symbol command))))))

(defun check-function-name (function-name model command)
  "Signal an error when defining FUNCTION-NAME as the function of COMMAND
would redefine something `st:defcommand` does not own."
  (check-home-package function-name
                      (format nil "the function of the command ~S" command)
                      command model)
  (check-function-owner function-name model command)
  ;; What a file being compiled has defined so far is not in the image
  ;; yet; the commands of that file are noted as they are expanded.
  (let ((noted (gethash function-name *command-functions*)))
    (when (and noted (not (eq noted model)))
      (function-owner-error function-name command noted model))))

(defun note-command-function (function-name model)
  "Remember that FUNCTION-NAME is the function of a command of MODEL."
  (setf (gethash function-name *command-functions*) model))

(defun move-command-function (function-name command owner model)
  "Make FUNCTION-NAME, the function of a command of the model OWNER, the
function of the command COMMAND of MODEL, and take COMMAND from OWNER."
  (setf (gethash function-name *command-functions*) model
        (get function-name 'command-model) model)
  (when (assoc command (gethash owner *registrations*))
    (forget-registration owner command))
  function-name)

(defun function-owner-error (function-name command owner &optional model)
  "Signal the error for a `st:defcommand` COMMAND of MODEL whose function
FUNCTION-NAME belongs to a command of the model OWNER, or, when OWNER is
NIL, to other code.  In the first case the `st:move-command` restart gives
the function to MODEL and returns."
  (flet ((fail ()
           (definition-error
            "ST:DEFCOMMAND ~S would redefine the function ~S, which ~:[is ~
already defined by other code~;belongs to a command of the model ~:*~S~].  ~
It only ever redefines the function of a command of the same model.  Do ~
one of these:~%  ~
1. give the command's function another name: (:function name);~%  ~
2. rename the command~:*~:[~;; two models in one package need distinct ~
command names~]~:*~:[~;;~%  ~
3. if the command has moved to another model, or its model was renamed: ~
choose the ST:MOVE-COMMAND restart, or evaluate (st:remove-command '~S) ~
or (st:remove-model '~S) before the form~]."
            command function-name owner command owner)))
    (if (and owner model)
        (restart-case (fail)
          (move-command ()
            :report (lambda (stream)
                      (format stream "Move the command to the model ~S: ~
take it and its function ~S from the model ~S."
                              model function-name owner))
            (move-command-function function-name command owner model)))
        (fail))))

(defun move-command (&optional condition)
  "Invoke the `st:move-command` restart of a `st:command-definition-error`
and so accept a `st:defcommand` form whose command belonged to another
model: the command and its function are taken from the old model and
defined for the new one.  Returns NIL when there is no such restart.

  (handler-bind ((st:command-definition-error #'st:move-command))
    (load \"model.lisp\"))

The restart is there when the function of the command belongs to a command
of another model, which is the case after the command was moved or its
model renamed in the source, and also when two models in one package have
a command of the same name, where it must not be chosen.  CONDITION, when
given, is the error the restart belongs to."
  (let ((restart (find-restart 'move-command condition)))
    (when restart
      (invoke-restart restart))))

(defun check-function-owner (function-name model command)
  "Signal an error when FUNCTION-NAME is defined in this image by anything
but a command of MODEL.  Called when a `st:defcommand` form is expanded,
and again when its expansion is loaded: under COMPILE-FILE a function
defined earlier in the same file exists only by then."
  (when (and (or (fboundp function-name)
                 (macro-function function-name)
                 (special-operator-p function-name))
             (not (eq model (get function-name 'command-model))))
    (function-owner-error function-name command
                          (get function-name 'command-model) model)))

(defvar *generated-methods* (make-hash-table :test 'eq)
  "Command name -> the methods the clauses of its `st:defcommand` made.")

(defun remove-generated-methods (command)
  "Remove the methods that an earlier `st:defcommand` of COMMAND made from
its clauses, so that a clause left out of a new definition is gone.  A
method that was replaced since, by a hand-written one for instance, is no
longer attached to its generic function and is left alone."
  (dolist (method (gethash command *generated-methods*))
    (let ((function (closer-mop:method-generic-function method)))
      (when function
        (remove-method function method))))
  (setf (gethash command *generated-methods*) '()))

(defun note-generated-method (command method)
  "Remember that METHOD came from a clause of `st:defcommand` COMMAND."
  (push method (gethash command *generated-methods*))
  method)

(defun names-assertion-operator-p (form)
  "True when the name of an assertion operator occurs anywhere in FORM,
the source of a clause (D19)."
  (cond ((symbolp form) (and (tc:assertion-operator-p form) t))
        ((consp form) (or (names-assertion-operator-p (car form))
                          (names-assertion-operator-p (cdr form))))
        (t nil)))

(defun check-bound-names (command model slots arguments callouts result)
  "Signal an error when the names `st:defcommand` binds for COMMAND would
shadow one another: nothing is shadowed silently."
  (loop for (argument . rest) on arguments
        do (when (member argument rest)
             (definition-error
              "The command ~S has two arguments named ~S."
              command argument)))
  (flet ((kind (name)
           (cond ((member name arguments) "argument")
                 ((member name callouts) "callout")
                 (t "slot"))))
    (dolist (name (append arguments callouts))
      (when (member name slots)
        (definition-error
         "The ~A ~S of the command ~S has the name of a slot of the model ~
~S.  ST:DEFCOMMAND binds both by name and shadows nothing silently: ~
rename the ~A."
         (kind name) name command model (kind name))))
    (dolist (name (append arguments callouts slots))
      (when (eq name 'state)
        (definition-error
         "The command ~S has ~:[an~;a~] ~A named ST:STATE, the name ~
ST:DEFCOMMAND binds to the model state in its clauses.  Rename the ~A~
~:[~; of the model ~S~]."
         command (string/= "argument" (kind name)) (kind name)
         (kind name) (string= "slot" (kind name)) model)))
    (dolist (name (append arguments callouts slots))
      (when (eq name result)
        (definition-error
         "The command ~S has ~:[an~;a~] ~A named ~S, the name ~
ST:DEFCOMMAND binds to the result of the command in :NEXT and :POST.  ~
Rename the ~A~:[~; of the model ~S~]."
         command (string/= "argument" (kind name)) (kind name) name
         (kind name) (string= "slot" (kind name)) model)))))

;;; ------------------------------------------------------------------
;;; Removing commands and models
;;; ------------------------------------------------------------------

(defun remove-command (command)
  "Remove the command class named COMMAND from every model and forget what
`st:defcommand` recorded about it, so that the name can be defined again
for another model without a new image.  Returns COMMAND.

The command is unregistered wherever it is registered, the methods made
from the clauses of its `st:defcommand` are removed, its callouts are
forgotten, and the function `st:defcommand` defined for it is made unbound.
A function that `st:defcommand` did not define is left alone.  The class
stays defined, so that cases which hold instances can still be printed.
A command that is not known is not an error."
  (check-type command symbol)
  (let ((function (and (find-class command nil)
                       (ignore-errors
                        (command-function-name
                         (command-prototype command)))))
        (models (loop for model being the hash-keys of *registrations*
                        using (hash-value entries)
                      when (assoc command entries)
                        collect model)))
    (dolist (model models)
      (forget-registration model command))
    (remove-generated-methods command)
    (remhash command *generated-methods*)
    (when (fboundp 'register-callouts)
      (funcall 'register-callouts command '()))
    (when (and function (symbolp function) (get function 'command-model))
      (remhash function *command-functions*)
      (remprop function 'command-model)
      (fmakunbound function)))
  command)

(defun remove-model (model)
  "Forget the model class named MODEL: its registrations, the commands
`st:defcommand` defined for it, see `st:remove-command`, and the slot names
`st:defmodel` recorded.  Returns MODEL.

This is for a model that was renamed or deleted in the source: afterwards
its commands can be defined for another model.  A command that was only
registered for MODEL with `st:register-command` is unregistered and
otherwise kept.  The class stays defined; subclasses keep what they
registered themselves.  A model that is not known is not an error."
  (check-type model symbol)
  (loop for (command) in (copy-list (gethash model *registrations*))
        for function = (and (find-class command nil)
                            (ignore-errors
                             (command-function-name
                              (command-prototype command))))
        do (if (and function (symbolp function)
                    (eq model (get function 'command-model)))
               (remove-command command)
               (forget-registration model command)))
  ;; What a compilation noted without loading it.
  (loop for function being the hash-keys of *command-functions*
          using (hash-value owner)
        when (eq owner model)
          collect function into noted
        finally (dolist (function noted)
                  (remhash function *command-functions*)
                  (when (eq model (get function 'command-model))
                    (remprop function 'command-model)
                    (fmakunbound function))))
  (remhash model *registrations*)
  (remhash model *model-records*)
  (incf *registrations-version*)
  model)

;;; ------------------------------------------------------------------
;;; Arguments
;;; ------------------------------------------------------------------

(setf (documentation 'state 'variable)
      "Inside the clauses of `st:defcommand` that see the model (:PRE,
:NEXT, :POST, :WEIGHT and the argument forms): the model state itself,
beside its slots, which are bound under their own names.  A :NEXT clause
that is one form builds the next state from it:
\(st:update st:state :count (1+ count)).  It is a lexical variable, bound
only there.")

(declaim (inline draw-argument))
(defun draw-argument (value source size)
  "The argument an argument form's VALUE stands for: a value drawn from
it when it is a generator, and otherwise VALUE itself, a constant."
  (if (gen:generator-p value)
      (gen:draw value source size)
      value))

;;; ------------------------------------------------------------------
;;; Callouts (seam)
;;; ------------------------------------------------------------------

(defvar *callouts-expander* nil
  "The function that expands the (:callouts ...) clause of
`st:defcommand`, or NIL while no mocking layer is loaded.

It is called with the model name, the command name, the model's slot
names, the argument names and the list of callout clauses, and returns
two values: a list of top-level forms, among them the method on
`st:callouts`, and the list of the callout names.  `st:defcommand` checks
those names like argument names and binds each, in :NEXT and :POST, to
\(st:answer command 'name).")

(defun expand-callouts (model command slots arguments clauses)
  "The forms and the names that the (:callouts ...) clauses of COMMAND
expand to."
  ;; The expander is asked about a command without the clause too, so
  ;; that a redefinition can forget the callouts of the old one.
  (cond (*callouts-expander*
         (funcall *callouts-expander* model command slots arguments clauses))
        ((null clauses) (values '() '()))
        (t
         (definition-error
          "The command ~S has a (:callouts ...) clause, which needs the ~
mocking layer of test-check; it is not loaded."
          command))))

;;; ------------------------------------------------------------------
;;; DEFCOMMAND
;;; ------------------------------------------------------------------

(defun parse-command-clauses (command clauses)
  "The clauses of a `st:defcommand` form as an alist from keyword to the
rest of the clause, with the documentation string, if any, under :DOC."
  (let ((known '(:pre :run :next :post :weight :function :callouts :timeout
                 :signals :slots))
        (parsed '()))
    (when (stringp (first clauses))
      (push (list :doc (pop clauses)) parsed))
    (dolist (clause clauses (nreverse parsed))
      (unless (and (consp clause) (member (first clause) known))
        (definition-error
         "~S is not a clause of ST:DEFCOMMAND ~S.  The clauses are ~
~{(~(~S~) ...)~^, ~}."
         clause command known))
      (when (assoc (first clause) parsed)
        (definition-error "The command ~S has two ~S clauses."
                          command (first clause)))
      (push clause parsed))))

(defmacro defcommand (name (model) arguments &body clauses)
  "Define the command NAME of the model class MODEL.

  (st:defcommand put (queue) ((q ptr) (x (gen:integer)))
    (:pre  (and ptr (< (length items) capacity)))
    (:run  (q-put q x))
    (:next :items (append items (list x)))
    (:post (tc:is= result x)))

ARGUMENTS is a list of (NAME FORM).  The forms are evaluated in order
when a step is generated, with the model's slots and the arguments before
them bound; a form that yields a generator is drawn from, and any other
value is a constant argument, for example a variable held in a slot.

The form defines a command class with one slot per argument, registers it
for MODEL, and defines an ordinary function, by default also called NAME,
whose lambda list is the arguments and whose body is the :RUN clause; the
command is executed by calling it, so a printed case runs when it is
pasted.  The clauses:

  (:run form ...)       the call of the real system; sees the resolved
                        arguments and `st:*context*`, but no model slot
  (:pre form ...)       the precondition
  (:next :slot form ... | form)
                        the next state: a plist of slot updates, or one
                        form that returns a state
  (:post form ...)      the postcondition
  (:weight form)        the weight, which may depend on the state
  (:function name)      another name for the function
  (:signals type ...)   condition types the command may signal
  (:timeout seconds)    a cooperative timeout for the call
  (:callouts ...)       expected external calls (mocking layer)
  (:slots name ...)     the model's slot names, for a model defined with
                        plain DEFCLASS in the same file

A :PRE or :POST clause whose source names an assertion operator, such as
`tc:is=`, is in assertion style, as a property body is (D19): its value is
ignored, and it holds when none of its assertions was false, so it may end
in WHEN or DOLIST.  A clause that names none is in boolean style and holds
when its last form is true.  Methods written by hand on
`st:postcondition` have no such rule and must return true.

Evaluating the form again replaces the command: the method of a clause
that is no longer there is removed.

In :PRE, :NEXT, :POST and :WEIGHT and in the argument forms the model's
slots are bound, read-only, under their names, and `st:state` is the
state itself; in :PRE, :NEXT and :POST so are the arguments; in :NEXT and
:POST the symbol RESULT of the current package is the result.  During
generation slots, arguments and the result may be variables or symbolic
calls, which :PRE and :NEXT must not inspect.

A `st:command-definition-error` is signalled when NAME or the function
name is not a symbol of the current package, when the function is already
defined by anything but a command of the same model, when an argument has
the name of a slot, or when a slot or an argument is named RESULT or
`st:state`.  The ownership of the function is checked again when the
compiled form is loaded.

A command cannot silently change its model: when the function belongs to a
command of another model, the error offers the `st:move-command` restart,
which takes the command from that model and goes on.  That is the way to
move a command or to rename its model in a running image; so are
`st:remove-command` and `st:remove-model` before the form."
  (check-type name symbol)
  (check-type model symbol)
  (let* ((clauses (parse-command-clauses name clauses))
         (argument-names (mapcar (lambda (argument)
                                   (unless (and (consp argument)
                                                (symbolp (first argument))
                                                (= 2 (length argument)))
                                     (definition-error
                                      "~S is not an argument of the ~
command ~S; an argument is (name form)."
                                      argument name))
                                   (first argument))
                                 arguments))
         (argument-forms (mapcar #'second arguments))
         (function-name (let ((clause (assoc :function clauses)))
                          (if clause (second clause) name)))
         (slots-clause (assoc :slots clauses))
         (result (intern "RESULT" *package*)))
    (flet ((clause-body (key) (rest (assoc key clauses))))
      (check-home-package name "a command" name model)
      (check-function-name function-name model name)
      (let ((slots (model-slot-names model name (rest slots-clause)
                                     (and slots-clause t))))
        (multiple-value-bind (callout-forms callout-names)
            (expand-callouts model name slots argument-names
                             (clause-body :callouts))
          (check-bound-names name model slots argument-names callout-names
                             result)
          (unless (assoc :run clauses)
            (definition-error
             "The command ~S has no (:run ...) clause, the call of the ~
real system."
             name))
          (alexandria:with-gensyms (state-variable command-variable source size
                                    condition context)
            (labels ((with-slots-bound (body)
                       `(let ((state ,state-variable)
                              ,@(loop for slot in slots
                                      collect `(,slot (slot-value
                                                       ,state-variable
                                                       ',slot))))
                          (declare (ignorable state ,@slots))
                          ,@body))
                     (with-arguments-bound (body &key answers)
                       `(let (,@(loop for argument in argument-names
                                      collect `(,argument
                                                (slot-value ,command-variable
                                                            ',argument)))
                              ,@(when answers
                                  (loop for callout in callout-names
                                        collect `(,callout
                                                  (answer ,command-variable
                                                          ',callout)))))
                          (declare (ignorable ,@argument-names
                                              ,@(and answers callout-names)))
                          ,@body))
                     (model-method (generic qualifiers lambda-list body
                                    &key answers)
                       `(note-generated-method
                         ',name
                         (defmethod ,generic ,@qualifiers ,lambda-list
                          (declare (ignorable ,state-variable
                                              ,command-variable
                                              ,@(when answers
                                                  (list result))))
                          ,(with-slots-bound
                             (list (with-arguments-bound
                                     body :answers answers))))))
                     (generated (form)
                       (if (and (consp form) (eq 'defmethod (first form)))
                           `(note-generated-method ',name ,form)
                           form)))
              `(progn
                 (eval-when (:compile-toplevel :load-toplevel :execute)
                   (note-command-function ',function-name ',model))
                 (check-function-owner ',function-name ',model ',name)
                 ;; A clause left out since the last definition must not
                 ;; leave its method behind.
                 (remove-generated-methods ',name)
                 (defclass ,name (command)
                   ,(loop for argument in argument-names
                          collect `(,argument
                                    :initarg ,(slot-key argument)))
                   ,@(when (assoc :doc clauses)
                       `((:documentation ,(second (assoc :doc clauses))))))
                 (defmethod command-argument-names ((,command-variable ,name))
                   ',argument-names)
                 (defmethod command-function-name ((,command-variable ,name))
                   ',function-name)
                 (register-command ',model ',name)
                 ;; The arguments, drawn in sequence (D20).
                 ,(generated
                   `(defmethod arguments ((,state-variable ,model)
                                          (,command-variable ,name))
                      ,(with-slots-bound
                         `((gen:make-generator
                            (lambda (,source ,size)
                              (declare (ignorable ,source ,size))
                              (let* ,(loop for argument in argument-names
                                           for form in argument-forms
                                           collect `(,argument
                                                     (draw-argument
                                                      ,form ,source ,size)))
                                (declare (ignorable ,@argument-names))
                                (list ,@(loop for argument in argument-names
                                              collect (slot-key argument)
                                              collect argument)))))))))
                 ,@(when (assoc :weight clauses)
                     (list (generated
                            `(defmethod weight ((,state-variable ,model)
                                                (,command-variable ,name))
                               ,(with-slots-bound (clause-body :weight))))))
                 ,@(when (assoc :pre clauses)
                     (list (model-method
                            'precondition '(and)
                            `((,state-variable ,model)
                              (,command-variable ,name))
                            ;; A clause that names an assertion operator
                            ;; is judged by its assertions (D19).
                            (if (names-assertion-operator-p
                                 (clause-body :pre))
                                `((null (nth-value
                                         1 (tc:with-assertion-scope
                                             ,@(clause-body :pre)))))
                                (clause-body :pre)))))
                 ,@(when (assoc :next clauses)
                     (let ((body (clause-body :next)))
                       (list (model-method
                              'next-state '()
                              `((,state-variable ,model)
                                (,command-variable ,name)
                                ,result)
                              (list (if (keywordp (first body))
                                        `(update ,state-variable ,@body)
                                        `(progn ,@body)))
                              :answers t))))
                 ,@(when (assoc :post clauses)
                     (list (model-method
                            'postcondition '(and)
                            `((,state-variable ,model)
                              (,command-variable ,name)
                              ,result)
                            ;; A clause that names an assertion operator
                            ;; is judged by the assertions the runner's
                            ;; scope records; its value does not count
                            ;; (D19).
                            (if (names-assertion-operator-p
                                 (clause-body :post))
                                `(,@(clause-body :post) t)
                                (clause-body :post))
                            :answers t)))
                 ,@(when (assoc :signals clauses)
                     (list (generated
                            `(defmethod expected-condition-p
                                 ((,state-variable ,model)
                                  (,command-variable ,name)
                                  ,condition)
                               (typep ,condition
                                      '(or ,@(clause-body :signals)))))))
                 ,@(when (assoc :timeout clauses)
                     (list (generated
                            `(defmethod command-timeout
                                 ((,command-variable ,name))
                               ,(first (clause-body :timeout))))))
                 ,@(mapcar #'generated callout-forms)
                 ;; The function, and the method that applies it.
                 (setf (get ',function-name 'command-model) ',model)
                 (defun ,function-name ,argument-names
                   (declare (ignorable ,@argument-names))
                   ,@(clause-body :run))
                 (defmethod execute ((,command-variable ,name) ,context)
                   (declare (ignore ,context))
                   (,function-name
                    ,@(loop for argument in argument-names
                            collect `(slot-value ,command-variable
                                                 ',argument))))
                 ',name))))))))
