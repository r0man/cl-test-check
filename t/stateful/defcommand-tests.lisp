;;;; defcommand-tests.lisp --- ST:DEFMODEL and ST:DEFCOMMAND (PLAN 5.3)

(in-package #:test.check.stateful.tests)

(defpackage #:test.check.stateful.tests.scratch
  (:use #:common-lisp)
  (:documentation "A package for DEFCOMMAND forms that must be refused."))

(defun definition-error-text (form &optional (package *package*))
  "The text of the `st:command-definition-error` that expanding FORM in
PACKAGE signals, or NIL when it expands."
  (let ((*package* (find-package package)))
    (handler-case (progn (macroexpand-1 form) nil)
      (st:command-definition-error (condition)
        (princ-to-string condition)))))

;;; What a definition makes

(define-test defmodel-makes-a-model-class
  (true (subtypep 'tally 'st:model))
  (of-type tally (st:initial-state (st:model-prototype 'tally)))
  ;; With a superclass of its own, ST:MODEL comes last.
  (is equal '(parent-model st:model)
      (mapcar #'class-name
              (closer-mop:class-direct-superclasses (find-class 'child-model))))
  (is equal '(st:model)
      (mapcar #'class-name
              (closer-mop:class-direct-superclasses
               (find-class 'parent-model)))))

(st:defmodel parent-model ()
  ((inherited :initform 1)))

(st:defmodel child-model (parent-model)
  ((own :initform 2))
  (:documentation "A model with a superclass."))

(st:defcommand inspect-slots (child-model) ()
  ;; The slots of the model and of its superclass are both bound.
  (:pre  (and (= 1 inherited) (= 2 own)))
  (:run  :ok))

(define-test defcommand-makes-a-class-a-function-and-methods
  ;; The command class, with one slot per argument, in order.
  (true (subtypep 'width 'st:command))
  (is equal '(lo hi) (st:command-argument-names (st:command-prototype 'width)))
  (is equal '(:lo 1 :hi 2)
      (st:command-arguments (st:make-command 'width '(:lo 1 :hi 2))))
  ;; The registration.
  (is eql 1 (st:registered-weight 'spans 'width))
  ;; An ordinary function named after the command.
  (true (fboundp 'width))
  (is eql 4 (width 3 7))
  (is eq 'width (st:command-function-name (make-instance 'width)))
  ;; EXECUTE applies it to the arguments.
  (is eql 4 (st:execute (st:make-command 'width '(:lo 3 :hi 7)) nil))
  ;; The clauses became methods.
  (true (st:precondition (make-instance 'child-model)
                         (make-instance 'inspect-slots)))
  (is eql 9 (slot-value (st:next-state (make-instance 'spans)
                                       (st:make-command 'width '(:lo 1 :hi 10))
                                       nil)
                        'widest)))

(st:defmodel doc-model () ((count :initform 0)))

(st:defcommand documented (doc-model) ((n (gen:integer 0 3)))
  "A command with a documentation string and another function name."
  (:function run-documented)
  (:run  (* 2 n))
  ;; One form that returns a state, built from ST:STATE.
  (:next (st:update st:state :count (+ count n))))

(define-test defcommand-options
  (is equal "A command with a documentation string and another function name."
      (documentation 'documented 'type))
  ;; (:function name)
  (false (fboundp 'documented))
  (is eql 6 (run-documented 3))
  (is eq 'run-documented
      (st:command-function-name (make-instance 'documented)))
  (is eql 6 (st:execute (st:make-command 'documented '(:n 3)) nil))
  ;; :NEXT as one form.
  (is eql 5 (slot-value (st:next-state (make-instance 'doc-model)
                                       (st:make-command 'documented '(:n 5))
                                       nil)
                        'count))
  ;; (:weight form), evaluated with the slots bound.
  (is eql 0 (st:weight (make-instance 'tally) (st:command-prototype 'clear)))
  (is eql 2 (st:weight (make-instance 'tally :total 1)
                       (st:command-prototype 'clear)))
  ;; (:signals ...) and (:timeout ...).
  (true (st:expected-condition-p (make-instance 'vault)
                                 (make-instance 'withdraw)
                                 (make-condition 'vault-locked)))
  (false (st:expected-condition-p (make-instance 'vault)
                                  (make-instance 'withdraw)
                                  (make-condition 'simple-error)))
  (false (st:expected-condition-p (make-instance 'vault)
                                  (make-instance 'unlock)
                                  (make-condition 'vault-locked)))
  (is eql 5 (st:command-timeout (make-instance 'blink))))

(define-test a-command-without-pre-runs
  ;; BUMP has no :PRE clause: the default precondition holds.
  (true (st:precondition (make-instance 'tally) (make-instance 'bump)))
  (true (tc:result-passed-p (quiet-check 'tally-sequential :seed 2))))

;;; A hand-written precondition combines with an inherited one

(st:defmodel capped-tally (tally)
  ((cap :initform 6 :reader tally-cap)))

(st:register-command 'capped-tally 'bump)
(st:register-command 'capped-tally 'peek)
(st:register-command 'capped-tally 'clear)

(defmethod st:precondition and ((state capped-tally) (command bump))
  (<= (+ (tally-total state) (st:command-argument command :by))
      (tally-cap state)))

(define-test a-hand-written-precondition-combines-with-the-inherited-one
  (let ((sequences (sample-sequences (st:commands 'capped-tally) :size 60)))
    (true (some (lambda (sequence) (> (st:sequence-length sequence) 5))
                sequences))
    (dolist (sequence sequences)
      (let ((total 0))
        (loop for (name by) in (calls sequence)
              do (ecase name
                   (bump (incf total by)
                    ;; The method above.
                    (true (<= total 6)))
                   ;; The inherited method of CLEAR's :PRE clause.
                   (clear (true (plusp total))
                    (setf total 0))
                   (peek))))))
  (true (tc:result-passed-p
         (quiet-check (tc:for-all ((cmds (st:commands 'capped-tally)))
                        (st:run-commands cmds))
                      :seed 3))))

;;; Slot names

(st:defcommand raise-level (plain-model) ((by 1))
  ;; PLAIN-MODEL is a plain DEFCLASS in an earlier file, so the class is
  ;; loaded when this form is expanded: source 2.  In this file it would
  ;; not be, under COMPILE-FILE.
  (:pre  (< level 10))
  (:run  by)
  (:next :level (+ level by)))

(define-test slot-names-come-from-three-sources
  ;; 1. The records of ST:DEFMODEL, superclasses included.
  (is equal '(inherited own)
      (sort (copy-list (st::model-slot-names 'child-model 'c nil nil))
            #'string<))
  ;; 2. The loaded class.
  (is equal '(level) (st::model-slot-names 'plain-model 'c nil nil))
  ;; 3. The (:slots ...) option, for a class that is not there yet.
  (is equal '(a b) (st::model-slot-names 'unknown-model 'c '(a b) t))
  (true (macroexpand-1 '(st:defcommand floating (unknown-model) ()
                         (:slots a b)
                         (:pre a)
                         (:run b))))
  ;; None applies: an error that names the three remedies.
  (let ((text (definition-error-text
               '(st:defcommand floating (unknown-model) () (:run 1)))))
    (true (contains-p "cannot tell the slots of the model UNKNOWN-MODEL" text))
    (true (contains-p "ST:DEFMODEL" text))
    (true (contains-p "load the model's DEFCLASS before" text))
    (true (contains-p "(:slots name ...)" text))))

;;; Names that are refused

(defun application-function ()
  "Stands for a function of the application under test."
  :application)

(define-test defcommand-does-not-redefine-what-it-does-not-own
  ;; A function that anything else defined.
  (let ((text (definition-error-text
               '(st:defcommand application-function (tally) () (:run 1)))))
    (true (contains-p "would redefine the function APPLICATION-FUNCTION" text))
    (true (contains-p "already defined by other code" text))
    (true (contains-p "(:function name)" text))
    (true (contains-p "rename the command" text)))
  (is eq :application (application-function))
  ;; The function of a command of another model.
  (let ((text (definition-error-text
               '(st:defcommand bump (spans) () (:run 1)))))
    (true (contains-p "belongs to a command of the model TALLY" text))
    (true (contains-p "two models in one package need distinct command names"
                      text)))
  ;; The check covers (:function name).
  (true (contains-p "would redefine the function APPLICATION-FUNCTION"
                    (definition-error-text
                     '(st:defcommand fresh-name (tally) ()
                       (:function application-function)
                       (:run 1)))))
  ;; Its own function it defines again, as when a file is reloaded.
  (false (definition-error-text
          '(st:defcommand bump (tally) ((by 1)) (:run by))))
  ;; (:function name) is the way out.
  (false (definition-error-text
          '(st:defcommand fresh-name (tally) ()
            (:function fresh-function)
            (:run 1)))))

(define-test defcommand-refuses-names-of-other-packages
  ;; A symbol of COMMON-LISP cannot name a command unless the test package
  ;; shadows it.  The error names both remedies.
  (dolist (name '(delete push pop get remove))
    (let ((text (definition-error-text
                 `(st:defcommand ,name (test.check.stateful.tests::tally) ()
                    (:run 1))
                 '#:test.check.stateful.tests.scratch)))
      (true (contains-p (format nil "~A cannot name a command" name) text))
      (true (contains-p "a symbol of COMMON-LISP" text))
      (true (contains-p (format nil "(:shadow #:~(~A~))" name) text))
      (true (contains-p "choose another name" text))
      (true (contains-p (format nil "tally-~(~A~)" name) text))))
  ;; Any other package's symbol, the application's for instance.
  (let ((text (definition-error-text
               '(st:defcommand test.check.fixtures.kv-store:kv-put
                 (test.check.stateful.tests::tally) ()
                 (:run 1))
               '#:test.check.stateful.tests.scratch)))
    (true (contains-p "a symbol of the package TEST.CHECK.FIXTURES.KV-STORE"
                      text))
    (true (contains-p "never defines a name that another package owns" text)))
  ;; The function name is checked the same way.
  (let ((text (definition-error-text
               '(st:defcommand store-put (tally) ()
                 (:function test.check.fixtures.kv-store:kv-put)
                 (:run 1)))))
    (true (contains-p "cannot name the function of the command STORE-PUT"
                      text)))
  ;; A shadowed symbol is the package's own: the queue model has a GET.
  (true (fboundp 'test.check.stateful.tests.queue:get))
  (isnt eq 'get 'test.check.stateful.tests.queue:get))

(define-test defcommand-shadows-nothing-silently
  ;; An argument with the name of a slot.
  (let ((text (definition-error-text
               '(st:defcommand shadowing (tally) ((total (gen:integer)))
                 (:run total)))))
    (true (contains-p "The argument TOTAL of the command SHADOWING has the"
                      text))
    (true (contains-p "name of a slot of the model TALLY" text))
    (true (contains-p "rename the argument" text)))
  ;; An argument or a slot named RESULT.
  (true (contains-p "an argument named RESULT"
                    (definition-error-text
                     '(st:defcommand shadowing (tally) ((result 1))
                       (:run result)))))
  (true (contains-p "a slot named RESULT"
                    (definition-error-text
                     '(st:defcommand shadowing (unknown-model) ()
                       (:slots result)
                       (:run 1)))))
  ;; Two arguments with one name.
  (true (contains-p "two arguments named X"
                    (definition-error-text
                     '(st:defcommand shadowing (tally) ((x 1) (x 2))
                       (:run x))))))

(define-test malformed-defcommand-forms
  (true (contains-p "is not a clause"
                    (definition-error-text
                     '(st:defcommand odd (tally) () (:when t) (:run 1)))))
  (true (contains-p "two :PRE clauses"
                    (definition-error-text
                     '(st:defcommand odd (tally) ()
                       (:pre t) (:pre nil) (:run 1)))))
  (true (contains-p "has no (:run ...) clause"
                    (definition-error-text
                     '(st:defcommand odd (tally) () (:pre t)))))
  (true (contains-p "is not an argument"
                    (definition-error-text
                     '(st:defcommand odd (tally) (x) (:run 1)))))
  ;; The seam of the mocking layer: without an expander the clause is
  ;; refused.
  (let ((st::*callouts-expander* nil))
    (true (contains-p "needs the mocking layer"
                      (definition-error-text
                       '(st:defcommand odd (tally) ()
                         (:callouts (charge (pay 1) (gen:return :ok)))
                         (:run 1)))))))

(define-test the-callouts-seam
  ;; What mock.lisp is to plug in: an expander that returns forms and the
  ;; names of the callouts, which are then checked and bound like
  ;; arguments.
  (let ((st::*callouts-expander*
          (lambda (model command slots arguments clauses)
            (when (eq command 'odd-pay)
              (is eq 'tally model)
              (is equal '(total) slots)
              (is equal '(amount) arguments))
            (values `((defmethod st:callouts ((state ,model) (command ,command))
                        ',clauses))
                    (mapcar #'first clauses)))))
    (let ((expansion (macroexpand-1
                      '(st:defcommand odd-pay (tally) ((amount 1))
                        (:callouts (charge (pay amount) :ok))
                        (:run amount)
                        (:post (eq charge :ok))))))
      ;; The expander's method is part of the expansion, and is one of
      ;; the methods a later redefinition replaces.
      (true (search "DEFMETHOD TEST.CHECK.STATEFUL:CALLOUTS"
                    (let ((*package* (find-package '#:keyword)))
                      (prin1-to-string expansion))))
      ;; The answer is bound by name in :POST.
      (true (search "ANSWER " (prin1-to-string expansion))))
    (true (contains-p "The callout TOTAL"
                      (definition-error-text
                       '(st:defcommand odd (tally) ()
                         (:callouts (total (pay 1) :ok))
                         (:run 1)))))))

;;; compile-file in a fresh image

(defparameter *model-file-text* "
(defpackage #:fresh-image-model
  (:use #:common-lisp)
  (:shadow #:get)
  (:local-nicknames (#:st #:test.check.stateful)
                    (#:tc #:test.check)
                    (#:gen #:test.check.generators)
                    (#:buffer #:test.check.fixtures.circular-buffer)))

(in-package #:fresh-image-model)

;;; The model and its commands in one file: DEFCOMMAND takes the slot
;;; names from what DEFMODEL recorded when this file is compiled.

(st:defmodel queue ()
  ((ptr :initform nil)
   (capacity :initform 0)
   (items :initform '())))

(st:defcommand new (queue) ((n (gen:integer 1 4)))
  (:pre  (null ptr))
  (:run  (buffer:q-new n))
  (:next :ptr result :capacity n :items '()))

(st:defcommand put (queue) ((q ptr) (x (gen:integer 0 9)))
  (:pre  (and ptr (< (length items) capacity)))
  (:run  (buffer:q-put q x))
  (:next :items (append items (list x)))
  (:post (tc:is= x result)))

(st:defcommand get (queue) ((q ptr))
  (:pre  (and ptr items t))
  (:run  (buffer:q-get q))
  (:next :items (rest items))
  (:post (tc:is= (first items) result)))

(st:defcommand size (queue) ((q ptr))
  (:pre  (and ptr t))
  (:run  (buffer:q-size q))
  (:post (tc:is= (length items) result)))

(tc:defproperty queue-property ((cmds (st:commands 'queue)))
  (st:run-commands cmds))
"
  "A model, its commands and a property, as one source file.")

(defun repository-file (name)
  "The file NAME of the repository this suite belongs to."
  (merge-pathnames name (asdf:system-source-directory "test-check")))

(defvar *fresh-image-cache* nil
  "The directory the fresh images of this run compile into, or NIL before
the first one.")

(defun fresh-image-cache ()
  "A fasl cache of this process's own for the images it spawns, made on
first use and removed when the process exits.

The spawned images must not compile into, or load from, the user's ASDF
cache: other processes compile the same tree there at the same time, and
an image would see a mixture of their files.  The first image of a run
compiles the library into this directory; the later ones load from it."
  (or *fresh-image-cache*
      (let ((directory (fresh-temporary-directory "test-check-fasl")))
        #+sbcl
        (push (lambda ()
                (uiop:delete-directory-tree directory :validate t
                                                      :if-does-not-exist :ignore))
              sb-ext:*exit-hooks*)
        (setf *fresh-image-cache* directory))))

(defun run-fresh-image (&rest forms)
  "Evaluate FORMS, each the text of one form read in CL-USER, in a new
Lisp image that has the stateful system and the circular buffer loaded and
the failure database off.  Return what it printed and its exit code.

The image shares nothing writable with other processes: it compiles into
the cache of `fresh-image-cache`."
  (let* ((prelude
           (list "(require :asdf)"
                 (format nil "(asdf:initialize-output-translations
                               '(:output-translations
                                 (t (~S :**/ :*.*.*))
                                 :ignore-inherited-configuration))"
                         (namestring (fresh-image-cache)))
                 (format nil "(asdf:load-asd ~S)"
                         (namestring (repository-file "test-check.asd")))
                 "(asdf:load-system \"test-check/stateful\")"
                 (format nil "(load ~S)"
                         (namestring
                          (repository-file
                           "t/stateful/fixtures/circular-buffer.lisp")))
                 "(setf test.check:*database-mode* :off)"))
         (arguments
           (append (list "--noinform" "--non-interactive" "--no-userinit"
                         "--no-sysinit")
                   (loop for form in (append prelude forms)
                         collect "--eval"
                         collect form))))
    (multiple-value-bind (output error-output code)
        (uiop:run-program (cons (first sb-ext:*posix-argv*) arguments)
                          :output :string :error-output :string
                          :ignore-error-status t)
      (values (concatenate 'string output error-output) code))))

(defmacro with-temporary-directory ((directory) &body body)
  "Evaluate BODY with DIRECTORY bound to a fresh directory, removed
afterwards."
  `(let ((,directory (fresh-temporary-directory "test-check-fresh")))
     (unwind-protect (progn ,@body)
       (uiop:delete-directory-tree ,directory :validate t
                                              :if-does-not-exist :ignore))))

(define-test a-model-and-its-commands-compile-from-one-file-in-a-fresh-image
  (with-temporary-directory (directory)
    (let ((source (merge-pathnames "fresh-image-model.lisp" directory))
          (fasl (merge-pathnames "fresh-image-model.fasl" directory)))
      (alexandria:write-string-into-file *model-file-text* source)
      (multiple-value-bind (output code)
          (run-fresh-image
           (format nil "(multiple-value-bind (fasl warningsp failurep)
                            (compile-file ~S :output-file ~S)
                          (format t \"~~&COMPILED ~~S ~~S ~~S~~%\"
                                  (and fasl t) warningsp failurep)
                          (load fasl))"
                   (namestring source) (namestring fasl))
           "(format t \"~&PASSED ~S~%\"
                    (test.check:result-passed-p
                     (test.check:check 'fresh-image-model::queue-property
                                       :seed 1 :reporter nil)))"
           "(setf test.check.fixtures.circular-buffer:*bug*
                  :size-modulo-capacity)"
           "(format t \"~&BUGGY ~S~%\"
                    (test.check:result-passed-p
                     (test.check:check 'fresh-image-model::queue-property
                                       :seed 1 :reporter nil)))")
        (is eql 0 code)
        ;; No warning and no failure from COMPILE-FILE.
        (true (contains-p "COMPILED T NIL NIL" output))
        (true (contains-p "PASSED T" output))
        (true (contains-p "BUGGY NIL" output))))))

;;; Findings of the review

(st:defmodel redefined-model ()
  ((n :initform 0)))

;;; Moving and removing

(st:defmodel moving-origin ()
  ((n :initform 0)))

(st:defmodel moving-target ()
  ((n :initform 0)))

(define-test a-command-moves-to-another-model-through-a-restart
  (let ((*package* (find-package '#:test.check.stateful.tests))
        (form '(st:defcommand moving (moving-target) ((by 2))
                (:run (list :target by)))))
    (st:remove-command 'moving)
    (eval '(st:defcommand moving (moving-origin) ()
            (:pre (< n 0)) (:weight 3)
            (:run :origin)))
    (is equal '((moving . 1)) (st:registered-commands 'moving-origin))
    (false (st:precondition (make-instance 'moving-origin)
                            (st:make-command 'moving '())))
    ;; Without the restart the form is refused, and the text names it.
    (let ((text (definition-error-text form)))
      (true (contains-p "belongs to a command of the model MOVING-ORIGIN" text))
      (true (contains-p "ST:MOVE-COMMAND restart" text))
      (true (contains-p "(st:remove-command 'MOVING)" text))
      (true (contains-p "(st:remove-model 'MOVING-ORIGIN)" text)))
    (is eq :origin (funcall 'moving))
    (is equal '((moving . 1)) (st:registered-commands 'moving-origin))
    ;; With it the command and its function change their model.
    (handler-bind ((st:command-definition-error #'st:move-command))
      (eval form))
    (is equal '(:target 2) (funcall 'moving 2))
    (is equal '() (st:registered-commands 'moving-origin))
    (is equal '((moving . 1)) (st:registered-commands 'moving-target))
    ;; The methods the old clauses made are gone.
    (true (st:precondition (make-instance 'moving-origin)
                           (st:make-command 'moving '(:by 1))))
    (is eql 0 (st:weight (make-instance 'moving-origin)
                         (st:command-prototype 'moving)))
    (is equal '(:by 2)
        (gen:generate (st:arguments (make-instance 'moving-target)
                                    (st:command-prototype 'moving))))
    ;; From now on the form is accepted as it stands.
    (false (definition-error-text form))
    ;; A function of other code is never taken: there is no such restart.
    (let ((restarts '()))
      (handler-case
          (handler-bind ((st:command-definition-error
                           (lambda (condition)
                             (setf restarts
                                   (list (find-restart 'st:move-command
                                                       condition))))))
            (macroexpand-1 '(st:defcommand application-function
                             (moving-target) ()
                             (:run 1))))
        (st:command-definition-error () nil))
      (is equal '(nil) restarts))
    (is eq nil (st:move-command))
    (st:remove-command 'moving)))

(define-test a-command-and-a-model-are-removed
  (let ((*package* (find-package '#:test.check.stateful.tests)))
    (eval '(st:defmodel removable-model ()
            ((n :initform 0))))
    (eval '(st:defcommand removable (removable-model) ()
            (:pre (< n 0))
            (:run :old)))
    (eval '(st:defcommand removable-too (removable-model) ()
            (:function run-removable-too)
            (:run :old)))
    (eval '(defclass removable-by-hand (st:command) ()))
    (st:register-command 'removable-model 'removable-by-hand)
    (is equal '(removable removable-too removable-by-hand)
        (mapcar #'car (st:registered-commands 'removable-model)))
    ;; One command: afterwards another model may define it.
    (is eq 'removable (st:remove-command 'removable))
    (false (fboundp 'removable))
    (is equal '(removable-too removable-by-hand)
        (mapcar #'car (st:registered-commands 'removable-model)))
    (true (st:precondition (make-instance 'removable-model)
                           (make-instance 'removable)))
    (false (definition-error-text
            '(st:defcommand removable (moving-target) () (:run :new))))
    (eval '(st:defcommand removable (moving-target) () (:run :new)))
    (is eq :new (funcall 'removable))
    ;; The model: the commands DEFCOMMAND made for it go with it, and a
    ;; command that was registered by hand is only unregistered.
    (is eq 'removable-model (st:remove-model 'removable-model))
    (false (fboundp 'run-removable-too))
    (is equal '() (st:registered-commands 'removable-model))
    (true (find-class 'removable-by-hand nil))
    (is equal '(removable)
        (mapcar #'car (st:registered-commands 'moving-target)))
    (false (definition-error-text
            '(st:defcommand removable-too (moving-target) ()
              (:function run-removable-too)
              (:run :new))))
    ;; A function that DEFCOMMAND did not define stays.
    (is eq 'removable-by-hand (st:remove-command 'removable-by-hand))
    (is eq :application (application-function))
    ;; What is not known is no error.
    (is eq 'never-defined (st:remove-command 'never-defined))
    (is eq 'never-defined (st:remove-model 'never-defined))
    (st:remove-command 'removable)
    (is equal '() (st:registered-commands 'moving-target))))

(define-test redefining-a-command-replaces-it
  ;; Evaluating a DEFCOMMAND again without a clause removes the method the
  ;; clause made.
  (eval '(st:defcommand redefined (redefined-model) ()
          (:pre (< n 0)) (:weight 0) (:timeout 3) (:signals error)
          (:run 1) (:post nil) (:next :n 9)))
  (let ((state (make-instance 'redefined-model))
        (command (st:make-command 'redefined '())))
    (false (st:precondition state command))
    (is eql 0 (st:weight state (st:command-prototype 'redefined)))
    (eval '(st:defcommand redefined (redefined-model) () (:run 1)))
    (true (st:precondition state command))
    (is eql 1 (st:weight state (st:command-prototype 'redefined)))
    (true (st:postcondition state command 1))
    (is eq state (st:next-state state command 1))
    (is eql nil (st:command-timeout command))
    (false (st:expected-condition-p state command
                                    (make-condition 'simple-error)))
    ;; A method written by hand is never removed, even one that took the
    ;; place of a generated one.
    (eval '(st:defcommand redefined (redefined-model) ()
            (:pre (< n 0)) (:run 1)))
    (eval '(defmethod st:precondition and ((state redefined-model)
                                           (command redefined))
            nil))
    (eval '(defmethod st:command-timeout ((command redefined))
            7))
    (eval '(st:defcommand redefined (redefined-model) () (:run 1)))
    (false (st:precondition state command))
    (is eql 7 (st:command-timeout command))))

(define-test state-is-a-name-defcommand-binds
  ;; ST:STATE joins RESULT: nothing is shadowed silently.
  (let ((text (definition-error-text
               '(st:defcommand shadowing (tally) ((st:state (gen:integer 0 3)))
                 (:run st:state)))))
    (true (contains-p "an argument named ST:STATE" text))
    (true (contains-p "binds to the model state" text)))
  (true (contains-p "a slot named ST:STATE"
                    (definition-error-text
                     '(st:defcommand shadowing (unknown-model) ()
                       (:slots st:state)
                       (:run 1))))))

(define-test an-incomplete-record-takes-the-slots-option
  ;; A model record whose superclass is neither recorded nor loaded does
  ;; not know all slots.
  (unwind-protect
       (progn
         (st::record-model 'half-known '(own-slot) '(unknown-base))
         ;; Recorded, but not complete.
         (is equal '(t nil)
             (rest (multiple-value-list
                    (st::recorded-slot-names 'half-known))))
         ;; (:slots ...) completes it.
         (is equal '(base-slot own-slot)
             (sort (copy-list (st::model-slot-names
                               'half-known 'c '(base-slot) t))
                   #'string<))
         ;; Without it: the error, which says what is missing.
         (let ((text (definition-error-text
                      '(st:defcommand floating (half-known) () (:run 1)))))
           (true (contains-p "a superclass of the model is a plain DEFCLASS"
                             text))
           (true (contains-p "(:slots name ...)" text))))
    (remhash 'half-known st::*model-records*)))

(defparameter *collision-files*
  '(("two-models.lisp" . "
(defpackage #:collision-a (:use #:common-lisp)
  (:local-nicknames (#:st #:test.check.stateful)))
(in-package #:collision-a)
(st:defmodel qa () ((a :initform 1)))
(st:defmodel qb () ((b :initform 2)))
(st:defcommand put4 (qa) () (:run :a))
(st:defcommand put4 (qb) () (:run :b))
")
    ("helper.lisp" . "
(defpackage #:collision-b (:use #:common-lisp)
  (:local-nicknames (#:st #:test.check.stateful)))
(in-package #:collision-b)
(defun helper4 () :application)
(st:defmodel qa () ((a :initform 1)))
(st:defcommand helper4 (qa) () (:run :clobbered))
")
    ("mixin.lisp" . "
(defpackage #:collision-c (:use #:common-lisp)
  (:local-nicknames (#:st #:test.check.stateful)))
(in-package #:collision-c)
(defclass base5 () ((x5 :initform 1)))
(st:defmodel m5 (base5) ((y5 :initform 2)))
(st:defcommand c5 (m5) () (:slots x5 y5) (:run 1) (:pre (plusp (+ x5 y5))))
"))
  "Source files for the checks that only COMPILE-FILE and LOAD can show.")

(define-test ownership-and-slots-under-compile-file
  (with-temporary-directory (directory)
    (loop for (name . text) in *collision-files*
          do (alexandria:write-string-into-file
              text (merge-pathnames name directory)))
    (flet ((compile-and-load (name)
             (format nil "(let ((source ~S))
                            (format t \"~~&FILE ~A~~%\")
                            (multiple-value-bind (fasl warningsp failurep)
                                (compile-file source)
                              (format t \"~~&COMPILED ~A ~~S ~~S~~%\"
                                      warningsp failurep)
                              (when fasl
                                (handler-case
                                    (progn (load fasl)
                                           (format t \"~~&LOADED ~A~~%\"))
                                  (error (condition)
                                    (format t \"~~&LOAD-ERROR ~A ~~A~~%\"
                                            (type-of condition))
                                    (format t \"~~&~~A~~%\" condition))))))"
                     (namestring (merge-pathnames name directory))
                     name name name name)))
      (let ((output (run-fresh-image
                     (compile-and-load "two-models.lisp")
                     (compile-and-load "helper.lisp")
                     "(format t \"~&HELPER ~S~%\" (collision-b::helper4))"
                     (compile-and-load "mixin.lisp")
                     "(format t \"~&PRE ~S~%\"
                              (test.check.stateful:precondition
                               (make-instance 'collision-c::m5)
                               (make-instance 'collision-c::c5)))")))
        ;; Two commands of different models with one function name in one
        ;; file: refused when the second is expanded.
        (true (contains-p "belongs to a command of the model QA" output))
        (true (contains-p "COMPILED two-models.lisp T T" output))
        ;; A function defined earlier in the same file is only there when
        ;; the fasl is loaded: refused then, and not clobbered.
        (true (contains-p "LOAD-ERROR helper.lisp COMMAND-DEFINITION-ERROR"
                          output))
        (true (contains-p "would redefine the function HELPER4" output))
        (true (contains-p "HELPER :APPLICATION" output))
        ;; A model over a plain DEFCLASS mixin of the same file: the
        ;; (:slots ...) option supplies what the record lacks.
        (true (contains-p "COMPILED mixin.lisp NIL NIL" output))
        (true (contains-p "LOADED mixin.lisp" output))
        (true (contains-p "PRE T" output))
        (false (contains-p "undefined variable" output))))))
