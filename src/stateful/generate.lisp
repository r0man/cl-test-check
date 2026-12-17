;;;; generate.lisp --- command sequences: generation and validation
;;;;
;;;; PLAN 5.4.  `st:commands` is an ordinary generator whose value, a
;;;; command sequence, is pinned in the core test case (4.2, D10).  The
;;;; pinned-value protocol is spread over three files: generation,
;;;; validation and the data form here, the shrink passes in shrink.lisp,
;;;; printing in report.lisp.
;;;;
;;;; SEAMS FOR THE MOCKING LAYER (5.8).  A step's expected callouts are
;;;; drawn from `st:callouts`, after the arguments and from the same step
;;;; buffer, and stored in the step untouched.  Two generic functions with
;;;; trivial defaults are all this file knows about them: `callout-answers`
;;;; turns the drawn value into the (NAME ANSWER) list the command carries,
;;;; and `validated-callouts` computes the expectation again when a step is
;;;; validated in a changed state.

(in-package #:test.check.stateful)

;;; ------------------------------------------------------------------
;;; The specification of one `st:commands` generator
;;; ------------------------------------------------------------------

(defstruct (commands-spec (:constructor %make-commands-spec) (:copier nil))
  "What one call to `st:commands` asked for.  Every case the generator
makes refers to its spec, and the spec is what the pin hands to validation
as its context."
  (model nil :type symbol :read-only t)
  (prototype nil :read-only t)
  (initial-state nil :read-only t)
  (initial-state-given nil :type boolean :read-only t)
  (only '() :type list :read-only t)
  (except '() :type list :read-only t)
  (weights '() :type list :read-only t)
  (max-attempts 10 :type (integer 1) :read-only t))

(defstruct (draw-context (:constructor make-draw-context (spec size))
                         (:copier nil))
  "The context of one pin: the spec of the generator and the size of the
draw."
  (spec nil :type commands-spec :read-only t)
  (size 0 :type (integer 0) :read-only t))

(defun make-commands-spec (model &key (initial-state nil initial-state-p)
                                   only except weights (max-attempts 10))
  "The spec of a generator of command sequences for the model class named
MODEL."
  (let ((prototype (model-prototype model)))
    (flet ((names (designator what)
             (let ((names (if (listp designator) designator (list designator))))
               (dolist (name names names)
                 (unless (symbolp name)
                   (error "~S in ~S is not the name of a command." name what)))))
           (weight-alist (weights)
             ;; Accept an alist ((name . weight) ...) or a plist.
             (cond ((null weights) '())
                   ((consp (first weights))
                    (loop for (name . weight) in weights
                          collect (cons name (if (consp weight)
                                                 (first weight)
                                                 weight))))
                   (t (loop for (name weight) on weights by #'cddr
                            collect (cons name weight))))))
      (let ((weights (weight-alist weights)))
        (loop for (name . weight) in weights
              do (unless (and (symbolp name) (typep weight '(real 0)))
                   (error "~S is not a weight for the command ~S."
                          weight name)))
        ;; A name that is not a command of the model is a typo, and would
        ;; otherwise give empty sequences and a passing property.
        (flet ((check (name option)
                 (unless (registered-weight prototype name)
                   (error "~S, given in ~S to ST:COMMANDS, is not a command ~
                           of the model ~S.  Its commands are ~{~S~^, ~}."
                          name option (class-name (class-of prototype))
                          (mapcar #'car (registered-commands prototype))))))
          (dolist (name (names only :only)) (check name :only))
          (dolist (name (names except :except)) (check name :except))
          (loop for (name) in weights do (check name :weights)))
        (%make-commands-spec
         :model (class-name (class-of prototype))
         :prototype prototype
         :initial-state (if initial-state-p
                            initial-state
                            (with-specification-errors
                                (:phase :symbolic :operation 'initial-state)
                              (initial-state prototype)))
         :initial-state-given (and initial-state-p t)
         :only (names only :only)
         :except (names except :except)
         :weights weights
         :max-attempts max-attempts)))))

;;; ------------------------------------------------------------------
;;; Command sequences
;;; ------------------------------------------------------------------

(defclass command-sequence ()
  ((spec :initarg :spec :reader sequence-spec
         :documentation "The spec of the generator the case belongs to.")
   (size :initarg :size :initform 0 :reader sequence-size
         :documentation "The size the case was generated at; argument
shrinking replays step buffers at this size.")
   (steps :initarg :steps :initform (vector) :type simple-vector
          :reader sequence-steps
          :documentation "The steps, a simple vector.")
   (initial-state :initarg :initial-state :reader sequence-initial-state
                  :documentation "The model state the case starts from.")
   (stuck :initarg :stuck :initform nil :reader sequence-stuck-p
          :documentation "True when generation ended because no command
could be generated, not because it chose to stop.")
   (validated :initarg :validated :initform nil :accessor sequence-validated
              :documentation "The spec the steps were last validated
against, a cache.")
   (states :initform nil :accessor sequence-states
           :documentation "The symbolic states before the first steps, as
far as the shrinker has asked for them: a cache, see `state-before`.")
   (fault :initarg :fault :initform nil :reader sequence-fault
          :documentation "The specification error the model signalled
while the case was generated or validated, or NIL.")
   (fault-step :initarg :fault-step :initform nil :reader sequence-fault-step
               :documentation "The step at which the fault arose, the last
step of the case, or NIL when no step had been made yet."))
  (:documentation
   "A sequential test case: a vector of steps and the state they start
from.  This is the value `st:commands` generates and pins (D10): what
`st:run-commands` runs, what a report prints and what the failure database
saves.  It is immutable; shrinking and validation make new ones."))

(document-functions
  (sequence-steps "The steps of the command sequence, a simple vector of
`st:step` objects in execution order.")
  (sequence-initial-state "The model state the command sequence starts
from: the model's `st:initial-state`, or the :INITIAL-STATE given to
`st:commands` (D23).  It holds no symbolic value.")
  (sequence-stuck-p "True when the generation of the command sequence
ended because no command could be generated in its last state.")
  (sequence-fault "The specification error the model signalled while the
command sequence was generated or validated, or NIL.

A model function that signals on the symbolic state, a ST:NEXT-STATE that
inspects its result for instance, ends the sequence there.  The case is
kept, with the steps made so far, and `st:run-commands` fails it as a
specification error without running the system, so that the fault is
reported like any other failure: with the command, the case and a replay
that reproduces it.")
  (sequence-fault-step "The step of the command sequence at which the
model signalled, its last step; NIL when there is no fault, or when the
fault arose before a step could be made, as in ST:WEIGHT or
ST:ARGUMENTS."))

(defun sequence-model (sequence)
  "The name of the model class of the command sequence SEQUENCE."
  (commands-spec-model (sequence-spec sequence)))

(defun sequence-initial-state-given-p (sequence)
  "True when the command sequence SEQUENCE starts from a state that was
passed to `st:commands`, not from the model's `st:initial-state`."
  (commands-spec-initial-state-given (sequence-spec sequence)))

(defun spec-allows-command-p (spec name)
  "True when the command named NAME may occur in a case of SPEC: it is a
command of the spec's model and its :ONLY and :EXCEPT let it through."
  (and (or (null (commands-spec-only spec))
           (member name (commands-spec-only spec)))
       (not (member name (commands-spec-except spec)))
       (registered-weight (commands-spec-prototype spec) name)
       t))

(defun sequence-length (sequence)
  "The number of steps of the command sequence SEQUENCE."
  (length (sequence-steps sequence)))

(defun make-command-sequence (spec size steps
                              &key stuck validated fault fault-step)
  "A command sequence of STEPS for SPEC."
  (make-instance 'command-sequence
                 :spec spec :size size
                 :steps (coerce steps 'simple-vector)
                 :initial-state (commands-spec-initial-state spec)
                 :stuck stuck
                 :validated (and validated spec)
                 :fault fault :fault-step fault-step))

(defun sequence-with-steps (sequence steps)
  "A copy of SEQUENCE that holds STEPS instead; it is not validated."
  (make-command-sequence (sequence-spec sequence) (sequence-size sequence) steps))

(defmethod print-object ((sequence command-sequence) stream)
  (if *print-readably*
      (call-next-method)
      (print-unreadable-object (sequence stream :type t)
        (format stream "~S, ~D step~:P"
                (sequence-model sequence) (sequence-length sequence)))))

;;; ------------------------------------------------------------------
;;; Seams for callouts (5.8)
;;; ------------------------------------------------------------------

(defgeneric callout-answers (callouts)
  (:documentation
   "The answers held in CALLOUTS, the value drawn from `st:callouts` for
one step, as the list of (NAME ANSWER) entries the step's command carries
\(see `st:command-answers`).  The default, for a model without callouts,
is the empty list; the mocking layer defines the representation of
CALLOUTS and the method for it.")
  (:method (callouts)
    (declare (ignore callouts))
    '()))

(defgeneric validated-callouts (state command callouts)
  (:documentation
   "The callouts COMMAND expects in STATE, computed again from CALLOUTS,
what the step held before the steps ahead of it changed (5.8): an answer
whose call is no longer expected is dropped, and a call that is newly
expected takes its simplest answer.  Returns CALLOUTS itself when nothing
changed.  The default returns CALLOUTS.")
  (:method (state command callouts)
    (declare (ignore state command))
    callouts))

;;; ------------------------------------------------------------------
;;; Drawing one step
;;; ------------------------------------------------------------------

(defun draw-plist (plist source size)
  "Draw the independent arguments of the shorthand PLIST, in order: a
generator is drawn from, any other value is a constant."
  (loop for (key value) on plist by #'cddr
        collect key
        collect (if (gen:generator-p value)
                    (gen:draw value source size)
                    value)))

(defun step-generator (state prototype)
  "A generator of what one step of the command PROTOTYPE needs in STATE:
a list of the argument plist, the command and the expected callouts.  The
arguments come first and the callouts second, from one source, so one
buffer covers both (5.4)."
  (let ((name (class-name (class-of prototype))))
    (gen:make-generator
     (lambda (source size)
       (let* ((arguments
                (let ((generator
                        (with-specification-errors
                            (:phase :symbolic :operation 'arguments
                             :command prototype :state state)
                          (arguments state prototype))))
                  ;; An error from an argument generator or, with
                  ;; ST:DEFCOMMAND, from an argument form is the model's.
                  (cond ((gen:generator-p generator)
                         (with-specification-errors
                             (:phase :symbolic :operation 'arguments
                              :command prototype :state state)
                           (gen:draw generator source size)))
                        ((listp generator)
                         (with-specification-errors
                             (:phase :symbolic :operation 'arguments
                              :command prototype :state state)
                           (draw-plist generator source size)))
                        (t
                         (specification-error
                          :invalid-arguments
                          "ST:ARGUMENTS returned ~S for the command ~S."
                          (list generator name)
                          :datum generator :operation 'arguments
                          :state state
                          :hint (format nil "Return a generator of the ~
argument plist, or a plist of generators and constants."))))))
              (command
                (handler-case (make-command name arguments)
                  (invalid-command (condition)
                    (specification-error
                     :invalid-arguments
                     "ST:ARGUMENTS of ~S generated ~S: ~A"
                     (list name arguments (invalid-command-reason condition))
                     :datum arguments :operation 'arguments :state state))))
              (callouts
                (let ((generator
                        (with-specification-errors
                            (:phase :symbolic :operation 'callouts
                             :command command :state state)
                          (callouts state command))))
                  (if (gen:generator-p generator)
                      (with-specification-errors
                          (:phase :symbolic :operation 'callouts
                           :command command :state state)
                        (gen:draw generator source size))
                      generator)))
              (answers (callout-answers callouts)))
         (list arguments
               (if answers
                   (command-with-answers command answers)
                   command)
               callouts))))))

(alexandria:define-constant +max-total-weight+ (expt 2 32) :test #'=
  :documentation "The largest sum of integer weights one choice of a
command is drawn from; a choice is an (unsigned-byte 64).  Not a DEFCONSTANT: the value is
a bignum where fixnums are narrow, and a bignum is not EQL to itself when
the file is loaded again.")

(defun simplest-rational (real)
  "The rational of the smallest denominator that REAL, when it is a float
with a fraction, is the nearest float to: 1/10 for 0.1d0.  Any other real
as the rational it is.

CL:RATIONALIZE may return this number, as SBCL's does, and may as well
return the exact value of the float, as ECL's does.  Weights are to be the
same integers in every Lisp, because a recorded choice means the command
that the weights give it."
  (if (not (floatp real))
      (rational real)
      (multiple-value-bind (significand exponent) (integer-decode-float real)
        (let ((exact (* significand (expt 2 exponent))))
          (if (or (integerp exact) (minusp real))
              (rational real)
              ;; The reals that REAL is the nearest float to lie within
              ;; half a step to the next float on either side, and the
              ;; float below the smallest significand is half as far.
              (let* ((half (expt 2 (1- exponent)))
                     (below (if (= significand
                                   (ash 1 (1- (float-digits real))))
                                (/ half 2)
                                half)))
                (labels ((simplest (low high)
                           ;; The simplest rational between LOW and HIGH,
                           ;; neither included, where 0 <= LOW < HIGH and
                           ;; a HIGH of NIL is no bound: the first integer
                           ;; above LOW if that is one, and else the whole
                           ;; part of LOW and the inverse of the simplest
                           ;; rational between the inverses of the rest.
                           (let ((whole (floor low)))
                             (if (or (null high) (< (1+ whole) high))
                                 (1+ whole)
                                 (+ whole
                                    (/ (simplest (/ (- high whole))
                                                 (and (< whole low)
                                                      (/ (- low whole))))))))))
                  (simplest (- exact below) (+ exact half)))))))))

(defun integer-weights (weights)
  "The positive reals WEIGHTS as positive integers in the same
proportions, or nearly so when exact proportions would need a total above
`+max-total-weight+`, as weights like 0.1d0 beside 600 do."
  (let* ((rationals (mapcar #'simplest-rational weights))
         (scale (reduce #'lcm rationals :key #'denominator :initial-value 1))
         (integers (mapcar (lambda (weight) (* weight scale)) rationals))
         (total (reduce #'+ integers)))
    (if (<= total +max-total-weight+)
        integers
        (mapcar (lambda (weight)
                  (max 1 (round (* weight +max-total-weight+) total)))
                integers))))

(defun candidate-commands (spec state)
  "The commands that may be generated in STATE under SPEC: a list of
\(prototype . weight) with positive integer weights, in registration
order."
  (let ((candidates '())
        (weights '()))
    (loop for (name) in (registered-commands (commands-spec-prototype spec))
          do (when (and (or (null (commands-spec-only spec))
                            (member name (commands-spec-only spec)))
                        (not (member name (commands-spec-except spec))))
               (let* ((prototype (command-prototype name))
                      (weight (with-specification-errors
                                  (:phase :symbolic :operation 'weight
                                   :command prototype :state state)
                                (weight state prototype)))
                      (override (cdr (assoc name
                                            (commands-spec-weights spec)))))
                 (unless (typep weight '(real 0))
                   (specification-error
                    :invalid-weight
                    "ST:WEIGHT returned ~S for the command ~S."
                    (list weight name)
                    :datum weight :operation 'weight :state state
                    :hint (format nil "A weight is a non-negative real; ~
0 excludes the command in that state.")))
                 ;; A per-run weight replaces the model's, but does not
                 ;; bring back a command the model excludes in this state.
                 (when (and override (plusp weight))
                   (setf weight override))
                 (when (plusp weight)
                   (push prototype candidates)
                   (push weight weights)))))
    (mapcar #'cons (nreverse candidates) (integer-weights (nreverse weights)))))

(defun choose-command (candidates source)
  "Choose one of CANDIDATES, a non-empty list of (prototype . weight),
with a choice from SOURCE.  Choice 0 is the first candidate."
  (let* ((total (reduce #'+ candidates :key #'cdr))
         (point (tc:draw-choice source (1- total))))
    (loop for (prototype . weight) in candidates
          do (if (< point weight)
                 (return prototype)
                 (decf point weight)))))

(defun draw-step (state prototype id source size)
  "Try to generate step number ID as a call of the command PROTOTYPE in
STATE, with choices from a child of SOURCE that become the step's buffer.
Return the step, or NIL when a generator rejected the draw or the
precondition does not hold."
  (let ((step-source (tc:make-child-source source)))
    (multiple-value-bind (drawn rejectedp)
        (tc:catch-rejection
          (gen:draw (step-generator state prototype) step-source size))
      (unless rejectedp
        (destructuring-bind (arguments command callouts) drawn
          (declare (ignore arguments))
          (when (symbolic-precondition state command)
            (make-step (make-var id) command
                       :callouts callouts
                       :buffer (tc:source-choices step-source))))))))

;;; ------------------------------------------------------------------
;;; Generation
;;; ------------------------------------------------------------------

(defun continue-p (source size)
  "The \"one more?\" choice before each step.  Its odds follow SIZE: a
sequence has SIZE / 2 steps on average."
  (tc:draw-boolean source size (+ size 2)))

(defun generate-sequence (spec source size &key keep-faults)
  "Generate a command sequence for SPEC with choices from SOURCE at SIZE
\(5.4).

A specification error of the model is signalled, unless KEEP-FAULTS is
true: the sequence then ends where the model signalled and is returned
with the error as its `st:sequence-fault`."
  (let ((state (commands-spec-initial-state spec))
        (steps '())
        (stuck nil)
        (fault nil)
        (fault-step nil)
        (id 0))
    (flet ((model (thunk)
             ;; The value of THUNK, or NIL after noting the fault.
             (if keep-faults
                 (handler-case (funcall thunk)
                   (specification-error (condition)
                     (setf fault condition)
                     nil))
                 (funcall thunk))))
      (loop while (continue-p source size)
            do (let* ((candidates
                        (model (lambda () (candidate-commands spec state))))
                      (step
                        (and candidates
                             (model
                              (lambda ()
                                (loop repeat (commands-spec-max-attempts spec)
                                      thereis (draw-step
                                               state
                                               (choose-command candidates
                                                               source)
                                               (1+ id) source size)))))))
                 (when fault
                   (return))
                 (unless step
                   ;; No command has a positive weight, or the retries are
                   ;; used up: the sequence ends here and the case is kept.
                   (setf stuck t)
                   (return))
                 (incf id)
                 (push step steps)
                 (let ((next (model (lambda ()
                                      (symbolic-next-state state step)))))
                   (when fault
                     (setf fault-step step)
                     (return))
                   (setf state next)))))
    (make-command-sequence spec size (nreverse steps)
                           :stuck stuck :validated t
                           :fault fault :fault-step fault-step)))

;;; ------------------------------------------------------------------
;;; Statistics of a run
;;; ------------------------------------------------------------------

(defstruct (run-statistics (:copier nil))
  "What the command sequences generated in one run add up to."
  (cases 0 :type (integer 0))
  (stuck 0 :type (integer 0))
  (steps 0 :type (integer 0))
  ;; Command name -> number of steps.
  (commands (make-hash-table :test 'eq) :type hash-table :read-only t))

(defun note-generated-sequence (sequence)
  "Count SEQUENCE in the statistics of the running `tc:check`."
  (let ((statistics (tc:run-datum 'command-statistics)))
    (unless statistics
      ;; Outside a run nothing is stored, and the counts are thrown away.
      (setf statistics (make-run-statistics)
            (tc:run-datum 'command-statistics) statistics))
    (incf (run-statistics-cases statistics))
    (when (sequence-stuck-p sequence)
      (incf (run-statistics-stuck statistics)))
    (loop for step across (sequence-steps sequence)
          do (incf (run-statistics-steps statistics))
             (incf (gethash (command-name (step-command step))
                            (run-statistics-commands statistics)
                            0)))))

;;; ------------------------------------------------------------------
;;; Validation
;;; ------------------------------------------------------------------

(defun validate-steps-to-fault (state steps)
  "Thread the symbolic STATE through STEPS and drop every step that uses
an unbound variable or whose precondition fails; compute the callouts of
the others again (5.4).  No system call is made.

Return the surviving steps as a list, true when anything changed, and the
final state.  When the model signals a specification error at a step, the
steps after it are dropped, and the error and that step, which is then the
last one kept, are the fourth and fifth values."
  (let ((bound (make-hash-table :test 'eql))
        (kept '())
        (changedp nil)
        (fault nil)
        (fault-step nil)
        (steps (coerce steps 'simple-vector)))
    (without-context
      (loop for step across steps
            for command = (step-command step)
            do (when fault
                 ;; What followed the faulty step is gone.
                 (setf changedp t)
                 (return))
               (handler-case
                   (cond ((or (uses-unbound-variable-p command bound)
                              (not (symbolic-precondition state command)))
                          (setf changedp t))
                         (t
                          (let ((callouts (validated-callouts
                                           state command
                                           (step-callouts step))))
                            (unless (eq callouts (step-callouts step))
                              (setf changedp t
                                    step (step-with-callouts step callouts))))
                          (push step kept)
                          (setf (gethash (var-id (step-var step)) bound) t
                                state (symbolic-next-state state step))))
                 (specification-error (condition)
                   (unless (eq step (first kept))
                     (push step kept))
                   (setf fault condition
                         fault-step step)))))
    (values (nreverse kept) changedp state fault fault-step)))

(defun validate-steps (state steps)
  "Thread the symbolic STATE through STEPS and drop every step that uses
an unbound variable or whose precondition fails; compute the callouts of
the others again (5.4).  No system call is made.  Return the surviving
steps as a list, true when anything changed, and the final state.  A
specification error of the model is signalled."
  (multiple-value-bind (kept changedp state fault)
      (validate-steps-to-fault state steps)
    (when fault
      (error fault))
    (values kept changedp state)))

(defun step-with-callouts (step callouts)
  "A copy of STEP that expects CALLOUTS; its command carries their
answers."
  (update-step step
               :callouts callouts
               :command (command-with-answers (step-command step)
                                              (callout-answers callouts))))

(defun validate-sequence (sequence spec)
  "SEQUENCE as a valid case of SPEC: with the initial state of SPEC
installed and the steps that no longer fit dropped.  Returns SEQUENCE
itself when it is valid as it stands."
  (cond
    ((eq spec (sequence-validated sequence))
     sequence)
    ((not (eq (commands-spec-model spec) (sequence-model sequence)))
     ;; The case was generated for another model, as happens when the model
     ;; is itself generated and a replay chose another one.  Its steps mean
     ;; nothing here, even where both models know a command of that name;
     ;; what remains is the simplest case of this model, the one the pin
     ;; generates when it has no stored value at all.
     (make-command-sequence spec (sequence-size sequence) '() :validated t))
    (t
     (let* ((same-start (state-equal (sequence-initial-state sequence)
                                     (commands-spec-initial-state spec)))
            (old (sequence-spec sequence))
            (all-steps (sequence-steps sequence))
            ;; Another generator of the same model may exclude commands.
            (fitting (if (or (eq spec old)
                             (and (equal (commands-spec-only spec)
                                         (commands-spec-only old))
                                  (equal (commands-spec-except spec)
                                         (commands-spec-except old))))
                         all-steps
                         (remove-if-not
                          (lambda (step)
                            (spec-allows-command-p
                             spec (command-name (step-command step))))
                          all-steps))))
       (multiple-value-bind (steps changedp state fault fault-step)
           (validate-steps-to-fault (commands-spec-initial-state spec)
                                    fitting)
         (declare (ignore state))
         (unless (= (length fitting) (length all-steps))
           (setf changedp t))
         ;; A fault that arose before a step was made, in ST:WEIGHT or
         ;; ST:ARGUMENTS, is not met again by threading the steps; it
         ;; stays with a case whose steps are all still there.
         (when (and (null fault)
                    (not changedp)
                    (sequence-fault sequence)
                    (null (sequence-fault-step sequence)))
           (setf fault (sequence-fault sequence)))
         (cond ((and same-start (not changedp)
                     (eq spec (sequence-spec sequence))
                     (eq fault (sequence-fault sequence)))
                (setf (sequence-validated sequence) spec)
                sequence)
               (t
                (make-command-sequence spec (sequence-size sequence) steps
                                       :validated t
                                       :fault fault
                                       :fault-step fault-step))))))))

(defmethod tc:validate-pinned-value ((value command-sequence)
                                     (context draw-context))
  (validate-sequence value (draw-context-spec context)))

;;; ------------------------------------------------------------------
;;; The generator
;;; ------------------------------------------------------------------

(defun commands (model &rest options
                 &key initial-state only except weights max-attempts)
  "A generator of command sequences for the model class named MODEL.

  (tc:defproperty queue-sequential ((cmds (st:commands 'queue)))
    (st:run-commands cmds))

A sequence starts from the model's `st:initial-state`, or from
INITIAL-STATE when it is given (D23), for example a state built from
values the property generated before.  Before each step a choice whose
odds follow the size decides whether to go on.  A command is chosen among
those whose `st:weight` is positive in the current symbolic state; its
arguments are drawn from `st:arguments`, then its expected callouts from
`st:callouts`; the step is kept if `st:precondition` holds, and otherwise
another is tried, up to MAX-ATTEMPTS times (default 10).  When no command
can be generated the sequence ends there.

ONLY and EXCEPT are lists of command names that restrict the commands for
this run.  WEIGHTS is a plist or alist from command name to weight that
replaces the model's weight wherever that is positive.

The value is pinned in the test case: it is what shrinking works on and
what the failure database saves, and a replay returns it, validated
against the model, instead of generating again."
  (declare (ignore initial-state only except weights max-attempts))
  (let ((spec (apply #'make-commands-spec model options)))
    (gen:make-generator
     (lambda (source size)
       (tc:pin source 'commands
               (lambda (child)
                 (let ((sequence (without-context
                                   (generate-sequence spec child size
                                                      :keep-faults t))))
                   (note-generated-sequence sequence)
                   sequence))
               :context (make-draw-context spec size))))))

(defun one-of-known (collection)
  "A generator of one of the things created so far: an element of
COLLECTION, a list or vector taken from the symbolic state.

  (st:one-of-known tokens)

The elements may be variables or symbolic calls; the generated argument
can then be passed on but not inspected.  On an empty collection the
generator rejects the draw, which counts as a failed attempt at the step
during generation and invalidates the candidate during argument
shrinking.  A command that needs a known thing should also have a weight
of 0 or a precondition for the state that has none.  The first element is
the simplest."
  (let ((elements (coerce collection 'simple-vector)))
    (gen:make-generator
     (lambda (source size)
       (declare (ignore size))
       (when (zerop (length elements))
         (tc:reject))
       (svref elements (tc:draw-choice source (1- (length elements))))))))

;;; ------------------------------------------------------------------
;;; Saving and loading (4.6, 5.4)
;;; ------------------------------------------------------------------

(defmethod tc:pinned-value-data-form ((value command-sequence))
  ;; A case that ends in a fault of the model is not saved as data: a
  ;; fault met before a step was made cannot be rebuilt from the steps.
  ;; The entry then holds the seed, from which the case is generated again.
  (when (sequence-fault value)
    (return-from tc:pinned-value-data-form (values nil nil)))
  (handler-case
      (values (list :commands
                    (writable-symbol (sequence-model value))
                    (map 'list #'step-data-form (sequence-steps value)))
              t)
    (unwritable-value ()
      (values nil nil))))

(defmethod tc:load-pinned-value ((label (eql 'commands)) form context)
  (let ((spec (draw-context-spec context)))
    (flet ((stale ()
             (error 'tc:stale-entry :reason "the model")))
      (unless (and (proper-list-p form)
                   (= 3 (length form))
                   (eq :commands (first form))
                   (eq (second form) (commands-spec-model spec))
                   (proper-list-p (third form)))
        (stale))
      (let ((steps (handler-case (mapcar #'load-step-data-form (third form))
                     ((or malformed-data-form invalid-command) ()
                       (stale)))))
        (dolist (step steps)
          ;; A command that is no longer registered for the model, or that
          ;; this generator excludes.
          (unless (spec-allows-command-p spec
                                         (command-name (step-command step)))
            (stale)))
        ;; A saved case is a regression case.  If the model no longer
        ;; accepts its steps as they are, replaying what is left of it
        ;; would report a different, shorter case as passing; the entry
        ;; is stale instead (4.6).  A model that signals is no better.
        (multiple-value-bind (kept changedp)
            (handler-case (validate-steps (commands-spec-initial-state spec)
                                          (coerce steps 'simple-vector))
              (specification-error () (stale)))
          (declare (ignore kept))
          (when changedp
            (stale)))
        (make-command-sequence spec (draw-context-size context) steps
                               :validated t)))))
