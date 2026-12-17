;;;; step.lisp --- the stepper and trace mode
;;;;
;;;; PLAN 5.9.  `st:step-through` runs a failing case against the model one
;;;; command at a time.  It is one function on `st:*step-hook*`: before each
;;;; command it shows the step and stops, with restarts that decide how to
;;;; go on; after the call it shows the result, what changed in the model
;;;; and the verdict.  Trace mode is the same hook without the stops.
;;;;
;;;; A stop signals a `st:stepper-stop` condition with the restarts
;;;; established, and then enters the debugger, where the restarts are the
;;;; stepper's commands.  A handler that invokes a restart drives the
;;;; stepper without a debugger, which is how the tests use it.

(in-package #:test.check.stateful)

;;; ------------------------------------------------------------------
;;; The condition of a stop
;;; ------------------------------------------------------------------

(define-condition stepper-stop (condition)
  ((phase :initarg :phase :reader stepper-stop-phase
          :documentation ":BEFORE a command, or :FAILED after a step that
failed.")
   (index :initarg :index :reader stepper-stop-index
          :documentation "The position of the step in the case, from 0.")
   (step :initarg :step :reader stepper-stop-step
         :documentation "The step at hand.")
   (command :initarg :command :reader stepper-stop-command
            :documentation "The command of the step, arguments resolved.")
   (state :initarg :state :reader stepper-stop-state
          :documentation "The dynamic model state before the step.")
   (entry :initarg :entry :initform nil :reader stepper-stop-entry
          :documentation "The trace entry of a step that failed, or NIL.")
   (text :initarg :text :initform nil :reader stepper-stop-text
         :documentation "The form of the step, as text."))
  (:report (lambda (condition stream)
             (format stream "~:[Step ~D failed~;Stopped before step ~D~]: ~A"
                     (eq :before (stepper-stop-phase condition))
                     (1+ (stepper-stop-index condition))
                     (stepper-stop-text condition))))
  (:documentation
   "`st:step-through` has stopped: before a command, or after a step that
failed.  It is signalled with the stepper's restarts established: at a
stop before a command `st:next`, `st:run-to-failure`, `st:step-into`,
`st:restart-from-start`, `st:skip`, `st:use-arguments`, `st:inspect-model`
and `st:stop-stepping`; after a failed step `st:restart-from-start`,
`st:inspect-model` and `st:stop-stepping`.  A handler drives the stepper by
invoking one of them; when none does, an interactive stepper enters the
debugger, and a stepper that is not interactive goes on as with `st:next`."))

(document-functions
  (stepper-stop-phase
   ":BEFORE when the stepper stopped before a command, :FAILED when it
stopped after a step that failed.")
  (stepper-stop-index
   "The position, counted from 0, of the step the stepper stopped at.")
  (stepper-stop-step "The step the stepper stopped at.")
  (stepper-stop-command
   "The command the stepper stopped at, with its arguments resolved.")
  (stepper-stop-state
   "The dynamic model state before the step the stepper stopped at.")
  (stepper-stop-entry
   "The trace entry of the failed step the stepper stopped after, or NIL
at a stop before a command."))

(defun invoke-stepper-restart (name condition &rest arguments)
  "Invoke the restart NAME of the stepper stop CONDITION, or signal an
error when the stepper has not established it."
  (let ((restart (find-restart name condition)))
    (unless restart
      (error "The restart ~S is not available~@[ at ~A~]; it is a restart ~
of ST:STEP-THROUGH." name condition))
    (apply #'invoke-restart restart arguments)))

(defun next (&optional condition)
  "A restart of `st:step-through`, as a function: execute the command the
stepper stopped at and stop before the next one.  CONDITION is the
`st:stepper-stop` at hand, if it is known."
  (invoke-stepper-restart 'next condition))

(defun run-to-failure (&optional condition)
  "A restart of `st:step-through`, as a function: go on without stopping
until a step fails or the case ends."
  (invoke-stepper-restart 'run-to-failure condition))

(defun step-into (&optional condition)
  "A restart of `st:step-through`, as a function: execute the command
under CL:STEP, then stop before the next one.  What CL:STEP shows depends
on the implementation and on how the code was compiled."
  (invoke-stepper-restart 'step-into condition))

(defun restart-from-start (&optional condition)
  "A restart of `st:step-through`, as a function: leave the execution, set
the system up again and replay the case up to the step the stepper stopped
at, with the code as it is now.  This is how a recompiled fix is tried."
  (invoke-stepper-restart 'restart-from-start condition))

(defun skip (&optional condition)
  "A restart of `st:step-through`, as a function: drop the command the
stepper stopped at.  The stepper warns about later steps that used its
result or whose precondition no longer holds."
  (invoke-stepper-restart 'skip condition))

(defun use-arguments (arguments &optional condition)
  "A restart of `st:step-through`, as a function: run the step with other
arguments.  ARGUMENTS is a plist like that of `st:command-arguments`,
complete or partial: (st:use-arguments '(:x 7))."
  (apply #'invoke-stepper-restart 'use-arguments condition arguments))

(defun inspect-model (&optional condition)
  "A restart of `st:step-through`, as a function: open the model state in
the inspector and stop at the same place again."
  (invoke-stepper-restart 'inspect-model condition))

(defun stop-stepping (&optional condition)
  "A restart of `st:step-through`, as a function: leave the stepper; the
context is cleaned up."
  (invoke-stepper-restart 'stop-stepping condition))

;;; ------------------------------------------------------------------
;;; Stepping into a command
;;; ------------------------------------------------------------------

(defvar *stepped-thunk* nil
  "The function that `step-under-cl-step` is calling under CL:STEP.")

(defun step-under-cl-step (thunk)
  "Call THUNK under CL:STEP, the default of the `st:step-into` restart."
  ;; The form is given the function in a special variable: an
  ;; implementation may evaluate the form of CL:STEP outside the lexical
  ;; environment it stands in, as ECL does.  ECL's stepper (24.5.10) also
  ;; fails on a FUNCALL without arguments, hence APPLY.
  (let ((*stepped-thunk* thunk))
    (cl:step (apply *stepped-thunk* '()))))

(defun step-into-note ()
  "What CL:STEP does in this implementation, for the stepper's output."
  (nth-value 1 (test.check.impl:stepper-support)))

;;; ------------------------------------------------------------------
;;; The stepper
;;; ------------------------------------------------------------------

(defstruct (stepper (:copier nil))
  "The state of one `st:step-through`, or of one trace hook.

STOP-AT is the position of the first step to stop before, or NIL to run
without stopping.  OVERRIDES maps the position of a step to :SKIP or to the
arguments it was given, so that a restart from the start replays them.
BEFORE is the model state before the step at hand.  HEADER says which
step's header was written last: a cons of the execution and the step."
  (stream nil)
  (interactive nil)
  (stop-at nil)
  (stop-on-failure nil)
  (overrides (make-hash-table :test 'eql) :read-only t)
  (inspector #'inspect)
  (step-function #'step-under-cl-step)
  (tag nil)
  (name-table nil)
  (name-table-of nil)
  (before nil)
  (header nil)
  (restarts 0 :type (integer 0)))

(defun stepper-result-names (stepper sequence)
  "The names of the results of SEQUENCE's steps, as a report prints them."
  (unless (eq sequence (stepper-name-table-of stepper))
    (setf (stepper-name-table stepper) (step-variable-names
                                        (sequence-steps sequence))
          (stepper-name-table-of stepper) sequence))
  (stepper-name-table stepper))

(defun stepper-form-text (stepper sequence step &optional entry)
  "The form of STEP, as a report prints it."
  (let ((*print-pretty* nil)
        (*print-readably* nil)
        (*print-case* :downcase))
    (prin1-to-string (step-form step (stepper-result-names stepper sequence)
                                entry))))

(defun write-model-diff (before after stream)
  "Write what changed from the model state BEFORE to the state AFTER."
  (let ((slots (differing-slots before after)))
    (cond ((null slots)
           (format stream "~&  model: unchanged~%"))
          ((eq slots :class)
           (format stream "~&  model: ~A~%      -> ~A~%"
                   (one-line before 400) (one-line after 400)))
          (t
           (format stream "~&  model:~%")
           (dolist (slot slots)
             (flet ((value (state)
                      (if (slot-boundp state slot)
                          (one-line (slot-value state slot) 200)
                          "#<unbound>")))
               (format stream "~&    ~(~A~): ~A -> ~A~%"
                       slot (value before) (value after))))))))

(defun write-step-header (stepper execution step command index)
  "Write the step, its command form and the model before it."
  (let* ((stream (stepper-stream stepper))
         (sequence (execution-sequence execution))
         (*print-pretty* nil))
    (format stream "~&~%Step ~D of ~D: ~A~%"
            (1+ index) (sequence-length sequence)
            (stepper-form-text stepper sequence step))
    ;; A command that could not be resolved is the step's own, and the
    ;; line above has shown it.
    (when (and (variables-of (step-command step))
               (not (eq command (step-command step))))
      (format stream "~&  call:  ~A~%"
              (one-line (cons (command-function-name command)
                              (loop for (nil value)
                                      on (command-arguments command) by #'cddr
                                    collect value))
                        400)))
    (format stream "~&  model: ~A~%"
            (one-line (execution-state execution) 400))))

(defun write-step-outcome (stepper execution entry)
  "Write the result of the step of ENTRY, what changed in the model and
the verdict."
  (let ((stream (stepper-stream stepper))
        (verdict (trace-entry-verdict entry))
        (*print-pretty* nil))
    (if (trace-entry-executed entry)
        (format stream "~&  => ~A~%"
                (or (trace-entry-result-text entry)
                    (one-line (trace-entry-result entry))))
        (format stream "~&  not executed~%"))
    (cond ((eq :ok verdict)
           (write-model-diff (stepper-before stepper)
                             (execution-state execution) stream)
           (format stream "~&  postcondition: holds~%"))
          (t
           (format stream "~&  ✗ ~A~%"
                   (case verdict
                     (:postcondition "postcondition: does not hold")
                     (:invariant "invariant: does not hold after the step")
                     (:unexpected-condition "the command signalled")
                     (:timeout "timeout")
                     (:specification-error "specification error")
                     (t (format nil "~(~A~)" verdict))))
           (when (trace-entry-message entry)
             (write-indented (trace-entry-message entry) 4 stream))
           (dolist (record (trace-entry-records entry))
             (write-assertion-record record stream))))))

(defun broken-later-steps (execution index)
  "The steps after position INDEX that no longer fit once the step there
is skipped: a list of (step . reason)."
  (let* ((steps (sequence-steps (execution-sequence execution)))
         (environment (execution-environment execution))
         (state (execution-state execution))
         (produced '())
         (broken '()))
    (loop for position from (1+ index) below (length steps)
          for step = (svref steps position)
          for command = (step-command step)
          do (flet ((knownp (id)
                      (or (environment-bound-p environment id)
                          (member id produced))))
               (cond ((uses-unbound-variable-p command #'knownp)
                      (push (cons step "uses a result that is missing")
                            broken))
                     (t
                      (handler-case
                          (let ((resolved
                                  (if (uses-unbound-variable-p
                                       command environment)
                                      command
                                      (resolve command environment))))
                            (cond ((symbolic-precondition state resolved)
                                   (push (var-id (step-var step)) produced)
                                   (setf state
                                         (ensure-state
                                          (next-state state resolved
                                                      (step-var step))
                                          resolved state)))
                                  (t
                                   (push (cons step "its precondition ~
                                                     no longer holds")
                                         broken))))
                        (error ()
                          ;; The model cannot be asked ahead of the run.
                          (return)))))))
    (nreverse broken)))

(defun warn-about-skip (stepper execution index)
  "Say which later steps break when the step at INDEX is skipped."
  (let ((stream (stepper-stream stepper))
        (sequence (execution-sequence execution))
        (broken (broken-later-steps execution index)))
    (format stream "~&  skipped~%")
    (when broken
      (format stream "~&  Warning: without this step ~D later step~:P no ~
                      longer fit~:*~[~;s~:;~] the model:~%"
              (length broken))
      (loop for (step . reason) in broken
            do (format stream "~&    step ~D ~A: ~?~%"
                       (1+ (position step (sequence-steps sequence)))
                       (stepper-form-text stepper sequence step)
                       reason '())))))

(defun read-arguments ()
  "Ask for the arguments of the `st:use-arguments` restart."
  (format *query-io* "~&Arguments, as a plist that is evaluated, for ~
example (list :x 5): ")
  (finish-output *query-io*)
  (let ((value (eval (read *query-io*))))
    (if (listp value) value (list value))))

(defun announce-stop (stepper condition)
  "Signal CONDITION, a stop; when no handler takes a restart, enter the
debugger if STEPPER is interactive.  Returns when neither took a restart."
  (signal condition)
  (when (stepper-interactive stepper)
    (invoke-debugger condition)))

(defun stop-before (stepper execution step command index)
  "Stop before the step at INDEX.  Return what the :BEFORE call of the
step hook returns: NIL, :SKIP or a command."
  (let* ((stream (stepper-stream stepper))
         (sequence (execution-sequence execution))
         (condition (make-condition
                     'stepper-stop
                     :phase :before :index index :step step :command command
                     :state (execution-state execution)
                     :text (stepper-form-text stepper sequence step))))
    (loop
      (finish-output stream)
      (restart-case
          (progn (announce-stop stepper condition)
                 (remhash index (stepper-overrides stepper))
                 (setf (stepper-stop-at stepper) (1+ index))
                 (return nil))
        (next ()
          :report "Execute this command and stop before the next one."
          ;; What was chosen here before no longer holds.
          (remhash index (stepper-overrides stepper))
          (setf (stepper-stop-at stepper) (1+ index))
          (return nil))
        (run-to-failure ()
          :report "Go on to the first step that fails."
          (remhash index (stepper-overrides stepper))
          (setf (stepper-stop-at stepper) nil)
          (return nil))
        (step-into ()
          :report "Execute this command under CL:STEP."
          (format stream "~&  stepping into the command.  ~A~%"
                  (step-into-note))
          (remhash index (stepper-overrides stepper))
          (setf (stepper-stop-at stepper) (1+ index))
          ;; The step hook hands the call of the command to this function.
          (return (stepper-step-function stepper)))
        (restart-from-start ()
          :report "Set up again and replay to this step with the current code."
          (setf (stepper-stop-at stepper) index)
          (throw (stepper-tag stepper) :restart))
        (skip ()
          :report "Drop this command."
          (setf (gethash index (stepper-overrides stepper)) :skip
                (stepper-stop-at stepper) (1+ index))
          (warn-about-skip stepper execution index)
          (return :skip))
        (use-arguments (&rest arguments)
          :report "Run this step with other arguments."
          :interactive read-arguments
          (let ((replacement
                  (handler-case
                      (progn
                        (unless (evenp (length arguments))
                          (error 'invalid-command
                                 :name (command-name command)
                                 :arguments arguments
                                 :reason "the arguments are not a plist."))
                        (apply #'copy-command command arguments))
                    (invalid-command (condition)
                      ;; A slip of the hand must not end the session.
                      (format stream "~&  ~A~%  The arguments of ~S are ~
                                      ~{~S~^, ~}.~%"
                              condition (command-name command)
                              (mapcar #'slot-key
                                      (command-argument-names command)))
                      nil))))
            (when replacement
              (setf (gethash index (stepper-overrides stepper)) arguments
                    (stepper-stop-at stepper) (1+ index))
              (format stream "~&  with:  ~A~%"
                      (one-line (cons (command-function-name replacement)
                                      (loop for (nil value)
                                              on (command-arguments
                                                  replacement)
                                            by #'cddr
                                            collect value))
                                400))
              (return replacement))))
        (inspect-model ()
          :report "Inspect the model state."
          (funcall (stepper-inspector stepper) (execution-state execution)))
        (stop-stepping ()
          :report "Leave the stepper."
          (throw (stepper-tag stepper) :quit))))))

(defun stop-after-failure (stepper execution step command index entry)
  "Stop after the step at INDEX failed."
  (let* ((stream (stepper-stream stepper))
         (sequence (execution-sequence execution))
         (condition (make-condition
                     'stepper-stop
                     :phase :failed :index index :step step :command command
                     :state (execution-state execution) :entry entry
                     :text (stepper-form-text stepper sequence step))))
    (loop
      (finish-output stream)
      (restart-case
          (progn (announce-stop stepper condition)
                 (return nil))
        (restart-from-start ()
          :report "Set up again and replay to this step with the current code."
          (setf (stepper-stop-at stepper) index)
          (throw (stepper-tag stepper) :restart))
        (inspect-model ()
          :report "Inspect the model state before the failed step."
          (funcall (stepper-inspector stepper) (execution-state execution)))
        (stop-stepping ()
          :report "Leave the stepper."
          (throw (stepper-tag stepper) :quit))))))

(defun stepper-hook (stepper)
  "The function for `st:*step-hook*` that shows every step on STEPPER's
stream and stops where STEPPER says."
  (lambda (phase execution step command &optional entry)
    (let ((index (position step (sequence-steps
                                 (execution-sequence execution)))))
      (flet ((write-header ()
               (setf (stepper-before stepper) (execution-state execution)
                     (stepper-header stepper) (cons execution step))
               (write-step-header stepper execution step command index)))
        (ecase phase
          (:before
           (write-header)
           (let ((override (gethash index (stepper-overrides stepper)))
                 (stop-at (stepper-stop-at stepper)))
             (cond ((and stop-at (>= index stop-at))
                    (stop-before stepper execution step command index))
                   ((eq override :skip)
                    (format (stepper-stream stepper) "~&  skipped~%")
                    :skip)
                   (override
                    (apply #'copy-command command override))
                   (t nil))))
          (:after
           ;; A step that failed before its command could be resolved, as a
           ;; step does that uses the result of a skipped one, was never
           ;; announced: its outcome must not go under the header of the
           ;; step before it.
           (let ((header (stepper-header stepper)))
             (unless (and header
                          (eq execution (car header))
                          (eq step (cdr header)))
               (write-header)))
           (write-step-outcome stepper execution entry)
           (when (and (stepper-stop-on-failure stepper)
                      (eq entry (execution-trace-failure
                                 (execution-trace execution))))
             (stop-after-failure stepper execution step command index entry))
           nil))))))

(defun make-trace-hook (&optional (stream *standard-output*))
  "A function for `st:*step-hook*` that writes every step of an execution
to STREAM as it runs: the step and its command form, the model before it,
the result, what changed in the model and the verdict.  It never stops.

  (let ((st:*step-hook* (st:make-trace-hook)))
    (tc:recheck 'queue-sequential))

This is trace mode: the hook the stepper uses, without its stops (5.9)."
  (stepper-hook (make-stepper :stream stream)))

;;; ------------------------------------------------------------------
;;; STEP-THROUGH
;;; ------------------------------------------------------------------

(defun failure-stepping-sequence (failure which)
  "The command sequence to step through for FAILURE and its case WHICH."
  (let* ((failure (if (typep failure 'tc:result)
                      (or (tc:result-failure failure)
                          (error "~S has no failure to step through."
                                 failure))
                      failure))
         (case (ecase which
                 (:minimal (tc:failure-minimal-case failure))
                 (:original (tc:failure-original-case failure))))
         (observation (ecase which
                        (:minimal (tc:failure-minimal-observation failure))
                        (:original (tc:failure-original-observation failure)))))
    (values
     (or (and case
              (loop for pin across (tc:test-case-pins case)
                    thereis (stepping-sequence (tc:pin-entry-value pin)
                                               observation)))
         (error "The ~(~A~) case of ~S holds no command sequence to step ~
through."
                which failure))
     observation)))

(defun closest-rejected-interleaving (case observation)
  "The order of the branch steps of the parallel case CASE that came
closest to explaining the failing run in OBSERVATION: the first of the
rejected orders its `st:parallel-execution` kept, completed with the steps
the search did not reach, by variable number.  Returns the interleaving as
a list of branch numbers, and the `st:rejection`; NIL when the observation
holds no rejected order of this case."
  (let* ((execution (and observation (tc:observation-note observation case)))
         (rejection (and (parallel-execution-p execution)
                         (first (parallel-execution-rejections execution)))))
    (when rejection
      (let ((branch-of (make-hash-table :test 'eql))
            (tried (mapcar (lambda (outcome) (step-id (outcome-step outcome)))
                           (append (rejection-order rejection)
                                   (and (rejection-outcome rejection)
                                        (list (rejection-outcome
                                               rejection)))))))
        (loop for branch in (parallel-case-branches case)
              for number from 1
              do (loop for step across branch
                       do (setf (gethash (step-id step) branch-of) number)))
        (when (every (lambda (id) (gethash id branch-of)) tried)
          (values
           (mapcar (lambda (id) (gethash id branch-of))
                   (append tried
                           (sort (loop for id being the hash-keys of branch-of
                                       unless (member id tried)
                                         collect id)
                                 #'<)))
           rejection))))))

(defun interleaved-sequence (case interleaving)
  "The parallel case CASE as a command sequence that runs its prefix and
then the steps of its branches in the order INTERLEAVING: a list of branch
numbers, counted from 1, each of which takes the next step of that branch."
  (let ((branches (mapcar (lambda (branch) (coerce branch 'list))
                          (parallel-case-branches case)))
        (steps '()))
    (dolist (number interleaving)
      (unless (and (typep number '(integer 1))
                   (<= number (length branches))
                   (nth (1- number) branches))
        (error "~S is not an interleaving of the branches of ~S: ~S names ~
no branch that has a step left."
               interleaving case number))
      (push (pop (nth (1- number) branches)) steps))
    (when (some #'identity branches)
      (error "~S is not an interleaving of the branches of ~S: it leaves ~
out ~D step~:P."
             interleaving case (reduce #'+ branches :key #'length)))
    (make-command-sequence (sequence-spec case) (sequence-size case)
                           (concatenate 'list (parallel-case-prefix case)
                                        (nreverse steps))
                           :validated t)))

(defun step-through (failure &key (case :minimal)
                                  (stream *standard-output*)
                                  (interactive t)
                                  (trace nil)
                                  (interleaving nil)
                                  (check-model t)
                                  (inspector #'inspect)
                                  (step-function #'step-under-cl-step))
  "Run a failing case against the model one command at a time (5.9).

  (st:step-through tc:*last-failure*)                  ; the minimal case
  (st:step-through tc:*last-failure* :case :original)  ; the first failing

FAILURE is a `tc:failure`, a `tc:result` that has one, or a command
sequence.  The context is established as in a run.  Before each command
the stepper writes the step, its command form and the model state to
STREAM and stops; after the call it writes the result, the slots of the
model that changed and the verdict of the postcondition.  A parallel case
is stepped as one interleaving, run sequentially.

A stop signals `st:stepper-stop` and then, when INTERACTIVE is true,
enters the debugger; in an image whose debugger is disabled, as under
sbcl --non-interactive, it says so and behaves as with INTERACTIVE NIL.
The stepper is driven by these restarts, each of which is also a function
of the same name:

  st:next                execute this command, stop before the next
  st:run-to-failure      go on to the first step that fails
  st:step-into           execute this command under CL:STEP
  st:restart-from-start  set up again, replay to this step with the
                         current code; it picks up a recompiled fix
  st:skip                drop this command; warns about later steps that
                         no longer fit
  st:use-arguments       run this step with other arguments, a plist
  st:inspect-model       inspect the model state, then stop here again
  st:stop-stepping       leave the stepper

After a step that failed the stepper stops once more, with
`st:restart-from-start`, `st:inspect-model` and `st:stop-stepping`.  A
skipped step and supplied arguments are replayed by a restart from the
start, until another choice is made at that step.  Arguments supplied to
a step with callouts get the callouts of those arguments (D24).  With
INTERACTIVE NIL a stop that no handler answers goes on as with `st:next`,
so a handler can drive the stepper without a debugger.

A parallel case has no single order.  A failure whose threaded run the
model could not explain is stepped in the order that came closest: the
first of the rejected interleavings in its observation.  Any other
parallel case is stepped in the order in which it runs without
concurrency, the prefix and then the branch steps as they were generated.
INTERLEAVING chooses another order: a list of branch numbers, counted from
1, each of which takes the next step of that branch, for example
(1 2 2 1).  The stepper shows what the model says about that one order; it
starts no thread, so a race does not happen under it.

TRACE true runs the case without stopping and only writes what the stops
would show.  CHECK-MODEL NIL turns off the comparison of the symbolic with
the dynamic state, as for `st:run-commands`.  INSPECTOR is the function
`st:inspect-model` calls with the state, and STEP-FUNCTION the one
`st:step-into` calls with a thunk that executes the command.

Returns the `st:execution-trace` of the last execution, or NIL after
`st:stop-stepping`."
  (check-type case (member :minimal :original))
  (let* ((observation nil)
         (sequence (if (typep failure 'command-sequence)
                       (or (stepping-sequence failure nil) failure)
                       (multiple-value-bind (sequence found)
                           (failure-stepping-sequence failure case)
                         (setf observation found)
                         sequence)))
         (parallelp (typep sequence 'parallel-case))
         (rejection nil)
         (interleaving
           (cond (interleaving)
                 (parallelp
                  (multiple-value-bind (order found)
                      (closest-rejected-interleaving sequence observation)
                    (setf rejection found)
                    order))))
         (rejected-at (and rejection
                           (rejection-outcome rejection)
                           (+ (parallel-case-prefix-length sequence)
                              (length (rejection-order rejection))
                              1)))
         (sequence (cond ((and parallelp interleaving)
                          (interleaved-sequence sequence interleaving))
                         (interleaving
                          (error "~S is not a parallel case; it has no ~
interleaving to choose."
                                 sequence))
                         (t sequence)))
         (tag (list 'stepper))
         (stepper (make-stepper :stream stream
                                :interactive (and interactive (not trace))
                                :stop-at (if trace nil 0)
                                :stop-on-failure (not trace)
                                :inspector inspector
                                :step-function step-function
                                :tag tag))
         (hook (stepper-hook stepper))
         (*print-pretty* nil))
    (format stream "~&~:[Stepping through~;Tracing~] ~D command~:P of the ~
                    model ~S.~%"
            trace (sequence-length sequence) (sequence-model sequence))
    (when (and (stepper-interactive stepper)
               (test.check.impl:debugger-disabled-p))
      ;; Entering the debugger would end the image.
      (setf (stepper-interactive stepper) nil)
      (format stream "~&The debugger is disabled in this image, so the ~
                      stepper does not stop for input: every stop goes on ~
                      as with ST:NEXT unless a handler of ST:STEPPER-STOP ~
                      invokes a restart.~%"))
    (when parallelp
      (format stream "~&A parallel case, run sequentially as one ~
                      interleaving: ~:[the prefix, then the branch steps in ~
                      the order they were generated~;~:*the prefix, then ~
                      the branches in the order ~S~].~%"
              interleaving)
      (when rejection
        (format stream "~&This is the order that came closest to ~
                        explaining the failing run~@[; there the model ~
                        rejected step ~D~]~@[, which returned ~A~].  Run ~
                        without threads, the steps may return other ~
                        results.~%"
                rejected-at
                (and rejected-at
                     (one-line (outcome-result
                                (rejection-outcome rejection)))))))
    (loop
      (let* ((outcome (catch tag
                        (execute-sequence sequence :check-model check-model
                                                   :step-hook hook))))
        (case outcome
          (:restart
           (incf (stepper-restarts stepper))
           (format stream "~&~%Restarting from the start; replaying to ~
                           step ~D.~%"
                   (1+ (stepper-stop-at stepper))))
          (:quit
           (format stream "~&~%Stepping stopped.~%")
           (finish-output stream)
           (return nil))
          (t
           (let ((failed (execution-trace-failure outcome)))
             (if failed
                 (format stream "~&~%The case fails at step ~D: ~A.~%"
                         (1+ (position (trace-entry-step failed)
                                       (sequence-steps sequence)))
                         (failure-sentence failed))
                 (format stream "~&~%The case passes: ~D of ~D step~:P ~
                                 ran~[~:;~:*, ~D skipped~].~%"
                         (count :ok (execution-trace-entries outcome)
                                :key #'trace-entry-verdict)
                         (sequence-length sequence)
                         (count :skipped (execution-trace-entries outcome)
                                :key #'trace-entry-verdict))))
           (finish-output stream)
           (return outcome)))))))
