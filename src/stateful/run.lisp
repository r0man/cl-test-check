;;;; run.lisp --- sequential execution of a command sequence
;;;;
;;;; PLAN 5.5.  `execute-sequence` runs a case against the real system and
;;;; returns a trace; `st:run-commands` adds what a property needs: the
;;;; trace goes into the observation of the case (D13) and the verdict is
;;;; recorded as one assertion (D19).
;;;;
;;;; SEAMS.  The parallel layer runs its prefix and its sequential check
;;;; with `execute-sequence`, whose trace hands back the environment and
;;;; the dynamic state.  The stepper and tracing share `*step-hook*`, which
;;;; is called before and after every command and is NIL in normal runs
;;;; (5.9).  The mocking layer adds its failure kinds by returning one from
;;;; `step-failure-class`.

(in-package #:test.check.stateful)

;;; ------------------------------------------------------------------
;;; Catching what a command signals
;;; ------------------------------------------------------------------

(defun call-catching (function)
  "Call FUNCTION, of no arguments, as the runner calls a command: return
its value, or a `st:signalled` object when it signals a condition of the
type `tc:*signalled-condition-type*`.  A specification error passes
through."
  (block nil
    (handler-bind
        ((serious-condition
           (lambda (condition)
             (when (and (typep condition tc:*signalled-condition-type*)
                        (not (typep condition 'specification-error)))
               (return (make-signalled :condition condition))))))
      (funcall function))))

(defmacro catching (form)
  "Evaluate FORM, a call of a command, and return its value; if it
signals, return the `st:signalled` object the runner would make of the
condition, so that the forms after it still run.

A report prints a step whose result was an expected condition this way:
\(st:catching (put q 1))."
  `(call-catching (lambda () ,form)))

;;; ------------------------------------------------------------------
;;; Traces
;;; ------------------------------------------------------------------

(defun one-line (object &optional (limit 160))
  "OBJECT printed on one line, cut off after LIMIT characters."
  (let* ((*print-pretty* nil)
         (*print-readably* nil)
         (*print-length* 20)
         (*print-level* 6)
         (text (substitute #\Space #\Newline
                           (handler-case (prin1-to-string object)
                             (error () "#<unprintable>")))))
    (if (> (length text) limit)
        (concatenate 'string (subseq text 0 limit) "...")
        text)))

(defstruct (trace-entry (:constructor make-trace-entry (step command))
                        (:copier nil))
  "What one step of an execution did.

STEP is the step and COMMAND its command with the arguments resolved.
RESULT is what the system returned, a `st:signalled` object when it
signalled, and EXECUTED says whether the call was made at all.  SECONDS is
how long the call took.  VERDICT is :OK, or the kind of check that failed:
:POSTCONDITION, :INVARIANT, :UNEXPECTED-CONDITION, :TIMEOUT or
:SPECIFICATION-ERROR; :SKIPPED for a step the step hook skipped.  For a
failed step, RECORDS holds the assertion records of the check, MESSAGE says
what went wrong, CONDITION is the specification error if there was one,
and STATE-BEFORE is the model state before the step.

RESULT-TEXT and STATE-TEXT are the result and the state before a failed
step as they printed when the step ran.  A report shows these, because the
objects themselves may have been changed by later steps."
  (step nil :read-only t)
  (command nil)
  (result nil)
  (result-text nil)
  (state-text nil)
  (executed nil :type boolean)
  (seconds 0 :type real)
  (verdict :ok :type keyword)
  (records '() :type list)
  (message nil)
  (condition nil)
  (state-before nil))

(defstruct (execution-trace (:constructor make-execution-trace (sequence))
                            (:copier nil))
  "What one execution of a command sequence showed (D13).

SEQUENCE is the case and ENTRIES a list of `st:trace-entry` objects, one
for each step that was reached, in order.  FAILURE is the entry of the
step that failed, or NIL when every step passed.  ENVIRONMENT holds the
results, and STATE the dynamic model state after the last step that
passed."
  (sequence nil :read-only t)
  (entries '() :type list)
  (failure nil :type (or null trace-entry))
  (environment nil)
  (state nil))

(document-functions
  (trace-entry-p "True when OBJECT is a `st:trace-entry`.")
  (trace-entry-step "The step the trace entry belongs to.")
  (trace-entry-command "The command of the entry as it was executed, with
its arguments resolved; the symbolic command when they could not be.")
  (trace-entry-result "What the system returned for the step; a
`st:signalled` object when it signalled.")
  (trace-entry-executed "True when the command of the entry was called.")
  (trace-entry-seconds "How long the call of the entry took, in seconds.")
  (trace-entry-verdict ":OK, :SKIPPED, or the kind of check that failed at
the entry: :POSTCONDITION, :INVARIANT, :UNEXPECTED-CONDITION, :TIMEOUT or
:SPECIFICATION-ERROR.")
  (trace-entry-records "The assertion records of the failed check of the
entry, a list of `tc:assertion-record` objects.")
  (trace-entry-message "A string that says what went wrong at the entry,
or NIL.")
  (trace-entry-condition "The specification error that ended the entry, or
NIL.")
  (trace-entry-state-before "The dynamic model state before the entry's
step; recorded for a step that failed.")
  (execution-trace-p "True when OBJECT is an `st:execution-trace`.")
  (execution-trace-sequence "The command sequence that was executed.")
  (execution-trace-entries "The entries of the trace, a list in execution
order, one for each step that was reached.")
  (execution-trace-failure "The entry of the step that failed, or NIL when
every step passed.")
  (execution-trace-environment "The environment of the execution: the
results of its steps and the symbolic calls it made.")
  (execution-trace-state "The dynamic model state after the last step that
passed."))

(defun execution-trace-passed-p (trace)
  "True when no step of the execution TRACE failed."
  (null (execution-trace-failure trace)))

;;; ------------------------------------------------------------------
;;; Protocol additions
;;; ------------------------------------------------------------------

(defgeneric command-timeout (command)
  (:documentation
   "The timeout of COMMAND in seconds, or NIL for none.  Timeouts are
cooperative (D11): the call is measured, and a step that returns late
fails as a timeout.  `st:defcommand` defines a method for (:timeout
seconds).  The default is NIL.")
  (:method ((command command))
    nil))

(defgeneric step-failure-class (kind)
  (:documentation
   "The failure class, a keyword of the core, of a case whose first
failing check is of KIND (D18).  The mocking layer adds methods for its
kinds.")
  (:method ((kind (eql :postcondition))) :falsified)
  (:method ((kind (eql :invariant))) :falsified)
  (:method ((kind (eql :specification-error))) :falsified)
  (:method ((kind (eql :unexpected-condition))) :signalled)
  (:method ((kind (eql :timeout))) :timeout))

(defgeneric call-with-callouts (callouts command environment function)
  (:documentation
   "Call FUNCTION, of no arguments, which executes COMMAND, while the
external calls in CALLOUTS, the callouts of the command's step (5.8), are
mocked.  Return what FUNCTION returned and, as second value, NIL or the
mock failure of the step: a list (KIND MESSAGE) whose KIND
`step-failure-class` knows.  ENVIRONMENT resolves what CALLOUTS holds.

The calls are served and checked in the calling thread only, so the
workers of a parallel run call it too, each around its own command.  The
default, for a step without callouts, only calls FUNCTION; the mocking
layer defines the method for its representation of CALLOUTS.")
  (:method (callouts command environment function)
    (declare (ignore callouts command environment))
    (values (funcall function) nil)))

(defvar *step-hook* nil
  "A function that is called between the commands of an execution, or
NIL, as in normal runs.  The stepper and tracing share it (5.9).

It is called as (hook :before execution step command) before a command
runs, with the arguments already resolved, and as (hook :after execution
step command entry) after the step's checks, with its trace entry.
EXECUTION is the `st:execution` in progress.  A step that fails before
its command exists, because an argument cannot be resolved, gets the
:AFTER call alone, with the command as the case stores it.  What the
:BEFORE call
returns decides how the step goes on: NIL runs it; :SKIP drops it, and
its variable stays unbound; a command runs in its place, which is how a
stepper supplies other arguments, with the callouts computed again for
it; a function runs the step's own command by calling the thunk it is
given, which is how a stepper runs a command under CL:STEP.  After a skip
or another command the comparison of the symbolic with the dynamic state
is off for the rest of the execution.")

(defstruct (execution (:copier nil))
  "An execution in progress, as the step hook sees it.

SEQUENCE is the case, TRACE the trace so far, ENVIRONMENT the results so
far, STATE the dynamic and SYMBOLIC-STATE the symbolic model state before
the step at hand, and CONTEXT the value of `st:*context*`."
  (sequence nil :read-only t)
  (trace nil :read-only t)
  (environment nil :read-only t)
  (state nil)
  (symbolic-state nil)
  (context nil :read-only t)
  (check-model t)
  (hook nil :read-only t)
  (last-entry nil))

(document-functions
  (execution-p "True when OBJECT is an `st:execution`.")
  (execution-sequence "The command sequence that is being executed.")
  (execution-trace "The trace of the execution so far.")
  (execution-environment "The environment of the execution: the results
so far.")
  (execution-state "The dynamic model state before the step at hand.")
  (execution-symbolic-state "The symbolic model state before the step at
hand.")
  (execution-context "The context of the execution, the value of
`st:*context*`."))

;;; ------------------------------------------------------------------
;;; Executing one step
;;; ------------------------------------------------------------------

(defun differing-slots (a b)
  "The names of the slots in which the model states A and B differ, or
:CLASS when they are of different classes."
  (if (eq (class-of a) (class-of b))
      (loop for name in (instance-slot-names (class-of a))
            unless (let ((bound-a (slot-boundp a name))
                         (bound-b (slot-boundp b name)))
                     (if (and bound-a bound-b)
                         (state-equal (slot-value a name) (slot-value b name))
                         (eq bound-a bound-b)))
              collect name)
      :class))

(defun check-model-agreement (symbolic dynamic environment command)
  "Signal a specification error unless the symbolic state SYMBOLIC,
resolved against ENVIRONMENT, is `st:state-equal` to the state DYNAMIC
\(5.5 step 7, D16)."
  (let ((resolved (call-with-specification-errors
                   (lambda () (resolve symbolic environment))
                   :phase :dynamic :operation 'next-state
                   :command command :state dynamic)))
    (unless (state-equal resolved dynamic)
      (let ((slots (differing-slots resolved dynamic)))
        (specification-error
         :state-mismatch
         "after ~S the state predicted during generation differs from the ~
state computed from the real result~A.~%  predicted: ~S~%  computed:  ~S"
         (list (command-name command)
               (if (listp slots)
                   (format nil " in the slot~P ~{~S~^, ~}"
                           (length slots) slots)
                   "")
               resolved dynamic)
         :phase :dynamic :operation 'next-state :command command
         :state dynamic
         :hint (format nil "ST:NEXT-STATE must not depend on the result: ~
it gets a variable during generation and the real value at execution, and ~
both must lead to the same state (D16).  Predict the outcome from the ~
state and the arguments; store the result, or wrap it in ST:CALL.  ~
:CHECK-MODEL NIL turns this comparison off."))))))

(defun fresh-data (value environment)
  "A copy of VALUE for the system under test: every cons, string, vector,
array and hash table in it is new, every variable is replaced by its result
in ENVIRONMENT and every symbolic call is made.

Only what the case itself holds is copied.  A result that a variable or a
symbolic call stands for is passed on as the object it is, lists included,
because the system may know its own objects by identity; so is any other
object, which goes through `st:resolve`.  The keys of a hash table are
resolved and not copied.  Circular structure is not supported, as in
`st:resolve`."
  (typecase value
    ((or number character symbol) value)
    (cons
     ;; Along the spine, so that a long list needs no deep stack.
     (let* ((head (list (fresh-data (car value) environment)))
            (last head))
       (loop for tail = (cdr value) then (cdr tail)
             while (consp tail)
             do (setf last (setf (cdr last)
                                 (list (fresh-data (car tail) environment))))
             finally (when tail
                       (setf (cdr last) (fresh-data tail environment))))
       head))
    (simple-string (copy-seq value))
    (simple-vector
     (let ((copy (make-array (length value))))
       (dotimes (index (length value) copy)
         (setf (svref copy index)
               (fresh-data (svref value index) environment)))))
    (array
     (let ((copy (alexandria:copy-array value)))
       (when (eq t (array-element-type copy))
         (dotimes (index (array-total-size copy))
           (setf (row-major-aref copy index)
                 (fresh-data (row-major-aref copy index) environment))))
       copy))
    (hash-table
     (let ((copy (make-hash-table :test (hash-table-test value)
                                  :size (max 1 (hash-table-count value)))))
       (maphash (lambda (key item)
                  (setf (gethash (resolve key environment) copy)
                        (fresh-data item environment)))
                value)
       copy))
    (t (resolve value environment))))

(defun command-for-execution (symbolic resolved environment
                              &optional (command resolved))
  "The command that `st:execute` receives for a step: a copy of COMMAND
whose arguments are fresh copies, see `fresh-data`, so that code under
test that modifies an argument, by sorting a list in place for instance,
changes neither the stored case nor what the model and the report see.

SYMBOLIC is the command of the step as the case stores it and RESOLVED the
same command resolved against ENVIRONMENT, which is what the model
functions get.  COMMAND is RESOLVED, or the command a step hook put in its
place: an argument it took over from RESOLVED is copied from SYMBOLIC, so
that results stay the objects they are, and an argument of its own is
copied as it is."
  (let* ((class (class-of command))
         (copy (allocate-instance class))
         (same-class (and (eq class (class-of symbolic))
                          (eq class (class-of resolved)))))
    (dolist (name (instance-slot-names class) copy)
      (when (slot-boundp command name)
        (let ((value (slot-value command name)))
          (setf (slot-value copy name)
                (if (and same-class
                         (slot-boundp resolved name)
                         (slot-boundp symbolic name)
                         (eq value (slot-value resolved name)))
                    (fresh-data (slot-value symbolic name) environment)
                    (fresh-data value environment))))))))

(defun model-package (sequence)
  "The home package of the name of SEQUENCE's model.  What an execution
prints for a later report it prints relative to this package, which is
where the model and, as a rule, the property are written."
  (or (symbol-package (sequence-model sequence)) *package*))

(defun fail-entry (execution entry verdict &key records message condition)
  "Mark ENTRY as the failing step of EXECUTION and return NIL."
  (setf (trace-entry-verdict entry) verdict
        (trace-entry-records entry) records
        (trace-entry-message entry) message
        (trace-entry-condition entry) condition
        (trace-entry-state-before entry) (execution-state execution)
        (trace-entry-state-text entry)
        (let ((*package* (model-package (execution-sequence execution))))
          (one-line (execution-state execution) 400))
        (execution-trace-failure (execution-trace execution)) entry)
  nil)

(defun execute-step (execution step)
  "Run STEP in EXECUTION and record it in the trace.  Return true when
the execution may go on with the next step."
  (let* ((trace (execution-trace execution))
         (hook (execution-hook execution))
         (entry (make-trace-entry step (step-command step))))
    ;; The entries stay a list in execution order that a hook may read at
    ;; any time; the execution remembers its last cons.
    (let ((cell (list entry)))
      (if (execution-last-entry execution)
          (setf (cdr (execution-last-entry execution)) cell)
          (setf (execution-trace-entries trace)
                (append (execution-trace-entries trace) cell)))
      (setf (execution-last-entry execution) cell))
    (let ((continuep
            (handler-case (perform-step execution step entry)
              (specification-error (condition)
                (fail-entry execution entry :specification-error
                            :condition condition
                            :message (princ-to-string condition))))))
      (when (and hook (not (eq :skipped (trace-entry-verdict entry))))
        (funcall hook :after execution step (trace-entry-command entry)
                 entry))
      continuep)))

(defun perform-step (execution step entry)
  "The eight steps of 5.5 for STEP, whose trace entry is ENTRY.  Return
true when the step passed.  A fault of the model is signalled as a
specification error."
  (let* ((trace (execution-trace execution))
         (environment (execution-environment execution))
         (state (execution-state execution))
         (hook (execution-hook execution))
         (callouts (step-callouts step))
         (wrapper nil))
        (flet ((model (operation command thunk)
                 (call-with-specification-errors
                  thunk :phase :dynamic :operation operation
                        :command command :state state)))
          ;; 1. Resolve the arguments.
          ;; A function named in ST:CALL belongs to the model: when it
          ;; signals, the step fails as a specification error.  The trace
          ;; gets a command of its own even when nothing was symbolic.
          (let* ((resolved
                   (let ((resolved (call-with-specification-errors
                                    (lambda ()
                                      (resolve (step-command step)
                                               environment))
                                    :phase :dynamic :operation 'resolve
                                    :command (step-command step)
                                    :state state)))
                     (if (eq resolved (step-command step))
                         (copy-command resolved)
                         resolved)))
                 (command resolved))
            (setf (trace-entry-command entry) command)
            (let ((decision (and hook
                                 (funcall hook :before execution step
                                          command))))
              (cond ((eq decision :skip)
                     (setf (trace-entry-verdict entry) :skipped
                           (execution-check-model execution) nil)
                     (return-from perform-step t))
                    ((functionp decision)
                     (setf wrapper decision))
                    ((typep decision 'command)
                     ;; Other arguments call for other callouts (D24).
                     (setf callouts (model 'callouts decision
                                           (lambda ()
                                             (validated-callouts
                                              state decision callouts)))
                           command (command-with-answers
                                    decision (callout-answers callouts))
                           (trace-entry-command entry) command
                           (execution-check-model execution) nil))))
            ;; 2. The precondition, on the dynamic state.
            (unless (model 'precondition command
                           (lambda () (precondition state command)))
              (specification-error
               :precondition
               "the precondition of ~S held during generation and is false ~
at execution."
               (list (command-name command))
               :phase :dynamic :operation 'precondition
               :command command :state state
               :hint (format nil "ST:PRECONDITION must give the same ~
answer on the symbolic and on the dynamic state; it cannot depend on a ~
result or on the real system.")))
            ;; 3. Execute, and measure.  The system gets copies of the
            ;; arguments: what it does to them must not reach the case,
            ;; which is replayed and reported, nor the model.
            (let* ((context (execution-context execution))
                   (executed (command-for-execution
                              (step-command step) resolved environment
                              command))
                   (start (get-internal-real-time))
                   (mock-failure nil)
                   (result (multiple-value-bind (result failure)
                               (call-with-callouts
                                callouts command environment
                                (lambda ()
                                  (call-catching
                                   (if wrapper
                                       (lambda ()
                                         (funcall
                                          wrapper
                                          (lambda ()
                                            (execute executed context))))
                                       (lambda ()
                                         (execute executed context))))))
                             (setf mock-failure failure)
                             result))
                   (seconds (/ (- (get-internal-real-time) start)
                               internal-time-units-per-second))
                   (timeout (command-timeout command)))
              ;; 4. Record the result.
              (setf (trace-entry-result entry) result
                    (trace-entry-executed entry) t
                    (trace-entry-seconds entry) seconds)
              ;; A mutable result is printed now, before later steps
              ;; change it.
              (unless (typep result '(or number character symbol string))
                (setf (trace-entry-result-text entry)
                      (let ((*package* (model-package
                                        (execution-sequence execution))))
                        (one-line result))))
              (environment-bind environment (step-var step) result)
              ;; A call the mock refused comes first: what the command
              ;; signalled after it is the mock's own error.
              (when (and mock-failure
                         (not (eq :missing-call (first mock-failure))))
                (return-from perform-step
                  (fail-entry execution entry (first mock-failure)
                              :message (second mock-failure))))
              (when (and (%signalled-p result)
                         (not (model 'expected-condition-p command
                                     (lambda ()
                                       (expected-condition-p
                                        state command
                                        (%signalled-condition result))))))
                (return-from perform-step
                  (fail-entry execution entry :unexpected-condition
                              :message
                              (format nil "~S signalled ~S: ~A"
                                      (command-name command)
                                      (%signalled-type result)
                                      (%signalled-condition result)))))
              (when mock-failure
                (return-from perform-step
                  (fail-entry execution entry (first mock-failure)
                              :message (second mock-failure))))
              (when (and timeout (> seconds timeout))
                (return-from perform-step
                  (fail-entry execution entry :timeout
                              :message
                              (format nil "~S took ~,3F s; its timeout is ~
                                           ~A s."
                                      (command-name command) seconds
                                      timeout))))
              ;; 5. The postcondition, against the state before the call.
              (multiple-value-bind (holdsp records)
                  (speculate-in-scope
                   (lambda ()
                     (model 'postcondition command
                            (lambda ()
                              (postcondition state command result)))))
                (unless holdsp
                  (return-from perform-step
                    (fail-entry execution entry :postcondition
                                :records records))))
              ;; 6. Advance the dynamic state.
              (let ((next (model 'next-state command
                                 (lambda ()
                                   (resolve
                                    (ensure-state
                                     (next-state state command result)
                                     command state)
                                    environment)))))
                ;; 7. Advance the symbolic state and compare (D16).
                (when (execution-check-model execution)
                  (let ((symbolic (symbolic-next-state
                                   (execution-symbolic-state execution)
                                   step)))
                    (check-model-agreement symbolic next environment command)
                    (setf (execution-symbolic-state execution) symbolic)))
                ;; 8. The invariant, on the new state.
                (multiple-value-bind (holdsp records)
                    (speculate-in-scope
                     (lambda ()
                       (call-with-specification-errors
                        (lambda () (invariant next))
                        :phase :dynamic :operation 'invariant
                        :command command :state next)))
                  (unless holdsp
                    (return-from perform-step
                      (fail-entry execution entry :invariant
                                  :records records))))
                (setf (execution-state execution) next
                      (execution-trace-state trace) next)))
            t))))

;;; ------------------------------------------------------------------
;;; Executing a sequence
;;; ------------------------------------------------------------------

(defun execute-sequence (sequence &key (check-model t)
                                       (step-hook *step-hook*))
  "Execute the command sequence SEQUENCE against the real system and
return its `st:execution-trace`.

The execution runs inside `st:call-with-context`, which receives the
initial state of the case (D23), with `st:*context*` bound.  For each step
it resolves the arguments, checks the precondition on the dynamic state,
calls `st:execute` and measures it, records the result, checks the
postcondition against the state before the call, advances the dynamic
state, compares it with the symbolic state resolved against the results
\(D16; CHECK-MODEL NIL turns that off), and checks the invariant.  It stops
at the first step that fails.

Nothing is recorded in the running case; `st:run-commands` does that.
STEP-HOOK is called around every command; see `st:*step-hook*`."
  (check-type sequence command-sequence)
  (when (sequence-fault sequence)
    ;; The model signalled while the case was generated: there is nothing
    ;; to run, and the fault is the verdict.
    (return-from execute-sequence (fault-trace sequence)))
  (let* ((spec (sequence-spec sequence))
         (initial (sequence-initial-state sequence))
         (trace (make-execution-trace sequence)))
    (setf (execution-trace-state trace) initial
          (execution-trace-environment trace) (make-environment))
    (call-with-context
     (commands-spec-prototype spec) initial
     (lambda (context)
       (let ((*context* context)
             (execution (make-execution
                         :sequence sequence :trace trace
                         :environment (execution-trace-environment trace)
                         :state initial :symbolic-state initial
                         :context context :check-model check-model
                         :hook step-hook)))
         (loop for step across (sequence-steps sequence)
               while (execute-step execution step)))))
    trace))

(defgeneric stepping-sequence (value observation)
  (:documentation
   "The command sequence that `st:step-through` walks for VALUE, a pinned
value of a test case, or NIL when VALUE is not a case of this layer (5.9).
OBSERVATION is the observation of the failing attempt, or NIL.  A command
sequence is walked as it is; the parallel layer returns one interleaving of
its case, to be run sequentially.")
  (:method (value observation)
    (declare (ignore value observation))
    nil)
  (:method ((value command-sequence) observation)
    (declare (ignore observation))
    value))

(defun fault-trace (sequence)
  "The trace of SEQUENCE, a case that ends in a fault of the model (see
`st:sequence-fault`): no step was run, and the failing entry is that of
the step, or of the command, at which the model signalled."
  (let* ((fault (sequence-fault sequence))
         (steps (sequence-steps sequence))
         (step (or (sequence-fault-step sequence)
                   ;; The fault arose before a step was made: stand in for
                   ;; the step that was being generated.
                   (make-step
                    (make-var (1+ (reduce #'max steps
                                          :key (lambda (step)
                                                 (var-id (step-var step)))
                                          :initial-value 0)))
                    (or (specification-error-command fault)
                        (make-instance 'command)))))
         (entry (make-trace-entry step (step-command step)))
         (trace (make-execution-trace sequence))
         (state (specification-error-state fault)))
    (setf (trace-entry-verdict entry) :specification-error
          (trace-entry-condition entry) fault
          (trace-entry-message entry) (princ-to-string fault)
          (trace-entry-state-before entry) state
          (trace-entry-state-text entry)
          (let ((*package* (model-package sequence)))
            (one-line state 400))
          (execution-trace-entries trace) (list entry)
          (execution-trace-failure trace) entry
          (execution-trace-state trace) (sequence-initial-state sequence)
          (execution-trace-environment trace) (make-environment))
    trace))

(defun failure-sentence (entry)
  "One sentence that says which check failed at ENTRY."
  (let ((name (command-name (trace-entry-command entry)))
        (*print-pretty* nil))
    (case (trace-entry-verdict entry)
      (:postcondition
       (format nil "the postcondition of ~S does not hold" name))
      (:invariant
       (format nil "the invariant does not hold after ~S" name))
      (:unexpected-condition
       (format nil "~S signalled ~S" name
               (%signalled-type (trace-entry-result entry))))
      (:timeout
       (format nil "~S returned after its timeout" name))
      (:specification-error
       (format nil "the model is inconsistent at ~S" name))
      (t (format nil "~(~A~) at ~S" (trace-entry-verdict entry) name)))))

(defun failure-detail (entry)
  "The signature detail of a sequential failure at ENTRY (D18): the kind
of check that failed and the name of the step's command; for an
unexpected condition also its class."
  (let ((name (command-name (trace-entry-command entry))))
    (if (eq :unexpected-condition (trace-entry-verdict entry))
        (list :unexpected-condition name
              (%signalled-type (trace-entry-result entry)))
        (list (trace-entry-verdict entry) name))))

(defun run-commands (sequence &key (check-model t))
  "Run the command sequence SEQUENCE, a value of `st:commands`, against
the real system and judge it with the model.  Return true when every step
passed, and the `st:execution-trace` as second value.

  (tc:defproperty queue-sequential ((cmds (st:commands 'queue)))
    (st:run-commands cmds))

The verdict is recorded as one assertion in the enclosing assertion scope,
so forms after it in a property body cannot hide a failure, and the trace
is stored in the observation of the case, from which the report is
rendered.  A failing run fails the case with a signature that names the
kind of check and the command: a false postcondition or invariant, an
unexpected condition, a timeout, or a specification error, which is a
fault of the model, not of the system.

CHECK-MODEL NIL turns off the comparison of the symbolic with the dynamic
state after every step."
  (let* ((trace (execute-sequence sequence :check-model check-model))
         (failure (execution-trace-failure trace)))
    (tc:observe sequence trace)
    (values
     (if failure
         (tc:record-assertion
          nil
          :form (list 'run-commands (sequence-model sequence))
          :operator 'run-commands
          :message (let ((*package* (model-package sequence)))
                     (failure-sentence failure))
          :detail (failure-detail failure)
          :failure-class (step-failure-class (trace-entry-verdict failure)))
         (tc:record-assertion t))
     trace)))

(tc:define-assertion-operator run-commands)
(tc:define-assertion-operator run-parallel-commands)
