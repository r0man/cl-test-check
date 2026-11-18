;;;; linearize.lisp --- the two interleaving searches of parallel testing
;;;;
;;;; PLAN 5.7.  Both searches are pure: they call the model through the
;;;; protocol and touch neither threads nor the system under test.
;;;;
;;;;  1. CHECK-INTERLEAVINGS and REPAIR-INTERLEAVINGS work on the symbolic
;;;;     state when a parallel case is generated or validated.
;;;;  2. FIND-INTERLEAVING works on the dynamic state after the threads of
;;;;     a parallel run have finished, and gives the verdict.
;;;;
;;;; THE ASSERTION-SCOPE SEAM.  The verdict search evaluates preconditions,
;;;; postconditions and invariants speculatively: most of them are expected
;;;; to be false, and a false assertion there must fail nothing (D15).  It
;;;; does so through *SPECULATE-FUNCTION*, or the :SPECULATE argument of
;;;; FIND-INTERLEAVING: a function of a thunk that returns the verdict and
;;;; the assertion records.  The default, SPECULATE-IN-SCOPE, wraps the
;;;; thunk in TC:WITH-ASSERTION-SCOPE.

(in-package #:test.check.stateful)

(defun branch-vectors (branches)
  "BRANCHES, a sequence of sequences, as a simple vector of simple vectors."
  (map 'simple-vector (lambda (branch) (coerce branch 'simple-vector))
       branches))

(defun all-done-p (positions branches)
  (every (lambda (position branch) (= position (length branch)))
         positions branches))

(defun advance (positions index)
  "A fresh copy of the list POSITIONS with the INDEXth position advanced."
  (let ((copy (copy-list positions)))
    (incf (nth index copy))
    copy))

(defun seen-state-p (memo positions state)
  "True when STATE was reached at POSITIONS before; otherwise remember it.

MEMO maps a list of branch positions to the states seen there.  The lists
are searched with ST:STATE-EQUAL; the tail limits keep them short, so
states need no hash function."
  (cond ((member state (gethash positions memo) :test #'state-equal)
         t)
        (t
         (push state (gethash positions memo))
         nil)))

;;; ------------------------------------------------------------------
;;; The interleaving check (generation and validation, symbolic state)
;;; ------------------------------------------------------------------

(defstruct (interleaving-failure
            (:constructor make-interleaving-failure
                (kind step &key variable order state))
            (:copier nil))
  "Why a parallel case is not valid.

KIND is :FOREIGN-VARIABLE, when STEP uses the variable numbered VARIABLE,
which another branch binds; :UNBOUND-VARIABLE, when neither the prefix nor
an earlier step of STEP's own branch binds that variable; or :PRECONDITION,
when the precondition of STEP is false in STATE, the symbolic state reached
by running the steps in ORDER after the prefix."
  (kind nil :type (member :foreign-variable :unbound-variable :precondition)
        :read-only t)
  (step nil :read-only t)
  (variable nil :read-only t)
  (order '() :type list :read-only t)
  (state nil :read-only t))

(document-functions
  (interleaving-failure-p "True when OBJECT is a ST:INTERLEAVING-FAILURE.")
  (interleaving-failure-kind
   ":FOREIGN-VARIABLE, :UNBOUND-VARIABLE or :PRECONDITION: why the parallel
case is not valid.")
  (interleaving-failure-step "The step at which the check failed.")
  (interleaving-failure-variable
   "The number of the variable the step must not use, when the kind is
:FOREIGN-VARIABLE or :UNBOUND-VARIABLE; otherwise NIL.")
  (interleaving-failure-order
   "The steps of the branches that ran before the failing step, in the
order of the interleaving that failed.")
  (interleaving-failure-state
   "The symbolic state in which the step's precondition is false; for a
variable failure, the state after the prefix."))

(defun step-id (step)
  (var-id (step-var step)))

(defun variable-misuse (prefix branches)
  "The first step in BRANCHES that mentions a variable it cannot have: one
bound neither by PREFIX, a sequence of steps, nor by an earlier step of the
same branch.  Returns the step, the variable's number, and :FOREIGN-VARIABLE
when another branch binds it or :UNBOUND-VARIABLE otherwise; NIL when every
step is fine."
  (let ((owner (make-hash-table :test 'eql))
        (prefix-ids (make-hash-table :test 'eql)))
    (map nil (lambda (step) (setf (gethash (step-id step) prefix-ids) t))
         prefix)
    (loop for branch across branches
          for index from 0
          do (loop for step across branch
                   do (setf (gethash (step-id step) owner) index)))
    (loop for branch across branches
          for index from 0
          do (let ((own '()))
               (loop for step across branch
                     do (dolist (id (variables-of (step-command step)))
                          (unless (or (gethash id prefix-ids)
                                      (member id own))
                            (let ((other (gethash id owner)))
                              (return-from variable-misuse
                                (values step id
                                        (if (and other (/= other index))
                                            :foreign-variable
                                            :unbound-variable))))))
                        (push (step-id step) own))))
    nil))

(defun check-interleavings (state prefix branches)
  "Decide whether the branches of a parallel case may run concurrently.

STATE is the symbolic state after PREFIX, the sequence of steps that run
before the branches; BRANCHES is a sequence of branches, each a sequence of
steps.  The case is valid when

- every variable a branch step uses is bound by the prefix or by an earlier
  step of the same branch, so no branch uses a variable of another branch
  or one that nothing binds; and
- the precondition of every command holds in every interleaving of the
  branches.

The second check is exhaustive and runs on the symbolic state:
ST:NEXT-STATE receives each step's variable as result.  It is memoised on
the branch positions and the state.  Only the variable numbers of PREFIX
are used; its steps are not run.

Returns true for a valid case.  Otherwise returns NIL and, as second value,
a ST:INTERLEAVING-FAILURE that names the offending step.  An error of the
model is signalled as a ST:SPECIFICATION-ERROR."
  (let ((branches (branch-vectors branches))
        (memo (make-hash-table :test 'equal)))
    (multiple-value-bind (step id kind) (variable-misuse prefix branches)
      (when step
        (return-from check-interleavings
          (values nil (make-interleaving-failure kind step
                                                 :variable id
                                                 :state state)))))
    (labels ((explore (positions state order)
               (unless (seen-state-p memo positions state)
                 (loop for branch across branches
                       for position in positions
                       for index from 0
                       when (< position (length branch))
                         do (let* ((step (aref branch position))
                                   (command (step-command step)))
                              (unless (symbolic-precondition state command)
                                (return-from check-interleavings
                                  (values nil
                                          (make-interleaving-failure
                                           :precondition step
                                           :order (reverse order)
                                           :state state))))
                              (explore (advance positions index)
                                       (symbolic-next-state state step)
                                       (cons step order)))))))
      (explore (make-list (length branches) :initial-element 0) state '())
      (values t nil))))

(defun ensure-state (value command state)
  "VALUE, which ST:NEXT-STATE returned for COMMAND in STATE, if it is a
model state; otherwise signal a specification error."
  (unless (typep value 'model)
    (specification-error
     :invalid-state
     "ST:NEXT-STATE returned ~S, which is not a model state."
     (list value)
     :datum value :operation 'next-state :command command :state state
     :hint (format nil "A ST:NEXT-STATE method returns the new state, an ~
instance of the model class, usually (st:update state ...); when nothing ~
changes it returns the state it was given.")))
  value)

(defun symbolic-precondition (state command)
  (with-specification-errors (:phase :symbolic :operation 'precondition
                              :command command :state state)
    (precondition state command)))

(defun symbolic-next-state (state step)
  (let ((command (step-command step)))
    (with-specification-errors (:phase :symbolic :operation 'next-state
                                :command command :state state)
      (ensure-state (next-state state command (step-var step))
                    command state))))

(defun repair-interleavings (state prefix branches)
  "Make a parallel case valid by moving commands from its tail into its
prefix.

STATE is the symbolic state after PREFIX, a sequence of steps; BRANCHES is
a sequence of branches, each a sequence of steps in generation order, that
is with ascending variable numbers.  While ST:CHECK-INTERLEAVINGS rejects
the branches, the first step of the tail in generation order, the branch
head with the lowest variable number, moves to the end of the prefix and
the state advances over it.  The generation order stays a valid
interleaving throughout, so the move is sound, and it only ever makes the
branches shorter.  The repair ends at the latest with empty branches; the
caller decides what a case without a tail is worth.

A step that cannot join the prefix, because its precondition is false
there, is dropped instead.  So is every step that uses a variable which
neither the prefix nor an earlier step of its own branch binds, the
dependants of a dropped step among them; such a step is dropped where it
stands, and nothing moves on its account.  None of this happens to a
freshly generated case; it is the validation rule of 5.4 applied to a case
whose steps were deleted.

Returns five values: the new prefix and the new branches, as lists of steps
and of lists of steps; the symbolic state after the new prefix; the steps
that moved, in order; and the steps that were dropped.  The result always
passes ST:CHECK-INTERLEAVINGS."
  (let ((prefix (coerce prefix 'list))
        (branches (map 'list (lambda (branch) (coerce branch 'list))
                       branches))
        (bound (make-hash-table :test 'eql))
        (moved '())
        (dropped '()))
    (dolist (step prefix)
      (setf (gethash (step-id step) bound) t))
    (flet ((pop-first-of-tail ()
             (let ((best nil))
               (loop for tail on branches
                     for head = (first (car tail))
                     do (when (and head
                                   (or (null best)
                                       (< (step-id head)
                                          (step-id (first (car best))))))
                          (setf best tail)))
               (pop (car best)))))
      (loop
        (multiple-value-bind (validp failure)
            (check-interleavings state (append prefix (reverse moved))
                                 branches)
          (cond
            (validp (return))
            ((eq :unbound-variable (interleaving-failure-kind failure))
             ;; No move can bind the variable: drop the step where it is.
             (let ((step (interleaving-failure-step failure)))
               (setf branches (mapcar (lambda (branch) (remove step branch))
                                      branches))
               (push step dropped)))
            (t
             (let* ((step (pop-first-of-tail))
                    (command (step-command step)))
               (cond ((or (uses-unbound-variable-p command bound)
                          (not (symbolic-precondition state command)))
                      (push step dropped))
                     (t
                      (setf state (symbolic-next-state state step)
                            (gethash (step-id step) bound) t)
                      (push step moved)))))))))
    (values (append prefix (reverse moved))
            branches
            state
            (nreverse moved)
            (nreverse dropped))))

;;; ------------------------------------------------------------------
;;; The verdict search (after execution, dynamic state)
;;; ------------------------------------------------------------------

(defstruct (outcome (:constructor make-outcome (step command result))
                    (:copier nil))
  "What one command of a parallel branch did: the STEP it belongs to, the
COMMAND as it was executed, with its arguments resolved, and the RESULT the
system returned, a ST:SIGNALLED object when it signalled."
  (step nil :read-only t)
  (command nil :read-only t)
  (result nil :read-only t))

(defstruct (rejection (:constructor make-rejection
                          (reason order outcome state records))
                      (:copier nil))
  "One order of the branch commands that the model does not accept.

ORDER lists the outcomes the model accepted, in the order tried; OUTCOME is
the one it then rejected in STATE, the model state before it.  REASON is
:PRECONDITION, :POSTCONDITION or :UNEXPECTED-CONDITION, or :INVARIANT when
every outcome was accepted and the final state breaks the invariant;
OUTCOME is then NIL.  RECORDS holds the assertion records of the failed
check; they are kept here and nowhere else (D15)."
  (reason nil :type (member :precondition :postcondition
                            :unexpected-condition :invariant)
          :read-only t)
  (order '() :type list :read-only t)
  (outcome nil :read-only t)
  (state nil :read-only t)
  (records '() :read-only t))

(defstruct (linearization (:constructor make-linearization
                              (found-p order final-state rejections))
                          (:copier nil))
  "The verdict of ST:FIND-INTERLEAVING.

FOUND-P is true when the model accepts some interleaving; ORDER is then
that interleaving, a list of outcomes, and FINAL-STATE the model state
after it.  REJECTIONS lists the orders the search tried and the model
rejected, in the order tried, whether or not one was found in the end."
  (found-p nil :read-only t)
  (order '() :type list :read-only t)
  (final-state nil :read-only t)
  (rejections '() :type list :read-only t))

(document-functions
  (make-outcome "Return the outcome of STEP: COMMAND, with its arguments
resolved, returned RESULT.")
  (outcome-p "True when OBJECT is a ST:OUTCOME.")
  (outcome-step "The step OUTCOME belongs to.")
  (outcome-command "The command of OUTCOME as it was executed, with its
arguments resolved.")
  (outcome-result "What the system returned for OUTCOME; a ST:SIGNALLED
object when it signalled.")
  (rejection-p "True when OBJECT is a ST:REJECTION.")
  (rejection-reason ":PRECONDITION, :POSTCONDITION, :UNEXPECTED-CONDITION
or :INVARIANT: the check that rejected the order.")
  (rejection-order "The outcomes the model accepted before it rejected the
order, in the order tried.")
  (rejection-outcome "The outcome the model rejected, or NIL when the
invariant failed on the final state.")
  (rejection-state "The model state in which the check failed: the state
before the rejected outcome, or the final state for an invariant.")
  (rejection-records "The assertion records of the failed check, as the
speculation function returned them.")
  (linearization-p "True when OBJECT is a ST:LINEARIZATION.")
  (linearization-found-p "True when the model accepts some interleaving of
the branches.")
  (linearization-order "The accepted interleaving, a list of outcomes; NIL
when none was found.")
  (linearization-final-state "The model state after the accepted
interleaving; NIL when none was found.")
  (linearization-rejections "The orders the search tried and the model
rejected, a list of ST:REJECTION objects in the order tried."))

(defun speculate-plainly (thunk)
  "Call THUNK and return its value as a boolean, and no records: a
speculation function that knows no assertions."
  (values (and (funcall thunk) t) '()))

(defun speculate-in-scope (thunk)
  "Call THUNK in an assertion scope of its own (D15).  Return true when
it returned true and no assertion in it was false, and the records of the
false assertions.  The default of ST:*SPECULATE-FUNCTION*."
  (multiple-value-bind (value records)
      (tc:with-assertion-scope (funcall thunk))
    (values (and value (null records) t) records)))

(defvar *speculate-function* 'speculate-in-scope
  "How the verdict search evaluates a check that is allowed to be false.

A function of one argument, a thunk that calls ST:PRECONDITION,
ST:EXPECTED-CONDITION-P, ST:POSTCONDITION or ST:INVARIANT.  It returns two
values: true when the check holds, that is when the thunk returned true and
no assertion in it was false; and the assertion records, which the search
stores in the ST:REJECTION of a failed check.  The function must open an
assertion scope of its own around the thunk, so that a false assertion
fails nothing outside (D15).  The default does so with
TC:WITH-ASSERTION-SCOPE.")

(defun find-interleaving (state branches
                          &key environment
                               (speculate *speculate-function*))
  "Search for an interleaving of the commands of BRANCHES that the model
accepts: the verdict of a parallel run.

STATE is the dynamic state after the prefix.  BRANCHES is a sequence of
branches, each a sequence of ST:OUTCOME objects in the order their thread
ran them.  The search is depth-first and tries the branches in order.  At
each point it takes the next outcome of a branch and applies, in the
current state: ST:PRECONDITION; ST:EXPECTED-CONDITION-P, when the result is
a ST:SIGNALLED object; ST:POSTCONDITION with the recorded result; and
ST:NEXT-STATE, whose value is resolved against ENVIRONMENT when one is
given.  When every outcome is placed, ST:INVARIANT must hold in the final
state.  The search is memoised on the branch positions, the final ones
included, with the states seen there, compared with ST:STATE-EQUAL.

Every check that may be false is evaluated through SPECULATE, which
defaults to ST:*SPECULATE-FUNCTION*, so that a false assertion in a
rejected order fails nothing.

Returns a ST:LINEARIZATION.  The caller binds ST:*CONTEXT*.  An error of
the model, a function named in ST:CALL included, is signalled as a
ST:SPECIFICATION-ERROR, and so is a ST:NEXT-STATE that returns no state."
  (let ((branches (branch-vectors branches))
        (memo (make-hash-table :test 'equal))
        (rejections '()))
    (labels ((reject (reason order outcome state records)
               (push (make-rejection reason (reverse order) outcome state
                                     records)
                     rejections)
               nil)
             (finish (state order)
               (multiple-value-bind (holdsp records)
                   (funcall speculate
                            (lambda ()
                              (with-specification-errors
                                  (:phase :dynamic :operation 'invariant
                                   :state state)
                                (invariant state))))
                 (if holdsp
                     (make-linearization t (reverse order) state '())
                     (reject :invariant order nil state records))))
             (accept (state outcome order)
               ;; The next state, or NIL after recording why the model
               ;; rejects OUTCOME in STATE.
               (let ((command (outcome-command outcome))
                     (result (outcome-result outcome)))
                 (labels ((model (operation thunk)
                            (call-with-specification-errors
                             thunk :phase :dynamic :operation operation
                                   :command command :state state))
                          (check (reason operation thunk)
                            ;; True, or NIL after recording the rejection.
                            (multiple-value-bind (holdsp records)
                                (funcall speculate
                                         (lambda () (model operation thunk)))
                              (or holdsp
                                  (reject reason order outcome state
                                          records)))))
                   (and (check :precondition 'precondition
                               (lambda () (precondition state command)))
                        (or (not (%signalled-p result))
                            (check :unexpected-condition
                                   'expected-condition-p
                                   (lambda ()
                                     (expected-condition-p
                                      state command
                                      (%signalled-condition result)))))
                        (check :postcondition 'postcondition
                               (lambda ()
                                 (postcondition state command result)))
                        (model 'next-state
                               (lambda ()
                                 (let ((next (ensure-state
                                              (next-state state command
                                                          result)
                                              command state)))
                                   (if environment
                                       (resolve next environment)
                                       next))))))))
             (explore (positions state order)
               (cond ((seen-state-p memo positions state)
                      nil)
                     ((all-done-p positions branches)
                      (finish state order))
                     (t
                      (loop for branch across branches
                            for position in positions
                            for index from 0
                            when (< position (length branch))
                              do (let* ((outcome (aref branch position))
                                        (next (accept state outcome order))
                                        (found
                                          (and next
                                               (explore
                                                (advance positions index)
                                                next
                                                (cons outcome order)))))
                                   (when found
                                     (return found))))))))
      (let ((found (explore (make-list (length branches) :initial-element 0)
                            state '())))
        (if found
            (make-linearization t
                                (linearization-order found)
                                (linearization-final-state found)
                                (reverse rejections))
            (make-linearization nil '() nil (reverse rejections)))))))
