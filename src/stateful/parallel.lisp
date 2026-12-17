;;;; parallel.lisp --- parallel cases: generation, execution, shrinking, report
;;;;
;;;; PLAN 5.7 and the parallel part of 5.10.  A parallel case is a
;;;; sequential prefix followed by two or three branches that run in
;;;; threads.  `st:parallel-commands` generates and pins one;
;;;; `st:run-parallel-commands` runs it: once sequentially (D17), then
;;;; several times with threads, and asks the model whether some order of
;;;; the branch commands explains what the threads saw.
;;;;
;;;; A `parallel-case` is a `command-sequence` whose steps are the prefix
;;;; followed by the branch steps by variable number, which is the order
;;;; the steps were generated in and a valid interleaving.  Everything that
;;;; works on a command sequence therefore works on a parallel case as its
;;;; sequential run: `execute-sequence`, the shrink passes of shrink.lisp,
;;;; `write-sequence-form`, the stepper.
;;;;
;;;; No function of the model protocol runs in a worker thread (D9): a
;;;; worker resolves arguments, calls `st:execute` and records results.
;;;; Resolving does call what the arguments name: the functions of the
;;;; symbolic calls in them (`st:call`) and the model's own methods on
;;;; `st:resolve`.  A branch command may use results of its own branch, so
;;;; this cannot be done ahead in the property's thread.  Assertion scopes,
;;;; the observation and the run data belong to the property's thread, and
;;;; only that thread touches them.

(in-package #:test.check.stateful)

;;; ------------------------------------------------------------------
;;; Parallel cases
;;; ------------------------------------------------------------------

(defun tail-limit (branches)
  "The largest number of steps the BRANCHES branches of a case hold
together: 8 for two branches and 6 for three, which keeps the interleaving
check to at most 90 interleavings."
  (ecase branches
    (2 8)
    (3 6)))

(defstruct (parallel-context (:include draw-context)
                             (:constructor make-parallel-context
                                 (spec size branches))
                             (:copier nil))
  "The context of one pin of `st:parallel-commands`: the spec and size of
the draw, and the number of branches."
  (branches 2 :type (integer 2 3) :read-only t))

(defclass parallel-case (command-sequence)
  ((prefix-length :initarg :prefix-length :initform 0
                  :reader parallel-case-prefix-length
                  :documentation "The number of steps in the prefix.")
   (branches :initarg :branches :initform '()
             :reader parallel-case-branches
             :documentation "The branches, a list of simple vectors of
steps."))
  (:documentation
   "A parallel test case: a sequential prefix, then two or three branches
that run in threads.  This is the value `st:parallel-commands` generates
and pins, and what `st:run-parallel-commands` runs.

It is also a `st:command-sequence`: its `st:sequence-steps` are the prefix
followed by the branch steps by variable number, the order in which the
case runs without concurrency."))

(document-functions
  (parallel-case-branches "The branches of the parallel case: a list of
simple vectors of `st:step` objects, each in the order its thread runs
them."))

(defun parallel-case-prefix (case)
  "The prefix of the parallel case CASE: a simple vector of the steps that
run before the branches."
  (subseq (sequence-steps case) 0 (parallel-case-prefix-length case)))

(defun tail-steps (branches)
  "The steps of BRANCHES as one fresh list, by variable number."
  (sort (loop for branch in branches
              nconc (copy-list (coerce branch 'list)))
        #'< :key #'step-id))

(defun make-parallel-case (spec size prefix branches
                           &key stuck validated fault fault-step)
  "A parallel case for SPEC with the steps PREFIX and the branches
BRANCHES, sequences of steps."
  (let ((prefix (coerce prefix 'simple-vector))
        (branches (map 'list (lambda (branch) (coerce branch 'simple-vector))
                       branches)))
    (make-instance 'parallel-case
                   :spec spec :size size
                   :steps (concatenate 'simple-vector
                                       prefix (tail-steps branches))
                   :initial-state (commands-spec-initial-state spec)
                   :stuck stuck
                   :validated (and validated spec)
                   :fault fault :fault-step fault-step
                   :prefix-length (length prefix)
                   :branches branches)))

(defun tail-count (case)
  "The number of steps in the branches of CASE."
  (- (sequence-length case) (parallel-case-prefix-length case)))

(defun branch-shape (case)
  "The variable numbers of the steps of each branch of CASE."
  (mapcar (lambda (branch) (map 'list #'step-id branch))
          (parallel-case-branches case)))

(defmethod print-object ((case parallel-case) stream)
  (if *print-readably*
      (call-next-method)
      (print-unreadable-object (case stream :type t)
        (format stream "~S, ~D step~:P in the prefix, branches of ~{~D~^, ~}"
                (sequence-model case)
                (parallel-case-prefix-length case)
                (mapcar #'length (parallel-case-branches case))))))

;;; ------------------------------------------------------------------
;;; Statistics of a run
;;; ------------------------------------------------------------------

(defstruct (parallel-statistics (:copier nil))
  "What the parallel cases generated in one run add up to."
  (cases 0 :type (integer 0))
  (discarded 0 :type (integer 0))
  (repaired 0 :type (integer 0))
  ;; Cases in which two branches or more have commands: those that test
  ;; concurrency.
  (concurrent 0 :type (integer 0))
  ;; Threaded runs with two branches or more, and those of them in which
  ;; no two branches were running at the same time.
  (runs 0 :type (integer 0))
  (disjoint 0 :type (integer 0))
  ;; Runs that were made again for that reason.
  (retried 0 :type (integer 0)))

(defun parallel-run-statistics ()
  "The parallel statistics of the running `tc:check`; a throwaway object
outside a run."
  (or (tc:run-datum 'parallel-statistics)
      (setf (tc:run-datum 'parallel-statistics) (make-parallel-statistics))
      (make-parallel-statistics)))

(defun note-parallel-case (discardedp repairedp &optional concurrentp)
  "Count one generated parallel case in the statistics of the running
`tc:check`."
  (let ((statistics (parallel-run-statistics)))
    (incf (parallel-statistics-cases statistics))
    (when discardedp
      (incf (parallel-statistics-discarded statistics)))
    (when repairedp
      (incf (parallel-statistics-repaired statistics)))
    (when concurrentp
      (incf (parallel-statistics-concurrent statistics)))))

(defun concurrent-ratio (result)
  "The share of the parallel cases generated in the run that gave RESULT
in which two branches or more have commands, the cases that test
concurrency: a real from 0 to 1, or NIL when the run generated none.  A
sequence of fewer than two commands cannot make such a case, and neither
can commands of which each needs the result of the one before."
  (let ((statistics (tc:result-datum result 'parallel-statistics)))
    (when (and statistics (plusp (parallel-statistics-cases statistics)))
      (/ (parallel-statistics-concurrent statistics)
         (parallel-statistics-cases statistics)))))

(defun discard-ratio (result)
  "The share of the parallel cases generated in the run that gave RESULT
which were discarded, because repairing their branches left no command to
run in parallel: a real from 0 to 1, or NIL when the run generated none."
  (let ((statistics (tc:result-datum result 'parallel-statistics)))
    (when (and statistics (plusp (parallel-statistics-cases statistics)))
      (/ (parallel-statistics-discarded statistics)
         (parallel-statistics-cases statistics)))))

;;; ------------------------------------------------------------------
;;; Generation
;;; ------------------------------------------------------------------

(defun deal-tail (tail branch-count source)
  "Deal the steps of TAIL to BRANCH-COUNT branches with choices from
SOURCE, keeping their order.  A step that uses results of exactly one
branch goes to that branch, since it could run nowhere else.  Otherwise
the choice is free, except that the last steps go to the branches that
are still empty, so that every branch has work whenever the tail is long
enough.  Return the branches as a list of lists."
  (let ((branches (make-array branch-count :initial-element '()))
        (owner (make-hash-table :test 'eql))
        (remaining (length tail)))
    (dolist (step tail)
      (let* ((owners (remove-duplicates
                      (loop for id in (variables-of step)
                            for index = (gethash id owner)
                            when index collect index)))
             (empty (loop for index below branch-count
                          when (null (aref branches index))
                            collect index))
             (index (cond ((= 1 (length owners))
                           (first owners))
                          ((and empty (<= remaining (length empty)))
                           (nth (tc:draw-choice source (1- (length empty)))
                                empty))
                          (t
                           (tc:draw-choice source (1- branch-count))))))
        (decf remaining)
        (push step (aref branches index))
        (setf (gethash (step-id step) owner) index)))
    (map 'list #'reverse branches)))

(defun generate-parallel-case (spec branch-count source size)
  "Generate a parallel case for SPEC with choices from SOURCE at SIZE
\(5.7): one sequential sequence, cut into a prefix and a tail whose steps
are dealt to BRANCH-COUNT branches, and repaired until every interleaving
is valid.  The case is rejected only when the repair leaves no tail.

When the model signals a specification error, during generation or in the
interleaving check, the case keeps all its steps in the prefix and carries
the error as its `st:sequence-fault`; the sequential run that comes first
then reports it."
  (let ((sequence (generate-sequence spec source size :keep-faults t)))
    (flet ((faulty (fault fault-step)
             (note-parallel-case nil nil)
             (note-generated-sequence sequence)
             (make-parallel-case spec size (sequence-steps sequence)
                                 (make-list branch-count)
                                 :stuck (sequence-stuck-p sequence)
                                 :validated t
                                 :fault fault :fault-step fault-step)))
      (if (sequence-fault sequence)
          (faulty (sequence-fault sequence) (sequence-fault-step sequence))
          (handler-case (split-into-branches spec sequence branch-count
                                             source size)
            (specification-error (condition)
              (faulty condition nil)))))))

(defun split-into-branches (spec sequence branch-count source size)
  "Cut SEQUENCE, which is valid, into a prefix and branches.

The tail is dealt and repaired.  When that leaves fewer than two branches
with work although two steps or more remain in the tail, because the
steps depend on each other or the repair emptied a branch, the first step
of the tail joins the prefix, which the order of generation always allows,
and the rest is dealt again."
  (let* ((steps (coerce (sequence-steps sequence) 'list))
         (count (length steps))
         (limit (min count (tail-limit branch-count)))
         (least (min limit 2))
         ;; From two steps, where there are two, to the limit; choice 0 is
         ;; the longest tail.
         (tail-length (if (zerop limit)
                          0
                          (- limit (tc:draw-choice source (- limit least)))))
         (prefix (subseq steps 0 (- count tail-length)))
         (tail (nthcdr (- count tail-length) steps))
         (tailp (and tail t))
         (repairedp nil))
    (loop
      (multiple-value-bind (new-prefix branches state moved)
          (repair-interleavings (state-before sequence (length prefix))
                                prefix
                                (deal-tail tail branch-count source))
        (declare (ignore state))
        (when moved
          (setf repairedp t))
        (let ((active (count-if-not #'null branches))
              (left (tail-steps branches)))
          (when (or (>= active 2) (< (length left) 2))
            (let ((discardedp (and tailp (zerop active))))
              (note-parallel-case discardedp repairedp (>= active 2))
              (when discardedp
                (tc:reject))
              (note-generated-sequence sequence)
              (return
                (make-parallel-case spec size new-prefix branches
                                    :stuck (sequence-stuck-p sequence)
                                    :validated t))))
          ;; The tail gets shorter each time round, so this ends.
          (if moved
              (setf prefix new-prefix
                    tail left)
              (setf prefix (append new-prefix (list (first left)))
                    tail (rest left))))))))

(defun parallel-commands (model &rest options
                          &key (branches 2)
                               initial-state only except weights max-attempts)
  "A generator of parallel cases for the model class named MODEL.

  (tc:defproperty queue-parallel ((cmds (st:parallel-commands 'queue)))
    (st:run-parallel-commands cmds))

A case is a sequential prefix followed by BRANCHES branches, 2 by default
or 3, that `st:run-parallel-commands` runs in threads.  It is generated as
one command sequence, exactly as `st:commands` does and with the same
options INITIAL-STATE, ONLY, EXCEPT, WEIGHTS and MAX-ATTEMPTS.  Further
choices cut that sequence into the prefix and a tail of at most 8 commands
for two branches and 6 for three, and deal the tail's commands to the
branches, keeping their order.

A case is valid when no branch uses a result of another branch and the
precondition of every command holds in every interleaving of the branches.
When a case is not, the first command of its tail moves to the end of the
prefix until it is; a case is discarded only when that leaves nothing to
run in parallel.  See `st:discard-ratio`.

The value is a `st:parallel-case`, pinned in the test case like a command
sequence.  The search for an interleaving is exponential in the length of
the branches, hence the limits."
  (declare (ignore initial-state only except weights max-attempts))
  (unless (typep branches '(integer 2 3))
    (error "A parallel case has 2 or 3 branches, not ~S." branches))
  (let ((spec (apply #'make-commands-spec model
                     (alexandria:remove-from-plist options :branches))))
    (gen:make-generator
     (lambda (source size)
       (tc:pin source 'parallel-commands
               (lambda (child)
                 (generate-parallel-case spec branches child size))
               :context (make-parallel-context spec size branches))))))

;;; ------------------------------------------------------------------
;;; Validation
;;; ------------------------------------------------------------------

(defun validate-parallel-case (case spec &optional branch-count)
  "CASE as a valid case of SPEC; see `validate-fit-parallel-case`.  A case
that carries a fault of the model is kept as it is: it fails its
sequential run, which reports the fault.

A case that was generated for another model than that of SPEC, as happens
when the model is itself generated and a replay chose another one, becomes
the simplest case of SPEC's model: no step, and BRANCH-COUNT empty
branches, by default as many as CASE has.  See `validate-sequence`."
  (cond ((eq spec (sequence-validated case))
         case)
        ((not (eq (commands-spec-model spec) (sequence-model case)))
         (make-parallel-case spec (sequence-size case) '()
                             (make-list (or branch-count
                                            (length (parallel-case-branches
                                                     case))))
                             :validated t))
        ((sequence-fault case)
         case)
        (t
         (validate-fit-parallel-case case spec))))

(defun validate-fit-parallel-case (case spec)
  "CASE as a valid case of SPEC (5.7): the prefix is validated as a
command sequence is, branch steps that use an unbound variable are
dropped, and the interleaving check runs with its repair, which moves
steps from the branches into the prefix.  Returns CASE itself when it is
valid as it stands.  The result is never larger than CASE in the case
order."
  (if (eq spec (sequence-validated case))
      case
      (let ((initial (commands-spec-initial-state spec))
            (prefix (parallel-case-prefix case))
            (branches (parallel-case-branches case))
            (changedp nil)
            (old (sequence-spec case)))
        ;; Another generator of the same model may exclude commands.
        (unless (or (eq spec old)
                    (and (equal (commands-spec-only spec)
                                (commands-spec-only old))
                         (equal (commands-spec-except spec)
                                (commands-spec-except old))))
          (flet ((fitting (steps)
                   (let ((kept (remove-if-not
                                (lambda (step)
                                  (spec-allows-command-p
                                   spec (command-name (step-command step))))
                                steps)))
                     (unless (= (length kept) (length steps))
                       (setf changedp t))
                     kept)))
            (setf prefix (fitting prefix)
                  branches (mapcar #'fitting branches))))
        ;; A step that the repair moved is a prefix step from then on, and
        ;; the whole prefix is validated again with it, from the initial
        ;; state: that computes its callouts as for any prefix step, and
        ;; it sees the variables the steps before it bind.  Every round
        ;; but the last takes steps out of the branches, so this ends.
        ;;
        ;; The callouts of the branch steps are computed again before the
        ;; repair looks at the branches: a pattern may mention a result
        ;; that no argument does, which the step then depends on, and one
        ;; computed for an earlier shape of the case would name a result
        ;; that the step no longer needs, or that is gone.  A round that
        ;; drops a step changes the states the callouts come from, so
        ;; that too is followed by another round.
        (loop
          (multiple-value-bind (kept prefix-changed-p state)
              (validate-steps initial prefix)
            (multiple-value-bind (current callouts-changed-p)
                (branches-with-current-callouts state kept branches)
              (multiple-value-bind (new-prefix new-branches after moved
                                    dropped)
                  (repair-interleavings state kept current)
                (declare (ignore after))
                (when (or prefix-changed-p callouts-changed-p moved dropped)
                  (setf changedp t))
                (setf prefix new-prefix
                      branches new-branches)
                (unless (or moved dropped)
                  (return))))))
        (cond ((and (not changedp)
                    (eq spec (sequence-spec case))
                    (state-equal (sequence-initial-state case) initial))
               (setf (sequence-validated case) spec)
               case)
              (t
               ;; The callouts of the branch steps are computed again:
               ;; the states before them have changed.
               (make-parallel-case
                spec (sequence-size case) prefix
                (branches-with-fresh-callouts
                 (reduce #'symbolic-next-state prefix :initial-value initial)
                 branches)
                :validated t))))))

(defun branches-with-current-callouts (state prefix branches)
  "BRANCHES, sequences of steps that may not be valid yet, with the
callouts computed again for every step that the sequential run of the
tail reaches, as `validate-steps` computes them for a sequence: STATE,
the state after PREFIX, is threaded through the branch steps by variable
number, and a step that uses a variable no step before it binds, or whose
precondition is false there, is passed over as it is; the repair deals
with it.  Return the branches as lists of steps, and true when a step
changed."
  (let ((bound (make-hash-table :test 'eql))
        (fresh (make-hash-table :test 'eq))
        (changedp nil))
    (map nil (lambda (step) (setf (gethash (step-id step) bound) t)) prefix)
    (without-context
      (dolist (step (tail-steps branches))
        (let ((command (step-command step)))
          (unless (or (uses-unbound-variable-p command bound)
                      (not (symbolic-precondition state command)))
            (let ((callouts (validated-callouts state command
                                                (step-callouts step))))
              (unless (eq callouts (step-callouts step))
                (setf changedp t
                      step (setf (gethash step fresh)
                                 (step-with-callouts step callouts)))))
            (setf (gethash (step-id step) bound) t
                  state (symbolic-next-state state step))))))
    (values (map 'list
                 (lambda (branch)
                   (map 'list (lambda (step) (gethash step fresh step))
                        branch))
                 branches)
            changedp)))

(defun branches-with-fresh-callouts (state branches)
  "BRANCHES, lists of steps, with the callouts of every step computed
again (5.8).  A branch step has no one state before it; the state of its
sequential run stands in, the one STATE leads to through the branch steps
by variable number, in which the step was generated."
  (let ((fresh (make-hash-table :test 'eq)))
    (dolist (step (tail-steps branches))
      (let ((callouts (validated-callouts state (step-command step)
                                          (step-callouts step))))
        (unless (eq callouts (step-callouts step))
          (setf (gethash step fresh) (step-with-callouts step callouts)))
        (setf state (symbolic-next-state state step))))
    (mapcar (lambda (branch)
              (map 'list (lambda (step) (gethash step fresh step)) branch))
            branches)))

(defmethod tc:validate-pinned-value ((value parallel-case)
                                     (context draw-context))
  (validate-parallel-case value (draw-context-spec context)
                          (and (parallel-context-p context)
                               (parallel-context-branches context))))

;;; ------------------------------------------------------------------
;;; Order, hash, data form
;;; ------------------------------------------------------------------

(defmethod tc:pinned-value-less-p ((a parallel-case) (b parallel-case))
  ;; By number of steps, then by number of steps in branches, then by the
  ;; step buffers (5.6).
  (let ((steps-a (sequence-length a))
        (steps-b (sequence-length b))
        (tail-a (tail-count a))
        (tail-b (tail-count b)))
    (cond ((/= steps-a steps-b) (< steps-a steps-b))
          ((/= tail-a tail-b) (< tail-a tail-b))
          (t (call-next-method)))))

(defmethod tc:pinned-value-hash ((value parallel-case))
  ;; The symbolic sequence and the branch shape.
  (let ((hash (mix-hash (call-next-method) (tag-hash 'parallel-case))))
    (dolist (branch (branch-shape value) hash)
      (setf hash (mix-hash hash (tag-hash 'branch)))
      (dolist (id branch)
        (setf hash (mix-hash hash (ldb (byte 62 0) id)))))))

(defmethod tc:pinned-value-equal ((a parallel-case) (b parallel-case))
  (or (eq a b)
      (and (call-next-method)
           (equal (branch-shape a) (branch-shape b)))))

(defmethod tc:pinned-value-data-form ((value parallel-case))
  ;; A case that carries a fault of the model is not saved: its entry
  ;; holds the seed and size only, and regenerating it meets the fault
  ;; again.
  (when (sequence-fault value)
    (return-from tc:pinned-value-data-form (values nil nil)))
  (handler-case
      (values (list :parallel-commands
                    (writable-symbol (sequence-model value))
                    (map 'list #'step-data-form (parallel-case-prefix value))
                    (mapcar (lambda (branch)
                              (map 'list #'step-data-form branch))
                            (parallel-case-branches value)))
              t)
    (unwritable-value ()
      (values nil nil))))

(defmethod tc:load-pinned-value ((label (eql 'parallel-commands)) form context)
  (let ((spec (draw-context-spec context)))
    (flet ((stale ()
             (error 'tc:stale-entry :reason "the model")))
      (unless (and (proper-list-p form)
                   (= 4 (length form))
                   (eq :parallel-commands (first form))
                   (eq (second form) (commands-spec-model spec))
                   (proper-list-p (third form))
                   (proper-list-p (fourth form))
                   (= (length (fourth form))
                      (if (parallel-context-p context)
                          (parallel-context-branches context)
                          (length (fourth form))))
                   (<= 2 (length (fourth form)) 3)
                   (every #'proper-list-p (fourth form)))
        (stale))
      (flet ((steps (forms)
               (let ((steps (handler-case (mapcar #'load-step-data-form forms)
                              ((or malformed-data-form invalid-command) ()
                                (stale)))))
                 (dolist (step steps steps)
                   ;; A command that is no longer registered for the
                   ;; model, or that this generator excludes.
                   (unless (spec-allows-command-p
                            spec (command-name (step-command step)))
                     (stale))))))
        (let ((prefix (steps (third form)))
              (branches (mapcar #'steps (fourth form))))
          (unless (<= (reduce #'+ branches :key #'length)
                      (tail-limit (length branches)))
            (stale))
          ;; A saved case that the model no longer accepts as it stands
          ;; is stale, not a smaller case.
          (let* ((case (make-parallel-case spec (draw-context-size context)
                                           prefix branches))
                 (valid (handler-case (validate-parallel-case case spec)
                          (specification-error () (stale)))))
            (unless (eq valid case)
              (stale))
            case))))))

;;; ------------------------------------------------------------------
;;; Shrinking (5.6, 5.7)
;;; ------------------------------------------------------------------
;;;
;;; The passes of the sequential shrinker run on the steps of the case in
;;; their sequential order.  A candidate they make is a plain command
;;; sequence; it becomes a parallel case again by leaving every step in
;;; the branch it had, and is then validated as a parallel case.  A
;;; candidate that is valid sequentially loses no step there: the repair
;;; only moves steps into the prefix, which keeps the sequential order.

(defun faulty-candidate (current steps fault fault-step)
  "The parallel case of the steps STEPS that carries FAULT, a
specification error of the model, as CURRENT does: all its steps are in
the prefix, and its sequential run reports the fault."
  (make-parallel-case (sequence-spec current) (sequence-size current)
                      steps
                      (mapcar (constantly '()) (parallel-case-branches current))
                      :validated t
                      :fault fault :fault-step fault-step))

(defun reshape-candidate (current candidate)
  "CANDIDATE, a command sequence made from the steps of the parallel case
CURRENT, as a valid parallel case with every step where CURRENT has it;
NIL when the model signals.

When CURRENT carries a fault of the model, that fault is the failure being
shrunk, and a candidate in which the model signals again is the candidate
wanted, as it is for a command sequence (see `valid-candidate`): it
becomes a case that carries the new fault, with all its steps in the
prefix, as the case that was generated with a fault has them."
  (cond ((typep candidate 'parallel-case)
         candidate)
        ((sequence-fault candidate)
         (and (sequence-fault current)
              (faulty-candidate current (sequence-steps candidate)
                                (sequence-fault candidate)
                                (sequence-fault-step candidate))))
        (t
         (let ((assignment (make-hash-table :test 'eql))
               (prefix '())
               (branches (make-list (length (parallel-case-branches current))
                                    :initial-element '()))
               (spec (sequence-spec current)))
           (loop for branch in (parallel-case-branches current)
                 for index from 0
                 do (loop for step across branch
                          do (setf (gethash (step-id step) assignment) index)))
           (loop for step across (sequence-steps candidate)
                 for index = (gethash (step-id step) assignment)
                 do (if index
                        (push step (nth index branches))
                        (push step prefix)))
           (handler-case
               (validate-parallel-case
                (make-parallel-case spec (sequence-size current)
                                    (nreverse prefix)
                                    (mapcar #'reverse branches))
                spec)
             (specification-error () nil))))))

(defun move-tail-to-prefix (case)
  "CASE with all its branch steps moved into the prefix, in the order of
its sequential run, and empty branches."
  (make-parallel-case (sequence-spec case) (sequence-size case)
                      (sequence-steps case)
                      (mapcar (constantly '()) (parallel-case-branches case))
                      :validated (and (sequence-validated case) t)))

(defun move-head-to-prefix (case index)
  "CASE with the first step of branch INDEX moved to the end of the
prefix, validated there like any prefix step, callouts included; NIL when
the branch is empty or the step cannot run at the end of the prefix."
  (let* ((branches (parallel-case-branches case))
         (branch (nth index branches))
         (spec (sequence-spec case)))
    (when (plusp (length branch))
      (handler-case
          (let* ((head (svref branch 0))
                 (moved (validate-fit-parallel-case
                         (make-parallel-case
                          spec (sequence-size case)
                          (concatenate 'simple-vector
                                       (parallel-case-prefix case)
                                       (vector head))
                          (loop for other in branches
                                for i from 0
                                collect (if (= i index)
                                            (subseq other 1)
                                            other)))
                         spec)))
            ;; Validation drops a step that does not fit; that would be
            ;; a deletion, which is another pass's business.
            (and (= (sequence-length moved) (sequence-length case))
                 moved))
        (specification-error () nil)))))

(defun move-to-prefix-pass (shrinking)
  "The extra shrink pass of parallel cases (5.7): move commands from the
branches into the prefix.  First all of them at once, which is where a
case that fails without concurrency ends up; then the first command of
each branch, for as long as that makes progress."
  (let ((current (shrinking-current shrinking)))
    (when (plusp (tail-count current))
      (try-candidate shrinking (move-tail-to-prefix current)
                     (parallel-case-prefix-length current))))
  (loop
    (let ((progressp nil))
      (dotimes (index (length (parallel-case-branches
                               (shrinking-current shrinking))))
        (let* ((current (shrinking-current shrinking))
               (candidate (move-head-to-prefix current index)))
          (when (and candidate
                     (try-candidate shrinking candidate
                                    (parallel-case-prefix-length current)))
            (setf progressp t))))
      (unless progressp
        (return)))))

(defmethod tc:shrink-pinned-value ((value parallel-case) try)
  (let* ((current value)
         (shrinking
           (make-shrinking
            value
            (lambda (candidate &key (smaller t))
              (let* ((parallel (reshape-candidate current candidate))
                     (accepted (and parallel
                                    (funcall try parallel :smaller smaller))))
                (when accepted
                  (setf current accepted))
                accepted)))))
    (delete-steps-pass shrinking)
    (delete-pairs-pass shrinking)
    (move-to-prefix-pass shrinking)
    (shrink-arguments-pass shrinking)))

;;; ------------------------------------------------------------------
;;; What an execution showed
;;; ------------------------------------------------------------------

(defstruct (branch-outcome (:include outcome)
                           (:constructor make-branch-outcome
                               (step command result
                                &key result-text seconds mock-failure))
                           (:copier nil))
  "The outcome of one branch command with what a report needs: the result
as it printed when the command returned, how long the call took, and the
mock failure of the step, if any."
  (result-text nil :read-only t)
  (seconds 0 :type real :read-only t)
  (mock-failure nil :read-only t))

(defstruct (parallel-execution (:constructor make-parallel-execution (case))
                               (:copier nil))
  "What running a parallel case showed (D13); the report of a parallel
failure is rendered from this.

CASE is the case.  KIND says how the run ended: :PASSED; :SEQUENTIAL, when
the sequential run that comes first failed (\"fails without
concurrency\"); :PREFIX, when the prefix failed in a threaded repetition;
:NO-INTERLEAVING, when the model accepts no order of what the branches
returned; :BRANCH-TIMEOUT, when a branch did not finish; and
:SPECIFICATION-ERROR, :TIMEOUT, :INVARIANT or a mock failure kind for a
fault met in a threaded run.  REPETITION is the number of the threaded run described, from 1,
or 0 when none was made, and REPETITIONS how many were asked for.

SEQUENTIAL-TRACE is the trace of the sequential run, PREFIX-TRACE that of
the prefix in the repetition described.  BRANCHES lists, for each branch,
the `st:outcome` objects of the commands that returned.  ORDER is the
interleaving the model accepted.  REJECTIONS holds the closest orders it
rejected, at most 8 `st:rejection` objects, those that got furthest
first; REJECTION-COUNT says how many orders were rejected in all.
MESSAGE says what went wrong in words."
  (case nil :read-only t)
  (kind :passed :type keyword)
  (repetition 0 :type (integer 0))
  (repetitions 0 :type (integer 0))
  (sequential-trace nil)
  (prefix-trace nil)
  (branches '() :type list)
  (order '() :type list)
  (rejections '() :type list)
  (rejection-count 0 :type (integer 0))
  (message nil)
  ;; For the report and the verdict.
  (rejection-texts '() :type list)
  (unfinished '() :type list)
  (state-text nil)
  (detail nil)
  (failure-class :falsified :type keyword)
  (timeout nil)
  ;; The :REPEAT the user asked for, and whether the execution was made
  ;; for a shrink candidate, which runs more often.
  (repeat nil)
  (shrinking nil)
  ;; False when the run had several branches and no two of them were
  ;; running at the same time.
  (concurrent t)
  ;; For each thread: branch index, and when it reached the barrier, left
  ;; it and finished, as values of FINE-TIME.
  (timings '() :type list))

(document-functions
  (parallel-execution-p "True when OBJECT is a `st:parallel-execution`.")
  (parallel-execution-case "The parallel case that was run.")
  (parallel-execution-kind ":PASSED, or how the run failed: :SEQUENTIAL,
:PREFIX, :NO-INTERLEAVING, :BRANCH-TIMEOUT, :SPECIFICATION-ERROR, :TIMEOUT
or a mock failure kind.")
  (parallel-execution-repetition "The number of the threaded run the
execution describes, from 1; 0 when no thread was started.")
  (parallel-execution-repetitions "How many threaded runs were asked for.")
  (parallel-execution-sequential-trace "The `st:execution-trace` of the
sequential run that comes first (D17), or NIL when it was skipped.")
  (parallel-execution-prefix-trace "The `st:execution-trace` of the prefix
in the threaded run the execution describes, or NIL.")
  (parallel-execution-branches "For each branch, the list of `st:outcome`
objects of its commands that returned, in the order the thread ran them.")
  (parallel-execution-order "The interleaving the model accepted: a list
of `st:outcome` objects, or NIL.")
  (parallel-execution-rejections "The closest orders the model rejected:
at most 8 `st:rejection` objects, those that got furthest first.")
  (parallel-execution-rejection-count "How many orders of the branch
commands the verdict search tried and the model rejected.")
  (parallel-execution-message "A string that says what went wrong, or
NIL."))

(defun parallel-execution-passed-p (execution)
  "True when the run that the parallel execution EXECUTION describes
passed."
  (eq :passed (parallel-execution-kind execution)))

(defmethod step-failure-class ((kind (eql :no-interleaving))) :falsified)
(defmethod step-failure-class ((kind (eql :branch-timeout))) :timeout)

(defun fail-execution (execution kind detail message
                       &key (failure-class :falsified))
  "Mark EXECUTION as failed and return it."
  (setf (parallel-execution-kind execution) kind
        (parallel-execution-detail execution) detail
        (parallel-execution-message execution) message
        (parallel-execution-failure-class execution) failure-class)
  execution)

(defmethod step-failure-class ((kind (eql :threaded))) :falsified)

(defun threaded-detail (detail)
  "The signature detail of a failure met in a threaded run, where the
same check failing in the sequential run has DETAIL (D18).  The two never
compare equal, so a failure seen in threads does not shrink into one that
fails without concurrency, nor the reverse."
  ;; Kind and command; the heading of a report reads these two.
  (list :threaded (first detail) (second detail)))

(defun sequential-detail-p (detail)
  "True when DETAIL is the signature detail of a failure of the
sequential run that comes first."
  (and (consp detail)
       (not (member (first detail)
                    '(:threaded :no-interleaving :branch-timeout)))))

(defun fail-with-trace (execution kind trace)
  "Mark EXECUTION as failed at the failing step of TRACE: the trace of
the sequential run when KIND is :SEQUENTIAL, of the prefix of a threaded
run otherwise."
  (let* ((entry (execution-trace-failure trace))
         (detail (failure-detail entry)))
    (fail-execution execution kind
                    (if (eq kind :sequential)
                        detail
                        (threaded-detail detail))
                    (let ((*package* (model-package
                                      (parallel-execution-case execution))))
                      (failure-sentence entry))
                    :failure-class
                    (step-failure-class (trace-entry-verdict entry)))))

(defun fail-with-specification-error (execution condition)
  "Mark EXECUTION as failed by the specification error CONDITION, met in
a threaded run."
  (let ((command (specification-error-command condition)))
    (fail-execution execution :specification-error
                    (threaded-detail
                     (list :specification-error
                           (and (typep command 'command)
                                (command-name command))))
                    (princ-to-string condition))))

;;; ------------------------------------------------------------------
;;; Jitter
;;; ------------------------------------------------------------------

(declaim (inline splitmix64))
(defun splitmix64 (z)
  "The output function of splitmix64."
  (declare (type (unsigned-byte 64) z))
  (let* ((z (ldb (byte 64 0) (* (logxor z (ash z -30)) #xBF58476D1CE4E5B9)))
         (z (ldb (byte 64 0) (* (logxor z (ash z -27)) #x94D049BB133111EB))))
    (declare (type (unsigned-byte 64) z))
    (logxor z (ash z -31))))

(defun jitter-seed (case-seed repetition branch)
  "The seed of the jitter generator of one worker: a function of the case
seed, the repetition and the branch number (5.7)."
  (splitmix64
   (ldb (byte 64 0)
        (+ (splitmix64 (ldb (byte 64 0) case-seed))
           (* #x9E3779B97F4A7C15 (+ 1 (* 4 repetition) branch))))))

(defstruct (jitter (:constructor make-jitter (mode state)) (:copier nil))
  "The jitter generator of one worker.  Its draws are no choices: they are
neither recorded nor shrunk."
  (mode nil :read-only t)
  (state 0 :type (unsigned-byte 64))
  ;; Where JITTER-SPIN leaves its result, so that its loop is no dead code.
  (sink 0 :type (unsigned-byte 32)))

(defun jitter-draw (jitter)
  "The next 24 random bits of JITTER.  The 64-bit arithmetic stays in
machine words and the value is a fixnum, so a draw allocates nothing: a
worker draws right after the barrier, where an allocation could cost it
the race (see `prepare-branch`)."
  (declare (type jitter jitter))
  (let ((state (ldb (byte 64 0)
                    (+ (jitter-state jitter) #x9E3779B97F4A7C15))))
    (declare (type (unsigned-byte 64) state))
    (setf (jitter-state jitter) state)
    (ldb (byte 24 32) (splitmix64 state))))

(defun jitter-spin (jitter bits)
  "Keep the processor busy for a short random while: 2^k iterations at
most, where BITS chooses both k, from 0 to 12, and the count below that
bound.  The pauses therefore spread over every scale from a nanosecond to
a few microseconds."
  (declare (type jitter jitter) (type (unsigned-byte 24) bits))
  (let* ((exponent (mod (ldb (byte 4 16) bits) 13))
         (count (ldb (byte exponent 0) bits))
         (value 1))
    (declare (type (integer 0 12) exponent)
             (type (unsigned-byte 16) count)
             (type (unsigned-byte 32) value))
    (dotimes (i count)
      (setf value (ldb (byte 32 0) (logxor (ash value 1) (ash value -3) i))))
    (setf (jitter-sink jitter) value)))

(defun jitter-pause (jitter)
  "What a worker does before each command.  By default: yield the
processor with probability 1/2, then spin for a short random while.  The
yield lets another thread in; the spin shifts the command by a random
fraction of the time a short command takes, without which two threads
that the barrier released together, on processors of unequal speed, would
meet in the same way every time.  Or: sleep for a random time up to the
bound; or nothing."
  (let ((mode (jitter-mode jitter)))
    (cond ((null mode))
          ((eq mode :yield)
           (let ((bits (jitter-draw jitter)))
             (when (logbitp 23 bits)
               (bordeaux-threads:thread-yield))
             (jitter-spin jitter bits)))
          (t
           (sleep (* mode (/ (jitter-draw jitter) (float (ash 1 24) 1d0))))))))

;;; ------------------------------------------------------------------
;;; Workers
;;; ------------------------------------------------------------------

(defstruct (gate (:constructor make-gate (expected)) (:copier nil))
  "What the property's thread and the workers of one run share.

SIGNAL is the barrier: NIL while the workers wait, then :GO or :ABORT.
Workers spin on it, so that they start their first commands as close
together as the machine allows.  The worker that arrives last, when
ARRIVED reaches EXPECTED, opens it.  The property's thread takes no part
in that: if it had to wake up to open the barrier, it could take the
processor of a worker that waits there, and the other branches would run
without that one.  LOCK and CHANGED tell the property's thread when a
worker has finished."
  (lock (bordeaux-threads:make-lock "test-check parallel run") :read-only t)
  (changed (bordeaux-threads:make-condition-variable) :read-only t)
  (expected 0 :type (integer 0) :read-only t)
  (arrived 0 :type (integer 0))
  (signal nil)
  ;; True once the run is over for the property's thread: a worker starts
  ;; no further command then.
  (cancelled nil))

(defstruct (worker (:constructor make-worker (index steps environment jitter))
                   (:copier nil))
  "One branch of a parallel run and the thread that runs it.

PHASE is :RUNNING, and :DONE when the thread has finished.  ENTERED is
true once `st:call-in-worker` has called its function.  OUTCOMES holds
what the commands returned, newest first; CURRENT the step whose command
is running; CONDITION what ended the thread other than its last command,
and BACKTRACE where."
  (index 0 :read-only t)
  (steps nil :read-only t)
  (environment nil :read-only t)
  (jitter nil :read-only t)
  (thread nil)
  (phase :running)
  (entered nil)
  (outcomes '())
  (current nil)
  (condition nil)
  (backtrace nil)
  ;; The first command with its arguments resolved, made ready before the
  ;; barrier, and whatever else the thread allocated there.
  (first-command nil)
  (scratch nil)
  ;; When the thread reached the barrier, left it and finished its
  ;; branch: values of FINE-TIME.
  (arrived nil)
  (started nil)
  (finished nil))

(declaim (inline fine-time))
(defun fine-time ()
  "The time in nanoseconds, from a monotonic clock where the
implementation has one.  GET-INTERNAL-REAL-TIME may tick only once in a
millisecond, which is longer than a whole branch takes."
  (test.check.impl:monotonic-nanoseconds))

(defconstant +barrier-spins+ 20000
  "How often a worker reads the barrier in one burst, before it yields
the processor and reads again.  A burst takes some twenty microseconds,
about as long as the next thread takes to start.")

(defconstant +barrier-seconds+ 600
  "After this long at the barrier a worker gives up; its run is long
gone.")

(defun await-gate (gate)
  "Arrive at the barrier of GATE, open it if every worker is there, and
otherwise wait until it opens.  Return :GO or :ABORT.

A waiting worker reads the barrier in short bursts and yields the
processor between them.  Where every worker has a processor of its own,
the others arrive within a burst or two and the yield, if it comes to
one, returns at once: the worker sees the barrier open within a few
instructions of the write.  Where the workers share a processor, on a
machine with one or in a container that is granted less than it shows,
the yield is what lets the others arrive: a worker that kept the
processor to itself would only delay the one that opens the barrier, in
every run and for as long as it went on reading."
  (bordeaux-threads:with-lock-held ((gate-lock gate))
    (when (and (= (incf (gate-arrived gate)) (gate-expected gate))
               (null (gate-signal gate)))
      (setf (gate-signal gate) :go)))
  (let ((deadline nil))
    (loop
      ;; The burst reads the slot without the lock, which the standard
      ;; does not promise to show another thread's write; the read that
      ;; follows it is made under the lock, which does.
      (dotimes (i +barrier-spins+)
        (let ((signal (gate-signal gate)))
          (when signal
            (return-from await-gate signal))))
      (let ((signal (bordeaux-threads:with-lock-held ((gate-lock gate))
                      (gate-signal gate))))
        (when signal
          (return signal)))
      (bordeaux-threads:thread-yield)
      ;; Do not wait for ever.
      (let ((now (get-internal-real-time)))
        (cond ((null deadline)
               (setf deadline
                     (+ now (* +barrier-seconds+
                               internal-time-units-per-second))))
              ((> now deadline)
               (return :abort)))))))

(defun finish-worker (worker gate)
  "Mark WORKER as done and tell the property's thread.  A worker that
ends before the barrier opened has failed, and the others must not run
without it."
  (bordeaux-threads:with-lock-held ((gate-lock gate))
    (unless (gate-signal gate)
      (setf (gate-signal gate) :abort))
    (setf (worker-phase worker) :done)
    (bordeaux-threads:condition-notify (gate-changed gate))))

(defun cancel-gate (gate)
  "Tell the workers of GATE that their run is over: none starts another
command, and the barrier, if it has not opened, never will."
  (bordeaux-threads:with-lock-held ((gate-lock gate))
    (setf (gate-cancelled gate) t)
    (unless (gate-signal gate)
      (setf (gate-signal gate) :abort))))

(defun branch-command (step environment)
  "The command of STEP for `st:execute` and, as the second value, the
command for the model: both have the arguments resolved against
ENVIRONMENT.  The first is a command of its own whose arguments are fresh
copies, as in a sequential run (see `command-for-execution`): what the
code under test does to an argument reaches neither the stored case nor
the command that the interleaving check and the report read.  A function
named in `st:call` belongs to the model; when it signals, that is a
specification error."
  (let ((symbolic (step-command step)))
    (call-with-specification-errors
     (lambda ()
       (let ((resolved (resolve symbolic environment)))
         (values (command-for-execution symbolic resolved environment)
                 resolved)))
     :phase :dynamic :operation 'resolve
     :command symbolic)))

(defun prepare-branch (worker)
  "What WORKER's thread does before it reaches the barrier, so that
nothing slow stands between the barrier and the first call.

The arguments of the first command depend on the prefix only and are
resolved here.  And the thread allocates an object of each kind, and
makes the table of its environment allocate its storage: the first
allocation of a kind makes the Lisp system find the thread a region of the
heap, which takes a global lock and, in a large heap, a hundred times as
long as a short command.  Left until after the barrier, that would run
the branches one after another, and no race would ever show."
  (let* ((steps (worker-steps worker))
         (environment (worker-environment worker))
         (table (environment-table environment)))
    (setf (gethash -1 table) t)
    (remhash -1 table)
    (setf (worker-scratch worker)
          (list (make-list 16)
                (make-array 16 :initial-element nil)
                (make-array 16 :element-type '(unsigned-byte 64)
                               :initial-element 0)
                (make-string 16 :initial-element #\Space)
                (lambda () worker))
          (worker-first-command worker)
          (and (plusp (length steps))
               (multiple-value-list
                (branch-command (svref steps 0) environment))))))

(defun run-branch (worker gate context package)
  "Run the steps of WORKER's branch: resolve the arguments from the
prefix's results and the branch's own, execute, record.  Of the model, only
the functions named in the symbolic calls of the arguments are called here,
by `branch-command` (D9).  Before every command the worker looks whether its
run was cancelled, and ends if so: a branch that outlives its run starts
nothing on a context that is being cleaned up."
  (let ((environment (worker-environment worker))
        (jitter (worker-jitter worker)))
    (loop for step across (worker-steps worker)
          for firstp = t then nil
          do (when (gate-cancelled gate)
               (return))
             (jitter-pause jitter)
             ;; EXECUTED goes to the system, COMMAND to the callouts,
             ;; the interleaving check and the report.
             (multiple-value-bind (executed command)
                 (if firstp
                     (values-list (worker-first-command worker))
                     (branch-command step environment))
               (when (gate-cancelled gate)
                 (return))
               (setf (worker-current worker) step)
               (let ((start (get-internal-real-time)))
                 (multiple-value-bind (result mock-failure)
                     (call-with-callouts
                      (step-callouts step) command environment
                      (lambda ()
                        (call-catching
                         (lambda () (execute executed context)))))
                   (let ((seconds (/ (- (get-internal-real-time) start)
                                     internal-time-units-per-second)))
                     (environment-bind environment (step-var step) result)
                     (push (make-branch-outcome
                            step command result
                            :seconds seconds
                            :mock-failure mock-failure
                            ;; A mutable result is printed now, before
                            ;; later commands change it.
                            :result-text
                            (unless (typep result '(or number character
                                                    symbol string))
                              (let ((*package* package))
                                (one-line result))))
                           (worker-outcomes worker))
                     (setf (worker-current worker) nil))))))))

(defun worker-function (worker gate context package)
  "The function WORKER's thread runs.  Nothing a worker signals leaves
its thread: the condition is kept for the property's thread, with the
backtrace of the place that signalled it."
  (let ((signalled-type tc:*signalled-condition-type*))
    (lambda ()
      (unwind-protect
           (block worker
             (handler-bind
                 ((serious-condition
                    (lambda (condition)
                      (setf (worker-condition worker) condition
                            (worker-backtrace worker)
                            (ignore-errors (test.check.impl:backtrace-string)))
                      (return-from worker))))
               (call-in-worker
                context
                (lambda ()
                  (let ((*context* context)
                        (tc:*signalled-condition-type* signalled-type))
                    (setf (worker-entered worker) t)
                    (prepare-branch worker)
                    (setf (worker-arrived worker) (fine-time))
                    (when (eq :go (await-gate gate))
                      (setf (worker-started worker) (fine-time))
                      (run-branch worker gate context package)
                      (setf (worker-finished worker) (fine-time))))))))
        (finish-worker worker gate)))))

(defun wait-for-workers (workers gate deadline)
  "Wait until every worker is done; return false when DEADLINE, in
internal time units, passes first."
  (bordeaux-threads:with-lock-held ((gate-lock gate))
    (loop
      (when (every (lambda (worker) (eq :done (worker-phase worker)))
                   workers)
        (return t))
      (let ((remaining (- deadline (get-internal-real-time))))
        (when (<= remaining 0)
          (return nil))
        (bordeaux-threads:condition-wait
         (gate-changed gate) (gate-lock gate)
         :timeout (float (/ remaining internal-time-units-per-second)
                         1d0))))))

(defvar *abandoned-threads* '()
  "The threads of branches that did not finish in time.")

(defvar *abandoned-threads-lock*
  (bordeaux-threads:make-lock "test-check abandoned threads"))

(defun abandoned-threads ()
  "The threads that parallel runs abandoned and that are still alive.

A branch that does not finish within the timeout of
`st:run-parallel-commands` is reported, and its thread is left alone: to
destroy a thread that may hold a lock or a connection is unsafe (D11).
The threads are listed here so that a caller can wait for them or, as a
last resort, destroy them with BORDEAUX-THREADS:DESTROY-THREAD."
  (bordeaux-threads:with-lock-held (*abandoned-threads-lock*)
    (setf *abandoned-threads*
          (remove-if-not #'bordeaux-threads:thread-alive-p
                         *abandoned-threads*))
    (copy-list *abandoned-threads*)))

(defun abandon-thread (thread)
  (bordeaux-threads:with-lock-held (*abandoned-threads-lock*)
    (push thread *abandoned-threads*)))

(defconstant +cancel-grace-seconds+ 1
  "How long, at most, the property's thread waits for cancelled workers
to end before it abandons them.")

(defun run-workers (workers gate context timeout package)
  "Start a thread for each of WORKERS and wait for them to finish; they
start their branches together, from the barrier of GATE.  Return true, or
false when a worker was still running TIMEOUT seconds later.

However this function is left, in time, late or by a non-local exit of
the property's thread, the workers are cancelled first, so that none
starts another command, and waited for, for a short bounded time; only
then does the caller clean the context up.  A thread that is still inside
one `st:execute` after that is abandoned: it ends when that call returns
and runs nothing more of its branch.  The finished threads are joined."
  (let ((deadline (+ (get-internal-real-time)
                     (ceiling (* timeout internal-time-units-per-second))))
        (finishedp nil))
    (unwind-protect
         (progn
           (dolist (worker workers)
             (setf (worker-thread worker)
                   (bordeaux-threads:make-thread
                    (worker-function worker gate context package)
                    :name (format nil "test-check branch ~D"
                                  (1+ (worker-index worker))))))
           (setf finishedp (wait-for-workers workers gate deadline))
           finishedp)
      (unless finishedp
        (cancel-gate gate)
        (wait-for-workers
         workers gate
         (+ (get-internal-real-time)
            (ceiling (* (min timeout +cancel-grace-seconds+)
                        internal-time-units-per-second)))))
      (dolist (worker workers)
        (let ((thread (worker-thread worker)))
          (when thread
            (if (eq :done (worker-phase worker))
                ;; Past its last instruction but one: this does not block.
                (ignore-errors (bordeaux-threads:join-thread thread))
                (abandon-thread thread))))))))

;;; ------------------------------------------------------------------
;;; One threaded execution
;;; ------------------------------------------------------------------

(defconstant +kept-rejections+ 8
  "How many rejected orders an execution keeps for the report.")

(defun state-text (case state)
  "STATE as a report shows it."
  (let ((*package* (model-package case)))
    (one-line state 400)))

(defun note-verdict (execution linearization)
  "Record in EXECUTION what the verdict search found."
  (let* ((case (parallel-execution-case execution))
         (rejections (linearization-rejections linearization))
         (closest (let ((sorted (stable-sort
                                 (copy-list rejections) #'>
                                 :key (lambda (rejection)
                                        (length (rejection-order rejection))))))
                    (subseq sorted 0 (min +kept-rejections+ (length sorted))))))
    (setf (parallel-execution-order execution)
          (linearization-order linearization)
          (parallel-execution-rejection-count execution) (length rejections)
          (parallel-execution-rejections execution) closest
          (parallel-execution-rejection-texts execution)
          (mapcar (lambda (rejection)
                    (state-text case (rejection-state rejection)))
                  closest))
    (unless (linearization-found-p linearization)
      (fail-execution
       execution :no-interleaving (list :no-interleaving)
       "no order of the commands of the branches explains their results"))
    execution))

;; The suite replaces this function to pretend a machine with one
;; processor.  A compiler that calls the functions of one file directly,
;; as ECL does, must not do so here.
(declaim (notinline workers-overlapped-p))
(defun workers-overlapped-p (workers)
  "True unless WORKERS are several and ran one after another: no thread
left the barrier before another had finished its branch.  Such a run was
a sequential one in all but name."
  (or (< (length workers) 2)
      (loop for (worker . others) on workers
            thereis (loop for other in others
                          thereis (let ((start-a (worker-started worker))
                                        (end-a (worker-finished worker))
                                        (start-b (worker-started other))
                                        (end-b (worker-finished other)))
                                    (or (null start-a) (null end-a)
                                        (null start-b) (null end-b)
                                        (and (<= start-a end-b)
                                             (<= start-b end-a))))))))

(defun judge-branches (execution state environment workers)
  "The verdict on what WORKERS recorded, from STATE, the dynamic state
after the prefix (5.7)."
  (let ((branches (parallel-execution-branches execution)))
    (dolist (worker workers)
      (environment-absorb environment (worker-environment worker)))
    (flet ((find-outcome (predicate)
             (loop for branch in branches
                     thereis (find-if predicate branch)))
           (fail-refused (outcome)
             (destructuring-bind (kind message)
                 (branch-outcome-mock-failure outcome)
               (fail-execution
                execution kind
                (threaded-detail
                 (list kind (command-name (outcome-command outcome))))
                message
                :failure-class (step-failure-class kind)))))
      ;; As in a sequential run: a call the mock refused comes first, and
      ;; a missing call counts only when the command did not signal
      ;; unexpectedly, which for a branch the search below decides.
      (let ((refused (find-outcome
                      (lambda (outcome)
                        (let ((failure (branch-outcome-mock-failure outcome)))
                          (and failure
                               (or (not (eq :missing-call (first failure)))
                                   (not (%signalled-p
                                         (outcome-result outcome)))))))))
            (missing (find-outcome #'branch-outcome-mock-failure))
            (late (find-outcome
                   (lambda (outcome)
                     (let ((timeout (command-timeout
                                     (outcome-command outcome))))
                       (and timeout
                            (> (branch-outcome-seconds outcome) timeout)))))))
        (cond (refused
               (fail-refused refused))
              (late
               (let ((name (command-name (outcome-command late))))
                 (fail-execution
                  execution :timeout (threaded-detail (list :timeout name))
                  (format nil "~S took ~,3F s in a branch; its timeout is ~
                               ~A s."
                          name (branch-outcome-seconds late)
                          (command-timeout (outcome-command late)))
                  :failure-class :timeout)))
              (t
               (handler-case
                   (note-verdict execution
                                 (find-interleaving state branches
                                                    :environment environment))
                 (specification-error (condition)
                   (fail-with-specification-error execution condition)))
               (when (and missing (parallel-execution-passed-p execution))
                 (fail-refused missing))
               execution))))))

(defun run-branches (execution state environment context
                     &key jitter timeout seed)
  "Run the branches of EXECUTION's case in threads, from a barrier, and
judge what they did."
  (let* ((case (parallel-execution-case execution))
         (package (model-package case))
         (workers (loop for branch in (parallel-case-branches case)
                        for index from 0
                        when (plusp (length branch))
                          collect (make-worker
                                   index branch
                                   (make-environment :parent environment)
                                   (make-jitter
                                    jitter
                                    (jitter-seed
                                     seed
                                     (parallel-execution-repetition execution)
                                     index)))))
         (finishedp (or (null workers)
                        (run-workers workers (make-gate (length workers))
                                     context timeout package))))
    (flet ((outcomes (index)
             (let ((worker (find index workers :key #'worker-index)))
               (and worker (reverse (worker-outcomes worker))))))
      (setf (parallel-execution-branches execution)
            (loop for index below (length (parallel-case-branches case))
                  collect (outcomes index))))
    (cond ((not finishedp)
           (setf (parallel-execution-unfinished execution)
                 (loop for worker in workers
                       when (< (length (worker-outcomes worker))
                               (length (worker-steps worker)))
                         collect (cons (worker-index worker)
                                       (worker-current worker)))
                 (parallel-execution-timeout execution) timeout)
           (fail-execution
            execution :branch-timeout (list :branch-timeout)
            (format nil "a branch did not finish within ~A s" timeout)
            :failure-class :timeout))
          (t
           ;; What ended a thread other than its last command comes
           ;; first: the other threads never left the barrier then.
           (let ((failed (find-if #'worker-condition workers)))
             (when failed
               (let ((condition (worker-condition failed)))
                 (when (typep condition 'specification-error)
                   (return-from run-branches
                     (fail-with-specification-error execution condition)))
                 ;; ST:CALL-IN-WORKER or the harness failed; this is no
                 ;; verdict on the case.  The condition is signalled again
                 ;; here, far from where it arose, so the backtrace of the
                 ;; worker goes into the observation.
                 (tc:observe 'worker-backtrace
                             (format nil "branch ~D~%~A"
                                     (1+ (worker-index failed))
                                     (or (worker-backtrace failed)
                                         "(no backtrace)")))
                 (error condition))))
           (let ((skipped (find-if-not #'worker-entered workers)))
             (when skipped
               (error "ST:CALL-IN-WORKER returned without calling its ~
                       function, so branch ~D did not run."
                      (1+ (worker-index skipped)))))
           (dolist (worker workers)
             (unless (= (length (worker-outcomes worker))
                        (length (worker-steps worker)))
               (error "The thread of branch ~D ended before it had run all ~
                       its commands."
                      (1+ (worker-index worker)))))
           (setf (parallel-execution-concurrent execution)
                 (workers-overlapped-p workers)
                 (parallel-execution-timings execution)
                 (loop for worker in workers
                       collect (list (worker-index worker)
                                     (worker-arrived worker)
                                     (worker-started worker)
                                     (worker-finished worker))))
           (judge-branches execution state environment workers)))))

(defun check-initial-invariant (execution state)
  "Check the invariant on STATE, the state an empty prefix leaves.  Return
true when it holds; otherwise mark EXECUTION as failed."
  (multiple-value-bind (holdsp records)
      (handler-case
          (speculate-in-scope
           (lambda ()
             (with-specification-errors (:phase :dynamic :operation 'invariant
                                         :state state)
               (invariant state))))
        (specification-error (condition)
          (fail-with-specification-error execution condition)
          (return-from check-initial-invariant nil)))
    (declare (ignore records))
    (or holdsp
        (progn
          (fail-execution execution :invariant
                          (threaded-detail (list :invariant nil))
                          "the invariant does not hold in the initial state")
          nil))))

(defun run-repetition (case repetition &key jitter check-model timeout seed)
  "One complete threaded execution of CASE: a context of its own, the
prefix run again, then the threads (5.7).  Return its
`st:parallel-execution`."
  (let* ((execution (make-parallel-execution case))
         (initial (sequence-initial-state case))
         (prefix-length (parallel-case-prefix-length case))
         (steps (sequence-steps case))
         ;; True once the body has run and only the cleanup is left.
         (judgedp nil))
    (setf (parallel-execution-repetition execution) repetition)
    (block nil
      (handler-bind
          ((error (lambda (condition)
                    (declare (ignore condition))
                    ;; After a branch timeout the context is cleaned up
                    ;; with its errors ignored: an abandoned thread may
                    ;; still be using it.  And once any failure is found,
                    ;; an error in the cleanup must not take its place:
                    ;; the verdict and its observation are worth more.
                    (when (and judgedp
                               (not (parallel-execution-passed-p execution)))
                      (return execution)))))
        (call-with-context
         (commands-spec-prototype (sequence-spec case)) initial
         (lambda (context)
           (let* ((*context* context)
                  (trace (make-execution-trace case))
                  (environment (make-environment))
                  (prefix (make-execution
                           :sequence case :trace trace
                           :environment environment
                           :state initial :symbolic-state initial
                           :context context :check-model check-model
                           :hook nil)))
             (setf (execution-trace-state trace) initial
                   (execution-trace-environment trace) environment
                   (parallel-execution-prefix-trace execution) trace)
             (cond ((not (loop for index below prefix-length
                               always (execute-step prefix
                                                    (svref steps index))))
                    (fail-with-trace execution :prefix trace))
                   ((and (zerop prefix-length)
                         (not (check-initial-invariant execution initial))))
                   (t
                    (let ((state (execution-state prefix)))
                      (setf (parallel-execution-state-text execution)
                            (state-text case state))
                      (run-branches execution state environment context
                                    :jitter jitter :timeout timeout
                                    :seed seed))))
             (setf judgedp t))))
        execution))))

;;; ------------------------------------------------------------------
;;; Running a parallel case
;;; ------------------------------------------------------------------

(defun execute-parallel-case (case &key (repeat 10) (jitter :yield)
                                        (sequential-check t) (check-model t)
                                        (timeout 30) (seed 0) wanted)
  "Run CASE as `st:run-parallel-commands` does and return the
`st:parallel-execution` that decides the verdict: the first run that
failed, or the last one when all passed.

WANTED is the detail of the failure signature that shrinking is to
preserve, or NIL.  With it, a threaded run that fails in another way does
not end the repetitions; it decides only when no run fails as WANTED.  And
when WANTED is the detail of a sequential failure, the sequential run
alone judges the case: no thread is started, since no threaded run could
fail as wanted (5.7)."
  (let ((sequential nil))
    ;; A fault of the model is reported by the sequential run, wanted or
    ;; not.
    (when (or sequential-check (sequence-fault case))
      (setf sequential (execute-sequence case :check-model check-model))
      (when (execution-trace-failure sequential)
        (let ((execution (make-parallel-execution case)))
          (setf (parallel-execution-sequential-trace execution) sequential
                (parallel-execution-repetitions execution) repeat)
          (return-from execute-parallel-case
            (fail-with-trace execution :sequential sequential)))))
    (let* ((active (count-if #'plusp (parallel-case-branches case)
                             :key #'length))
           (runs (cond ((and sequential (sequential-detail-p wanted)) 0)
                       ((>= active 2) repeat)
                       ;; One branch runs concurrently with nothing: one
                       ;; run shows what its commands do in a thread.
                       ((= active 1) 1)
                       ;; Without a tail the sequential run has said
                       ;; everything.
                       (sequential-check 0)
                       (t 1)))
           ;; A run that passed although its branches ran one after
           ;; another has tested no concurrency.  It is made again, at
           ;; most as often as there are repetitions.
           (retries runs)
           (statistics (parallel-run-statistics))
           (other nil)
           (last nil))
      (loop for repetition from 1 to runs
            do (let ((execution
                       (loop
                         (let ((execution (run-repetition
                                           case repetition
                                           :jitter jitter
                                           :check-model check-model
                                           :timeout timeout
                                           :seed (+ seed retries))))
                           (when (<= 2 (count-if
                                        #'identity
                                        (parallel-execution-branches
                                         execution)))
                             (incf (parallel-statistics-runs statistics))
                             (unless (parallel-execution-concurrent execution)
                               (incf (parallel-statistics-disjoint
                                      statistics))))
                           (when (or (parallel-execution-concurrent execution)
                                     (not (parallel-execution-passed-p
                                           execution))
                                     (zerop retries))
                             (return execution))
                           (decf retries)
                           (incf (parallel-statistics-retried statistics))
                           (bordeaux-threads:thread-yield)))))
                 (setf (parallel-execution-sequential-trace execution)
                       sequential
                       (parallel-execution-repetitions execution) runs
                       last execution)
                 (unless (parallel-execution-passed-p execution)
                   (when (or (null wanted)
                             (equal wanted
                                    (parallel-execution-detail execution))
                             (eq :branch-timeout
                                 (parallel-execution-kind execution)))
                     (return-from execute-parallel-case execution))
                   (unless other
                     (setf other execution)))))
      (or other
          last
          (let ((execution (make-parallel-execution case)))
            (setf (parallel-execution-sequential-trace execution) sequential)
            execution)))))

(defun execution-after-timeout (case)
  "The verdict on CASE when an earlier case of the run left a thread
behind: a branch timeout, with nothing executed."
  (fail-execution
   (make-parallel-execution case) :branch-timeout (list :branch-timeout)
   "a branch of an earlier case of this run did not finish; nothing was ~
    executed after that"
   :failure-class :timeout))

(defun wanted-detail ()
  "The detail of the failure signature that the shrinker is trying to
preserve, when the running case is one of its attempts; otherwise NIL."
  (second (tc:shrinking-signature)))

(defun run-parallel-commands (case &key (repeat 10) shrink-repeat
                                        (jitter :yield) (sequential-check t)
                                        (check-model t) (timeout 30))
  "Run the parallel case CASE, a value of `st:parallel-commands`, against
the real system and judge it with the model.  Return true when it passed,
and the `st:parallel-execution` as second value.

  (tc:defproperty queue-parallel ((cmds (st:parallel-commands 'queue)))
    (st:run-parallel-commands cmds :repeat 10))

First the case runs once without concurrency, in a context of its own: the
prefix, then the commands of the branches in the order they were generated
in, judged as `st:run-commands` judges a sequence (D17).  If that run
fails the case fails as a sequential one, reported under \"fails without
concurrency\", and no thread starts.  SEQUENTIAL-CHECK NIL skips it, for
suites that run the sequential property anyway.

Then the case runs REPEAT times (default 10) with threads, and fails if
any run fails; a case in which fewer than two branches have commands runs
once.  A run that passes although its threads ran one after
another, as happens on a machine without idle processors, has tested no
concurrency; it is made again, at most REPEAT times in all, and the report
of the property's run warns when that was the rule.  Every run is a
complete execution in its own
`st:call-with-context`: the prefix runs as in a sequential run; then one
thread per branch starts from a barrier, inside `st:call-in-worker` and
with `st:*context*` bound, resolves its arguments from the results of the
prefix and its own, calls `st:execute` and records the results.  No
function of the model protocol runs in a thread.  A function named in a
`st:call` among the arguments of a branch command does: the thread calls
it where it resolves the arguments, and when it signals there the case
fails with a specification error.  When the threads have finished, the
model is asked for an order of the branch commands that explains what they
returned, with `st:precondition`, `st:postcondition`, `st:next-state` and
`st:invariant`; if there is none, the case fails with the signature detail
\(:NO-INTERLEAVING).  Any other failure of a threaded run, such as a prefix
step that fails there or a command that returns after its timeout, has a
detail that starts with :THREADED, so that it is never taken for a failure
of the sequential run.  A postcondition that is false in an order the search
rejects fails nothing.  While a failure is shrunk, each candidate runs up
to SHRINK-REPEAT times, by default five times REPEAT, until a run fails with
the signature that is being shrunk.

JITTER says what a thread does before each command: :YIELD, the default,
yields the processor with probability 1/2 and then spins for a random
while of at most a few microseconds; a number sleeps for a random time up
to that many seconds; NIL does nothing.  The draws come from a
generator per thread, seeded from the case seed, the repetition and the
branch; they are no choices and make no run reproducible, so the property
is marked nondeterministic (D13).

TIMEOUT, in seconds (default 30), bounds the threaded part of one run.  A
branch that has not finished by then fails the case as a timeout; its
threads are told to stop, which they do before their next command, and
are waited for, for a second at most; a thread still inside one call is
abandoned, see `st:abandoned-threads`, and runs nothing further when that
call returns.  The context is cleaned up with errors ignored, the case is
reported without shrinking, and the run of the property ends: nothing is
executed after a branch timeout.

The verdict is recorded as one assertion in the enclosing assertion scope,
and the execution is stored in the observation of the case, from which the
report is rendered.  CHECK-MODEL NIL turns off the comparison of the
symbolic with the dynamic state in the sequential run and the prefix."
  (check-type case parallel-case)
  (check-type repeat (integer 1))
  (check-type shrink-repeat (or null (integer 1)))
  (check-type jitter (or null (eql :yield) (real 0)))
  (check-type timeout (real (0)))
  (tc:mark-nondeterministic)
  (let* ((shrinkingp (tc:shrinking-p))
         (execution
           ;; After a branch timeout nothing more is executed in this run
           ;; of the property: the abandoned thread may still be using
           ;; what the next execution would use.  Whatever case comes
           ;; next, a shrink candidate for instance, gets the timeout as
           ;; its verdict.
           (or (and (tc:run-datum 'parallel-branch-timeout)
                    (execution-after-timeout case))
               (execute-parallel-case
                case
                :repeat (if shrinkingp (or shrink-repeat (* 5 repeat)) repeat)
                :jitter jitter
                :sequential-check sequential-check
                :check-model check-model
                :timeout timeout
                :seed (or (ignore-errors (tc:current-case-seed)) 0)
                :wanted (wanted-detail))))
         (passedp (parallel-execution-passed-p execution)))
    (unless (parallel-execution-repeat execution)
      (setf (parallel-execution-repeat execution) repeat
            (parallel-execution-shrinking execution) (and shrinkingp t)))
    (when (eq :branch-timeout (parallel-execution-kind execution))
      (setf (tc:run-datum 'parallel-branch-timeout) t))
    (tc:observe case execution)
    (values
     (if passedp
         (tc:record-assertion t)
         (tc:record-assertion
          nil
          :form (list 'run-parallel-commands (sequence-model case))
          :operator 'run-parallel-commands
          :message (parallel-execution-message execution)
          :detail (parallel-execution-detail execution)
          :failure-class (parallel-execution-failure-class execution)
          :no-shrink (eq :branch-timeout
                         (parallel-execution-kind execution))))
     execution)))

;;; ------------------------------------------------------------------
;;; The report (5.10)
;;; ------------------------------------------------------------------

(defun result-text (outcome)
  "The result of OUTCOME as a report shows it."
  (or (and (branch-outcome-p outcome) (branch-outcome-result-text outcome))
      (let ((*print-case* :downcase))
        (one-line (outcome-result outcome) 60))))

(defun branch-step-text (step names)
  "The call of the branch step STEP as a report shows it; a result that a
later step uses is named."
  (let ((*print-pretty* nil)
        (*print-readably* nil)
        (*print-case* :downcase)
        (name (gethash (step-id step) names)))
    (format nil "~@[~S = ~]~S" name (step-form step names))))

(defun write-columns (columns stream indent)
  "Write COLUMNS, lists of strings, side by side."
  (let ((widths (mapcar (lambda (column)
                          (reduce #'max column :key #'length
                                               :initial-value 0))
                        columns))
        (height (reduce #'max columns :key #'length :initial-value 0)))
    (dotimes (row height)
      (format stream "~&~v@T" indent)
      (loop for column in columns
            for width in widths
            for firstp = t then nil
            for cell = (or (nth row column) "")
            do (unless firstp
                 (write-string " │ " stream))
               (write-string cell stream)
               (dotimes (i (- width (length cell)))
                 (write-char #\Space stream)))
      (terpri stream))))

(defun write-branches (case execution names stream)
  "Write the branches of CASE in one column each, with the results
EXECUTION recorded."
  (let* ((outcomes (and execution (parallel-execution-branches execution)))
         (unfinished (and execution (parallel-execution-unfinished execution)))
         (columns
           (loop for branch in (parallel-case-branches case)
                 for index from 0
                 collect
                 (cons (format nil "branch ~D" (1+ index))
                       (or (loop for step across branch
                                 for outcome = (find step (nth index outcomes)
                                                     :key #'outcome-step)
                                 collect
                                 (format nil "~A~@[  ; ~A~]"
                                         (branch-step-text step names)
                                         (cond (outcome
                                                (format nil "=> ~A"
                                                        (result-text outcome)))
                                               ((not (assoc index unfinished))
                                                nil)
                                               ((eq step
                                                    (cdr (assoc index
                                                                unfinished)))
                                                "did not finish")
                                               (t "not run")
                                               (t nil))))
                           (list "(nothing)"))))))
    (write-columns columns stream 4)))

(defun write-shape (case execution stream)
  "Write the prefix of CASE as a form and its branches in columns."
  (let ((names (step-variable-names (sequence-steps case)))
        (prefix-length (parallel-case-prefix-length case)))
    (format stream "~&  prefix:~:[~; (none)~]~%" (zerop prefix-length))
    (when (plusp prefix-length)
      (write-sequence-form case stream
                           :trace (and execution
                                       (parallel-execution-prefix-trace
                                        execution))
                           :indent 4 :end prefix-length))
    (format stream "~&  then, in parallel:~%")
    (write-branches case execution names stream)))

(defun rejection-sentence (rejection)
  "What the model objected to in REJECTION."
  (let ((outcome (rejection-outcome rejection))
        (*print-pretty* nil))
    (ecase (rejection-reason rejection)
      (:precondition
       (format nil "✗ precondition of ~S"
               (command-name (outcome-command outcome))))
      (:postcondition
       (format nil "✗ postcondition of ~S"
               (command-name (outcome-command outcome))))
      (:unexpected-condition
       (format nil "✗ signalled ~S"
               (%signalled-type (outcome-result outcome))))
      (:invariant "✗ invariant on the final state"))))

(defun write-rejections (case execution names stream)
  "Write the closest orders the model rejected, each with the step at
which it did and the assertion records of that step."
  (let ((branch-of (make-hash-table :test 'eql))
        (rejections (parallel-execution-rejections execution))
        (count (parallel-execution-rejection-count execution)))
    (loop for branch in (parallel-case-branches case)
          for index from 1
          do (loop for step across branch
                   do (setf (gethash (step-id step) branch-of) index)))
    (flet ((call (outcome)
             (let ((step (outcome-step outcome))
                   (*print-pretty* nil)
                   (*print-case* :downcase))
               (format nil "[~D] ~S => ~A"
                       (gethash (step-id step) branch-of)
                       (step-form step names)
                       (result-text outcome)))))
      (when rejections
        (format stream "~&  closest attempted orders (~D of ~D rejected):~%"
                (length rejections) count)
        (loop for rejection in rejections
              for text in (parallel-execution-rejection-texts execution)
              for number from 1
              for outcome = (rejection-outcome rejection)
              do (format stream "~&  ~D. ~{~A~^, ~}~:[~;, ~]~@[~A~]   ~A~%"
                         number
                         (mapcar #'call (rejection-order rejection))
                         (and outcome (rejection-order rejection))
                         (and outcome (call outcome))
                         (rejection-sentence rejection))
                 (dolist (record (rejection-records rejection))
                   (when (typep record 'tc:assertion-record)
                     (write-assertion-record record stream)))
                 (format stream "~&    model ~:[at the end~;~:*before ~S~]: ~
                                 ~A~%"
                         (and outcome
                              (command-name (outcome-command outcome)))
                         text))))))

(defun write-parallel-reproduction-notes (stream)
  (let ((property (and *reported-failure*
                       (tc:property-name
                        (tc:failure-property *reported-failure*))))
        (*print-pretty* nil))
    (format stream "~&  Thread scheduling is not reproducible: a replay ~
                    may pass.~%")
    (when property
      ;; With its package, as the replay line names it, so that the form
      ;; works from any package.
      (format stream "~&  To run the case against the model again: ~
                      (tc:recheck '~A).~%"
              (let ((*package* (find-package "KEYWORD")))
                (format nil "~(~S~)" property))))))

(defun repetition-text (execution)
  "Which threaded run EXECUTION describes, for a report.  The count is
the user's :REPEAT; a run made for a shrink candidate, which runs more
often, says so."
  (let ((repetition (parallel-execution-repetition execution))
        (runs (parallel-execution-repetitions execution))
        (repeat (parallel-execution-repeat execution)))
    (if (and (parallel-execution-shrinking execution) repeat)
        (format nil "threaded run ~D of a shrink candidate, which gets up ~
                     to ~D; :repeat is ~D"
                repetition runs repeat)
        (format nil "repetition ~D of ~D" repetition runs))))

(defun write-parallel-report (case execution stream)
  "Write the parallel case CASE with what EXECUTION, its
`st:parallel-execution` or NIL, showed (5.10).  Nothing is run."
  (let ((kind (and execution (parallel-execution-kind execution)))
        (*print-pretty* nil))
    (case kind
      (:sequential
       (format stream "~&  fails without concurrency: the commands were run ~
                       one after another,~%  the prefix and then the ~
                       commands of the branches in the order they were ~
                       generated in.~%")
       (write-sequence-report
        case (parallel-execution-sequential-trace execution) stream)
       (when (plusp (tail-count case))
         (format stream "~&  The last ~D command~:P ~:*~[~;is~:;are~] dealt ~
                         to branches of ~{~D~^, ~}; no thread was started.~%"
                 (tail-count case)
                 (mapcar #'length (parallel-case-branches case)))))
      (:prefix
       (format stream "~&  the prefix failed in a threaded run, before any ~
                       thread started (~A);~%  it passed when the case was ~
                       run without concurrency~:[, a check that was turned ~
                       off~;~].~%"
               (repetition-text execution)
               (parallel-execution-sequential-trace execution))
       (write-shape case execution stream)
       (write-failure-details (parallel-execution-prefix-trace execution)
                              stream))
      (t
       (write-shape case execution stream)
       (when execution
         (let ((names (step-variable-names (sequence-steps case))))
           (case kind
             (:passed)
             (:no-interleaving
              (format stream "~&~%  no valid interleaving: the model accepts ~
                              no order of the commands of the branches~%  ~
                              with these results (~A).~%"
                      (repetition-text execution)))
             (:branch-timeout
              (format stream "~&~%  ~{branch ~D~^, ~} did not finish within ~
                              ~A s.  It was told to stop; a thread that ~
                              was still inside a call~%  was abandoned, and ~
                              the run of the property ended here: that ~
                              thread may~%  still be using the context.~%"
                      (mapcar (lambda (entry) (1+ (car entry)))
                              (parallel-execution-unfinished execution))
                      (parallel-execution-timeout execution)))
             (:specification-error
              (format stream "~&~%  The model is at fault here, not the ~
                              system under test:~%")
              (write-indented (parallel-execution-message execution) 2
                              stream))
             (t
              (format stream "~&~%  ~A~%"
                      (parallel-execution-message execution))))
           (when (parallel-execution-state-text execution)
             (format stream "~&  model after the prefix: ~A~%"
                     (parallel-execution-state-text execution)))
           (unless (eq kind :passed)
             (write-rejections case execution names stream))
           (when (eq kind :no-interleaving)
             (write-parallel-reproduction-notes stream))))))))

(defmethod tc:print-pinned-value ((value parallel-case) stream)
  (fresh-line stream)
  (write-shape value nil stream))

(defmethod tc:report-binding (name (value parallel-case) observation
                              (reporter tc:terminal-reporter))
  (let ((stream (reporter-output reporter))
        (execution (tc:observation-note observation value)))
    (format stream "~&  ~A =~%" (tc:report-label name))
    (write-parallel-report value execution stream)
    (when execution
      (push value *rendered-sequences*))))

(defmethod tc:report-note ((key parallel-case) value observation
                           (reporter tc:terminal-reporter))
  (declare (ignore observation))
  ;; The execution of a case, stored under the case itself.  The binding
  ;; has rendered it, unless the case is part of a larger value.
  (if (member key *rendered-sequences* :test #'eq)
      (setf *rendered-sequences* (remove key *rendered-sequences* :test #'eq))
      (let ((stream (reporter-output reporter)))
        (format stream "~&  parallel commands:~%")
        (write-parallel-report key value stream))))

(defmethod tc:report-run-datum ((key (eql 'parallel-statistics)) value result
                                (reporter tc:terminal-reporter))
  (declare (ignore result))
  (let ((cases (parallel-statistics-cases value))
        (discarded (parallel-statistics-discarded value))
        (runs (parallel-statistics-runs value))
        (disjoint (parallel-statistics-disjoint value)))
    (when (plusp cases)
      (format (reporter-output reporter)
              "~&  parallel cases: ~D, of which ~D (~D%) have commands in ~
               two or more branches~%"
              cases (parallel-statistics-concurrent value)
              (round (* 100 (parallel-statistics-concurrent value)) cases)))
    (when (> (* 2 disjoint) runs)
      (format (reporter-output reporter)
              "~&  Warning: in ~D of ~D threaded runs the branches ran one ~
               after another, not at the same time.~%  The machine has too ~
               few idle processors to test concurrency.~%"
              disjoint runs))
    (when (> (* 100 discarded) (* 5 cases))
      (format (reporter-output reporter)
              "~&  Warning: ~D of ~D parallel cases (~D%) were discarded: ~
               their commands cannot run in parallel~%  in any order, and ~
               moving them into the prefix left nothing for the branches.~%"
              discarded cases (round (* 100 discarded) cases)))))
