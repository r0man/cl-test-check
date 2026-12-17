;;;; shrink.lisp --- the command-sequence shrinker
;;;;
;;;; PLAN 5.6.  These are the shrink passes a pinned command sequence
;;;; supplies to the core loop, with the order and the hash the loop needs.
;;;; The core calls `tc:shrink-pinned-value` again for as long as anything
;;;; makes progress, so one call runs each pass once.

(in-package #:test.check.stateful)

(defvar *resynchronise* t
  "Whether the shrinker follows every accepted candidate with a
resynchronisation sweep (5.6).  The sweep replays the unedited buffer of
each later step against the changed state and, when that regenerates other
arguments, runs the case with them; if it still fails they replace the
step's arguments.  With NIL a step whose buffer no longer generates its
arguments simply keeps them; it still shrinks from edited copies of its
buffer.")

;;; ------------------------------------------------------------------
;;; Order and hash
;;; ------------------------------------------------------------------

(defvar *no-buffer* (tc:choices)
  "The buffer of a step that has none.")

(defun step-choices (step)
  "The buffer of STEP as a choice vector."
  (let ((buffer (step-buffer step)))
    (cond ((null buffer) *no-buffer*)
          ((typep buffer 'tc:choices) buffer)
          (t (coerce buffer 'tc:choices)))))

(defmethod tc:pinned-value-less-p ((a command-sequence) (b command-sequence))
  ;; By number of steps, then by the step buffers, compared step by step
  ;; in shortlex order.
  (let ((steps-a (sequence-steps a))
        (steps-b (sequence-steps b)))
    (cond ((< (length steps-a) (length steps-b)) t)
          ((> (length steps-a) (length steps-b)) nil)
          (t (loop for x across steps-a
                   for y across steps-b
                   do (let ((u (step-choices x))
                            (v (step-choices y)))
                        (cond ((tc:choices< u v) (return t))
                              ((tc:choices< v u) (return nil))))
                   finally (return nil))))))

(defmethod tc:pinned-value-hash ((value command-sequence))
  ;; The symbolic sequence: commands, arguments, answers.  Buffers do not
  ;; count, so two cases with equal buffers and different arguments are
  ;; distinct, and two with equal arguments are one.
  (mix-hash (mix-hash (tag-hash (sequence-model value))
                      (symbolic-hash (sequence-steps value)))
            (if (sequence-fault value) 1 0)))

(defmethod tc:pinned-value-equal ((a command-sequence) (b command-sequence))
  ;; The same case in the sense of the hash above: the same model and the
  ;; same symbolic steps.  Buffers and the shrinker's notes do not count.
  (or (eq a b)
      (let ((steps-a (sequence-steps a))
            (steps-b (sequence-steps b)))
        (and (eq (sequence-model a) (sequence-model b))
             (= (length steps-a) (length steps-b))
             (eq (null (sequence-fault a)) (null (sequence-fault b)))
             (state-equal (sequence-initial-state a)
                          (sequence-initial-state b))
             (every (lambda (x y)
                      (and (= (var-id (step-var x)) (var-id (step-var y)))
                           (state-equal (step-command x) (step-command y))
                           (state-equal (step-callouts x) (step-callouts y))))
                    steps-a steps-b)))))

;;; ------------------------------------------------------------------
;;; Helpers
;;; ------------------------------------------------------------------

(defstruct (shrinking (:constructor make-shrinking (current try))
                      (:copier nil))
  "The state of one call to the shrink passes: the current sequence, and
the function that tries a candidate."
  (current nil :type command-sequence)
  (try nil :type function :read-only t))

(defun state-before (sequence index)
  "The symbolic state before step INDEX of SEQUENCE.

The states are kept in SEQUENCE as they are computed, each from the one
before it, so that the shrinker, which asks for the state before one step
after another and before the same step again and again, calls
`st:next-state` once for each step of a case and not once for each step
ahead of every step it looks at.  A sequence and its steps are immutable
and the model is a pure function of them, which is what makes the states
safe to keep."
  (let ((states (or (sequence-states sequence)
                    (setf (sequence-states sequence)
                          (let ((states (make-array
                                         (1+ (sequence-length sequence))
                                         :fill-pointer 0)))
                            (vector-push (sequence-initial-state sequence)
                                         states)
                            states))))
        (steps (sequence-steps sequence)))
    (loop for known = (fill-pointer states)
          while (<= known index)
          do (vector-push (symbolic-next-state (aref states (1- known))
                                               (svref steps (1- known)))
                          states))
    (aref states index)))

(defun inherit-states (sequence from)
  "Give SEQUENCE the states that FROM, the sequence it was derived from,
has already computed for the steps both begin with, and return SEQUENCE.
An accepted candidate differs from the case before it from one step on;
the states up to there carry over, and the sweep that follows goes on from
them instead of from the initial state."
  (let ((known (sequence-states from)))
    (when (and known
               (not (eq sequence from))
               (null (sequence-states sequence))
               (eq (sequence-initial-state sequence)
                   (sequence-initial-state from)))
      (let* ((steps (sequence-steps sequence))
             (old (sequence-steps from))
             (common (or (mismatch steps old :test #'eq)
                         (length steps)))
             (count (min (1+ common) (fill-pointer known)))
             (states (make-array (1+ (length steps)) :fill-pointer count)))
        (replace states known :end2 count)
        (setf (sequence-states sequence) states))))
  sequence)

(defun valid-candidate (sequence steps &key keep)
  "The validated sequence made of STEPS, a candidate derived from
SEQUENCE; NIL when validation drops the step KEEP or the model signals.

When SEQUENCE itself ends in a fault of the model, the failure that is
being shrunk is that fault, and a candidate in which the model signals
again is the candidate wanted: it is returned, cut off at its faulty step."
  (handler-case
      (multiple-value-bind (kept changedp state fault fault-step)
          (validate-steps-to-fault (sequence-initial-state sequence)
                                   (coerce steps 'simple-vector))
        (declare (ignore changedp state))
        (when (and (or (null fault) (sequence-fault sequence))
                   (or (null keep) (member keep kept :test #'eq)))
          (make-command-sequence (sequence-spec sequence)
                                 (sequence-size sequence)
                                 kept :validated t
                                 :fault fault :fault-step fault-step)))
    ;; Whatever goes wrong while a candidate is built makes it invalid;
    ;; nothing may leave the shrinker.
    (error () nil)))

(defun replay-step (sequence index buffer)
  "Replay BUFFER through the generator of step INDEX of SEQUENCE, against
the symbolic state before that step.  Return the regenerated command and
callouts, the canonical buffer and the spans; all NIL when the generator
rejected the draw, the precondition fails, or anything signals an error.

The state before the step was reached by deleting or changing earlier
steps, so the generator may meet a state in which the command would never
have been chosen, an empty collection for instance.  An error there says
nothing about the model; it makes the candidate invalid, as a rejected
draw does."
  (handler-case
      (without-context
      (let* ((step (svref (sequence-steps sequence) index))
             (state (state-before sequence index))
             (prototype (command-prototype (step-command step))))
        (multiple-value-bind (drawn canonical spans status)
            (tc:replay-generator (step-generator state prototype) buffer
                                 (sequence-size sequence) :record-spans t)
          (if (eq status :ok)
              (destructuring-bind (arguments command callouts) drawn
                (declare (ignore arguments))
                (if (symbolic-precondition state command)
                    (values command callouts canonical spans)
                    (values nil nil nil spans)))
              (values nil nil nil spans)))))
    (error () (values nil nil nil nil))))

(defun try-candidate (shrinking candidate start &key (smaller t))
  "Run CANDIDATE.  When it is accepted, make it current, sweep the steps
from START on, and return true."
  (let ((accepted (and candidate
                       (funcall (shrinking-try shrinking) candidate
                                :smaller smaller))))
    (when accepted
      (setf (shrinking-current shrinking)
            (inherit-states accepted (shrinking-current shrinking)))
      (when *resynchronise*
        (resynchronise shrinking start))
      t)))

;;; ------------------------------------------------------------------
;;; Resynchronisation
;;; ------------------------------------------------------------------

(defun resynchronise (shrinking start)
  "One sweep over the steps of the current sequence from START on (5.6).

A step whose unedited buffer still generates its arguments is in sync.
Where it generates others, the case is run with them: if it still fails
they replace the step's arguments, and otherwise the step is stale and the
arguments that were tried are remembered, so that they are not tried for
that step again.  A sweep is no shrink step: it leaves the order of the
case unchanged."
  (let ((index start))
    (loop
      (let* ((current (shrinking-current shrinking))
             (steps (sequence-steps current)))
        (when (>= index (length steps))
          (return))
        (let ((step (svref steps index)))
          (when (step-buffer step)
            (multiple-value-bind (command callouts)
                (replay-step current index (step-choices step))
              (cond ((null command)
                     (unless (step-stale step)
                       (setf (step-stale step) t)))
                    ((state-equal command (step-command step))
                     (setf (step-stale step) nil))
                    (t
                     (let ((hash (symbolic-hash command)))
                       (unless (eql hash (step-stale step))
                         (let* ((new (update-step step :command command
                                                       :callouts callouts
                                                       :stale nil))
                                (candidate
                                  (valid-candidate
                                   current (substitute new step steps)
                                   :keep new))
                                (accepted
                                  (and candidate
                                       (funcall (shrinking-try shrinking)
                                                candidate :smaller nil))))
                           (if accepted
                               (setf (shrinking-current shrinking)
                                     (inherit-states accepted current))
                               (setf (step-stale step) hash))))))))))
        (incf index)))))

;;; ------------------------------------------------------------------
;;; Pass 1: delete steps
;;; ------------------------------------------------------------------

(defun without-steps (steps &rest indices)
  "The simple vector STEPS without the elements at INDICES."
  (coerce (loop for step across steps
                for index from 0
                unless (member index indices)
                  collect step)
          'simple-vector))

(defun delete-steps-pass (shrinking)
  "Delete steps in halving chunk sizes, the last chunk first.  Each
candidate is validated against the model before the system is run, which
also drops the steps that depended on the deleted ones.

Chunks go from the end of the case toward its start, because a deletion
can only make the steps after it stale: what follows the failing step is
gone before anything ahead of it is touched."
  (let ((size (sequence-length (shrinking-current shrinking))))
    (loop while (>= size 1)
          do (let ((end (sequence-length (shrinking-current shrinking))))
               (loop while (> end 0)
                     do (let* ((current (shrinking-current shrinking))
                               (steps (sequence-steps current))
                               (end* (min end (length steps)))
                               (start (max 0 (- end* size))))
                          (try-candidate
                           shrinking
                           (valid-candidate
                            current
                            (concatenate 'simple-vector
                                         (subseq steps 0 start)
                                         (subseq steps end*)))
                           start)
                          (setf end start))))
             (setf size (floor size 2)))))

(defconstant +max-pair-deletion-length+ 24
  "The pair pass is quadratic; longer cases are left to the chunks.")

(defun delete-pairs-pass (shrinking)
  "Delete two steps that are not neighbours, such as a PUT and the GET
that undoes it.  Neither can go alone when the failure needs the state to
balance, and no chunk holds both."
  (let ((j (1- (sequence-length (shrinking-current shrinking)))))
    (loop while (>= j 2)
          do (let ((i (- j 2)))
               (loop while (>= i 0)
                     do (let* ((current (shrinking-current shrinking))
                               (steps (sequence-steps current)))
                          (when (or (>= j (length steps))
                                    (> (length steps)
                                       +max-pair-deletion-length+))
                            (return))
                          (when (try-candidate
                                 shrinking
                                 (valid-candidate current
                                                  (without-steps steps i j))
                                 i)
                            ;; Step J is gone and what followed it has
                            ;; moved up; go on with the step before it.
                            (decf j))
                          (decf i))))
             (decf j))))

;;; ------------------------------------------------------------------
;;; Pass 2: shrink the arguments and answers of each step
;;; ------------------------------------------------------------------

(defun shrink-step-arguments (shrinking index)
  "Shrink the buffer of step INDEX with the core passes: an edited copy
is replayed through `st:arguments` of the step's stored command against
the state before the step, the later steps are validated, and the case is
run.  A stale step takes part like any other."
  (let* ((sequence (shrinking-current shrinking))
         (step (svref (sequence-steps sequence) index))
         (buffer (step-choices step)))
    (when (some #'plusp buffer)
      (tc:shrink-choices
       buffer
       (nth-value 3 (replay-step sequence index buffer))
       (lambda (candidate-buffer)
         (let* ((current (shrinking-current shrinking))
                (steps (sequence-steps current))
                (step (svref steps index)))
           (multiple-value-bind (command callouts canonical spans)
               (replay-step current index candidate-buffer)
             (when (and command
                        (tc:choices< canonical (step-choices step))
                        (not (state-equal command (step-command step))))
               (let ((new (update-step step :command command
                                            :callouts callouts
                                            :buffer canonical
                                            :stale nil)))
                 (when (try-candidate
                        shrinking
                        (valid-candidate current (substitute new step steps)
                                         :keep new)
                        (1+ index))
                   (values canonical spans)))))))))))

(defun shrink-arguments-pass (shrinking)
  "Shrink the arguments of every step, first to last."
  (let ((index 0))
    (loop while (< index (sequence-length (shrinking-current shrinking)))
          do (shrink-step-arguments shrinking index)
             (incf index))))

;;; ------------------------------------------------------------------
;;; The passes
;;; ------------------------------------------------------------------

(defmethod tc:shrink-pinned-value ((value command-sequence) try)
  (let ((shrinking (make-shrinking value try)))
    (delete-steps-pass shrinking)
    (delete-pairs-pass shrinking)
    (shrink-arguments-pass shrinking)))
