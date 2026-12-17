;;;; parallel-tests.lisp --- parallel testing (PLAN 5.7, 5.10, phase 6)

(in-package #:test.check.stateful.tests)

;;; ------------------------------------------------------------------
;;; Helpers
;;; ------------------------------------------------------------------

(defvar *par-main-thread* (bt:current-thread)
  "The thread that runs the property at hand; bound by the tests whose
systems behave differently in a worker.")

(defun par-worker-thread-p ()
  (not (eq (bt:current-thread) *par-main-thread*)))

(defun par-wait-until (predicate &optional (seconds 5))
  "Poll PREDICATE until it is true or SECONDS have passed; its value."
  (loop with deadline = (+ (get-internal-real-time)
                           (* seconds internal-time-units-per-second))
        for value = (funcall predicate)
        until (or value (> (get-internal-real-time) deadline))
        do (sleep 0.005)
        finally (return value)))

(defun par-check (property &rest arguments)
  "QUIET-CHECK with bounds on wall time, so that a loaded machine makes
these tests slow but never endless: 10 seconds for generating cases,
after which the run ends as it stands, and 10 for shrinking a failure."
  (apply #'quiet-check property
         (append arguments (list :time-budget 10 :shrink-seconds 10))))

(defun par-elapsed-since (start)
  "Seconds since START, a value of GET-INTERNAL-REAL-TIME."
  (/ (- (get-internal-real-time) start) internal-time-units-per-second))

(defmacro par-without-leaked-threads (&body body)
  "Evaluate BODY and check that every thread it started has ended."
  (let ((before (gensym "BEFORE")))
    `(let ((,before (bt:all-threads)))
       (multiple-value-prog1 (progn ,@body)
         (true (par-wait-until
                (lambda ()
                  (null (set-difference
                         (remove-if-not #'bt:thread-alive-p (bt:all-threads))
                         ,before)))))))))

(defun par-parallel-case-of (case)
  "The parallel case pinned in the test case CASE."
  (loop for pin across (tc:test-case-pins case)
        for value = (tc:pin-entry-value pin)
        when (typep value 'st:parallel-case)
          return value))

(defun par-minimal-parallel-case (result)
  (par-parallel-case-of (tc:failure-minimal-case (tc:result-failure result))))

(defun par-original-parallel-case (result)
  (par-parallel-case-of (tc:failure-original-case (tc:result-failure result))))

(defun par-minimal-execution (result)
  "The parallel execution in the observation of RESULT's minimal case."
  (let ((failure (tc:result-failure result)))
    (tc:observation-note (tc:failure-minimal-observation failure)
                         (par-minimal-parallel-case result))))

(defun par-step-names (steps)
  (map 'list (lambda (step) (st:command-name (st:step-command step))) steps))

(defun par-branch-names (case)
  "The command names of each branch of CASE."
  (mapcar #'par-step-names (st:parallel-case-branches case)))

(defun par-branch-results (execution)
  "The results of each branch of EXECUTION."
  (mapcar (lambda (branch) (mapcar #'st:outcome-result branch))
          (st:parallel-execution-branches execution)))

(defun par-tail-length (case)
  (reduce #'+ (st:parallel-case-branches case) :key #'length))

(defun par-valid-parallel-case-p (case)
  "True when CASE is well formed: its steps are the prefix followed by
the branch steps by variable number, and every interleaving is valid."
  (let* ((prefix (st:parallel-case-prefix case))
         (branches (st:parallel-case-branches case))
         (tail (sort (loop for branch in branches append (coerce branch 'list))
                     #'< :key (lambda (step) (st:var-id (st:step-var step))))))
    (and (equalp (coerce (st:sequence-steps case) 'list)
                 (append (coerce prefix 'list) tail))
         (every (lambda (branch)
                  (apply #'<= 0 (step-ids branch)))
                branches)
         (values
          (st:check-interleavings
           (st::state-before case (length prefix)) prefix branches)))))

(defvar *par-seen-cases* '()
  "The cases a collecting property saw, newest first.")

(defvar *par-seen-executions* '()
  "The executions a collecting property saw, newest first.")

(defvar *par-parallel-options* '()
  "The options the properties of this file pass to
ST:RUN-PARALLEL-COMMANDS.")

(defvar *par-atomic-store* nil
  "Whether the model PAR-STORE sets up the store without the lost update.")

;;; ------------------------------------------------------------------
;;; The ticket dispenser
;;; ------------------------------------------------------------------

(defvar *par-locked-dispenser* nil
  "Whether the model PAR-TICKETS sets up the locked dispenser.")

(defvar *par-setups* 0 "How many contexts were set up.")
(defvar *par-cleanups* 0 "How many contexts were cleaned up.")

(defclass par-tickets (st:model)
  ((last :initarg :last :initform 0 :reader par-tickets-last)))

(defclass par-d-take (st:command) ())
(defclass par-d-reset (st:command) ())

(st:register-command 'par-tickets 'par-d-take :weight 4)
(st:register-command 'par-tickets 'par-d-reset)

(defmethod st:setup ((model par-tickets) state)
  (declare (ignore state))
  (incf *par-setups*)
  (dispenser:make-dispenser :locked *par-locked-dispenser*))

(defmethod st:cleanup ((model par-tickets) context)
  (declare (ignore context))
  (incf *par-cleanups*))

(defgeneric par-take-from (system)
  (:method ((system dispenser:dispenser))
    (dispenser:take-ticket system)))

(defgeneric par-reset-system (system)
  (:method ((system dispenser:dispenser))
    (dispenser:reset-dispenser system)))

(defmethod st:execute ((command par-d-take) context)
  (par-take-from context))

(defmethod st:execute ((command par-d-reset) context)
  (par-reset-system context))

(defmethod st:next-state ((state par-tickets) (command par-d-take) result)
  (declare (ignore result))
  (st:update state :last (1+ (par-tickets-last state))))

(defmethod st:postcondition and ((state par-tickets) (command par-d-take) result)
  (tc:is= (1+ (par-tickets-last state)) result))

(defmethod st:next-state ((state par-tickets) (command par-d-reset) result)
  (declare (ignore result))
  (st:update state :last 0))

(tc:defproperty par-dispenser-parallel ((cmds (st:parallel-commands 'par-tickets)))
  (apply #'st:run-parallel-commands cmds *par-parallel-options*))

(tc:defproperty par-dispenser-three-branches
    ((cmds (st:parallel-commands 'par-tickets :branches 3)))
  (apply #'st:run-parallel-commands cmds *par-parallel-options*))

(tc:defproperty par-dispenser-sequential ((cmds (st:commands 'par-tickets)))
  (st:run-commands cmds))

(tc:defproperty par-dispenser-collecting ((cmds (st:parallel-commands 'par-tickets)))
  (push cmds *par-seen-cases*)
  (multiple-value-bind (passed execution)
      (apply #'st:run-parallel-commands cmds *par-parallel-options*)
    (push execution *par-seen-executions*)
    passed))

(defun par-race-description (result)
  "What RESULT found, for comparison with `+par-the-race+`: the signature of
the failure, then the prefix, the branches and the results of its minimal
case."
  (if (tc:result-passed-p result)
      :passed
      (let ((case (par-minimal-parallel-case result))
            (execution (par-minimal-execution result)))
        (list (tc:failure-signature (tc:result-failure result))
              (par-step-names (st:parallel-case-prefix case))
              (par-branch-names case)
              (par-branch-results execution)))))

(defparameter +par-the-race+
  '((:falsified (:no-interleaving)) () ((par-d-take) (par-d-take)) ((1) (1)))
  "The dispenser race, shrunk: no prefix, and two parallel TAKE calls
that returned the same ticket.")

(defun par-race-shown-p (result)
  "True when RESULT is a failure of the threaded run in which two
branches were handed the same ticket."
  (and (not (tc:result-passed-p result))
       (equal '(:falsified (:no-interleaving))
              (tc:failure-signature (tc:result-failure result)))
       (destructuring-bind (first second)
           (par-branch-results (par-minimal-execution result))
         (and (intersection first second) t))))

;;; ------------------------------------------------------------------
;;; Generation
;;; ------------------------------------------------------------------

(tc:defproperty par-queue-shapes
    ((cmds (st:parallel-commands 'test.check.stateful.tests.queue:queue)))
  (push cmds *par-seen-cases*)
  t)

(tc:defproperty par-queue-shapes-of-three
    ((cmds (st:parallel-commands 'test.check.stateful.tests.queue:queue
                                 :branches 3)))
  (push cmds *par-seen-cases*)
  t)

(define-test parallel-cases-are-valid-by-construction
  (dolist (entry '((par-queue-shapes 2 8) (par-queue-shapes-of-three 3 6)))
    (destructuring-bind (property branches limit) entry
      (let* ((*par-seen-cases* '())
             (result (par-check property :seed 7 :cases 200)))
        (true (tc:result-passed-p result))
        (true (>= (length *par-seen-cases*) 200))
        (true (every (lambda (case) (typep case 'st:parallel-case))
                     *par-seen-cases*))
        (true (every (lambda (case)
                       (= branches (length (st:parallel-case-branches case))))
                     *par-seen-cases*))
        (true (every (lambda (case) (<= (par-tail-length case) limit))
                     *par-seen-cases*))
        (true (every #'par-valid-parallel-case-p *par-seen-cases*))
        ;; The queue's commands depend on each other through the queue
        ;; pointer, and still most cases keep a tail in which two
        ;; branches have work to do.
        (true (> (count-if (lambda (case)
                             (<= 2 (count-if #'plusp
                                             (st:parallel-case-branches case)
                                             :key #'length)))
                           *par-seen-cases*)
                 60))
        ;; No branch uses a variable of another branch.
        (true (some (lambda (case)
                      (some (lambda (branch)
                              (some (lambda (step)
                                      (st:variables-of (st:step-command step)))
                                    branch))
                            (st:parallel-case-branches case)))
                    *par-seen-cases*))))))

(define-test parallel-commands-accepts-two-or-three-branches
  (fail (st:parallel-commands 'par-tickets :branches 1))
  (fail (st:parallel-commands 'par-tickets :branches 4))
  (of-type gen:generator (st:parallel-commands 'par-tickets :branches 3)))

;;; Generation alone: these bodies run nothing, so the shares below do
;;; not depend on how fast the machine is.

(tc:defproperty par-dispenser-shapes
    ((cmds (st:parallel-commands 'par-tickets)))
  (push cmds *par-seen-cases*)
  t)

(tc:defproperty par-kv-shapes ((cmds (st:parallel-commands 'par-store)))
  (push cmds *par-seen-cases*)
  t)

(define-test few-parallel-cases-are-discarded
  ;; Phase 6: fewer than 5% for the dispenser and the key-value store.
  ;; And the cases that are kept test concurrency: most have commands in
  ;; two branches or more.  The rest are sequences of fewer than two
  ;; commands, which the small sizes at the start of a run generate, and
  ;; for the queue the sequences that end before the queue has a use.
  (flet ((ratios (property)
           (let ((result (quiet-check property :seed 11 :cases 300)))
             (true (tc:result-passed-p result))
             (is = 300 (tc:result-cases result))
             (true (< (st:discard-ratio result) 5/100))
             (true (< (tc:result-rejected result) 15))
             (st:concurrent-ratio result))))
    (let ((*par-seen-cases* '()))
      (true (> (ratios 'par-dispenser-shapes) 80/100))
      (true (> (ratios 'par-kv-shapes) 80/100))
      (true (> (ratios 'par-queue-shapes) 60/100))
      ;; Whenever the generated sequence allows it: no case with two
      ;; steps or more in its branches leaves a branch without work.
      (true (notany (lambda (case)
                      (and (>= (par-tail-length case) 2)
                           (< (count-if #'plusp
                                        (st:parallel-case-branches case)
                                        :key #'length)
                              2)))
                    *par-seen-cases*)))))

(define-test the-run-report-shows-the-share-of-concurrent-cases
  (let* ((*par-locked-dispenser* t)
         (*par-parallel-options* '(:repeat 1))
         (result (par-check 'par-dispenser-parallel :seed 11 :cases 50))
         (statistics (tc:result-datum result 'st::parallel-statistics)))
    (true (contains-p (format nil "parallel cases: ~D, of which ~D ("
                              (st::parallel-statistics-cases statistics)
                              (st::parallel-statistics-concurrent statistics))
                      (report-text result)))
    (true (contains-p "have commands in two or more branches"
                      (report-text result)))))

;;; ------------------------------------------------------------------
;;; The pinned-value protocol
;;; ------------------------------------------------------------------

(defun par-sample-parallel-cases (property &key (cases 60) (seed 5))
  (let ((*par-seen-cases* '()))
    (par-check property :seed seed :cases cases)
    (reverse *par-seen-cases*)))

(define-test the-case-order-counts-branch-steps
  (let* ((cases (par-sample-parallel-cases 'par-queue-shapes))
         (case (find-if (lambda (case) (>= (par-tail-length case) 2)) cases))
         (moved (st::move-tail-to-prefix case)))
    (true case)
    ;; The same steps with fewer of them in branches is the smaller case.
    (is = (st:sequence-length case) (st:sequence-length moved))
    (is = 0 (par-tail-length moved))
    (true (tc:pinned-value-less-p moved case))
    (false (tc:pinned-value-less-p case moved))
    (false (tc:pinned-value-less-p case case))
    ;; Fewer steps come first, whatever the shape.
    (let ((shorter (find-if (lambda (other)
                              (< (st:sequence-length other)
                                 (st:sequence-length moved)))
                            cases)))
      (true (tc:pinned-value-less-p shorter moved)))))

(define-test the-hash-covers-the-branch-shape
  (let* ((cases (par-sample-parallel-cases 'par-queue-shapes))
         (case (find-if (lambda (case) (>= (par-tail-length case) 2)) cases))
         (moved (st::move-tail-to-prefix case)))
    (false (tc:pinned-value-equal case moved))
    (true (tc:pinned-value-equal case case))
    (isnt = (tc:pinned-value-hash case) (tc:pinned-value-hash moved))
    ;; A copy made afresh is the same case.
    (let ((copy (st::make-parallel-case
                 (st::sequence-spec case) (st::sequence-size case)
                 (st:parallel-case-prefix case)
                 (st:parallel-case-branches case))))
      (true (tc:pinned-value-equal case copy))
      (is = (tc:pinned-value-hash case) (tc:pinned-value-hash copy)))))

(define-test a-parallel-case-is-saved-and-loaded-as-data
  (dolist (case (par-sample-parallel-cases 'par-queue-shapes :cases 40))
    (multiple-value-bind (form savablep) (tc:pinned-value-data-form case)
      (true savablep)
      (is eq :parallel-commands (first form))
      (let* ((context (st::make-parallel-context
                       (st::sequence-spec case) (st::sequence-size case) 2))
             (loaded (tc:validate-pinned-value
                      (tc:load-pinned-value 'st:parallel-commands form context)
                      context)))
        (true (tc:pinned-value-equal case loaded))
        (true (par-valid-parallel-case-p loaded)))))
  ;; A saved case that the model no longer accepts unchanged is stale:
  ;; here the step that made the queue is gone from the prefix.
  (let ((case (find-if (lambda (case)
                         (and (plusp (length (st:parallel-case-prefix case)))
                              (>= (st:sequence-length case) 2)))
                       (par-sample-parallel-cases 'par-queue-shapes :cases 40))))
    (true case)
    (destructuring-bind (tag model prefix branches)
        (tc:pinned-value-data-form case)
      (fail (tc:load-pinned-value
             'st:parallel-commands (list tag model (rest prefix) branches)
             (st::make-parallel-context
              (st::sequence-spec case) (st::sequence-size case) 2))
          'tc:stale-entry)))
  ;; A form that does not fit is stale.
  (let ((context (st::make-parallel-context
                  (st::make-commands-spec 'par-tickets) 10 2)))
    (dolist (form (list '(:parallel-commands queue () (() ()))
                        '(:commands par-tickets ())
                        `(:parallel-commands par-tickets () (() () () ()))
                        `(:parallel-commands par-tickets ((:step 1 (no-such) nil nil))
                                             (() ()))))
      (fail (tc:load-pinned-value 'st:parallel-commands form context)
          'tc:stale-entry))))

(define-test validation-repairs-a-case-and-never-enlarges-it
  (dolist (case (par-sample-parallel-cases 'par-queue-shapes :cases 80))
    (let* ((context (st::make-parallel-context
                     (st::sequence-spec case) (st::sequence-size case) 2))
           (prefix (st:parallel-case-prefix case))
           (branches (st:parallel-case-branches case)))
      ;; Valid as it stands.
      (is eq case (tc:validate-pinned-value case context))
      ;; Without its first prefix step: the steps that used its result
      ;; go, in the prefix and in the branches, and the rest is valid.
      (when (plusp (length prefix))
        (let* ((broken (st::make-parallel-case
                        (st::sequence-spec case) (st::sequence-size case)
                        (subseq prefix 1) branches))
               (repaired (tc:validate-pinned-value broken context)))
          (true (par-valid-parallel-case-p repaired))
          (true (<= (st:sequence-length repaired) (st:sequence-length broken)))
          (false (tc:pinned-value-less-p broken repaired))))
      ;; With two branches merged into one: validation may move steps
      ;; into the prefix, and it adds none.
      (when (and (>= (length branches) 2)
                 (plusp (length (first branches)))
                 (plusp (length (second branches))))
        (let* ((swapped (st::make-parallel-case
                         (st::sequence-spec case) (st::sequence-size case)
                         prefix
                         (list (sort (concatenate 'simple-vector
                                                  (first branches)
                                                  (second branches))
                                     #'< :key (lambda (step)
                                                (st:var-id (st:step-var step))))
                               (vector))))
               (repaired (tc:validate-pinned-value swapped context)))
          (true (par-valid-parallel-case-p repaired))
          (false (tc:pinned-value-less-p swapped repaired)))))))

;;; Validation of a case whose repair moves steps that use variables.

(st:defmodel par-chain ()
  ((box :initform nil)
   (sealed :initform nil)
   (last :initform nil)))

(st:defcommand par-chain-new (par-chain) ()
  (:pre (null box))
  (:run (list :box))
  (:next :box result))

;;; MARK and SEAL cannot run in parallel: after SEAL the precondition of
;;; MARK is false.  The repair therefore moves a MARK into the prefix, and
;;; MARK uses the result of NEW.
(st:defcommand par-chain-mark (par-chain) ((in box))
  (:pre (and box (not sealed)))
  (:run (list :mark in))
  (:next :last result))

(st:defcommand par-chain-seal (par-chain) ((in box))
  (:pre (and box (not sealed)))
  (:run (list :seal in))
  (:next :sealed t))

(st:defcommand par-chain-open (par-chain) ((in box))
  (:pre (and box sealed))
  (:run (list :open in))
  (:next :sealed nil))

(st:defcommand par-chain-echo (par-chain) ((value last))
  (:pre (and last t))
  (:run value)
  (:next :last result))

(defun par-all-variables-bound-p (case)
  "True when every step of CASE uses only results of the prefix steps
before it and, in a branch, of the steps before it in that branch."
  (flet ((bound-p (steps bound)
           (loop for step across steps
                 always (subsetp (st:variables-of step) bound)
                 do (push (st:var-id (st:step-var step)) bound))))
    (let ((prefix (st:parallel-case-prefix case)))
      (and (bound-p prefix '())
           (every (lambda (branch) (bound-p branch (step-ids prefix)))
                  (st:parallel-case-branches case))))))

(define-test a-step-that-moves-into-the-prefix-keeps-its-variables
  ;; In the order SEAL, MARK the precondition of MARK is false, so MARK
  ;; moves into the prefix.  It uses the result of NEW there, and ECHO,
  ;; which stays in its branch, uses the result of MARK.
  (let* ((box (st:make-var 1))
         (case (par-hand-case 'par-chain '(par-chain-new)
                              `((par-chain-mark :in ,box)
                                (par-chain-echo :value ,(st:make-var 2)))
                              `((par-chain-seal :in ,box))))
         (valid (st::validate-fit-parallel-case case (st::sequence-spec case))))
    (is equal '(1 2) (step-ids (st:parallel-case-prefix valid)))
    (is equal '((3) (4)) (mapcar #'step-ids (st:parallel-case-branches valid)))
    (true (par-all-variables-bound-p valid))
    (true (par-valid-parallel-case-p valid))
    (is eq valid (st::validate-fit-parallel-case valid (st::sequence-spec case)))
    ;; And so it runs, where a case with an unbound variable would be
    ;; reported as an inconsistent model.
    (multiple-value-bind (passed execution)
        (st:run-parallel-commands valid :repeat 2)
      (true passed)
      (is eq :passed (st:parallel-execution-kind execution)))))

(defvar *par-chain-repairs* nil
  "Counts what the property PAR-CHAIN-VALIDATION saw: cases, cases whose
validation moved a step into the prefix, and cases that lost a step.")

(tc:defproperty par-chain-validation
    ((cmds (st:commands 'par-chain))
     (branch-count (gen:integer 2 3))
     (cut (gen:integer 0 8))
     (deal (gen:list (gen:integer 0 2) :min-length 8 :max-length 8))
     (keep (gen:list (gen:integer 0 5) :min-length 60 :max-length 60)))
  ;; What a shrink candidate looks like: a valid sequence with some steps
  ;; deleted, its last steps dealt to branches without regard to what
  ;; they need.
  (let* ((steps (loop for step across (st:sequence-steps cmds)
                      for chance in keep
                      unless (zerop chance)
                        collect step))
         (tail-length (min cut (length steps) (st::tail-limit branch-count)))
         (prefix (butlast steps tail-length))
         (branches (make-list branch-count :initial-element '()))
         (spec (st::sequence-spec cmds)))
    (loop for step in (last steps tail-length)
          for index in deal
          do (push step (nth (mod index branch-count) branches)))
    (let* ((case (st::make-parallel-case spec (st::sequence-size cmds) prefix
                                         (mapcar #'reverse branches)))
           (valid (st::validate-fit-parallel-case case spec)))
      (incf (first *par-chain-repairs*))
      (when (> (st::parallel-case-prefix-length valid) (length prefix))
        (incf (second *par-chain-repairs*)))
      (when (< (st:sequence-length valid) (st:sequence-length case))
        (incf (third *par-chain-repairs*)))
      (and (tc:is (st::sequence-validated valid))
           (tc:is (par-all-variables-bound-p valid))
           (tc:is (par-valid-parallel-case-p valid))
           (tc:is (not (tc:pinned-value-less-p case valid)))
           ;; Validation has nothing to add to its own result.
           (tc:is (eq valid (st::validate-fit-parallel-case valid spec)))))))

(define-test every-validated-case-has-all-its-variables-bound
  (let* ((*par-chain-repairs* (list 0 0 0))
         (result (quiet-check 'par-chain-validation :seed 3 :cases 1500)))
    (true (tc:result-passed-p result))
    ;; The cases that matter were among them: a step moved into the
    ;; prefix, and a step was dropped.
    (destructuring-bind (cases moved dropped) *par-chain-repairs*
      (true (<= 1500 cases))
      (true (< 100 moved))
      (true (< 100 dropped)))))

;;; ------------------------------------------------------------------
;;; The race
;;; ------------------------------------------------------------------

(defun par-race-checks (count seconds)
  "Check the racy dispenser with the seeds from 1 to COUNT, or as many of
them as SECONDS allow; a loaded machine gets through fewer.  Return the
list of (seed result)."
  (loop with start = (get-internal-real-time)
        for seed from 1 to count
        while (or (= seed 1) (< (par-elapsed-since start) seconds))
        collect (list seed (par-check 'par-dispenser-parallel :seed seed
                                                               :shrink-seconds 5))))

(define-test the-dispenser-race-is-found-100-times-in-a-row
  ;; Phase 6: two parallel TAKE calls return the same ticket.  100 runs
  ;; on an idle machine; under load as many as 20 seconds allow, and all
  ;; of those must show the race.
  (par-without-leaked-threads
    (let ((checks (par-race-checks 100 20)))
      (true (>= (length checks) 1))
      (is equal '()
          (loop for (seed result) in checks
                unless (par-race-shown-p result)
                  collect (list seed (par-race-description result)))))))

(define-test the-race-shrinks-to-two-parallel-takes
  ;; Shrinking a race is a matter of chance: a candidate that still has
  ;; the race can pass all its runs when the machine is busy.  At most
  ;; one check in ten, and never more than three, may end above the
  ;; smallest case; on an idle machine none does.
  (par-without-leaked-threads
    (let* ((checks (par-race-checks 40 10))
           (larger (loop for (seed result) in checks
                         unless (equal +par-the-race+
                                       (par-race-description result))
                           collect (list seed (par-race-description result)))))
      (true (<= (length larger) (min 3 (ceiling (length checks) 10))))
      ;; Whatever is left is still that race, with a few commands more.
      (true (every (lambda (entry)
                     (equal '(:falsified (:no-interleaving))
                            (first (second entry))))
                   larger)))))

(define-test the-race-is-found-without-jitter
  (par-without-leaked-threads
    ;; Without jitter nothing varies how the threads meet, so on some
    ;; machines a case can pass every time; the race is found all the
    ;; same, if not always in its smallest form.
    (let ((*par-parallel-options* '(:jitter nil)))
      (is equal '()
          (loop for (seed result) in (par-race-checks 20 10)
                unless (par-race-shown-p result)
                  collect (list seed (par-race-description result)))))
    (let ((*par-parallel-options* '(:jitter 0.0002)))
      (false (tc:result-passed-p
              (par-check 'par-dispenser-parallel :seed 1))))))

(define-test the-race-is-found-with-three-branches
  (let ((result (par-check 'par-dispenser-three-branches :seed 2)))
    (false (tc:result-passed-p result))
    (is equal '(:falsified (:no-interleaving))
        (tc:failure-signature (tc:result-failure result)))
    ;; Two of the three branches suffice for the race; shrinking gets
    ;; there on an idle machine, and close to it on a busy one.
    (true (<= 2 (st:sequence-length (par-minimal-parallel-case result))))
    (is = 3 (length (st:parallel-case-branches
                     (par-minimal-parallel-case result))))))

(define-test the-unchanged-model-passes-sequentially
  ;; The racy dispenser is correct for one thread: the sequential
  ;; property passes, and so does the sequential run of every parallel
  ;; case, which is why the failure above is not a sequential one.
  (true (tc:result-passed-p (par-check 'par-dispenser-sequential :seed 1)))
  (let* ((result (par-check 'par-dispenser-parallel :seed 1))
         (execution (par-minimal-execution result)))
    (is eq :no-interleaving (st:parallel-execution-kind execution))
    (true (st:execution-trace-passed-p
           (st:parallel-execution-sequential-trace execution)))
    (true (st:execution-trace-passed-p
           (st:execute-sequence (par-minimal-parallel-case result))))
    (true (st:execution-trace-passed-p
           (st:execute-sequence (par-original-parallel-case result))))))

(define-test the-locked-dispenser-passes
  (par-without-leaked-threads
    (let ((*par-locked-dispenser* t))
      (true (tc:result-passed-p
             (par-check 'par-dispenser-parallel :seed 1 :cases 150)))
      (true (tc:result-passed-p
             (par-check 'par-dispenser-three-branches :seed 1 :cases 100)))
      (let ((*par-parallel-options* '(:jitter nil :repeat 20)))
        (true (tc:result-passed-p
               (par-check 'par-dispenser-parallel :seed 2 :cases 100)))))))

(define-test the-run-is-marked-nondeterministic
  (let ((result (par-check 'par-dispenser-parallel :seed 1)))
    (false (tc:failure-deterministic-p (tc:result-failure result)))
    (isnt eq :flaky (tc:failure-class (tc:result-failure result)))))

;;; ------------------------------------------------------------------
;;; Repetition, contexts and options
;;; ------------------------------------------------------------------

(defun par-expected-executions (cases repeat sequential-check)
  "How many contexts running CASES costs: for a case with work in two
branches, one sequential run and REPEAT threaded ones; one threaded run
when a single branch has work."
  (loop for case in cases
        for active = (count-if #'plusp (st:parallel-case-branches case)
                               :key #'length)
        sum (+ (if sequential-check 1 0)
               (cond ((>= active 2) repeat)
                     ((= active 1) 1)
                     (sequential-check 0)
                     (t 1)))))

(define-test every-repetition-runs-in-a-context-of-its-own
  (let ((*par-locked-dispenser* t))
    (dolist (options '((:repeat 3) (:repeat 1) ()
                       (:repeat 4 :sequential-check nil)))
      (let* ((*par-setups* 0)
             (*par-cleanups* 0)
             (*par-seen-cases* '())
             (*par-seen-executions* '())
             (*par-parallel-options* options)
             (result (par-check 'par-dispenser-collecting :seed 3 :cases 30)))
        (true (tc:result-passed-p result))
        (is = (tc:result-cases result) (length *par-seen-cases*))
        ;; A threaded run whose branches did not overlap is made again,
        ;; which a loaded machine makes happen now and then.
        (is = (+ (par-expected-executions *par-seen-cases*
                                      (getf options :repeat 10)
                                      (getf options :sequential-check t))
                 (st::parallel-statistics-retried
                  (tc:result-datum result 'st::parallel-statistics)))
            *par-setups*)
        (is = *par-setups* *par-cleanups*)
        ;; A passing case with two busy branches costs 1 + N executions.
        (true (some (lambda (case)
                      (every #'plusp (mapcar #'length
                                             (st:parallel-case-branches case))))
                    *par-seen-cases*))
        (true (every (lambda (execution)
                       (and (st:parallel-execution-passed-p execution)
                            (eq :passed
                                (st:parallel-execution-kind execution))))
                     *par-seen-executions*))))))

(define-test the-jitter-generators-differ-by-repetition-and-branch
  (let ((seeds (loop for repetition from 1 to 3
                     append (loop for branch from 0 to 2
                                  collect (st::jitter-seed 42 repetition
                                                           branch)))))
    (is = 9 (length (remove-duplicates seeds)))
    (true (every (lambda (seed) (typep seed '(unsigned-byte 64))) seeds))
    (is = (st::jitter-seed 42 1 0) (st::jitter-seed 42 1 0))
    (isnt = (st::jitter-seed 42 1 0) (st::jitter-seed 43 1 0))))

;;; Runs that tested no concurrency

(define-test a-run-whose-branches-did-not-overlap-is-recognised
  (flet ((worker (index started finished)
           (let ((worker (st::make-worker index (vector) nil nil)))
             (setf (st::worker-started worker) started
                   (st::worker-finished worker) finished)
             worker)))
    ;; One after the other, in either order.
    (false (st::workers-overlapped-p (list (worker 0 10 20) (worker 1 30 40))))
    (false (st::workers-overlapped-p (list (worker 0 30 40) (worker 1 10 20))))
    ;; At the same time, wholly or in part.
    (true (st::workers-overlapped-p (list (worker 0 10 30) (worker 1 20 40))))
    (true (st::workers-overlapped-p (list (worker 0 10 40) (worker 1 20 30))))
    ;; Two of three suffice; one branch has nothing to overlap with.
    (true (st::workers-overlapped-p
           (list (worker 0 10 20) (worker 1 30 50) (worker 2 40 60))))
    (false (st::workers-overlapped-p
            (list (worker 0 10 20) (worker 1 30 40) (worker 2 50 60))))
    (true (st::workers-overlapped-p (list (worker 0 10 20))))))

(define-test the-run-report-warns-about-discards-and-idle-processors
  (flet ((text (&rest arguments)
           (with-output-to-string (stream)
             (tc:report-run-datum
              'st::parallel-statistics
              (apply #'st::make-parallel-statistics arguments)
              nil
              (make-instance 'tc:terminal-reporter :stream stream)))))
    (false (contains-p "Warning"
                       (text :cases 100 :discarded 5 :runs 1000 :disjoint 500)))
    (true (contains-p "6 of 100 parallel cases (6%) were discarded"
                      (text :cases 100 :discarded 6)))
    (true (contains-p "in 501 of 1000 threaded runs the branches ran one after another"
                      (text :cases 100 :runs 1000 :disjoint 501)))))

(defun par-allocation-measurable-p ()
  "True when a bound on allocation says something about the library: on
SBCL, and unless the compiler policy is restricted.  With a minimum for
SAFETY or DEBUG the compiler boxes 64-bit values that it otherwise keeps
in registers, and code that allocates nothing allocates."
  #+sbcl (null (sb-ext:restrict-compiler-policy))
  #-sbcl nil)

(define-test the-jitter-pauses-allocate-nothing-and-end
  ;; A worker draws right after the barrier; see ST::PREPARE-BRANCH.
  (let ((jitter (st::make-jitter :yield (st::jitter-seed 1 1 0))))
    (true (every (lambda (bits) (typep bits '(unsigned-byte 24)))
                 (loop repeat 1000 collect (st::jitter-draw jitter))))
    ;; The draws differ, and both halves of the yield bit occur.
    (true (< 900 (length (remove-duplicates
                          (loop repeat 1000 collect (st::jitter-draw jitter))))))
    (true (< 300 (loop repeat 1000 count (logbitp 23 (st::jitter-draw jitter)))
             700))
    ;; No allocation: 200,000 draws that made a bignum each would cons
    ;; 3 MB and more.  The count of the implementation is coarse, hence
    ;; the margin.
    (flet ((consed ()
             (let ((before (tc::bytes-consed)))
               (dotimes (i 200000)
                 (st::jitter-spin jitter (logand 15 (st::jitter-draw jitter))))
               (- (tc::bytes-consed) before))))
      (if (par-allocation-measurable-p)
          (true (< (consed) 1000000))
          (skip "Allocation is measured on SBCL with an unrestricted compiler policy."
            (true (< (consed) 1000000)))))
    ;; The spin leaves any 32-bit value in the generator.
    (st::jitter-spin jitter #xFFFFFF)
    (of-type (unsigned-byte 32) (st::jitter-sink jitter))
    (is = #xFFFFFFFF (setf (st::jitter-sink jitter) #xFFFFFFFF))
    ;; Every mode returns.
    (dotimes (i 2000)
      (st::jitter-pause jitter))
    (st::jitter-pause (st::make-jitter nil 0))
    (st::jitter-pause (st::make-jitter 0.00001 7))
    (is = 7 (st::jitter-state (st::make-jitter 0.00001 7)))))

;;; The barrier

(define-test the-barrier-opens-when-the-last-worker-arrives
  ;; A worker that waits reads the barrier in bursts and yields between
  ;; them.  A burst must stay a matter of microseconds: on a machine with
  ;; one processor the other workers arrive only when this one yields.
  (true (<= st::+barrier-spins+ 100000))
  (par-without-leaked-threads
    (flet ((waiter (gate results index)
             (bt:make-thread (lambda ()
                               (setf (svref results index)
                                     (st::await-gate gate))))))
      ;; Two workers wait, far longer than one burst of reads, and are
      ;; still waiting; the third opens the barrier for all.
      (let* ((gate (st::make-gate 3))
             (results (vector nil nil nil))
             (threads (list (waiter gate results 0) (waiter gate results 1))))
        (true (par-wait-until (lambda () (= 2 (st::gate-arrived gate)))))
        (sleep 0.05)
        (is equalp #(nil nil nil) results)
        (is eq :go (st::await-gate gate))
        (mapc #'bt:join-thread threads)
        (is equalp #(:go :go nil) results))
      ;; A run that is cancelled releases its waiting workers, and those
      ;; that arrive later.
      (let* ((gate (st::make-gate 2))
             (results (vector nil))
             (thread (waiter gate results 0)))
        (true (par-wait-until (lambda () (= 1 (st::gate-arrived gate)))))
        (st::cancel-gate gate)
        (bt:join-thread thread)
        (is equalp #(:abort) results)
        (is eq :abort (st::await-gate gate))))))

;;; The context in workers

(defvar *par-worker-special* :global)
(defvar *par-worker-observations* '())
(defvar *par-worker-lock* (bt:make-lock "worker observations"))

(defclass par-lookout (st:model) ())
(defclass par-probe-look (st:command) ())
(st:register-command 'par-lookout 'par-probe-look)

(defmethod st:setup ((model par-lookout) state)
  (declare (ignore state))
  (list :probe-context))

(defmethod st:call-in-worker ((context cons) function)
  (let ((*par-worker-special* :rebound))
    (funcall function)))

(defmethod st:execute ((command par-probe-look) context)
  (bt:with-lock-held (*par-worker-lock*)
    (push (list (par-worker-thread-p)
                (and (boundp 'st:*context*) (eq context st:*context*))
                *par-worker-special*)
          *par-worker-observations*))
  :seen)

(tc:defproperty par-probe-parallel ((cmds (st:parallel-commands 'par-lookout)))
  (st:run-parallel-commands cmds :repeat 2))

(define-test workers-run-inside-call-in-worker-with-the-context-bound
  (par-without-leaked-threads
    ;; Workers see global values only, so the list is set, not bound.
    (setf *par-worker-observations* '())
    (let ((*par-main-thread* (bt:current-thread)))
      (true (tc:result-passed-p (par-check 'par-probe-parallel :seed 1 :cases 40)))
      ;; In a worker: the context is bound and CALL-IN-WORKER wraps the
      ;; call.  In the property's thread, for the prefix and the
      ;; sequential run: the context is bound, and nothing is rebound.
      (true (member '(t t :rebound) *par-worker-observations* :test #'equal))
      (true (member '(nil t :global) *par-worker-observations* :test #'equal))
      (is = 2 (length (remove-duplicates *par-worker-observations*
                                         :test #'equal))))))

;;; ------------------------------------------------------------------
;;; A sequential bug
;;; ------------------------------------------------------------------

(defclass par-skipping-dispenser (dispenser:locked-dispenser) ()
  (:documentation "Hands out 1, 2, 4: wrong for one thread already."))

(defmethod par-take-from ((system par-skipping-dispenser))
  (let ((ticket (dispenser:take-ticket system)))
    (if (= ticket 3)
        (dispenser:take-ticket system)
        ticket)))

(defclass par-skipping-tickets (par-tickets) ())

(defmethod st:setup ((model par-skipping-tickets) state)
  (declare (ignore state))
  (make-instance 'par-skipping-dispenser))

(tc:defproperty par-skipping-parallel
    ((cmds (st:parallel-commands 'par-skipping-tickets)))
  (st:run-parallel-commands cmds))

(define-test a-sequential-bug-fails-without-concurrency
  (par-without-leaked-threads
    (let* ((result (par-check 'par-skipping-parallel :seed 1))
           (failure (tc:result-failure result))
           (case (par-minimal-parallel-case result))
           (execution (par-minimal-execution result))
           (text (report-text failure)))
      (false (tc:result-passed-p result))
      ;; The signature is the sequential one, not NO-INTERLEAVING.
      (is equal '(:falsified (:postcondition par-d-take))
          (tc:failure-signature failure))
      ;; It shrinks to three TAKEs in the prefix and empty branches.
      (is equal '(par-d-take par-d-take par-d-take) (command-names case))
      (is = 3 (length (st:parallel-case-prefix case)))
      (is equal '(() ()) (par-branch-names case))
      ;; The observation is the trace of the sequential run.
      (is eq :sequential (st:parallel-execution-kind execution))
      (is eq :postcondition
          (st:trace-entry-verdict
           (st:execution-trace-failure
            (st:parallel-execution-sequential-trace execution))))
      ;; No thread was started.
      (is = 0 (st:parallel-execution-repetition execution))
      (is equal '() (par-branch-results execution))
      ;; The report.
      (true (contains-p "falsified: postcondition of PAR-D-TAKE" text))
      (true (contains-p "fails without concurrency" text))
      (true (contains-p "(par-d-take)" text))
      (true (contains-p "; => 4   ✗ postcondition" text))
      (true (contains-p "expected: 3" text))
      (true (contains-p "actual:   4" text))
      (false (contains-p "no valid interleaving" text))
      (true (contains-p " → 3 commands" text)))))

;;; ------------------------------------------------------------------
;;; Postconditions with assertions
;;; ------------------------------------------------------------------

;;; Two parallel TAKE calls, always the same case, so that what these
;;; tests see does not depend on what a run happens to generate.

(tc:defproperty par-twin-takes ((n (gen:integer 0 5)))
  n
  (multiple-value-bind (passed execution)
      (st:run-parallel-commands
       (par-hand-case 'par-tickets '() '(par-d-take) '(par-d-take))
       :repeat 1)
    (push execution *par-seen-executions*)
    passed))

(define-test rejected-interleavings-add-nothing-to-the-report
  ;; On the way to a valid order the search evaluates postconditions
  ;; that are false; their TC:IS= records stay in the rejections.  The
  ;; search tries branch 1 first, so every run in which branch 2 took
  ;; the first ticket has such a rejection.
  (let ((*par-locked-dispenser* t)
        (*par-seen-executions* '()))
    (let ((result (par-check 'par-twin-takes :seed 4 :cases 300)))
      (true (tc:result-passed-p result))
      (let ((with-rejections
              (remove-if-not #'st:parallel-execution-rejections
                             *par-seen-executions*)))
        (true (plusp (length with-rejections)))
        (true (every #'st:parallel-execution-passed-p with-rejections))
        (true (every (lambda (execution)
                       (every (lambda (rejection)
                                (and (eq :postcondition
                                         (st:rejection-reason rejection))
                                     (st:rejection-records rejection)))
                              (st:parallel-execution-rejections execution)))
                     with-rejections)))))
  ;; In a failing case the false assertions of the rejected orders are
  ;; in the rejections, and the case holds one failed assertion: the
  ;; verdict.
  (let* ((*par-seen-executions* '())
         (result (par-check 'par-twin-takes :seed 1 :cases 2000 :shrink nil))
         (failure (tc:result-failure result))
         (observation (tc:failure-minimal-observation failure))
         (execution (first *par-seen-executions*))
         (text (with-output-to-string (stream)
                 (st::write-parallel-report
                  (st:parallel-execution-case execution) execution stream))))
    (false (tc:result-passed-p result))
    (is = 1 (length (tc:observation-failures observation)))
    (is eq 'st:run-parallel-commands
        (tc:assertion-record-operator
         (first (tc:observation-failures observation))))
    (is = 2 (length (st:parallel-execution-rejections execution)))
    (true (every #'st:rejection-records
                 (st:parallel-execution-rejections execution)))
    ;; The report shows them under the rejected orders only.
    (is = 2 (loop with start = 0
                  for position = (search "expected: 2" text :start2 start)
                  while position
                  count t
                  do (setf start (1+ position))))))

;;; ------------------------------------------------------------------
;;; The parallel report
;;; ------------------------------------------------------------------

(define-test the-report-of-a-race
  ;; The same case every time, unshrunk, so that the text is the same
  ;; whatever the machine is doing.
  (let* ((*par-seen-executions* '())
         (result (par-check 'par-twin-takes :seed 1 :cases 2000 :shrink nil))
         (failure (tc:result-failure result))
         (text (report-text failure)))
    (true (contains-p "✗ PAR-TWIN-TAKES failed: no valid interleaving after"
                      text))
    (true (contains-p "prefix:" text))
    (true (contains-p "branch 1" text))
    (true (contains-p "branch 2" text))
    (true (contains-p "(par-d-take)" text))
    (true (contains-p "=> 1" text))
    (true (contains-p "no valid interleaving" text))
    (true (contains-p "closest attempted orders" text))
    (true (contains-p "✗ postcondition" text))
    (true (contains-p "expected: 2" text))
    (true (contains-p "actual:   1" text))
    (true (contains-p "model before PAR-D-TAKE: #<PAR-TICKETS :last 1>" text))
    (false (contains-p "fails without concurrency" text))
    (true (contains-p "(tc:recheck 'test.check.stateful.tests::par-twin-takes)"
                      text))
    ;; The report of a run of generated cases ends with the
    ;; command-frequency table.
    (let ((text (report-text (par-check 'par-dispenser-parallel :seed 1))))
      (true (contains-p "commands: " text))
      (true (contains-p "% PAR-D-TAKE" text)))))

(define-test the-report-shows-prefix-and-branches
  ;; A case made by hand, with a prefix and two branches of unequal
  ;; length, run once against the locked dispenser.
  (let* ((*par-locked-dispenser* t)
         (execution
           (let* ((spec (st::make-commands-spec 'par-tickets))
                  (steps (list (make-test-step 1 'par-d-take)
                               (make-test-step 2 'par-d-take)
                               (make-test-step 3 'par-d-reset)
                               (make-test-step 4 'par-d-take)))
                  (case (st::make-parallel-case
                         spec 10 (subseq steps 0 1)
                         (list (list (second steps) (third steps))
                               (list (fourth steps))))))
             (nth-value 1 (st:run-parallel-commands case :repeat 1))))
         (text (with-output-to-string (stream)
                 (st::write-parallel-report
                  (st:parallel-execution-case execution) execution stream))))
    (true (st:parallel-execution-passed-p execution))
    (is equal '(1) (map 'list #'st:trace-entry-result
                        (st:execution-trace-entries
                         (st:parallel-execution-prefix-trace execution))))
    (true (contains-p "prefix:" text))
    (true (contains-p "(par-d-take)" text))
    (true (contains-p "branch 1" text))
    (true (contains-p "(par-d-reset)" text))
    (true (contains-p "│" text))))

;;; ------------------------------------------------------------------
;;; Shrinking a race past a sequential bug
;;; ------------------------------------------------------------------

;;; A dispenser that must be armed: unarmed, its second TAKE is wrong
;;; when the property's own thread makes it, that is in a sequential run.
;;; Armed, it only has the race.  The model knows nothing of this, so
;;; deleting ARM from a failing race gives a case that fails sequentially.

(defclass par-fussy-dispenser (dispenser:dispenser)
  ((armed :initform nil :accessor par-armedp)
   (par-takes :initform 0 :accessor par-takes)))

(defmethod par-take-from ((system par-fussy-dispenser))
  (let ((ticket (dispenser:take-ticket system)))
    (if (and (not (par-worker-thread-p))
             (not (par-armedp system))
             (= 2 (incf (par-takes system))))
        -1
        ticket)))

(defclass par-fussy-tickets (par-tickets)
  ((armed :initarg :armed :initform nil :reader par-fussy-armed)))

(defclass par-d-arm (st:command) ())
(st:register-command 'par-fussy-tickets 'par-d-arm)
(st:unregister-command 'par-fussy-tickets 'par-d-reset)

(defmethod st:weight ((state par-fussy-tickets) (command par-d-arm))
  ;; Nearly every case starts by arming.
  (if (par-fussy-armed state) 0 100000))

(defmethod st:setup ((model par-fussy-tickets) state)
  (declare (ignore state))
  (make-instance 'par-fussy-dispenser))

(defmethod st:execute ((command par-d-arm) context)
  (setf (par-armedp context) t)
  :armed)

(defmethod st:next-state ((state par-fussy-tickets) (command par-d-arm) result)
  (declare (ignore result))
  (st:update state :armed t))

(tc:defproperty par-fussy-parallel ((cmds (st:parallel-commands 'par-fussy-tickets)))
  (st:run-parallel-commands cmds))

(define-test shrinking-a-race-keeps-out-sequential-failures
  (par-without-leaked-threads
    (dolist (seed '(1 2 3 4 5))
      (let* ((*par-main-thread* (bt:current-thread))
             (result (par-check 'par-fussy-parallel :seed seed))
             (failure (tc:result-failure result))
             (case (par-minimal-parallel-case result)))
        (false (tc:result-passed-p result))
        ;; The race is the failure, and ARM stays: without it the case
        ;; fails its sequential run, which is another failure.
        (is equal '(:falsified (:no-interleaving))
            (tc:failure-signature failure))
        (true (member 'par-d-arm (command-names case)))
        (true (every (lambda (branch) (member 'par-d-take branch))
                     (par-branch-names case)))
        (true (st:execution-trace-passed-p (st:execute-sequence case)))
        ;; The candidate without ARM is listed as a secondary failure.
        (let ((secondary (find '(:falsified (:postcondition par-d-take))
                               (tc:failure-secondary-failures failure)
                               :key #'tc:secondary-failure-signature
                               :test #'equal)))
          (true secondary)
          (when secondary
            (let ((execution
                    (tc:observation-note
                     (tc:secondary-failure-observation secondary)
                     (par-parallel-case-of
                      (tc:secondary-failure-case secondary)))))
              (is eq :sequential (st:parallel-execution-kind execution))
              (false (member 'par-d-arm
                             (command-names
                              (par-parallel-case-of
                               (tc:secondary-failure-case secondary)))))))
          (true (contains-p "fails without concurrency"
                            (report-text failure))))))))

;;; ------------------------------------------------------------------
;;; The key-value store
;;; ------------------------------------------------------------------

(defclass par-store (st:model)
  ;; An alist sorted by key, so that equal contents are equal states.
  ((entries :initarg :entries :initform '() :reader par-store-entries)))

(defun par-entry-value (state key)
  (cdr (assoc key (par-store-entries state))))

(defun par-entries-with (state key value)
  (st:update state
             ;; SORT is destructive: the old state keeps its own list.
             :entries (sort (acons key value
                                   (remove key (copy-list
                                                (par-store-entries state))
                                           :key #'car))
                            #'string< :key #'car)))

(defun par-entries-without (state key)
  (st:update state :entries (remove key (par-store-entries state) :key #'car)))

(defclass par-s-put (st:command) ((key :initarg :key :reader par-arg-key)
                              (value :initarg :value :reader par-arg-value)))
(defclass par-s-get (st:command) ((key :initarg :key :reader par-arg-key)))
(defclass par-s-increment (st:command) ((key :initarg :key :reader par-arg-key)))
(defclass par-s-delete (st:command) ((key :initarg :key :reader par-arg-key)))

(st:register-command 'par-store 'par-s-put :weight 2)
(st:register-command 'par-store 'par-s-get :weight 2)
(st:register-command 'par-store 'par-s-increment :weight 3)
(st:register-command 'par-store 'par-s-delete)

(defun par-key-generator ()
  (gen:element '(:a :b)))

(defmethod st:arguments ((state par-store) (command par-s-put))
  (list :key (par-key-generator) :value (gen:integer 0 3)))

(defmethod st:arguments ((state par-store) (command par-s-get))
  (list :key (par-key-generator)))

(defmethod st:arguments ((state par-store) (command par-s-increment))
  (list :key (par-key-generator)))

(defmethod st:arguments ((state par-store) (command par-s-delete))
  (list :key (par-key-generator)))

(defmethod st:setup ((model par-store) state)
  (declare (ignore state))
  (kv:make-kv-store :atomic *par-atomic-store*))

(defmethod st:execute ((command par-s-put) context)
  (kv:kv-put context (par-arg-key command) (par-arg-value command)))

(defmethod st:execute ((command par-s-get) context)
  (kv:kv-get context (par-arg-key command)))

(defmethod st:execute ((command par-s-increment) context)
  (kv:kv-increment context (par-arg-key command)))

(defmethod st:execute ((command par-s-delete) context)
  (kv:kv-delete context (par-arg-key command)))

(defmethod st:next-state ((state par-store) (command par-s-put) result)
  (declare (ignore result))
  (par-entries-with state (par-arg-key command) (par-arg-value command)))

(defmethod st:postcondition and ((state par-store) (command par-s-get) result)
  (tc:is= (par-entry-value state (par-arg-key command)) result))

(defmethod st:next-state ((state par-store) (command par-s-increment) result)
  (declare (ignore result))
  (par-entries-with state (par-arg-key command)
              (1+ (or (par-entry-value state (par-arg-key command)) 0))))

(defmethod st:postcondition and ((state par-store) (command par-s-increment) result)
  (tc:is= (1+ (or (par-entry-value state (par-arg-key command)) 0)) result))

;; Only a key that is there can be deleted: two branches conflict when
;; both delete it, and generation repairs such a case.
(defmethod st:precondition and ((state par-store) (command par-s-delete))
  (and (assoc (par-arg-key command) (par-store-entries state)) t))

(defmethod st:next-state ((state par-store) (command par-s-delete) result)
  (declare (ignore result))
  (par-entries-without state (par-arg-key command)))

(defmethod st:postcondition and ((state par-store) (command par-s-delete) result)
  (tc:is result))

(tc:defproperty par-kv-parallel ((cmds (st:parallel-commands 'par-store)))
  (apply #'st:run-parallel-commands cmds *par-parallel-options*))

(tc:defproperty par-kv-sequential ((cmds (st:commands 'par-store)))
  (st:run-commands cmds))

(define-test the-lost-update-of-the-key-value-store-is-found
  (par-without-leaked-threads
    (true (tc:result-passed-p (par-check 'par-kv-sequential :seed 1)))
    (dolist (seed '(1 2 3))
      (let* ((result (par-check 'par-kv-parallel :seed seed :cases 300))
             (failure (tc:result-failure result)))
        (false (tc:result-passed-p result))
        (is equal '(:falsified (:no-interleaving))
            (tc:failure-signature failure))
        ;; An increment raced with another command on its key: with a
        ;; second increment, of which one is lost, or with a delete or a
        ;; put that it overwrites.
        (let ((case (par-minimal-parallel-case result)))
          (true (find 'par-s-increment (apply #'append (par-branch-names case))))
          (true (every #'plusp (mapcar #'length (par-branch-names case)))))))
    ;; The plainest of these: two increments, one result.
    ;; (As many seeds as 15 seconds allow; a machine too busy to get
    ;; through five of them is excused.)
    (true (loop with start = (get-internal-real-time)
                for seed from 1 to 30
                for result = (if (< (par-elapsed-since start) 15)
                                 (par-check 'par-kv-parallel :seed seed
                                                             :cases 300
                                                             :shrink-seconds 5)
                                 (return (< seed 6)))
                  thereis (and (equal '((par-s-increment) (par-s-increment))
                                      (par-branch-names
                                       (par-minimal-parallel-case result)))
                               (equal '((1) (1))
                                      (par-branch-results
                                       (par-minimal-execution result))))))
    (let ((*par-atomic-store* t))
      (true (tc:result-passed-p
             (par-check 'par-kv-parallel :seed 1 :cases 150))))))

;;; ------------------------------------------------------------------
;;; The failure database
;;; ------------------------------------------------------------------

(define-test a-parallel-failure-is-saved-and-replayed
  (with-temporary-database ()
    (let* ((first-run (database-check 'par-dispenser-parallel :seed 1))
           (text (entry-file-text)))
      (true (par-race-shown-p first-run))
      (true (contains-p ":PARALLEL-COMMANDS" text))
      (true (contains-p "PAR-D-TAKE" text))
      (let ((result (database-recheck 'par-dispenser-parallel)))
        (is equal '(:fails) (tc:result-entry-statuses result))
        (true (par-race-shown-p result)))
      ;; With the lock the saved case passes each of its replays.
      (let* ((*par-locked-dispenser* t)
             (result (database-recheck 'par-dispenser-parallel :repeat 5)))
        (is equal '(:did-not-reproduce) (tc:result-entry-statuses result))))))

;;; A system that fails once, and never again.

(defvar *par-glitch* nil
  "True until the glitching dispenser has handed out one wrong ticket.")

(defclass par-glitching-dispenser (dispenser:locked-dispenser) ())

(defmethod par-take-from ((system par-glitching-dispenser))
  (let ((ticket (dispenser:take-ticket system)))
    (cond ((and *par-glitch* (par-worker-thread-p))
           (setf *par-glitch* nil)
           (+ ticket 100))
          (t ticket))))

(defclass par-glitching-tickets (par-tickets) ())

(defmethod st:setup ((model par-glitching-tickets) state)
  (declare (ignore state))
  (make-instance 'par-glitching-dispenser))

(tc:defproperty par-glitching-parallel
    ((cmds (st:parallel-commands 'par-glitching-tickets)))
  (st:run-parallel-commands cmds :repeat 2))

(define-test a-failure-that-does-not-reproduce-is-reported-in-full
  (with-temporary-database ()
    (unwind-protect
         (let ((*par-main-thread* (bt:current-thread)))
           (setf *par-glitch* t)
           (let* ((result (database-check 'par-glitching-parallel :seed 1))
                  (failure (tc:result-failure result))
                  (text (report-text failure)))
             (false (tc:result-passed-p result))
             (false *par-glitch*)
             ;; No attempt of the shrinker failed again: the case is the
             ;; one that was generated, and it is not called flaky.
             (is equal '(:falsified (:no-interleaving))
                 (tc:failure-signature failure))
             (isnt eq :flaky (tc:failure-class failure))
             (is = 0 (tc:failure-shrink-accepted failure))
             (true (tc:pinned-value-equal (par-original-parallel-case result)
                                          (par-minimal-parallel-case result)))
             ;; The report is complete all the same, from the observation.
             (is eq :no-interleaving
                 (st:parallel-execution-kind (par-minimal-execution result)))
             (true (contains-p "no valid interleaving" text))
             (true (contains-p "branch 1" text))
             (true (contains-p "closest attempted orders" text))
             (true (contains-p "=> 10" text))
             (true (contains-p "✗ postcondition" text))
             ;; RECHECK replays the saved case, which now passes.
             (let* ((recheck (tc:recheck 'par-glitching-parallel :repeat 3
                                                             :reporter nil))
                    (recheck-text (report-text recheck)))
               (is equal '(:did-not-reproduce)
                   (tc:result-entry-statuses recheck))
               (true (contains-p "did not reproduce" recheck-text))
               ;; And shows the report that was saved with the failure.
               (true (contains-p "no valid interleaving" recheck-text)))))
      (setf *par-glitch* nil))))

;;; ------------------------------------------------------------------
;;; Timeouts and errors in workers
;;; ------------------------------------------------------------------

(defvar *par-gate-open* t
  "False while the command PAR-DOZE of a worker thread must not return.")

(defvar *par-failing-cleanup* nil
  "Whether the cleanup of a context with a hanging thread signals.")

(defvar *par-hanging* nil
  "True once a PAR-DOZE has begun to hang in a worker thread.")

(defclass par-dozer (st:model) ())
(defclass par-doze (st:command) ())
(defclass par-tick-tock (st:command) ())
(st:register-command 'par-dozer 'par-doze)
(st:register-command 'par-dozer 'par-tick-tock)

(defmethod st:setup ((model par-dozer) state)
  (declare (ignore state))
  (incf *par-setups*)
  :sleeper)

(defmethod st:cleanup ((model par-dozer) context)
  (declare (ignore context))
  (incf *par-cleanups*)
  (when (and *par-failing-cleanup* *par-hanging*)
    (error "The cleanup failed.")))

(defmethod st:execute ((command par-doze) context)
  (declare (ignore context))
  (when (and (par-worker-thread-p) (not *par-gate-open*))
    (setf *par-hanging* t)
    ;; Never longer than ten seconds, whatever the test does.
    (par-wait-until (lambda () *par-gate-open*) 10))
  :rested)

(defvar *par-ticks* 0
  "How often PAR-TICK-TOCK ran; set, never bound, since workers count.")

(defvar *par-ticks-lock* (bt:make-lock "ticks"))

(defmethod st:execute ((command par-tick-tock) context)
  (declare (ignore context))
  (bt:with-lock-held (*par-ticks-lock*)
    (incf *par-ticks*))
  :tock)

(defvar *par-sleeper-bodies* 0)

(tc:defproperty par-sleeper-parallel ((cmds (st:parallel-commands 'par-dozer)))
  (incf *par-sleeper-bodies*)
  (st:run-parallel-commands cmds :repeat 2 :timeout 0.2))

(define-test a-branch-that-does-not-finish-is-a-timeout
  (dolist (*par-failing-cleanup* '(nil t))
    (let ((threads (bt:all-threads))
          (*par-main-thread* (bt:current-thread))
          (*par-setups* 0)
          (*par-cleanups* 0)
          (*par-sleeper-bodies* 0))
      (unwind-protect
           (progn
             (setf *par-gate-open* nil
                   *par-hanging* nil)
             (let* ((start (get-internal-real-time))
                    (result (par-check 'par-sleeper-parallel :seed 1))
                    (seconds (/ (- (get-internal-real-time) start)
                                internal-time-units-per-second))
                    (failure (tc:result-failure result)))
               (false (tc:result-passed-p result))
               ;; The main thread gave up at the deadline.
               (true (< seconds 5))
               (is eq :timeout (tc:failure-class failure))
               (is equal '(:timeout (:branch-timeout))
                   (tc:failure-signature failure))
               ;; The case is reported as it was, without shrinking, and
               ;; the run ended there: the body ran for the cases before
               ;; it and for this one, and never again.
               (is = 0 (tc:failure-shrink-attempts failure))
               (is = (1+ (tc:result-cases result)) *par-sleeper-bodies*)
               ;; The context was cleaned up, an error there ignored.
               (is = *par-setups* *par-cleanups*)
               (let ((execution (par-minimal-execution result))
                     (text (report-text failure)))
                 (is eq :branch-timeout
                     (st:parallel-execution-kind execution))
                 (false (st:parallel-execution-passed-p execution))
                 (true (contains-p "timed out: a parallel branch did not finish"
                                   text))
                 (true (contains-p "did not finish" text))
                 (true (contains-p "(par-doze)" text))
                 (true (contains-p "abandoned" text)))
               ;; The thread was abandoned, not destroyed.
               (true (st:abandoned-threads))
               (true (every #'bt:thread-alive-p (st:abandoned-threads)))))
        (setf *par-gate-open* t
              *par-hanging* nil))
      ;; Once the system lets go, the abandoned threads end by themselves.
      (true (par-wait-until
             (lambda ()
               (and (null (st:abandoned-threads))
                    (null (set-difference
                           (remove-if-not #'bt:thread-alive-p (bt:all-threads))
                           threads)))))))))

(define-test a-case-that-finishes-in-time-is-no-timeout
  (par-without-leaked-threads
    (let ((*par-main-thread* (bt:current-thread)))
      (setf *par-gate-open* t)
      (true (tc:result-passed-p
             (par-check 'par-sleeper-parallel :seed 1 :cases 30))))))

;;; A command that signals in a worker only.

(defclass par-grumbler (st:model) ())
(defclass par-grumble (st:command) ())
(st:register-command 'par-grumbler 'par-grumble)

(defmethod st:execute ((command par-grumble) context)
  (declare (ignore context))
  (when (par-worker-thread-p)
    (error "Not in a thread, please."))
  :fine)

(tc:defproperty par-grumbler-parallel ((cmds (st:parallel-commands 'par-grumbler)))
  (st:run-parallel-commands cmds :repeat 2))

(define-test a-command-that-signals-in-a-worker-fails-the-case
  (par-without-leaked-threads
    (let* ((*par-main-thread* (bt:current-thread))
           (result (par-check 'par-grumbler-parallel :seed 1))
           (failure (tc:result-failure result))
           (execution (par-minimal-execution result))
           (text (report-text failure)))
      (false (tc:result-passed-p result))
      ;; No order explains a condition the model does not expect.
      (is equal '(:falsified (:no-interleaving))
          (tc:failure-signature failure))
      (is = 1 (st:sequence-length (par-minimal-parallel-case result)))
      (true (st:signalled-p
             (first (find-if #'identity (par-branch-results execution)))))
      (true (contains-p "✗ signalled" text))
      (true (contains-p "SIMPLE-ERROR" text)))))

;;; A CALL-IN-WORKER that signals.

(defvar *par-worker-refuses* nil)

(defclass par-refuser (st:model) ())
(defclass par-loaf (st:command) ())
(st:register-command 'par-refuser 'par-loaf)

(defstruct par-refuser-context)

(defmethod st:setup ((model par-refuser) state)
  (declare (ignore state))
  (make-par-refuser-context))

(defmethod st:call-in-worker ((context par-refuser-context) function)
  (when *par-worker-refuses*
    (error 'program-error))
  (funcall function))

(defmethod st:execute ((command par-loaf) context)
  (declare (ignore context))
  :idle)

(tc:defproperty par-refuser-parallel ((cmds (st:parallel-commands 'par-refuser)))
  (st:run-parallel-commands cmds :repeat 2 :timeout 5))

(define-test an-error-in-call-in-worker-fails-the-case-and-hangs-nothing
  (par-without-leaked-threads
    (unwind-protect
         (progn
           (setf *par-worker-refuses* t)
           (let* ((start (get-internal-real-time))
                  (result (par-check 'par-refuser-parallel :seed 1))
                  (seconds (/ (- (get-internal-real-time) start)
                              internal-time-units-per-second)))
             (false (tc:result-passed-p result))
             (true (< seconds 4))
             (is equal '(:signalled program-error)
                 (tc:failure-signature (tc:result-failure result)))))
      (setf *par-worker-refuses* nil))
    (true (tc:result-passed-p (par-check 'par-refuser-parallel :seed 1
                                                             :cases 30)))))

;;; ------------------------------------------------------------------
;;; Misuse
;;; ------------------------------------------------------------------

(define-test run-parallel-commands-wants-a-parallel-case
  (fail (st:run-parallel-commands
         (gen:generate (st:commands 'par-tickets) :size 5 :seed 1)))
  (true (tc:assertion-operator-p 'st:run-parallel-commands)))

(define-test a-parallel-case-runs-outside-a-property
  ;; At the REPL: no case is running, so nothing is recorded.
  (let* ((spec (st::make-commands-spec 'par-tickets))
         (case (st::make-parallel-case
                spec 10 '()
                (list (list (make-test-step 1 'par-d-take))
                      (list (make-test-step 2 'par-d-take))))))
    (let ((*par-locked-dispenser* t))
      (multiple-value-bind (passed execution)
          (st:run-parallel-commands case :repeat 3)
        (true passed)
        (is equal '(1 2) (sort (apply #'append (par-branch-results execution))
                               #'<))))
    (true (loop repeat 50
                  thereis (not (st:run-parallel-commands case :repeat 20))))))

;;; ------------------------------------------------------------------
;;; Callouts in branches (5.8)
;;; ------------------------------------------------------------------

;;; The model EXCHANGE-MODEL of mock-tests.lisp: QUOTE-RATE calls the
;;; global function FETCH-RATE, which each step mocks with its own answer.

(tc:defproperty par-exchange-parallel
    ((cmds (st:parallel-commands 'exchange-model :only '(quote-rate))))
  (push cmds *par-seen-cases*)
  (st:run-parallel-commands cmds :repeat 5))

(define-test callout-answers-are-served-per-thread-in-a-parallel-run
  (par-without-leaked-threads
    (let* ((original (fdefinition 'fetch-rate))
           (*par-seen-cases* '())
           (result (par-check 'par-exchange-parallel :seed 1 :cases 60)))
      ;; Each branch command got the answer of its own step, whatever the
      ;; other branch was doing, and the function is back in place.
      (true (tc:result-passed-p result))
      (true (some (lambda (case)
                    (every #'plusp (mapcar #'length
                                           (st:parallel-case-branches case))))
                  *par-seen-cases*))
      (is eq original (fdefinition 'fetch-rate)))))


;;; ------------------------------------------------------------------
;;; A model that signals during generation
;;; ------------------------------------------------------------------

(defclass par-brittle (st:model)
  ((count :initarg :count :initform 0 :reader par-brittle-count)))

(defclass par-crack (st:command) ())
(st:register-command 'par-brittle 'par-crack)

(defmethod st:execute ((command par-crack) context)
  (declare (ignore context))
  :cracked)

(defmethod st:next-state ((state par-brittle) (command par-crack) result)
  (declare (ignore result))
  (when (= 2 (par-brittle-count state))
    (error "The model cannot count to three."))
  (st:update state :count (1+ (par-brittle-count state))))

(tc:defproperty par-brittle-parallel
    ((cmds (st:parallel-commands 'par-brittle)))
  (st:run-parallel-commands cmds :sequential-check nil))

(define-test a-fault-of-the-model-during-generation-is-a-specification-error
  (par-without-leaked-threads
    (let* ((result (par-check 'par-brittle-parallel :seed 1))
           (failure (tc:result-failure result))
           (case (par-original-parallel-case result)))
      (false (tc:result-passed-p result))
      ;; Not flaky: the case is pinned, with its fault, and its sequential
      ;; run reports the fault although the check was turned off.
      (isnt eq :flaky (tc:failure-class failure))
      (is eq :specification-error
          (first (second (tc:failure-signature failure))))
      (true (st:sequence-fault case))
      ;; It is not saved as data: regenerating it meets the fault again.
      (is equal '(nil nil)
          (multiple-value-list (tc:pinned-value-data-form case)))
      (is equal '(() ()) (par-branch-names case))
      (is eq :sequential
          (st:parallel-execution-kind (par-minimal-execution result)))
      (true (contains-p "The model cannot count to three."
                        (report-text failure))))))

;;; Shrinking a case that carries a fault of the model.

(st:defmodel par-prying ()
  ((count :initform 0)))

(st:defcommand par-pry-step (par-prying) ((x (gen:integer 0 100)))
  (:weight 10)
  (:run x)
  (:next :count (1+ count)))

;;; The model inspects a result, which is a variable when a case is
;;; generated: a specification error.
(st:defcommand par-pry-open (par-prying) ()
  (:pre (> count 3))
  (:run 1)
  (:next :count (+ 1 result)))

(tc:defproperty par-prying-sequential ((cmds (st:commands 'par-prying)))
  (st:run-commands cmds))

(tc:defproperty par-prying-parallel ((cmds (st:parallel-commands 'par-prying)))
  (st:run-parallel-commands cmds))

(define-test a-parallel-case-with-a-fault-of-the-model-shrinks
  (par-without-leaked-threads
    (let* ((sequential (par-check 'par-prying-sequential :seed 7))
           (parallel (par-check 'par-prying-parallel :seed 7))
           (failure (tc:result-failure parallel))
           (original (par-original-parallel-case parallel))
           (minimal (par-minimal-parallel-case parallel)))
      (false (tc:result-passed-p parallel))
      (is equal (tc:failure-signature (tc:result-failure sequential))
          (tc:failure-signature failure))
      (is eq :specification-error (first (second (tc:failure-signature failure))))
      ;; The case was longer than it had to be, and is no longer: four
      ;; steps make the precondition of OPEN true, with the smallest
      ;; arguments.  The sequential shrinker gets as far.
      (true (< 5 (st:sequence-length original)))
      (is equal (calls (minimal-sequence sequential)) (calls minimal))
      (is equal '((par-pry-step 0) (par-pry-step 0) (par-pry-step 0)
                  (par-pry-step 0) (par-pry-open))
          (calls minimal))
      ;; It still carries a fault, at its last step, and has no branches.
      (true (st:sequence-fault minimal))
      (is eq (svref (st:sequence-steps minimal) 4)
          (st:sequence-fault-step minimal))
      (is equal '(() ()) (par-branch-names minimal))
      (is eq :sequential
          (st:parallel-execution-kind (par-minimal-execution parallel))))))

;;; A fault that only the interleaving check meets: the precondition of
;;; FIRE signals in the order that has it before ARM, an order in which no
;;; sequence is generated.  The case carries it without a faulty step.  A
;;; candidate without ARM meets the fault in its sequential validation,
;;; and is the smaller case with the same failure.

(st:defmodel par-fuse ()
  ((armed :initform nil)
   (noise :initform 0)))

(st:defcommand par-fuse-hum (par-fuse) ((x (gen:integer 0 100)))
  (:weight 3)
  (:run x)
  (:next :noise (1+ noise)))

(st:defcommand par-fuse-arm (par-fuse) ()
  (:pre (not armed))
  (:run :armed)
  (:next :armed t))

(st:defcommand par-fuse-fire (par-fuse) ()
  (:weight (if armed 1 0))
  (:pre (or armed (error "The fuse is not armed.")))
  (:run :fired))

(tc:defproperty par-fuse-parallel ((cmds (st:parallel-commands 'par-fuse)))
  (st:run-parallel-commands cmds))

(define-test a-fault-met-in-the-interleaving-check-shrinks
  (par-without-leaked-threads
    (let* ((result (par-check 'par-fuse-parallel :seed 7))
           (failure (tc:result-failure result))
           (original (par-original-parallel-case result))
           (minimal (par-minimal-parallel-case result)))
      (false (tc:result-passed-p result))
      (is eq :specification-error (first (second (tc:failure-signature failure))))
      (true (st:sequence-fault original))
      (false (st:sequence-fault-step original))
      (true (< 2 (st:sequence-length original)))
      (is equal '(par-fuse-fire) (command-names minimal))
      (true (st:sequence-fault minimal))
      (true (contains-p "The fuse is not armed." (report-text failure))))))


;;; ------------------------------------------------------------------
;;; Cancellation: what a branch does once its run is over
;;; ------------------------------------------------------------------

(defun par-hand-case (model prefix &rest branches)
  "A parallel case of MODEL made by hand.  PREFIX and each of BRANCHES
are lists of command names or (name argument ...) lists; the steps are
numbered in that order."
  (let ((id 0))
    (flet ((steps (entries)
             (loop for entry in entries
                   collect (apply #'make-test-step (incf id)
                                  (if (consp entry) entry (list entry))))))
      (st::make-parallel-case (st::make-commands-spec model) 10
                              (steps prefix) (mapcar #'steps branches)))))

(defun par-hanging-case ()
  "Branch 1 hangs in its first command and has two more; branch 2 has one."
  (par-hand-case 'par-dozer '()
                 '(par-doze par-tick-tock par-tick-tock) '(par-tick-tock)))

(define-test a-timed-out-branch-runs-nothing-more
  ;; The thread that is stuck in a call cannot be stopped, but when the
  ;; call returns it must not go on with its branch: the context has
  ;; been cleaned up by then.
  (let ((threads (bt:all-threads))
        (*par-main-thread* (bt:current-thread))
        (*par-setups* 0)
        (*par-cleanups* 0))
    (unwind-protect
         (progn
           (setf *par-gate-open* nil *par-hanging* nil *par-ticks* 0)
           (multiple-value-bind (passed execution)
               (st:run-parallel-commands (par-hanging-case)
                                         :repeat 1 :timeout 0.2
                                         :sequential-check nil)
             (false passed)
             (is eq :branch-timeout (st:parallel-execution-kind execution))
             (is = 1 *par-cleanups*)
             ;; Branch 2 ran its command; branch 1 is inside DOZE.
             (is = 1 *par-ticks*)
             (is = 1 (length (st:abandoned-threads)))
             ;; The report tells the call that hangs from those that were
             ;; never made.
             (let ((text (with-output-to-string (stream)
                           (st::write-parallel-report
                            (st:parallel-execution-case execution)
                            execution stream))))
               (true (contains-p "(par-doze)  ; did not finish" text))
               (true (contains-p "(par-tick-tock)  ; not run" text)))))
      (setf *par-gate-open* t))
    ;; The call returns, the thread ends, and nothing else was executed.
    (true (par-wait-until
           (lambda ()
             (and (null (st:abandoned-threads))
                  (null (set-difference
                         (remove-if-not #'bt:thread-alive-p (bt:all-threads))
                         threads))))))
    (is = 1 *par-ticks*)
    (setf *par-hanging* nil)))

(define-test a-non-local-exit-cancels-the-workers
  ;; The property's thread is thrown out of the run while a branch
  ;; hangs, as an interrupting timeout would do it.
  (let ((threads (bt:all-threads))
        (main (bt:current-thread))
        (*par-main-thread* (bt:current-thread))
        (*par-setups* 0)
        (*par-cleanups* 0))
    (unwind-protect
         (progn
           (setf *par-gate-open* nil *par-hanging* nil *par-ticks* 0)
           (let* ((start (get-internal-real-time))
                  (interrupter
                    (bt:make-thread
                     (lambda ()
                       (par-wait-until (lambda () *par-hanging*) 5)
                       (sleep 0.05)
                       (bt:interrupt-thread
                        main (lambda () (throw 'par-thrown-out :thrown))))))
                  (value (catch 'par-thrown-out
                           (st:run-parallel-commands (par-hanging-case)
                                                     :repeat 1 :timeout 20
                                                     :sequential-check nil))))
             (bt:join-thread interrupter)
             (is eq :thrown value)
             ;; It did not wait for the timeout of the run, only for the
             ;; short time it gives cancelled workers.
             (true (< (par-elapsed-since start) 10))
             (is = 1 *par-cleanups*)
             (is = 1 *par-ticks*)))
      (setf *par-gate-open* t))
    (true (par-wait-until
           (lambda ()
             (null (set-difference
                    (remove-if-not #'bt:thread-alive-p (bt:all-threads))
                    threads)))))
    (is = 1 *par-ticks*)
    (setf *par-hanging* nil)))

;;; A branch timeout met while a failure is shrunk.

(defvar *par-setups-at-timeout* nil)

(tc:defproperty par-hangs-while-shrinking
    ((cmds (st:parallel-commands 'par-dozer)))
  ;; Fails for any case of three commands or more; once the shrinker is
  ;; at work, a DOZE in a branch hangs.
  (when (tc:shrinking-p)
    (setf *par-gate-open* nil))
  (multiple-value-bind (passed execution)
      (st:run-parallel-commands cmds :repeat 2 :timeout 0.2)
    (incf *par-sleeper-bodies*)
    (when (and (eq :branch-timeout (st:parallel-execution-kind execution))
               (null *par-setups-at-timeout*))
      (setf *par-setups-at-timeout* (list *par-setups* *par-sleeper-bodies*)))
    (tc:is (< (st:sequence-length cmds) 3))
    passed))

(define-test nothing-is-executed-after-a-branch-timeout-in-a-shrink-attempt
  (let ((threads (bt:all-threads))
        (*par-main-thread* (bt:current-thread))
        (*par-setups* 0)
        (*par-cleanups* 0)
        (*par-sleeper-bodies* 0)
        (*par-setups-at-timeout* nil))
    (unwind-protect
         (progn
           (setf *par-gate-open* t *par-hanging* nil)
           (let* ((result (par-check 'par-hangs-while-shrinking :seed 1))
                  (failure (tc:result-failure result)))
             (false (tc:result-passed-p result))
             ;; A shrink attempt did hang.  Shrinking stopped there and
             ;; the run ended: no body ran after it, and no context was
             ;; set up.
             (true *par-setups-at-timeout*)
             (is equal *par-setups-at-timeout*
                 (list *par-setups* *par-sleeper-bodies*))
             (is eq :no-shrink (tc:failure-shrink-stopped-by failure))
             (true (find '(:timeout (:branch-timeout))
                         (cons (tc:failure-signature failure)
                               (mapcar #'tc:secondary-failure-signature
                                       (tc:failure-secondary-failures failure)))
                         :test #'equal))))
      (setf *par-gate-open* t))
    (true (par-wait-until
           (lambda ()
             (null (set-difference
                    (remove-if-not #'bt:thread-alive-p (bt:all-threads))
                    threads)))))
    (setf *par-hanging* nil)))

;;; ------------------------------------------------------------------
;;; What shrinking preserves (D18)
;;; ------------------------------------------------------------------

(define-test a-sequential-failure-is-shrunk-without-threads
  ;; 5.7: such a failure "needs no repetition during shrinking".  A
  ;; candidate that passes its sequential run is done: one context.
  (let* ((*par-locked-dispenser* t)
         (*par-setups* 0)
         (case (par-hand-case 'par-tickets '() '(par-d-take) '(par-d-take)))
         (execution (st::execute-parallel-case
                     case :repeat 50 :wanted '(:postcondition par-d-take))))
    (true (st:parallel-execution-passed-p execution))
    (is = 0 (st:parallel-execution-repetition execution))
    (is = 1 *par-setups*)
    ;; When a threaded failure is wanted, the repetitions are made.
    (setf *par-setups* 0)
    (st::execute-parallel-case case :repeat 5 :wanted '(:no-interleaving))
    (true (>= *par-setups* 6))
    (true (st::sequential-detail-p '(:postcondition par-d-take)))
    (false (st::sequential-detail-p '(:no-interleaving)))
    (false (st::sequential-detail-p '(:threaded :timeout par-d-take)))
    (false (st::sequential-detail-p '(:branch-timeout)))
    (false (st::sequential-detail-p nil))))

;;; A command that is late in a branch only.

(defclass par-dawdler (st:model) ())
(defclass par-dawdle (st:command) ())
(st:register-command 'par-dawdler 'par-dawdle)

(defvar *par-dawdler-contexts* 0)

(defmethod st:setup ((model par-dawdler) state)
  (declare (ignore state))
  (incf *par-dawdler-contexts*))

(defmethod st:command-timeout ((command par-dawdle))
  0.02)

(defmethod st:execute ((command par-dawdle) context)
  (declare (ignore context))
  (when (par-worker-thread-p)
    (sleep 0.08))
  :done)

(define-test a-late-command-in-a-branch-is-a-threaded-timeout
  (par-without-leaked-threads
    (let ((*par-main-thread* (bt:current-thread))
          (*par-dawdler-contexts* 0)
          (case (par-hand-case 'par-dawdler '() '(par-dawdle) '(par-dawdle))))
      (multiple-value-bind (passed execution)
          (st:run-parallel-commands case :repeat 3)
        (false passed)
        (is eq :timeout (st:parallel-execution-kind execution))
        ;; Not the detail of a sequential timeout, (:timeout par-dawdle).
        (is equal '(:threaded :timeout par-dawdle)
            (st::parallel-execution-detail execution))
        (is eq :timeout (st::parallel-execution-failure-class execution))
        (true (contains-p "took" (st:parallel-execution-message execution)))
        ;; The first failing run decided: the sequential run and one more.
        (is = 2 *par-dawdler-contexts*))
      ;; While another failure is being shrunk, a run that fails in this
      ;; way does not end the repetitions; it decides when none fails as
      ;; wanted.
      (setf *par-dawdler-contexts* 0)
      (let ((execution (st::execute-parallel-case
                        case :repeat 3 :wanted '(:no-interleaving))))
        (is eq :timeout (st:parallel-execution-kind execution))
        (is = 1 (st:parallel-execution-repetition execution))
        (is = 4 *par-dawdler-contexts*)))))

;;; A prefix that fails in a threaded run only.

(defvar *par-turncoat-contexts* 0)

(defclass par-turncoat (st:model) ())
(defclass par-ask (st:command) ())
(st:register-command 'par-turncoat 'par-ask)

(defmethod st:setup ((model par-turncoat) state)
  (declare (ignore state))
  (incf *par-turncoat-contexts*))

(defmethod st:execute ((command par-ask) context)
  ;; The first context answers yes, every later one no.
  (if (= context 1) :yes :no))

(defmethod st:postcondition and ((state par-turncoat) (command par-ask) result)
  (tc:is= :yes result))

(tc:defproperty par-turncoat-parallel
    ((cmds (gen:return (par-hand-case 'par-turncoat '(par-ask)
                                      '(par-ask) '(par-ask)))))
  (setf *par-turncoat-contexts* 0)
  (st:run-parallel-commands cmds :repeat 2))

(define-test a-prefix-that-fails-in-a-threaded-run-is-no-sequential-failure
  (par-without-leaked-threads
    (let* ((*par-turncoat-contexts* 0)
           (case (par-hand-case 'par-turncoat '(par-ask) '(par-ask) '(par-ask))))
      (multiple-value-bind (passed execution)
          (st:run-parallel-commands case :repeat 3)
        (false passed)
        (is eq :prefix (st:parallel-execution-kind execution))
        (is equal '(:threaded :postcondition par-ask)
            (st::parallel-execution-detail execution))
        (is = 1 (st:parallel-execution-repetition execution))
        (true (st:execution-trace-passed-p
               (st:parallel-execution-sequential-trace execution)))
        (let ((text (with-output-to-string (stream)
                      (st::write-parallel-report case execution stream))))
          (true (contains-p "the prefix failed in a threaded run" text))
          (true (contains-p "repetition 1 of 3" text))
          (true (contains-p "✗ postcondition" text))
          (false (contains-p "fails without concurrency" text)))))
    ;; In a property: the heading says where it failed.
    (let* ((result (par-check 'par-turncoat-parallel :cases 1 :shrink nil))
           (failure (tc:result-failure result)))
      (is equal '(:falsified (:threaded :postcondition par-ask))
          (tc:failure-signature failure))
      (true (contains-p "failed in a threaded run: postcondition in PAR-ASK"
                        (report-text failure))))))

;;; The invariant on the state an empty prefix leaves.

(defvar *par-fragile-broken* nil)

(defclass par-fragile (st:model) ())
(defclass par-touch (st:command) ())
(st:register-command 'par-fragile 'par-touch)

(defmethod st:execute ((command par-touch) context)
  (declare (ignore context))
  :touched)

(defmethod st:invariant and ((state par-fragile))
  (not *par-fragile-broken*))

(define-test the-invariant-is-checked-on-the-initial-state
  (let ((case (par-hand-case 'par-fragile '() '(par-touch) '(par-touch))))
    (true (st:run-parallel-commands case :repeat 1))
    (let ((*par-fragile-broken* t))
      (multiple-value-bind (passed execution)
          (st:run-parallel-commands case :repeat 1 :sequential-check nil)
        (false passed)
        (is eq :invariant (st:parallel-execution-kind execution))
        (is equal '(:threaded :invariant nil)
            (st::parallel-execution-detail execution))
        ;; No thread was started.
        (is equal '() (st:parallel-execution-branches execution))))))

;;; A function named in ST:CALL that signals in a worker.

(defclass par-caller (st:model) ())
(defclass par-make (st:command) ())
(defclass par-use (st:command) ((part :initarg :part)))
(st:register-command 'par-caller 'par-make)
(st:register-command 'par-caller 'par-use)

(defun par-part-of (thing)
  (when (par-worker-thread-p)
    (error "No part of ~S in a thread." thing))
  (list :part thing))

(defmethod st:execute ((command par-make) context)
  (declare (ignore context))
  :thing)

(defmethod st:execute ((command par-use) context)
  (declare (ignore context))
  :used)

(define-test a-symbolic-call-that-signals-in-a-worker-is-a-specification-error
  (par-without-leaked-threads
    (let* ((*par-main-thread* (bt:current-thread))
           (spec (st::make-commands-spec 'par-caller))
           (make (make-test-step 1 'par-make))
           (use-1 (make-test-step 2 'par-use
                                  :part (st:call 'par-part-of (st:make-var 1))))
           (use-2 (make-test-step 3 'par-use :part :whole))
           (case (st::make-parallel-case spec 10 (list make)
                                         (list (list use-2 use-1)
                                               (list (make-test-step
                                                      4 'par-use :part 1))))))
      (declare (ignorable use-2))
      (multiple-value-bind (passed execution)
          (st:run-parallel-commands case :repeat 1)
        (false passed)
        ;; A fault of the model, not a condition of the harness.
        (is eq :specification-error (st:parallel-execution-kind execution))
        (is equal '(:threaded :specification-error par-use)
            (st::parallel-execution-detail execution))
        (true (contains-p "No part of"
                          (st:parallel-execution-message execution)))))))

;;; ST:CALL-IN-WORKER that skips its function in one branch.

(defvar *par-skipped-branch* nil)

(defclass par-skipper (st:model) ())
(defclass par-hop (st:command) ())
(st:register-command 'par-skipper 'par-hop)

(defstruct par-skipper-context)

(defmethod st:setup ((model par-skipper) state)
  (declare (ignore state))
  (make-par-skipper-context))

(defmethod st:call-in-worker ((context par-skipper-context) function)
  (unless (and *par-skipped-branch*
               (search *par-skipped-branch*
                       (bt:thread-name (bt:current-thread))))
    (funcall function)))

(defmethod st:execute ((command par-hop) context)
  (declare (ignore context))
  :hopped)

(define-test a-call-in-worker-that-skips-its-function-names-its-branch
  (par-without-leaked-threads
    (let ((case (par-hand-case 'par-skipper '() '(par-hop) '(par-hop))))
      (true (st:run-parallel-commands case :repeat 2))
      (dolist (branch '("branch 1" "branch 2"))
        (unwind-protect
             (progn
               (setf *par-skipped-branch* branch)
               (let ((message (handler-case
                                  (st:run-parallel-commands case :repeat 1)
                                (error (condition)
                                  (princ-to-string condition)))))
                 (true (stringp message))
                 (true (contains-p (format nil "so ~A did not run" branch)
                                   message))))
          (setf *par-skipped-branch* nil))))))

;;; A command that writes into itself.

(defclass par-scribbler (st:model) ())
(defclass par-scribble (st:command) ((note :initarg :note :initform nil)))
(st:register-command 'par-scribbler 'par-scribble)

(defmethod st:execute ((command par-scribble) context)
  (declare (ignore context))
  (setf (slot-value command 'note) :scribbled))

(define-test execute-gets-a-command-of-its-own-in-a-branch
  (let ((case (par-hand-case 'par-scribbler '((par-scribble :note nil))
                             '((par-scribble :note nil))
                             '((par-scribble :note nil)))))
    (true (st:run-parallel-commands case :repeat 2))
    ;; The case is what it was, for the next repetition and the report.
    (is equal '(nil nil nil)
        (map 'list (lambda (step)
                     (slot-value (st:step-command step) 'note))
             (st:sequence-steps case)))))

;;; Code under test that modifies its arguments, in a branch.

(st:defmodel par-sorter () ())

(st:defcommand par-sort-in-place (par-sorter)
    ((xs (gen:list (gen:integer 0 100))))
  ;; Destructive, as SORT may be; right only for the list as it was made.
  (:run (let ((first (first xs)))
          (setf (first xs) :gone)
          (setf (cdr xs) nil)
          first))
  (:post (tc:is (eql result (first xs)))))

(define-test the-system-cannot-change-the-case-in-a-branch
  ;; As in a sequential run, EXECUTE gets copies of the argument data.
  (let* ((left (list 9 3 7 1))
         (right (list 5 4))
         (case (par-hand-case 'par-sorter '()
                              `((par-sort-in-place :xs ,left))
                              `((par-sort-in-place :xs ,right)))))
    ;; Every repetition runs the case as it was generated, and the model
    ;; judges the result with the arguments as they were.
    (multiple-value-bind (passed execution)
        (st:run-parallel-commands case :repeat 3 :sequential-check nil)
      (true passed)
      (is equal '((9 3 7 1) (5 4))
          (mapcar (lambda (branch)
                    (st:command-argument
                     (st:outcome-command (first branch)) :xs))
                  (st:parallel-execution-branches execution))))
    (is equal '(9 3 7 1) left)
    (is equal '(5 4) right)
    (is eq left (st:command-argument
                 (st:step-command (svref (st:sequence-steps case) 0)) :xs))))

;;; ------------------------------------------------------------------
;;; A result that only a callout pattern mentions
;;; ------------------------------------------------------------------

(declaim (notinline par-publish) (ftype (function (t) t) par-publish))
(defun par-publish (token)
  (error "The real PAR-PUBLISH was called: ~S." token))

(st:defmodel par-ledger ()
  ((last :initform nil)))

(defmethod st:setup ((model par-ledger) state)
  (declare (ignore state))
  (list nil))

(st:defcommand par-issue (par-ledger) ()
  (:run (setf (car (st:context)) (list :token)))
  (:next :last result))

(defun par-kind-of (token)
  (declare (ignore token))
  :token)

;; No argument of this command is symbolic; its callout pattern is, once a
;; token was issued.  What the pattern comes to does not depend on which
;; token it was, so that the model holds in every interleaving.
(st:defcommand par-announce (par-ledger) ()
  (:callouts (note (par-publish (st:call 'par-kind-of last))
                   (gen:return :ok)))
  (:run (par-publish :token)))

(st:defcommand par-idle (par-ledger) ()
  (:run :idle))

(tc:defproperty par-ledger-parallel ((cmds (st:parallel-commands 'par-ledger)))
  (push cmds *par-seen-cases*)
  (st:run-parallel-commands cmds :repeat 2))

(defun par-validated (case)
  (tc:validate-pinned-value
   case (st::make-parallel-context (st::sequence-spec case) 10
                                   (length (st:parallel-case-branches case)))))

(define-test a-variable-in-a-callout-pattern-is-a-dependency-of-its-step
  ;; The variables of a step are those of its command and of its callouts.
  (let* ((case (par-validated
                (par-hand-case 'par-ledger '(par-issue par-announce)
                               '() '())))
         (announce (svref (st:sequence-steps case) 1)))
    (is equal '() (st:variables-of (st:step-command announce)))
    (is equal '(1) (st:variables-of announce)))
  ;; A step whose pattern names the result of another branch cannot run
  ;; beside that branch: the repair moves the tail into the prefix until it
  ;; can.
  (let ((case (par-validated
               (par-hand-case 'par-ledger '()
                              '(par-issue) '(par-announce par-idle)))))
    (is equal '(par-issue) (par-step-names (st:parallel-case-prefix case)))
    (true (par-valid-parallel-case-p case))
    (true (par-all-variables-bound-p case))
    (true (st:run-parallel-commands case :repeat 2)))
  ;; In its own branch the step stays where it is.
  (let ((case (par-validated
               (par-hand-case 'par-ledger '()
                              '(par-issue par-announce) '(par-idle)))))
    (is equal '((par-issue par-announce) (par-idle)) (par-branch-names case))
    (true (st:run-parallel-commands case :repeat 2)))
  ;; A pattern computed for an earlier shape of the case costs no step:
  ;; without the PAR-ISSUE, the announcement mentions no result and stays.
  (let* ((case (par-validated
                (par-hand-case 'par-ledger '(par-issue)
                               '(par-announce) '(par-idle))))
         (steps (st:sequence-steps case))
         (candidate (st::make-parallel-case
                     (st::sequence-spec case) 10 '()
                     (list (list (svref steps 1)) (list (svref steps 2)))))
         (valid (par-validated candidate)))
    (is equal '(1) (st:variables-of (svref steps 1)))
    (is equal '((par-announce) (par-idle)) (par-branch-names valid))
    (is equal '() (st:variables-of
                   (svref (first (st:parallel-case-branches valid)) 0)))
    (true (st:run-parallel-commands valid :repeat 2)))
  ;; Generated cases deal such a step to the branch of its result, and
  ;; every one of them runs.
  (let* ((*par-seen-cases* '())
         (result (par-check 'par-ledger-parallel :seed 1 :cases 300)))
    (true (tc:result-passed-p result))
    (true (every #'par-all-variables-bound-p *par-seen-cases*))
    (true (some (lambda (case)
                  (some (lambda (branch)
                          (some (lambda (step)
                                  (and (st:variables-of step)
                                       (null (st:variables-of
                                              (st:step-command step)))))
                                branch))
                        (st:parallel-case-branches case)))
                *par-seen-cases*))))

;;; ------------------------------------------------------------------
;;; Loading, moving, warning
;;; ------------------------------------------------------------------

(define-test a-saved-case-with-another-branch-count-is-stale
  (let* ((three (par-hand-case 'par-tickets '() '(par-d-take) '(par-d-take)
                               '(par-d-take)))
         (form (tc:pinned-value-data-form three))
         (spec (st::sequence-spec three)))
    (of-type st:parallel-case
             (tc:load-pinned-value 'st:parallel-commands form
                                   (st::make-parallel-context spec 10 3)))
    (fail (tc:load-pinned-value 'st:parallel-commands form
                                (st::make-parallel-context spec 10 2))
        'tc:stale-entry)))

;;; A case belongs to the model it was generated for; see the tests of
;;; the same for command sequences.

(tc:defproperty par-either-model
    ((model (gen:element '(left-model right-model)))
     (cmds (st:parallel-commands model)))
  (dolist (name (command-names cmds))
    (unless (st:registered-weight model name)
      (push (list model name) *foreign-commands*)))
  (st:run-parallel-commands cmds :repeat 1))

(define-test a-pinned-parallel-case-is-not-reused-for-another-model
  (let* ((case (par-hand-case 'right-model '((right-op :x 1))
                              '((right-op :x 0)) '((right-op :x 2))))
         (other (st::make-parallel-context
                 (st::make-commands-spec 'left-model) 30 3))
         (repaired (tc:validate-pinned-value case other)))
    (of-type st:parallel-case repaired)
    (is eq 'left-model (st::sequence-model repaired))
    (is eql 0 (st:sequence-length repaired))
    ;; The branches are those of the generator that asks.
    (is equalp '(#() #() #()) (st:parallel-case-branches repaired))
    (of-type left-model (st:sequence-initial-state repaired))
    (true (tc:pinned-value-less-p repaired case))
    (true (st:run-parallel-commands repaired :repeat 1))
    ;; The original is untouched.
    (is eq 'right-model (st::sequence-model case))
    (is eql 3 (st:sequence-length case)))
  ;; The model is generated, and the shrinker tries the other one with the
  ;; commands it has: that candidate must not fail on RIGHT-OP.
  (let* ((*foreign-commands* '())
         (result (par-check 'par-either-model :seed 3 :cases 300))
         (minimal (par-minimal-parallel-case result)))
    (false (tc:result-passed-p result))
    (is equal '() *foreign-commands*)
    (is eq 'right-model (st::sequence-model minimal))
    (is equal '((right-op 3)) (calls minimal))))

(define-test a-pinned-parallel-case-keeps-only-the-commands-its-generator-allows
  (let* ((case (par-hand-case 'tally '((bump :by 1) peek)
                              '((bump :by 2) peek) '(peek (bump :by 3))))
         (only (tc:validate-pinned-value
                case
                (st::make-parallel-context
                 (st::make-commands-spec 'tally :only '(bump)) 30 2)))
         (except (tc:validate-pinned-value
                  case
                  (st::make-parallel-context
                   (st::make-commands-spec 'tally :except '(bump)) 30 2))))
    (is equal '(bump bump bump) (command-names only))
    (is equal '(peek peek peek) (command-names except))
    (true (par-valid-parallel-case-p only))
    (true (par-valid-parallel-case-p except))
    ;; A saved case with a command the generator excludes is stale.
    (multiple-value-bind (form savedp) (tc:pinned-value-data-form case)
      (true savedp)
      (of-type st:parallel-case
               (tc:load-pinned-value
                'st:parallel-commands form
                (st::make-parallel-context
                 (st::make-commands-spec 'tally) 30 2)))
      (fail (tc:load-pinned-value
             'st:parallel-commands form
             (st::make-parallel-context
              (st::make-commands-spec 'tally :only '(bump)) 30 2))
          'tc:stale-entry))))

(define-test the-first-step-of-a-branch-moves-to-the-prefix
  (let* ((case (par-hand-case 'par-tickets '(par-d-take)
                              '(par-d-take par-d-reset) '(par-d-take)))
         (moved (st::move-head-to-prefix case 1)))
    (true (par-valid-parallel-case-p moved))
    (is equal '(1 4) (step-ids (st:parallel-case-prefix moved)))
    (is equal '((2 3) ()) (mapcar #'step-ids
                                  (st:parallel-case-branches moved)))
    (true (tc:pinned-value-less-p moved case))
    ;; An empty branch has no first step.
    (is eq nil (st::move-head-to-prefix moved 1))
    ;; A step that cannot run at the end of the prefix does not move: the
    ;; queue is made once.
    (let* ((queue 'test.check.stateful.tests.queue:queue)
           (new 'test.check.stateful.tests.queue:new)
           (twice (par-hand-case queue `((,new :n 1)) `((,new :n 1)) '())))
      (is eq nil (st::move-head-to-prefix twice 0)))))

(define-test the-idle-processor-warning-fires-in-a-run
  ;; Every threaded run is taken for one whose branches did not overlap,
  ;; as on a machine with one processor that never preempts.
  (let ((original (fdefinition 'st::workers-overlapped-p))
        (*par-locked-dispenser* t)
        (*par-parallel-options* '(:repeat 2)))
    (unwind-protect
         (progn
           (setf (fdefinition 'st::workers-overlapped-p)
                 (lambda (workers) (< (length workers) 2)))
           (let* ((result (par-check 'par-dispenser-parallel :seed 1 :cases 40))
                  (statistics (tc:result-datum result
                                               'st::parallel-statistics)))
             (true (tc:result-passed-p result))
             (true (plusp (st::parallel-statistics-runs statistics)))
             (is = (st::parallel-statistics-runs statistics)
                 (st::parallel-statistics-disjoint statistics))
             (true (contains-p "threaded runs the branches ran one after another"
                               (report-text result)))))
      (setf (fdefinition 'st::workers-overlapped-p) original))
    ;; And not otherwise.
    (false (contains-p "ran one after another"
                       (report-text
                        (par-check 'par-dispenser-parallel :seed 1
                                                           :cases 40))))))

(define-test the-report-states-the-repeat-the-user-asked-for
  ;; The minimal case comes from a shrink attempt, which runs more often
  ;; than :REPEAT says; the report tells the two numbers apart.
  (let* ((result (par-check 'par-dispenser-parallel :seed 1))
         (failure (tc:result-failure result))
         (minimal (report-text failure))
         (original (tc:observation-note
                    (tc:failure-original-observation failure)
                    (par-original-parallel-case result))))
    (true (contains-p "of a shrink candidate, which gets up to 50; :repeat is 10"
                      minimal))
    (false (contains-p "of 50)" minimal))
    (is = 10 (st:parallel-execution-repetitions original))
    (true (contains-p " of 10"
                      (with-output-to-string (stream)
                        (st::write-parallel-report
                         (par-original-parallel-case result) original
                         stream))))))

;;; ------------------------------------------------------------------
;;; A faulty case and the database
;;; ------------------------------------------------------------------

(define-test a-faulty-parallel-case-rechecks-from-its-seed
  (with-temporary-database ()
    (let* ((first-run (database-check 'par-brittle-parallel :seed 1))
           (signature (tc:failure-signature (tc:result-failure first-run))))
      (false (tc:result-passed-p first-run))
      (is eq :specification-error (first (second signature)))
      ;; The entry holds no case, only the seed and the size.
      (false (contains-p ":PARALLEL-COMMANDS" (entry-file-text)))
      ;; RECHECK generates the case again and meets the fault again.
      (let ((result (tc:recheck 'par-brittle-parallel :reporter nil)))
        (false (tc:result-passed-p result))
        (is equal signature (tc:failure-signature (tc:result-failure result)))
        (true (st:sequence-fault (par-original-parallel-case result)))
        (isnt eq :flaky (tc:failure-class (tc:result-failure result)))))))
