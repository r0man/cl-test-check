;;;; linearize-tests.lisp --- the two interleaving searches of parallel testing

(in-package #:test.check.stateful.tests)

;;; The interleaving check, on hand-built parallel cases of the queue.

(defun queue-after-new (capacity &optional (id 1))
  "The symbolic queue state after the step ID created a queue."
  (st:next-state (make-instance 'queue)
                 (st:make-command 'q-new (list :n capacity))
                 (v id)))

(defun new-prefix (capacity &optional (id 1))
  "The prefix that QUEUE-AFTER-NEW stands for."
  (list (make-test-step id 'q-new :n capacity)))

(define-test check-accepts-commuting-branches
  ;; Capacity 2: both puts fit in either order.
  (let ((state (queue-after-new 2)))
    (is equal '(t nil)
        (multiple-value-list
         (st:check-interleavings
          state (new-prefix 2)
          (list (list (make-test-step 2 'q-put :q (v 1) :x 1))
                (list (make-test-step 3 'q-put :q (v 1) :x 2))))))
    ;; Branches may be vectors, and may be empty.
    (true (st:check-interleavings
           state (coerce (new-prefix 2) 'vector)
           (vector (vector (make-test-step 2 'q-put :q (v 1) :x 1))
                   (vector))))
    (true (st:check-interleavings state (new-prefix 2) '(() ())))
    (true (st:check-interleavings state '() '()))))

(define-test check-rejects-a-false-precondition
  ;; Capacity 1: whichever put comes second finds the queue full.
  (let ((put-a (make-test-step 2 'q-put :q (v 1) :x 1))
        (put-b (make-test-step 3 'q-put :q (v 1) :x 2)))
    (multiple-value-bind (validp failure)
        (st:check-interleavings (queue-after-new 1) (new-prefix 1)
                                (list (list put-a) (list put-b)))
      (false validp)
      (of-type st:interleaving-failure failure)
      (is eq :precondition (st:interleaving-failure-kind failure))
      (is eq put-b (st:interleaving-failure-step failure))
      (is equal (list put-a) (st:interleaving-failure-order failure))
      (is equal '(1) (queue-items (st:interleaving-failure-state failure))))))

(define-test check-finds-a-precondition-false-in-one-order-only
  ;; get | put on an empty queue: put then get is fine, get first is not.
  ;; The generation order (put 2, get 3) is valid; the check still rejects.
  (let ((put (make-test-step 2 'q-put :q (v 1) :x 1))
        (get (make-test-step 3 'q-get :q (v 1))))
    (multiple-value-bind (validp failure)
        (st:check-interleavings (queue-after-new 2) (new-prefix 2)
                                (list (list put) (list get)))
      (false validp)
      (is eq get (st:interleaving-failure-step failure))
      (is equal '() (st:interleaving-failure-order failure)))))

(define-test check-rejects-a-variable-of-another-branch
  (let ((new (make-test-step 1 'q-new :n 2))
        (put (make-test-step 2 'q-put :q (v 1) :x 1)))
    (multiple-value-bind (validp failure)
        (st:check-interleavings (make-instance 'queue) '()
                                (list (list new) (list put)))
      (false validp)
      (is eq :foreign-variable (st:interleaving-failure-kind failure))
      (is eq put (st:interleaving-failure-step failure))
      (is eql 1 (st:interleaving-failure-variable failure)))
    ;; A branch may use its own variables and those of the prefix.
    (true (st:check-interleavings (make-instance 'queue) '()
                                  (list (list new put) '())))))

(define-test check-rejects-variables-bound-nowhere
  ;; The check knows what the prefix binds.  A branch step may use those
  ;; variables and the ones bound earlier in its own branch, nothing else.
  (let ((state (queue-after-new 3)))
    (flet ((failure (prefix branches)
             (multiple-value-bind (validp failure)
                 (st:check-interleavings state prefix branches)
               (and (not validp) failure))))
      ;; Bound by no step at all.
      (let* ((put (make-test-step 2 'q-put :q (v 9) :x 1))
             (failure (failure (new-prefix 3) (list (list put)))))
        (is eq :unbound-variable (st:interleaving-failure-kind failure))
        (is eq put (st:interleaving-failure-step failure))
        (is eql 9 (st:interleaving-failure-variable failure)))
      ;; The same step, when the prefix is not what the state suggests.
      (let ((put (make-test-step 2 'q-put :q (v 1) :x 1)))
        (is eq :unbound-variable
            (st:interleaving-failure-kind (failure '() (list (list put)))))
        (false (failure (new-prefix 3) (list (list put)))))
      ;; A forward reference inside one branch.
      (let* ((early (make-test-step 2 'q-put :q (v 1) :x (v 3)))
             (late (make-test-step 3 'q-size :q (v 1)))
             (failure (failure (new-prefix 3) (list (list early late)))))
        (is eq :unbound-variable (st:interleaving-failure-kind failure))
        (is eq early (st:interleaving-failure-step failure))
        (is eql 3 (st:interleaving-failure-variable failure))
        ;; Backwards it is fine.
        (false (failure (new-prefix 3)
                        (list (list late
                                    (make-test-step 4 'q-put
                                                    :q (v 1) :x (v 3))))))))))

(defclass forgetful (st:model) ())
(defclass forget (st:command) ())

(defmethod st:next-state ((state forgetful) (command forget) result)
  (declare (ignore result))
  nil)

(define-test check-refuses-a-next-state-that-returns-no-state
  (true (signals-specification-error
         :invalid-state
         (lambda ()
           (st:check-interleavings
            (make-instance 'forgetful) '()
            (list (list (make-test-step 1 'forget)
                        (make-test-step 2 'forget))))))))

(defvar *precondition-calls* 0)

(defclass counted-take (take) ())

(defmethod st:precondition and ((state counter) (command counted-take))
  (incf *precondition-calls*)
  t)

(define-test check-is-exhaustive-and-memoised
  ;; Two branches of three commuting commands: 20 interleavings, but only
  ;; 16 distinct (positions, state) points, 24 edges between them.
  (let ((*precondition-calls* 0)
        (branches (list (loop for id from 1 to 3
                              collect (make-test-step id 'counted-take))
                        (loop for id from 4 to 6
                              collect (make-test-step id 'counted-take)))))
    (true (st:check-interleavings (make-instance 'counter) '() branches))
    (is eql 24 *precondition-calls*)))

(defclass inspecting (st:model) ((last :initform nil :reader last-result)))
(defclass inspect-result (st:command) ())

(defmethod st:next-state ((state inspecting) (command inspect-result) result)
  ;; Wrong: branches on a result, which is a variable here.
  (st:update state :last (1+ result)))

(define-test check-reports-model-errors-as-specification-errors
  (let ((condition
          (handler-case
              (st:check-interleavings
               (make-instance 'inspecting) '()
               (list (list (make-test-step 1 'inspect-result)
                           (make-test-step 2 'inspect-result))))
            (st:specification-error (condition) condition))))
    (of-type st:specification-error condition)
    (is eq :symbolic-value (st:specification-error-kind condition))
    (is eq :symbolic (st:specification-error-phase condition))
    (is eq 'st:next-state (st:specification-error-operation condition))))

;;; Repair

(define-test repair-leaves-a-valid-case-alone
  (let ((prefix (list (make-test-step 1 'q-new :n 2)))
        (branches (list (list (make-test-step 2 'q-put :q (v 1) :x 1))
                        (list (make-test-step 3 'q-put :q (v 1) :x 2))))
        (state (queue-after-new 2)))
    (multiple-value-bind (new-prefix new-branches new-state moved dropped)
        (st:repair-interleavings state prefix branches)
      (is equal prefix new-prefix)
      (is equal branches new-branches)
      (is eq state new-state)
      (is equal '() moved)
      (is equal '() dropped))))

(define-test repair-moves-the-first-command-of-the-tail
  ;; Capacity 1 and two puts: one put has to join the prefix.
  (multiple-value-bind (prefix branches state moved dropped)
      (st:repair-interleavings
       (queue-after-new 1)
       (vector (make-test-step 1 'q-new :n 1))
       (vector (vector (make-test-step 3 'q-get :q (v 1))
                       (make-test-step 5 'q-size :q (v 1)))
               (vector (make-test-step 2 'q-put :q (v 1) :x 7)
                       (make-test-step 4 'q-put :q (v 1) :x 8))))
    ;; Generation order is 2 3 4 5.  With 2 in the prefix, get | put is
    ;; still invalid (put first overflows), so 3 moves as well; then
    ;; size | put is valid.
    (is equal '(1 2 3) (step-ids prefix))
    (is equal '((5) (4)) (mapcar #'step-ids branches))
    (is equal '(2 3) (step-ids moved))
    (is equal '() dropped)
    (is equal '() (queue-items state))
    (true (st:check-interleavings state prefix branches))))

(define-test repair-fixes-a-variable-of-another-branch
  (multiple-value-bind (prefix branches state moved)
      (st:repair-interleavings
       (make-instance 'queue)
       '()
       (list (list (make-test-step 1 'q-new :n 2)
                   (make-test-step 3 'q-size :q (v 1)))
             (list (make-test-step 2 'q-put :q (v 1) :x 1))))
    (is equal '(1) (step-ids prefix))
    (is equal '((3) (2)) (mapcar #'step-ids branches))
    (is equal '(1) (step-ids moved))
    (true (st:var-p (queue-ptr state)))))

(define-test repair-ends-with-an-empty-tail
  ;; Three puts into a queue of capacity 1, as a shrinker might leave them:
  ;; the first joins the prefix and fills the queue; the others fit neither
  ;; a branch nor the prefix and are dropped.
  (multiple-value-bind (prefix branches state moved dropped)
      (st:repair-interleavings
       (queue-after-new 1)
       (list (make-test-step 1 'q-new :n 1))
       (list (list (make-test-step 2 'q-put :q (v 1) :x 1)
                   (make-test-step 4 'q-put :q (v 1) :x 3))
             (list (make-test-step 3 'q-put :q (v 1) :x 2))))
    (is equal '(1 2) (step-ids prefix))
    (is equal '(2) (step-ids moved))
    (is equal '(3 4) (step-ids dropped))
    (is equal '(() ()) branches)
    (is equal '(1) (queue-items state))
    (true (st:check-interleavings state prefix branches))))

(define-test repair-drops-steps-that-use-unbound-variables
  ;; As after a deletion by the shrinker: step 4 uses a variable that no
  ;; step binds any more.  Step 3 moves first and fills the queue, so
  ;; step 5 goes as well.
  (multiple-value-bind (prefix branches state moved dropped)
      (st:repair-interleavings
       (queue-after-new 1)
       (list (make-test-step 1 'q-new :n 1))
       (list (list (make-test-step 3 'q-put :q (v 1) :x 1))
             (list (make-test-step 4 'q-put :q (v 9) :x 2)
                   (make-test-step 5 'q-put :q (v 1) :x 3))))
    (declare (ignore state))
    (is equal '(1 3) (step-ids prefix))
    (is equal '(3) (step-ids moved))
    (is equal '(4 5) (step-ids dropped))
    (is equal '(() ()) branches)))

(define-test repair-drops-the-dependants-of-a-dropped-step
  ;; Step 1 cannot join the prefix: a queue exists already.  Step 2 uses
  ;; its variable and has to go with it.
  (multiple-value-bind (prefix branches state moved dropped)
      (st:repair-interleavings
       (queue-after-new 3 0)
       (new-prefix 3 0)
       (list (list (make-test-step 1 'q-new :n 1))
             (list (make-test-step 2 'q-put :q (v 1) :x 5))))
    (is equal '(0) (step-ids prefix))
    (is equal '(() ()) branches)
    (is equal '() moved)
    (is equal '(1 2) (step-ids dropped))
    (true (st:check-interleavings state prefix branches)))
  ;; The dependant sits in the same branch, behind a step that stays.
  (multiple-value-bind (prefix branches state moved dropped)
      (st:repair-interleavings
       (queue-after-new 3 0)
       (new-prefix 3 0)
       (list (list (make-test-step 1 'q-new :n 1)
                   (make-test-step 3 'q-size :q (v 0))
                   (make-test-step 4 'q-put :q (v 1) :x 5))
             (list (make-test-step 2 'q-size :q (v 0)))))
    ;; Nothing moves on their account.
    (is equal '(0) (step-ids prefix))
    (is equal '() moved)
    (is equal '(1 4) (step-ids dropped))
    (is equal '((3) (2)) (mapcar #'step-ids branches))
    (true (st:check-interleavings state prefix branches))))

(define-test repair-never-leaves-an-unbound-variable
  ;; Whatever the shrinker left behind, the repaired case binds every
  ;; variable it uses before it uses it.
  (dolist (branches
           (list (list (list (make-test-step 2 'q-put :q (v 1) :x (v 3))
                             (make-test-step 3 'q-size :q (v 1)))
                       (list (make-test-step 4 'q-put :q (v 3) :x 0)))
                 (list (list (make-test-step 2 'q-put :q (v 7) :x 0))
                       (list (make-test-step 3 'q-put :q (v 2) :x 0)
                             (make-test-step 4 'q-size :q (v 1))))))
    (multiple-value-bind (prefix new-branches state)
        (st:repair-interleavings (queue-after-new 3) (new-prefix 3) branches)
      (true (st:check-interleavings state prefix new-branches))
      (let ((bound (step-ids prefix)))
        (dolist (branch new-branches)
          (let ((bound bound))
            (dolist (step branch)
              (false (st:uses-unbound-variable-p step bound))
              (push (st:var-id (st:step-var step)) bound))))))))

;;; The verdict search, on recorded results of the ticket dispenser.

(defun taken (id result)
  "The outcome of step ID: TAKE returned RESULT."
  (let ((step (make-test-step id 'take)))
    (st:make-outcome step (st:step-command step) result)))

(defun outcome-ids (outcomes)
  (mapcar (lambda (outcome) (st:var-id (st:step-var (st:outcome-step outcome))))
          outcomes))

(define-test verdict-duplicate-tickets-have-no-interleaving
  ;; Two parallel takes both returned 1: the race.
  (let* ((a (taken 1 1))
         (b (taken 2 1))
         (verdict (st:find-interleaving (make-instance 'counter)
                                        (list (list a) (list b)))))
    (of-type st:linearization verdict)
    (false (st:linearization-found-p verdict))
    (is equal '() (st:linearization-order verdict))
    ;; Both orders were tried, and each records where the model said no.
    (let ((rejections (st:linearization-rejections verdict)))
      (is eql 2 (length rejections))
      (destructuring-bind (first second) rejections
        (is eq :postcondition (st:rejection-reason first))
        (is equal (list a) (st:rejection-order first))
        (is eq b (st:rejection-outcome first))
        (is eql 1 (counter-count (st:rejection-state first)))
        (is equal (list b) (st:rejection-order second))
        (is eq a (st:rejection-outcome second))))))

(define-test verdict-distinct-tickets-are-linearizable
  (let* ((a (taken 1 1))
         (b (taken 2 2))
         (verdict (st:find-interleaving (make-instance 'counter)
                                        (list (list a) (list b)))))
    (true (st:linearization-found-p verdict))
    (is equal (list a b) (st:linearization-order verdict))
    (is eql 2 (counter-count (st:linearization-final-state verdict)))
    (is equal '() (st:linearization-rejections verdict)))
  ;; The other thread won: found after one rejected order.
  (let* ((a (taken 1 2))
         (b (taken 2 1))
         (verdict (st:find-interleaving (make-instance 'counter)
                                        (list (list a) (list b)))))
    (true (st:linearization-found-p verdict))
    (is equal (list b a) (st:linearization-order verdict))
    (let ((rejections (st:linearization-rejections verdict)))
      (is eql 1 (length rejections))
      (is equal '() (st:rejection-order (first rejections)))
      (is eq a (st:rejection-outcome (first rejections)))
      (is eql 0 (counter-count (st:rejection-state (first rejections)))))))

(define-test verdict-starts-from-the-state-after-the-prefix
  (let ((state (make-instance 'counter :count 5)))
    ;; Branch 1 took 6 and 8, branch 2 took 7.
    (let ((verdict (st:find-interleaving
                    state (list (list (taken 1 6) (taken 3 8))
                                (list (taken 2 7))))))
      (true (st:linearization-found-p verdict))
      (is equal '(1 2 3) (outcome-ids (st:linearization-order verdict)))
      (is eql 8 (counter-count (st:linearization-final-state verdict))))
    ;; A branch's own order cannot be changed: 8 before 6 is no run.
    (false (st:linearization-found-p
            (st:find-interleaving
             state (list (list (taken 1 8) (taken 3 6))
                         (list (taken 2 7))))))
    ;; Three branches, vectors, an empty branch, no branch at all.
    (true (st:linearization-found-p
           (st:find-interleaving
            state (vector (vector (taken 1 8)) (vector (taken 2 6))
                          (vector (taken 3 7))))))
    (true (st:linearization-found-p
           (st:find-interleaving state (list '() (list (taken 1 6))))))
    (let ((verdict (st:find-interleaving state '())))
      (true (st:linearization-found-p verdict))
      (is eq state (st:linearization-final-state verdict)))))

(defvar *postcondition-calls* 0)

(defmethod st:postcondition and ((state counter) (command counted-take) result)
  (declare (ignore result))
  (incf *postcondition-calls*)
  t)

(define-test verdict-search-is-memoised
  ;; Three takes per branch, the last result impossible.  Every order
  ;; fails, at the latest when the 99 is placed; there are 20 of them.
  ;; Memoised on positions and state, each of the 15 inner points is
  ;; expanded once.
  (flet ((counted (id result)
           (let ((step (make-test-step id 'counted-take)))
             (st:make-outcome step (st:step-command step) result))))
    (let* ((*postcondition-calls* 0)
           (verdict (st:find-interleaving
                     (make-instance 'counter)
                     (list (list (counted 1 1) (counted 2 2) (counted 3 3))
                           (list (counted 4 1) (counted 5 2) (counted 6 99))))))
      (false (st:linearization-found-p verdict))
      (true (<= *postcondition-calls* 24)))))

(define-test verdict-uses-the-assertion-scope-seam
  ;; The seam decides what a check is worth and supplies the records.  This
  ;; one stands in for TC:WITH-ASSERTION-SCOPE: it records every check and
  ;; overrules the value of one that looked true.
  (let* ((log '())
         (speculate (lambda (thunk)
                      (let ((value (funcall thunk)))
                        (push value log)
                        (values value (list :record value)))))
         (a (taken 1 1))
         (b (taken 2 1))
         (verdict (st:find-interleaving (make-instance 'counter)
                                        (list (list a) (list b))
                                        :speculate speculate)))
    (false (st:linearization-found-p verdict))
    (is equal '(:record nil)
        (st:rejection-records (first (st:linearization-rejections verdict))))
    ;; Two orders, each: a precondition and a postcondition that hold,
    ;; then a precondition that holds and a postcondition that does not.
    (is equal '(nil t t t nil t t t) log))
  (let ((st:*speculate-function*
          (lambda (thunk)
            (funcall thunk)
            (values nil '(:false-assertion)))))
    (let ((verdict (st:find-interleaving (make-instance 'counter)
                                         (list (list (taken 1 1))))))
      (false (st:linearization-found-p verdict))
      (is equal '(:false-assertion)
          (st:rejection-records
           (first (st:linearization-rejections verdict)))))))

(define-test verdict-rejects-a-false-precondition
  ;; put then get is the only order the queue model accepts.
  (let* ((state (st:resolve (queue-after-new 2) (env 1 :queue)))
         (put-step (make-test-step 2 'q-put :q :queue :x 7))
         (get-step (make-test-step 3 'q-get :q :queue))
         (put (st:make-outcome put-step (st:step-command put-step) 7))
         (get (st:make-outcome get-step (st:step-command get-step) 7))
         (verdict (st:find-interleaving state (list (list get) (list put)))))
    (true (st:linearization-found-p verdict))
    (is equal (list put get) (st:linearization-order verdict))
    (let ((rejection (first (st:linearization-rejections verdict))))
      (is eq :precondition (st:rejection-reason rejection))
      (is eq get (st:rejection-outcome rejection)))))

(define-test verdict-speculates-on-preconditions-too
  ;; An assertion made by a precondition must not leak out of a rejected
  ;; order either, so that check goes through the seam as well.
  (let* ((state (st:resolve (queue-after-new 2) (env 1 :queue)))
         (get-step (make-test-step 3 'q-get :q :queue))
         (get (st:make-outcome get-step (st:step-command get-step) 7))
         (verdict (st:find-interleaving
                   state (list (list get))
                   :speculate (lambda (thunk)
                                (values (funcall thunk) '(:scope)))))
         (rejection (first (st:linearization-rejections verdict))))
    (is eq :precondition (st:rejection-reason rejection))
    (is equal '(:scope) (st:rejection-records rejection))))

(defclass strict-counter (counter) ())
(defclass lenient-counter (counter) ())

(defmethod st:expected-condition-p ((state lenient-counter) (command take)
                                    condition)
  (typep condition 'file-error))

(defmethod st:postcondition and ((state lenient-counter) (command take) result)
  ;; Overrides nothing: AND combines it with the method on COUNTER, so a
  ;; signalled result is still refused there.
  (declare (ignore result))
  t)

(defclass empty-dispenser (st:model) ())

(defmethod st:expected-condition-p ((state empty-dispenser) (command take)
                                    condition)
  (typep condition 'file-error))

(define-test verdict-and-signalled-results
  (flet ((signalled (id type)
           (let ((step (make-test-step id 'take)))
             (st:make-outcome
              step (st:step-command step)
              (st:make-signalled :condition (make-condition type))))))
    ;; An unexpected condition rejects the order before any postcondition.
    (let ((verdict (st:find-interleaving
                    (make-instance 'strict-counter)
                    (list (list (signalled 1 'file-error))))))
      (false (st:linearization-found-p verdict))
      (is eq :unexpected-condition
          (st:rejection-reason (first (st:linearization-rejections verdict)))))
    ;; An expected one goes on to the postcondition like any result.
    (let ((verdict (st:find-interleaving
                    (make-instance 'lenient-counter)
                    (list (list (signalled 1 'file-error))))))
      (is eq :postcondition
          (st:rejection-reason (first (st:linearization-rejections verdict)))))
    (true (st:linearization-found-p
           (st:find-interleaving (make-instance 'empty-dispenser)
                                 (list (list (signalled 1 'file-error))))))
    (false (st:linearization-found-p
            (st:find-interleaving (make-instance 'empty-dispenser)
                                  (list (list (signalled 1 'type-error))))))))

(defclass capped-counter (counter) ())

(defmethod st:invariant and ((state capped-counter))
  (< (counter-count state) 2))

(define-test verdict-checks-the-invariant-on-the-final-state
  (let ((verdict (st:find-interleaving (make-instance 'capped-counter)
                                       (list (list (taken 1 1))
                                             (list (taken 2 2)))
                                       :speculate
                                       (lambda (thunk)
                                         (values (funcall thunk) '(:scope))))))
    (false (st:linearization-found-p verdict))
    (let ((rejection (first (st:linearization-rejections verdict))))
      (is eq :invariant (st:rejection-reason rejection))
      (is eql nil (st:rejection-outcome rejection))
      (is equal '(1 2) (outcome-ids (st:rejection-order rejection)))
      (is eql 2 (counter-count (st:rejection-state rejection)))
      (is equal '(:scope) (st:rejection-records rejection))))
  (true (st:linearization-found-p
         (st:find-interleaving (make-instance 'capped-counter)
                               (list (list (taken 1 1)))))))

(defclass never-valid (counter) ())

(defmethod st:invariant and ((state never-valid))
  nil)

(define-test verdict-judges-each-final-state-once
  ;; Both orders of two resets end in the same state; its invariant is
  ;; evaluated, and its rejection recorded, once.
  (let* ((steps (list (make-test-step 1 'reset) (make-test-step 2 'reset)))
         (verdict (st:find-interleaving
                   (make-instance 'never-valid :count 3)
                   (mapcar (lambda (step)
                             (list (st:make-outcome
                                    step (st:step-command step) nil)))
                           steps))))
    (false (st:linearization-found-p verdict))
    (is equal '(:invariant)
        (mapcar #'st:rejection-reason (st:linearization-rejections verdict)))))

(defclass issuing (st:model) ((tokens :initform '() :reader tokens)))
(defclass issue (st:command) ((user :initarg :user)))

(defmethod st:next-state ((state issuing) (command issue) result)
  (st:update state :tokens (cons (st:call 'make-token result) (tokens state))))

(define-test verdict-resolves-the-state-against-the-environment
  (let* ((*calls* 0)
         (environment (env))
         (step (make-test-step 1 'issue :user "u"))
         (verdict (st:find-interleaving
                   (make-instance 'issuing)
                   (list (list (st:make-outcome step (st:step-command step)
                                                "id-1")))
                   :environment environment))
         (tokens (tokens (st:linearization-final-state verdict))))
    (true (st:linearization-found-p verdict))
    (of-type token (first tokens))
    (is equal "id-1" (token-of (first tokens)))
    ;; The same object the environment hands out elsewhere.
    (is eq (first tokens)
        (st:resolve (st:call 'make-token "id-1") environment))
    (is eql 1 *calls*))
  ;; Without an environment the state is left as NEXT-STATE returned it.
  (let* ((step (make-test-step 1 'issue :user "u"))
         (verdict (st:find-interleaving
                   (make-instance 'issuing)
                   (list (list (st:make-outcome step (st:step-command step)
                                                "id-1"))))))
    (true (st:symbolic-call-p
           (first (tokens (st:linearization-final-state verdict)))))))

(defclass careless (st:model) ((head :initform nil)))

(defmethod st:next-state ((state careless) (command take) result)
  (st:update state :head (st:call 'car result)))

(define-test verdict-reports-errors-of-symbolic-calls
  ;; The function named in ST:CALL is part of the model.
  (let ((condition (handler-case
                       (st:find-interleaving (make-instance 'careless)
                                             (list (list (taken 1 5)))
                                             :environment (env))
                     (error (condition) condition))))
    (of-type st:specification-error condition)
    (is eq 'st:next-state (st:specification-error-operation condition))
    (of-type type-error (st:specification-error-cause condition))))

(define-test verdict-refuses-a-next-state-that-returns-no-state
  (let ((step (make-test-step 1 'forget)))
    (true (signals-specification-error
           :invalid-state
           (lambda ()
             (st:find-interleaving
              (make-instance 'forgetful)
              (list (list (st:make-outcome step (st:step-command step)
                                           nil)))))))))

(defclass broken (st:model) ())

(defmethod st:postcondition and ((state broken) (command take) result)
  (plusp (length result)))

(define-test verdict-reports-model-errors-as-specification-errors
  (let ((condition (handler-case
                       (st:find-interleaving (make-instance 'broken)
                                             (list (list (taken 1 1))))
                     (st:specification-error (condition) condition))))
    (of-type st:specification-error condition)
    (is eq :dynamic (st:specification-error-phase condition))
    (is eq 'st:postcondition (st:specification-error-operation condition))
    (of-type take (st:specification-error-command condition))))
