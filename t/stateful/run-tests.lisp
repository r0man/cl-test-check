;;;; run-tests.lisp --- sequential execution (PLAN 5.5)

(in-package #:test.check.stateful.tests)

(defun sequence-of (model &rest calls)
  "A hand-built command sequence of MODEL: each of CALLS is
\(command-name argument-plist...), numbered from 1."
  (st::make-command-sequence
   (st::make-commands-spec model) 10
   (loop for (name . arguments) in calls
         for id from 1
         collect (st:make-step (st:make-var id)
                               (st:make-command name arguments)))
   :validated t))

(defun entry-verdicts (trace)
  (mapcar #'st:trace-entry-verdict (st:execution-trace-entries trace)))

(defun entry-results (trace)
  (mapcar #'st:trace-entry-result (st:execution-trace-entries trace)))

;;; A passing run

(define-test run-commands-passes
  (let ((sequence (sequence-of 'tally '(bump :by 2) '(peek) '(bump :by 3)
                               '(clear) '(peek))))
    (multiple-value-bind (passed trace) (st:run-commands sequence)
      (true passed)
      (of-type st:execution-trace trace)
      (true (st:execution-trace-passed-p trace))
      (is eq sequence (st:execution-trace-sequence trace))
      (is equal '(:ok :ok :ok :ok :ok) (entry-verdicts trace))
      (is equal '(2 2 5 0 0) (entry-results trace))
      (is eql nil (st:execution-trace-failure trace))
      ;; The dynamic state and the environment after the run.
      (is eql 0 (tally-total (st:execution-trace-state trace)))
      (is eql 5 (st:environment-lookup (st:execution-trace-environment trace)
                                       3))
      (dolist (entry (st:execution-trace-entries trace))
        (true (st:trace-entry-executed entry))
        (true (realp (st:trace-entry-seconds entry)))))))

(define-test run-commands-resolves-arguments
  ;; USE gets the real id that CREATE returned.
  (multiple-value-bind (passed trace)
      (st:run-commands (st::make-command-sequence
                        (st::make-commands-spec 'registry) 10
                        (list (make-test-step 1 'create)
                              (make-test-step 2 'create)
                              (make-test-step 3 'use :id (v 2)))
                        :validated t))
    (true passed)
    (is equal '(1 2 20) (entry-results trace))
    (is eql 2 (st:command-argument
               (st:trace-entry-command
                (third (st:execution-trace-entries trace)))
               :id))))

(define-test run-commands-of-the-empty-sequence
  (multiple-value-bind (passed trace) (st:run-commands (sequence-of 'tally))
    (true passed)
    (is equal '() (st:execution-trace-entries trace))))

;;; The context (D23)

(defvar *contexts* '())

(defclass watched-tally (tally) ())

(defmethod st:call-with-context ((model watched-tally) state function)
  (push (list :enter (tally-total state)) *contexts*)
  (unwind-protect (funcall function (list (tally-total state)))
    (push :exit *contexts*)))

(st:register-command 'watched-tally 'peek)

(define-test the-context-is-built-from-the-initial-state
  (let* ((*contexts* '())
         (sequence (gen:generate
                    (st:commands 'watched-tally
                                 :initial-state
                                 (make-instance 'watched-tally :total 9)
                                 :only 'peek)
                    :size 30 :seed 4)))
    (true (plusp (st:sequence-length sequence)))
    (multiple-value-bind (passed trace) (st:run-commands sequence)
      (true passed)
      (is eql 9 (first (entry-results trace))))
    (is equal '((:enter 9) :exit) (reverse *contexts*))
    (false (boundp 'st:*context*))))

;;; Postconditions

(define-test a-false-postcondition-fails-the-run
  (let ((*tally-ceiling* 4)
        (sequence (sequence-of 'tally '(bump :by 3) '(bump :by 3) '(peek))))
    (multiple-value-bind (passed trace) (st:run-commands sequence)
      (false passed)
      (false (st:execution-trace-passed-p trace))
      ;; The run stops at the first failing step.
      (is equal '(:ok :postcondition) (entry-verdicts trace))
      (let ((entry (st:execution-trace-failure trace)))
        (is eq (second (st:execution-trace-entries trace)) entry)
        (is eql 4 (st:trace-entry-result entry))
        ;; The assertion record of the check goes into the entry.
        (let ((record (first (st:trace-entry-records entry))))
          (of-type tc:assertion-record record)
          (is equal '(6 4) (tc:assertion-record-arguments record)))
        ;; The model state before the failing step.
        (is eql 3 (tally-total (st:trace-entry-state-before entry)))))))

(define-test the-verdict-is-one-assertion
  ;; D19: the verdict is recorded in the enclosing scope, the assertions of
  ;; the postcondition are not.
  (let ((*tally-ceiling* 4))
    (multiple-value-bind (value records count)
        (tc:with-assertion-scope
          (st:run-commands (sequence-of 'tally '(bump :by 3) '(bump :by 3))))
      (false value)
      (is eql 1 count)
      (is eql 1 (length records))
      (let ((record (first records)))
        (is eq 'st:run-commands (tc:assertion-record-operator record))
        (is equal '(:postcondition bump) (tc:assertion-record-detail record))
        (is eq :falsified (tc:assertion-record-failure-class record)))))
  (multiple-value-bind (value records count)
      (tc:with-assertion-scope
        (st:run-commands (sequence-of 'tally '(bump :by 3) '(peek))))
    (true value)
    (is equal '() records)
    (is eql 1 count))
  (true (tc:assertion-operator-p 'st:run-commands))
  (true (tc:assertion-operator-p 'st:run-parallel-commands)))

(tc:defproperty hidden-verdict ((cmds (st:commands 'tally)))
  ;; The body ends in a form that returns true; the failed run still
  ;; counts.
  (st:run-commands cmds)
  t)

(define-test forms-after-run-commands-cannot-hide-a-failure
  (let* ((*tally-ceiling* 4)
         (result (quiet-check 'hidden-verdict :seed 1)))
    (false (tc:result-passed-p result))
    (is equal '(:postcondition bump) (failure-detail result)))
  (true (tc:result-passed-p (quiet-check 'hidden-verdict :seed 1))))

;;; Invariants

(defclass bounded-tally (tally) ())
(st:register-command 'bounded-tally 'bump)

(defmethod st:invariant and ((state bounded-tally))
  (tc:is (< (tally-total state) 5)))

(define-test a-false-invariant-fails-the-run
  (multiple-value-bind (passed trace)
      (st:run-commands (sequence-of 'bounded-tally '(bump :by 3) '(bump :by 3)))
    (false passed)
    (is equal '(:ok :invariant) (entry-verdicts trace))
    (let ((entry (st:execution-trace-failure trace)))
      (is eql 1 (length (st:trace-entry-records entry)))
      (is eql 3 (tally-total (st:trace-entry-state-before entry)))))
  (multiple-value-bind (value records)
      (tc:with-assertion-scope
        (st:run-commands (sequence-of 'bounded-tally '(bump :by 3)
                                      '(bump :by 3))))
    (declare (ignore value))
    (is equal '(:invariant bump)
        (tc:assertion-record-detail (first records)))))

;;; Conditions

(define-condition vault-locked (error) ())

(defvar *vault-opens* t)

(st:defmodel vault ()
  ((locked :initform t)))

(st:defcommand unlock (vault) ()
  (:run  :unlocked)
  (:next :locked nil))

(st:defcommand withdraw (vault) ((amount (gen:integer 1 9)))
  (:signals vault-locked)
  (:run  (if *vault-opens*
             amount
             (error 'vault-locked)))
  (:post (if locked
             (tc:is (st:signalled-p result))
             (tc:is= amount result))))

(st:defcommand rattle (vault) ()
  (:run  (error "The door fell off.")))

(define-test an-expected-condition-is-a-result
  ;; The vault never opens: WITHDRAW signals, which (:signals ...) allows,
  ;; and the postcondition decides whether signalling was right.
  (let ((*vault-opens* nil))
    (multiple-value-bind (passed trace)
        (st:run-commands (sequence-of 'vault '(withdraw :amount 5)))
      (true passed)
      (let ((result (first (entry-results trace))))
        (true (st:signalled-p result))
        (is eq 'vault-locked (st:signalled-type result))
        (of-type vault-locked (st:signalled-condition result))))
    ;; After UNLOCK the model expects the money: the postcondition fails.
    (multiple-value-bind (passed trace)
        (st:run-commands (sequence-of 'vault '(unlock) '(withdraw :amount 5)))
      (false passed)
      (is equal '(:ok :postcondition) (entry-verdicts trace)))))

(define-test an-unexpected-condition-fails-the-step
  (multiple-value-bind (passed trace)
      (st:run-commands (sequence-of 'vault '(unlock) '(rattle)))
    (false passed)
    (is equal '(:ok :unexpected-condition) (entry-verdicts trace))
    (let ((entry (st:execution-trace-failure trace)))
      (true (st:signalled-p (st:trace-entry-result entry)))
      (true (contains-p "The door fell off"
                        (st:trace-entry-message entry)))))
  (multiple-value-bind (value records)
      (tc:with-assertion-scope
        (st:run-commands (sequence-of 'vault '(rattle))))
    (declare (ignore value))
    (let ((record (first records)))
      (is equal '(:unexpected-condition rattle simple-error)
          (tc:assertion-record-detail record))
      (is eq :signalled (tc:assertion-record-failure-class record)))))

(define-test catching
  (is eql 3 (st:catching (+ 1 2)))
  (let ((result (st:catching (error 'vault-locked))))
    (true (st:signalled-p result))
    (is eq 'vault-locked (st:signalled-type result)))
  ;; What the runner does not catch, CATCHING does not catch.
  (is eq :thrown (catch 'out (st:catching (throw 'out :thrown)))))

;;; Timeouts (D11)

(st:defmodel sleeper () ())

(st:defcommand nap (sleeper) ((seconds 0.05))
  (:timeout 0.01)
  (:run  (sleep seconds) :rested))

(st:defcommand blink (sleeper) ()
  (:timeout 5)
  (:run  :done))

(define-test a-late-command-times-out
  (is eql 0.01 (st:command-timeout (make-instance 'nap)))
  (is eql nil (st:command-timeout (make-instance 'peek)))
  (multiple-value-bind (passed trace)
      (st:run-commands (sequence-of 'sleeper '(blink) '(nap :seconds 0.05)
                                    '(blink)))
    (false passed)
    ;; Cooperative: the call returned, late.
    (is equal '(:ok :timeout) (entry-verdicts trace))
    (is eq :rested (st:trace-entry-result (st:execution-trace-failure trace)))
    (true (> (st:trace-entry-seconds (st:execution-trace-failure trace))
             0.01)))
  (multiple-value-bind (value records)
      (tc:with-assertion-scope
        (st:run-commands (sequence-of 'sleeper '(nap :seconds 0.05))))
    (declare (ignore value))
    (is equal '(:timeout nap)
        (tc:assertion-record-detail (first records)))
    (is eq :timeout (tc:assertion-record-failure-class (first records)))))

;;; Specification errors

(st:defmodel fickle ()
  ((evens :initform 0 :reader fickle-evens)))

(defvar *fickle-counter* 0)

(st:defcommand draw-number (fickle) ()
  (:run  (incf *fickle-counter*))
  ;; Wrong: branches on the result.  On a variable the test is false, on
  ;; an even number it is true.
  (:next :evens (if (and (integerp result) (evenp result))
                    (1+ evens)
                    evens)))

(tc:defproperty fickle-sequential ((cmds (st:commands 'fickle)))
  (setf *fickle-counter* 0)
  (st:run-commands cmds))

(define-test next-state-that-branches-on-its-result
  ;; D16: the state comparison after every step catches it.
  (let ((*fickle-counter* 0))
    (multiple-value-bind (passed trace)
        (st:run-commands (sequence-of 'fickle '(draw-number) '(draw-number)))
      (false passed)
      (is equal '(:ok :specification-error) (entry-verdicts trace))
      (let* ((entry (st:execution-trace-failure trace))
             (condition (st:trace-entry-condition entry)))
        (is eq :state-mismatch (st:specification-error-kind condition))
        ;; The report lists the slots that differ and says why.
        (true (contains-p "EVENS" (st:trace-entry-message entry)))
        (true (contains-p "must not depend on the result"
                          (st:trace-entry-message entry))))))
  ;; :CHECK-MODEL NIL turns the comparison off.
  (let ((*fickle-counter* 0))
    (true (st:run-commands (sequence-of 'fickle '(draw-number) '(draw-number))
                           :check-model nil)))
  ;; In a property: reported as a specification error, with its own
  ;; heading, and shrunk to the two steps it takes.
  (let* ((result (quiet-check 'fickle-sequential :seed 1))
         (failure (tc:result-failure result)))
    (false (tc:result-passed-p result))
    (is equal '(:specification-error draw-number) (failure-detail result))
    (is equal '(draw-number draw-number)
        (command-names (minimal-sequence result)))
    (let ((text (report-text failure)))
      (true (contains-p "has a specification error at DRAW-NUMBER" text))
      (true (contains-p "The model is at fault here" text))
      (true (contains-p "must not depend on the result" text)))))

(st:defmodel nosy ()
  ((failed :initform nil)))

(st:defcommand probe (nosy) ()
  (:run  42)
  ;; Wrong: asks whether a result that is not known yet is a condition.
  (:next :failed (st:signalled-p result)))

(define-test next-state-that-calls-signalled-p-on-its-result
  ;; It is a variable during generation: a specification error there.
  (let* ((result (quiet-check (tc:for-all ((cmds (st:commands 'nosy)))
                                (st:run-commands cmds))
                              :seed 1))
         (failure (tc:result-failure result)))
    (false (tc:result-passed-p result))
    (is eq :falsified (tc:failure-class failure))
    (is equal '(:specification-error probe) (failure-detail result))
    (is eq :symbolic-value
        (st:specification-error-kind
         (st:sequence-fault (minimal-sequence result))))
    (true (contains-p "has a specification error at PROBE"
                      (report-text failure)))))

(st:defmodel moody ()
  ((count :initform 0)))

(defvar *moody-limit* 100)

(st:defcommand poke (moody) ()
  ;; Wrong: depends on something that changes between generation and
  ;; execution.
  (:pre  (< count *moody-limit*))
  (:run  :poked)
  (:next :count (1+ count)))

(define-test a-precondition-false-at-execution
  (let ((sequence (sequence-of 'moody '(poke) '(poke) '(poke))))
    (true (st:run-commands sequence))
    (let ((*moody-limit* 2))
      (multiple-value-bind (passed trace) (st:run-commands sequence)
        (false passed)
        (is equal '(:ok :ok :specification-error) (entry-verdicts trace))
        (let ((entry (st:execution-trace-failure trace)))
          (false (st:trace-entry-executed entry))
          (is eq :precondition
              (st:specification-error-kind
               (st:trace-entry-condition entry))))))))

(st:defmodel clumsy ()
  ((value :initform 0)))

(st:defcommand fumble (clumsy) ()
  (:run  :ok)
  (:post (plusp (length result))))

(define-test errors-of-the-model-are-specification-errors
  (multiple-value-bind (passed trace)
      (st:run-commands (sequence-of 'clumsy '(fumble)))
    (false passed)
    (let ((condition (st:trace-entry-condition
                      (st:execution-trace-failure trace))))
      (is eq :condition (st:specification-error-kind condition))
      (is eq 'st:postcondition (st:specification-error-operation condition))
      (is eq :dynamic (st:specification-error-phase condition))
      (of-type type-error (st:specification-error-cause condition)))))

;;; Symbolic calls

(defclass box () ((content :initarg :content :reader box-content)))

(defun make-box (content)
  (make-instance 'box :content content))

(st:defmodel boxing ()
  ((boxes :initform '())))

(st:defcommand wrap (boxing) ((x (gen:integer 0 5)))
  (:run  (list x))
  ;; MAKE-BOX returns a fresh instance at every call.  The symbolic and
  ;; the dynamic state still hold the same object, because symbolic calls
  ;; are memoised for one execution.
  (:next :boxes (cons (st:call 'make-box result) boxes)))

(st:defcommand unwrap (boxing) ((box (st:one-of-known boxes)))
  (:run  (box-content box))
  (:post (tc:is (listp result))))

(define-test a-symbolic-call-that-returns-a-fresh-instance
  (let ((result (quiet-check (tc:for-all ((cmds (st:commands 'boxing)))
                               (st:run-commands cmds))
                             :seed 1)))
    (true (tc:result-passed-p result))
    (true (assoc 'unwrap (st:command-frequencies result)))))

;;; The step hook (5.9)

(define-test the-step-hook
  (let* ((events '())
         (sequence (sequence-of 'tally '(bump :by 2) '(peek)))
         (hook (lambda (event execution step command &optional entry)
                 (push (list event
                             (st:command-name command)
                             (tally-total (st:execution-state execution))
                             (and entry (st:trace-entry-result entry)))
                       events)
                 (of-type st:execution execution)
                 (is eq sequence (st:execution-sequence execution))
                 (of-type st:step step)
                 nil)))
    (true (st:execution-trace-passed-p
           (st:execute-sequence sequence :step-hook hook)))
    (is equal '((:before bump 0 nil) (:after bump 2 2)
                (:before peek 2 nil) (:after peek 2 2))
        (reverse events))
    ;; The variable serves as well, and it is NIL in normal runs.
    (is eq nil st:*step-hook*)
    (setf events '())
    (let ((st:*step-hook* hook))
      (st:run-commands sequence))
    (is eql 4 (length events))))

(define-test the-step-hook-can-skip-and-replace
  (let ((sequence (sequence-of 'tally '(bump :by 2) '(bump :by 3) '(peek))))
    ;; Skipping the second step: neither the system nor the model sees
    ;; it, so the PEEK after it still agrees.
    (let ((trace (st:execute-sequence
                  sequence
                  :step-hook (lambda (event execution step command
                                      &optional entry)
                               (declare (ignore execution command entry))
                               (and (eq event :before)
                                    (= 2 (st:var-id (st:step-var step)))
                                    :skip)))))
      (is equal '(:ok :skipped :ok) (entry-verdicts trace))
      (is equal '(2 nil 2) (entry-results trace))
      (false (st:trace-entry-executed
              (second (st:execution-trace-entries trace)))))
    ;; Running a step with other arguments.
    (let ((trace (st:execute-sequence
                  (sequence-of 'tally '(bump :by 2))
                  :step-hook (lambda (event execution step command
                                      &optional entry)
                               (declare (ignore execution step command entry))
                               (and (eq event :before)
                                    (st:make-command 'bump '(:by 1)))))))
      (is equal '(1) (entry-results trace)))))

;;; Findings of the review

(defun pick-id (pair)
  (car pair))

(st:defmodel handles ()
  ((handle :initform nil)))

(st:defcommand make-handle (handles) ()
  (:pre  (null handle))
  (:run  42)
  (:next :handle result))

(st:defcommand use-handle (handles) ((id (st:call 'pick-id handle)))
  (:pre  (and handle t))
  (:run  id))

(define-test an-error-in-a-symbolic-call-of-an-argument-fails-the-step
  ;; PICK-ID is applied to 42 when the arguments are resolved.  The step
  ;; fails as a specification error; the run keeps its trace and verdict.
  (multiple-value-bind (passed trace)
      (st:run-commands
       (st::make-command-sequence
        (st::make-commands-spec 'handles) 10
        (list (make-test-step 1 'make-handle)
              (make-test-step 2 'use-handle :id (st:call 'pick-id (v 1))))
        :validated t))
    (false passed)
    (is equal '(:ok :specification-error) (entry-verdicts trace))
    (let* ((entry (st:execution-trace-failure trace))
           (condition (st:trace-entry-condition entry)))
      (false (st:trace-entry-executed entry))
      (is eq 'st:resolve (st:specification-error-operation condition))
      (of-type type-error (st:specification-error-cause condition))))
  (let ((result (quiet-check (tc:for-all ((cmds (st:commands 'handles)))
                               (st:run-commands cmds))
                             :seed 1)))
    (is equal '(:specification-error use-handle) (failure-detail result))
    (true (contains-p "model before USE-HANDLE"
                      (report-text (tc:result-failure result))))))

(defvar *executed-commands* '())

(defclass recorded-tally (tally) ())
(defclass note-it (st:command) ((items :initarg :items)))
(st:register-command 'recorded-tally 'note-it)

(defmethod st:execute ((command note-it) context)
  (declare (ignore context))
  (push command *executed-commands*)
  :noted)

(define-test execute-gets-a-command-of-its-own
  ;; Even when no argument was symbolic: a method that changed its command
  ;; would otherwise change the pinned case.
  (let* ((*executed-commands* '())
         (sequence (st::make-command-sequence
                    (st::make-commands-spec 'recorded-tally) 10
                    (list (make-test-step 1 'note-it :items '(1 2)))
                    :validated t))
         (step (svref (st:sequence-steps sequence) 0)))
    (true (st:run-commands sequence))
    (isnt eq (st:step-command step) (first *executed-commands*))
    (true (st:state-equal (st:step-command step)
                          (first *executed-commands*)))))

(st:defmodel lenient-model ()
  ((n :initform 0)))

(st:defcommand count-up (lenient-model) ()
  (:run  (list :wrong))
  (:next :n (1+ n))
  ;; Assertion style: the clause ends in WHEN, which returns NIL while N
  ;; is small.  Its assertions decide, as in a property body (D19).
  (:post (when (>= n 2)
           (tc:is (eq result :right)))))

(st:defcommand guarded-up (lenient-model) ()
  ;; The same for a precondition.
  (:pre  (dolist (limit '(5 4))
           (tc:is (< n limit))))
  (:run  :ok)
  (:next :n (1+ n)))

(st:defcommand plain-up (lenient-model) ()
  ;; Boolean style: no assertion operator, so the value counts.
  (:run  :ok)
  (:post (when (>= n 2) nil)))

(define-test clauses-that-name-an-assertion-operator-are-judged-by-it
  (flet ((verdicts (&rest names)
           (entry-verdicts
            (nth-value 1 (st:run-commands
                          (apply #'sequence-of 'lenient-model
                                 (mapcar #'list names)))))))
    ;; No assertion ran, or none was false: the postcondition holds.
    (is equal '(:ok :ok) (verdicts 'count-up 'count-up))
    ;; A false assertion fails it, with its record.
    (is equal '(:ok :ok :postcondition)
        (verdicts 'count-up 'count-up 'count-up))
    ;; A clause without assertions is a boolean.
    (is equal '(:postcondition) (verdicts 'plain-up)))
  ;; A precondition in assertion style holds while its assertions do, and
  ;; records nothing outside.
  (multiple-value-bind (value records count)
      (tc:with-assertion-scope
        (list (st:precondition (make-instance 'lenient-model)
                               (make-instance 'guarded-up))
              (st:precondition (st:update (make-instance 'lenient-model) :n 4)
                               (make-instance 'guarded-up))))
    (is equal '(t nil) value)
    (is equal '() records)
    (is eql 0 count)))

(define-test long-traces-stay-in-order
  (let* ((sequence (apply #'sequence-of 'tally
                          (loop repeat 300 collect '(peek))))
         (trace (st:execute-sequence sequence)))
    (is eql 300 (length (st:execution-trace-entries trace)))
    (true (every (lambda (entry step) (eq step (st:trace-entry-step entry)))
                 (st:execution-trace-entries trace)
                 (coerce (st:sequence-steps sequence) 'list)))))

;;; Code under test that modifies its arguments

(st:defmodel sorting () ())

(st:defcommand smallest-first (sorting) ((xs (gen:list (gen:integer 0 100))))
  ;; The bug shows for four numbers of which the first is above the last.
  ;; And the function is destructive, as SORT may be.
  (:run (let ((bug (and (>= (length xs) 4)
                        (> (first xs) (car (last xs))))))
          (sort xs #'<)
          (if bug :bug :ok)))
  (:post (tc:is (eq result :ok))))

(tc:defproperty sorting-sequential ((cmds (st:commands 'sorting)))
  (st:run-commands cmds))

(define-test the-system-cannot-change-the-case
  ;; EXECUTE gets copies of the argument data: a command that sorts its
  ;; list in place changes neither the pinned case nor the trace.
  (let* ((xs (list 9 3 7 1))
         (sequence (sequence-of 'sorting (list 'smallest-first :xs xs)))
         (step (svref (st:sequence-steps sequence) 0)))
    (multiple-value-bind (passed trace) (st:run-commands sequence)
      (false passed)
      (is equal '(9 3 7 1) xs)
      (is eq xs (st:command-argument (st:step-command step) :xs))
      (is equal '(9 3 7 1)
          (st:command-argument
           (st:trace-entry-command (st:execution-trace-failure trace))
           :xs)))
    ;; The case fails every time it runs, not only the first time.
    (false (st:run-commands sequence)))
  ;; So the failure shrinks, to the smallest such list, and is not flaky.
  (let* ((result (quiet-check 'sorting-sequential :seed 1 :cases 300))
         (failure (tc:result-failure result)))
    (of-type tc:falsified failure)
    (true (tc:failure-deterministic-p failure))
    (is equal '((smallest-first (1 0 0 0))) (calls (minimal-sequence result)))
    (true (contains-p "(smallest-first (quote (1 0 0 0)))"
                      (string-downcase (report-text failure))))))

(define-test fresh-data-copies-the-case-and-shares-the-results
  (let* ((result (list :a :handle))
         (text (make-array 3 :element-type 'character :initial-contents "abc"))
         (inner (list 1 2))
         (table (make-hash-table :test 'equal))
         (value (list inner text (vector (v 1) inner) (v 1)
                      (st:call 'first (v 1)) table #*101 'symbol 4.5))
         (environment (env 1 result)))
    (setf (gethash "key" table) inner)
    (let ((copy (st::fresh-data value environment)))
      (true (equalp (list inner text (vector result inner) result :a
                          table #*101 'symbol 4.5)
                    copy))
      ;; What the case holds is new all the way down ...
      (isnt eq value copy)
      (isnt eq inner (first copy))
      (isnt eq text (second copy))
      (isnt eq inner (aref (third copy) 1))
      (isnt eq table (sixth copy))
      (isnt eq inner (gethash "key" (sixth copy)))
      (isnt eq (seventh value) (seventh copy))
      ;; ... and a result is the object the system returned.
      (is eq result (aref (third copy) 0))
      (is eq result (fourth copy)))
    ;; Nothing was changed in place.
    (is eq inner (first value))
    (true (st:var-p (fourth value))))
  ;; A dotted list, a long list, an adjustable vector with a fill pointer.
  (is equal '(1 2 . 3) (st::fresh-data '(1 2 . 3) (env)))
  (let ((long (make-list 200000 :initial-element 0)))
    (is eql 200000 (length (st::fresh-data long (env)))))
  (let* ((vector (make-array 4 :adjustable t :fill-pointer 2
                               :initial-contents (list "a" "b" "c" "d")))
         (copy (st::fresh-data vector (env))))
    (is eql 2 (length copy))
    (true (adjustable-array-p copy))
    (isnt eq (aref vector 0) (aref copy 0))
    (is equal "a" (aref copy 0))))

(st:defmodel pairs ()
  ((made :initform '())))

(defvar *pairs-seen* '())

(st:defcommand build-pair (pairs) ()
  (:run (list 1 2))
  (:next :made (cons result made)))

(st:defcommand show-pair (pairs) ((pair (st:one-of-known made)))
  (:weight (if made 1 0))
  (:run (push pair *pairs-seen*) :shown))

(define-test a-result-reaches-a-later-command-as-the-object-it-is
  ;; Only the data of the case is copied.  A list the system returned is
  ;; passed back to it as that list: it may know its objects by identity.
  (let ((*pairs-seen* '()))
    (multiple-value-bind (passed trace)
        (st:run-commands (st::make-command-sequence
                          (st::make-commands-spec 'pairs) 10
                          (list (make-test-step 1 'build-pair)
                                (make-test-step 2 'show-pair :pair (v 1)))
                          :validated t))
      (true passed)
      (is eq (first (entry-results trace)) (first *pairs-seen*)))))

(define-test a-replaced-command-gets-copies-too
  ;; The command a step hook puts in place of the step's own: the arguments
  ;; it supplies are copied, and those it took over are the step's.
  (let* ((replacement-xs (list 4 3 2 1))
         (sequence (sequence-of 'sorting (list 'smallest-first
                                               :xs (list 2 1)))))
    (st:execute-sequence
     sequence
     :step-hook (lambda (phase execution step command &optional entry)
                  (declare (ignore execution step entry))
                  (when (eq phase :before)
                    (st:copy-command command :xs replacement-xs))))
    (is equal '(4 3 2 1) replacement-xs)))
