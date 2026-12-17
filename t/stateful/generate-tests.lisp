;;;; generate-tests.lisp --- generation and validation of command sequences
;;;; (PLAN 5.4)

(in-package #:test.check.stateful.tests)

(defun steps-of (sequence)
  (coerce (st:sequence-steps sequence) 'list))

(defun valid-sequence-p (sequence)
  "True when no step of SEQUENCE uses an unbound variable and every
precondition holds on the symbolic state."
  (let ((state (st:sequence-initial-state sequence))
        (bound '()))
    (loop for step in (steps-of sequence)
          always (and (not (st:uses-unbound-variable-p step bound))
                      (st:precondition state (st:step-command step)))
          do (push (st:var-id (st:step-var step)) bound)
             (setf state (st:next-state state (st:step-command step)
                                        (st:step-var step))))))

;;; The shape of a case

(define-test commands-generates-a-sequence
  (let ((sequence (gen:generate (st:commands 'tally) :size 40 :seed 7)))
    (of-type st:command-sequence sequence)
    (is eq 'tally (st:sequence-model sequence))
    (of-type simple-vector (st:sequence-steps sequence))
    (true (plusp (st:sequence-length sequence)))
    (of-type tally (st:sequence-initial-state sequence))
    (false (st:sequence-initial-state-given-p sequence))
    ;; Variables are numbered from 1 in order.
    (is equal (loop for i from 1 to (st:sequence-length sequence) collect i)
        (step-ids (st:sequence-steps sequence)))
    (dolist (step (steps-of sequence))
      (of-type st:command (st:step-command step))
      ;; The buffer of a step: the choices of its arguments.
      (of-type tc:choices (st:step-buffer step)))
    (true (valid-sequence-p sequence))
    ;; The same seed gives the same case.
    (is equal (calls sequence)
        (calls (gen:generate (st:commands 'tally) :size 40 :seed 7)))))

(define-test commands-follow-the-size
  (is eql 0 (st:sequence-length
             (gen:generate (st:commands 'tally) :size 0 :seed 1)))
  (let ((small (sample-sequences (st:commands 'tally) :size 4))
        (large (sample-sequences (st:commands 'tally) :size 60)))
    (true (< (reduce #'+ small :key #'st:sequence-length)
             (reduce #'+ large :key #'st:sequence-length)))))

(define-test commands-are-valid-by-construction
  (dolist (generator (list (st:commands 'tally)
                           (st:commands 'registry)
                           (st:commands 'spans)
                           (st:commands 'pusher)
                           (st:commands 'test.check.stateful.tests.queue:queue)))
    (dolist (sequence (sample-sequences generator))
      (true (valid-sequence-p sequence)))))

;;; Weights

(define-test weights-depend-on-the-state
  ;; CLEAR has weight 0 while the total is 0: never first, never right
  ;; after another CLEAR.
  (let ((sequences (sample-sequences (st:commands 'tally) :count 60)))
    (true (some (lambda (sequence) (member 'clear (command-names sequence)))
                sequences))
    (dolist (sequence sequences)
      (let ((names (command-names sequence)))
        (isnt eq 'clear (first names))
        (false (search '(clear clear) names))))))

(defclass idle (st:model) ())
(defclass never (st:command) ())
(st:register-command 'idle 'never :weight 0)

(define-test no-positive-weight-ends-the-sequence
  (dolist (sequence (sample-sequences (st:commands 'idle) :count 10))
    (is eql 0 (st:sequence-length sequence)))
  (true (some #'st:sequence-stuck-p
              (sample-sequences (st:commands 'idle) :count 10))))

(define-test invalid-weights-are-specification-errors
  (fail (gen:generate (st:commands 'tally :weights '(bump -1))))
  (fail (st:commands 'no-such-model))
  (fail (st:commands 'bump)))

;;; Per-run filters

(define-test only-and-except
  (dolist (sequence (sample-sequences (st:commands 'tally :only '(bump peek))))
    (false (member 'clear (command-names sequence))))
  (dolist (sequence (sample-sequences (st:commands 'tally :only 'peek)))
    (true (every (lambda (name) (eq name 'peek)) (command-names sequence))))
  (dolist (sequence (sample-sequences (st:commands 'tally :except '(peek))))
    (false (member 'peek (command-names sequence))))
  (true (some (lambda (sequence) (member 'bump (command-names sequence)))
              (sample-sequences (st:commands 'tally :except '(peek))))))

(define-test per-run-weights
  (flet ((share (name sequences)
           (let ((names (mapcan #'command-names sequences)))
             (/ (count name names) (max 1 (length names))))))
    ;; A weight of 0 excludes the command for the run.
    (is eql 0 (share 'peek (sample-sequences
                            (st:commands 'tally :weights '(peek 0)))))
    ;; A plist or an alist; a heavy command dominates.
    (true (> (share 'peek (sample-sequences
                           (st:commands 'tally :weights '(peek 50))))
             8/10))
    (true (> (share 'peek (sample-sequences
                           (st:commands 'tally :weights '((peek . 50)))))
             8/10))
    ;; A per-run weight does not bring back a command the model excludes
    ;; in a state: CLEAR is still never first.
    (dolist (sequence (sample-sequences
                       (st:commands 'tally :weights '(clear 100))))
      (isnt eq 'clear (first (command-names sequence))))))

;;; The initial state (D23)

(define-test commands-from-a-given-initial-state
  (let* ((state (make-instance 'tally :total 5))
         (sequences (sample-sequences
                     (st:commands 'tally :initial-state state))))
    (dolist (sequence sequences)
      (is eq state (st:sequence-initial-state sequence))
      (true (st:sequence-initial-state-given-p sequence))
      (true (valid-sequence-p sequence)))
    ;; With a positive total CLEAR can come first.
    (true (some (lambda (sequence) (eq 'clear (first (command-names sequence))))
                sequences))))

;;; Arguments

(define-test arguments-are-generated-in-sequence
  ;; D20: the generator of HI uses LO.
  (let ((sequences (sample-sequences (st:commands 'spans))))
    (true (some (lambda (sequence) (plusp (st:sequence-length sequence)))
                sequences))
    (dolist (sequence sequences)
      (loop for (nil lo hi) in (calls sequence)
            do (true (<= 0 lo 10))
               (true (<= lo hi 20))))))

(defclass shorthand (st:model) ())
(defclass shorthand-call (st:command)
  ((a :initarg :a) (b :initarg :b) (c :initarg :c)))
(st:register-command 'shorthand 'shorthand-call)

(defmethod st:arguments ((state shorthand) (command shorthand-call))
  ;; A plist of generators and constants, drawn in plist order.
  (list :a (gen:integer 0 5) :b :constant :c (gen:integer 10 12)))

(define-test arguments-plist-shorthand
  (let ((sequences (sample-sequences (st:commands 'shorthand))))
    (true (some (lambda (sequence) (plusp (st:sequence-length sequence)))
                sequences))
    (dolist (sequence sequences)
      (loop for (nil a b c) in (calls sequence)
            do (true (<= 0 a 5))
               (is eq :constant b)
               (true (<= 10 c 12))))))

(defclass sloppy (st:model) ())
(defclass sloppy-call (st:command) ((a :initarg :a)))
(st:register-command 'sloppy 'sloppy-call)

(defmethod st:arguments ((state sloppy) (command sloppy-call))
  (list :b 1))

(define-test arguments-that-do-not-fit-are-specification-errors
  ;; The fault ends the sequence and stays with it.
  (let ((sequence (faulty-sequence (st:commands 'sloppy))))
    (is eq :invalid-arguments
        (st:specification-error-kind (st:sequence-fault sequence)))
    (is eql nil (st:sequence-fault-step sequence)))
  ;; The plain generation function signals it.
  (true (signals-specification-error
         :invalid-arguments
         (lambda ()
           (loop for seed from 1 to 5
                 do (st::generate-sequence
                     (st::make-commands-spec 'sloppy)
                     (tc:make-replay-source (tc:choices 1 0 1 0)) 30))))))

(define-test one-of-known
  ;; USE takes one of the ids CREATE returned: a variable bound earlier.
  (let ((sequences (sample-sequences (st:commands 'registry))))
    (true (some (lambda (sequence) (member 'use (command-names sequence)))
                sequences))
    (dolist (sequence sequences)
      (let ((created '()))
        (loop for step in (steps-of sequence)
              for command = (st:step-command step)
              do (ecase (st:command-name command)
                   (create (push (st:var-id (st:step-var step)) created))
                   (use (let ((id (st:command-argument command :id)))
                          (true (st:var-p id))
                          (true (member (st:var-id id) created)))))))))
  ;; On an empty collection the draw is rejected: with nothing but USE no
  ;; step can be generated, and the sequence ends stuck.
  (dolist (sequence (sample-sequences (st:commands 'registry :only 'use)
                                      :count 10))
    (is eql 0 (st:sequence-length sequence)))
  ;; The generator itself.
  (is eql 7 (gen:generate (st:one-of-known '(7))))
  (true (member (gen:generate (st:one-of-known #(1 2 3))) '(1 2 3)))
  (is equal '(nil t)
      (multiple-value-list
       (tc:catch-rejection
         (gen:draw (st:one-of-known '())
                   (tc:make-replay-source (tc:choices)) 10)))))

;;; Retries and stuck sequences

(defclass picky (st:model) ())
(defclass refused (st:command) ())
(st:register-command 'picky 'refused)

(defvar *refusals* 0)

(defmethod st:precondition and ((state picky) (command refused))
  (incf *refusals*)
  nil)

(define-test bounded-retries
  ;; A precondition that never holds: the step is retried a bounded number
  ;; of times, then the sequence ends there and the case is kept.
  (let* ((*refusals* 0)
         (sequence (gen:generate (st:commands 'picky) :size 50 :seed 3)))
    (is eql 0 (st:sequence-length sequence))
    (true (st:sequence-stuck-p sequence))
    (is eql 10 *refusals*))
  (let ((*refusals* 0))
    (gen:generate (st:commands 'picky :max-attempts 3) :size 50 :seed 3)
    (is eql 3 *refusals*))
  (false (st:sequence-stuck-p
          (gen:generate (st:commands 'tally) :size 30 :seed 3))))

(define-test stuck-statistics-and-the-warning
  (let ((result (quiet-check (tc:for-all ((cmds (st:commands 'picky)))
                               (st:run-commands cmds))
                             :cases 50 :seed 1)))
    (true (tc:result-passed-p result))
    (true (> (st:stuck-ratio result) 2/10))
    (let ((text (report-text result)))
      (true (contains-p "Warning" text))
      (true (contains-p "ended early because no command could be generated"
                        text))))
  (let ((result (quiet-check 'tally-sequential :cases 50 :seed 1)))
    (true (tc:result-passed-p result))
    (is eql 0 (st:stuck-ratio result))
    (false (contains-p "Warning" (report-text result)))))

(define-test command-frequency-table
  (let* ((result (quiet-check 'tally-sequential :cases 50 :seed 1))
         (frequencies (st:command-frequencies result))
         (text (report-text result)))
    (is equal '(bump clear peek)
        (sort (mapcar #'car frequencies) #'string<))
    (true (every #'plusp (mapcar #'cdr frequencies)))
    (true (apply #'>= (mapcar #'cdr frequencies)))
    (true (contains-p "commands:" text))
    (true (contains-p "% BUMP" text))
    (true (contains-p "% PEEK" text))))

;;; Callouts (the seam for the mocking layer)

(defstruct expectation name answer)

(defmethod st::callout-answers ((callouts expectation))
  (list (list (expectation-name callouts) (expectation-answer callouts))))

(defclass paying (st:model) ((paid :initform 0 :reader paid)))
(defclass pay (st:command) ((amount :initarg :amount)))
(st:register-command 'paying 'pay)

(defmethod st:arguments ((state paying) (command pay))
  (list :amount (gen:integer 1 9)))

(defmethod st:callouts ((state paying) (command pay))
  (gen:fmap (lambda (ok) (make-expectation :name 'charge
                                           :answer (if ok :ok :declined)))
            (gen:boolean)))

(defmethod st:next-state ((state paying) (command pay) result)
  (declare (ignore result))
  ;; An answer is a real value in the symbolic phase too.
  (if (eq :ok (st:answer command 'charge))
      (st:update state :paid (+ (paid state)
                                (st:command-argument command :amount)))
      state))

(define-test callouts-are-drawn-with-the-step
  (let ((sequences (sample-sequences (st:commands 'paying))))
    (true (some (lambda (sequence) (plusp (st:sequence-length sequence)))
                sequences))
    (dolist (sequence sequences)
      (dolist (step (steps-of sequence))
        (of-type expectation (st:step-callouts step))
        (is eq (expectation-answer (st:step-callouts step))
            (st:answer (st:step-command step) 'charge))))
    (true (some (lambda (sequence)
                  (some (lambda (step)
                          (eq :declined
                              (st:answer (st:step-command step) 'charge)))
                        (steps-of sequence)))
                sequences)))
  ;; Without a method a step expects nothing.
  (dolist (step (steps-of (gen:generate (st:commands 'tally) :size 30 :seed 2)))
    (is equal '() (st:step-callouts step))
    (is equal '() (st:command-answers (st:step-command step)))))

;;; Validation

(defun registry-sequence ()
  "A registry case with a USE of every CREATE, from a fixed seed."
  (loop for seed from 1
        for sequence = (gen:generate (st:commands 'registry)
                                     :size 40 :seed seed)
        when (and (member 'use (command-names sequence))
                  (> (count 'create (command-names sequence)) 1))
          return sequence))

(define-test validation-drops-steps-with-unbound-variables
  (let* ((sequence (registry-sequence))
         (steps (st:sequence-steps sequence))
         (creates (remove 'create steps
                          :key (lambda (step)
                                 (st:command-name (st:step-command step)))
                          :test-not #'eq))
         (victim (elt creates 0))
         (dependants (count-if (lambda (step)
                                 (member (st:var-id (st:step-var victim))
                                         (st:variables-of step)))
                               steps)))
    (multiple-value-bind (kept changedp)
        (st::validate-steps (st:sequence-initial-state sequence)
                            (remove victim steps))
      (is eql (- (length steps) 1 dependants) (length kept))
      (is eq (plusp dependants) changedp)
      (false (member (st:var-id (st:step-var victim))
                     (mapcan #'st:variables-of (copy-list kept)))))
    ;; A valid case is left alone.
    (multiple-value-bind (kept changedp)
        (st::validate-steps (st:sequence-initial-state sequence) steps)
      (false changedp)
      (true (every #'eq kept steps)))))

(define-test validation-drops-steps-whose-precondition-fails
  ;; Without the NEW the queue commands have no queue.
  (let* ((sequence (loop for seed from 1
                         for sequence = (gen:generate
                                         (st:commands
                                          'test.check.stateful.tests.queue:queue)
                                         :size 30 :seed seed)
                         when (> (st:sequence-length sequence) 3)
                           return sequence))
         (steps (st:sequence-steps sequence)))
    (is eq 'test.check.stateful.tests.queue:new (first (command-names sequence)))
    (is equal '()
        (st::validate-steps (st:sequence-initial-state sequence)
                            (subseq steps 1)))))

(define-test validation-against-another-initial-state
  ;; The pin validates a replayed case against the state its generator was
  ;; given; a case that starts with CLEAR needs a positive total.
  (let* ((rich (make-instance 'tally :total 5))
         (generator (st:commands 'tally :initial-state rich))
         (sequence (loop for seed from 1
                         for sequence = (gen:generate generator
                                                      :size 30 :seed seed)
                         when (eq 'clear (first (command-names sequence)))
                           return sequence))
         (same (st::make-draw-context (st::sequence-spec sequence) 30))
         (poor (st::make-draw-context
                (st::make-commands-spec 'tally) 30)))
    ;; Valid as it stands: the very same object comes back.
    (is eq sequence (tc:validate-pinned-value sequence same))
    (let ((repaired (tc:validate-pinned-value sequence poor)))
      (isnt eq sequence repaired)
      (is eql 0 (tally-total (st:sequence-initial-state repaired)))
      (true (< (st:sequence-length repaired) (st:sequence-length sequence)))
      (isnt eq 'clear (first (command-names repaired)))
      (true (valid-sequence-p repaired))
      ;; The original is untouched.
      (is eq 'clear (first (command-names sequence))))))

;;; Data forms of a case

(define-test sequences-are-saved-as-data
  (let* ((sequence (registry-sequence))
         (context (st::make-draw-context (st::sequence-spec sequence) 40)))
    (multiple-value-bind (form savablep) (tc:pinned-value-data-form sequence)
      (true savablep)
      (is eq :commands (first form))
      (is eq 'registry (second form))
      ;; Printed and read back under standard syntax, nothing is lost.
      (let* ((text (with-standard-io-syntax (prin1-to-string form)))
             (read (with-standard-io-syntax
                     (let ((*read-eval* nil)) (read-from-string text))))
             (loaded (tc:load-pinned-value 'st:commands read context)))
        (of-type st:command-sequence loaded)
        (is equal (calls sequence) (calls loaded))
        (is equal (step-ids (st:sequence-steps sequence))
            (step-ids (st:sequence-steps loaded)))
        (true (every (lambda (a b)
                       (equalp (st:step-buffer a) (st:step-buffer b)))
                     (st:sequence-steps sequence) (st:sequence-steps loaded)))
        (is = (tc:pinned-value-hash sequence) (tc:pinned-value-hash loaded))))))

(define-test stale-data-forms
  (let ((context (st::make-draw-context (st::make-commands-spec 'registry) 10)))
    (flet ((stale-p (form)
             (handler-case (progn (tc:load-pinned-value 'st:commands form
                                                        context)
                                  nil)
               (tc:stale-entry (condition)
                 (equal "the model" (tc:stale-entry-reason condition))))))
      (false (stale-p '(:commands registry
                        ((:step 1 (:command create ()) nil nil)))))
      ;; The command class is gone.
      (true (stale-p '(:commands registry
                       ((:step 1 (:command no-such-command ()) nil nil)))))
      ;; The arguments no longer fit the command's slots.
      (true (stale-p '(:commands registry
                       ((:step 1 (:command use (:id 1 :extra 2)) nil nil)))))
      (true (stale-p '(:commands registry
                       ((:step 1 (:command use ()) nil nil)))))
      ;; A command of another model, not registered for this one.
      (true (stale-p '(:commands registry
                       ((:step 1 (:command peek ()) nil nil)))))
      ;; A case of another model, or no case at all.
      (true (stale-p '(:commands tally
                       ((:step 1 (:command peek ()) nil nil)))))
      (true (stale-p '(:commands registry ((:bogus)))))
      (true (stale-p 42)))))

(defclass opaque-model (st:model) ())
(defclass opaque-call (st:command) ((f :initarg :f)))
(st:register-command 'opaque-model 'opaque-call)

(defmethod st:arguments ((state opaque-model) (command opaque-call))
  (list :f #'identity))

(define-test a-case-that-cannot-be-written-is-not-saved
  (let ((sequence (loop for seed from 1
                        for sequence = (gen:generate
                                        (st:commands 'opaque-model)
                                        :size 30 :seed seed)
                        when (plusp (st:sequence-length sequence))
                          return sequence)))
    (is equal '(nil nil)
        (multiple-value-list (tc:pinned-value-data-form sequence)))))

;;; A specification error during generation

(defclass prying (st:model) ((last :initform nil)))
(defclass pry (st:command) ())
(st:register-command 'prying 'pry)

(defmethod st:next-state ((state prying) (command pry) result)
  ;; Wrong: inspects the result, which is a variable during generation.
  (st:update state :last (1+ result)))

(define-test generation-reports-specification-errors
  (let* ((result (quiet-check (tc:for-all ((cmds (st:commands 'prying)))
                                (st:run-commands cmds))
                              :cases 30 :seed 1))
         (failure (tc:result-failure result)))
    (false (tc:result-passed-p result))
    ;; A failure of its own kind that names the command; it is
    ;; deterministic, so it is not flaky, and it shrinks to the one step
    ;; it takes.
    (is eq :falsified (tc:failure-class failure))
    (is equal '(:specification-error pry) (failure-detail result))
    (is equal '(pry) (command-names (minimal-sequence result)))
    (let* ((sequence (minimal-sequence result))
           (condition (st:sequence-fault sequence))
           (text (report-text failure))
           (run-text (report-text result)))
      (is eq :symbolic-value (st:specification-error-kind condition))
      (is eq :symbolic (st:specification-error-phase condition))
      (is eq (svref (st:sequence-steps sequence) 0)
          (st:sequence-fault-step sequence))
      (true (contains-p "has a specification error at PRY" text))
      (false (contains-p "then passed when it was replayed" text))
      ;; The case generated so far is printed, the faulty step marked.
      (true (contains-p "cmds =" text))
      (true (contains-p "(pry))" text))
      (true (contains-p "✗ specification error" text))
      (true (contains-p "must not inspect it" text))
      (true (contains-p "model before PRY" text))
      ;; The sequences that ended in the fault are counted.
      (false (contains-p "commands: 0 in" run-text))
      (true (contains-p "% PRY" run-text)))
    ;; The same seed gives the same failure again.
    (let ((again (quiet-check (tc:for-all ((cmds (st:commands 'prying)))
                                (st:run-commands cmds))
                              :cases 30 :seed 1)))
      (is equal '(:specification-error pry) (failure-detail again))
      (is eq :falsified (tc:failure-class (tc:result-failure again))))))

(st:defmodel adding ()
  ((total :initform 0)))

(st:defcommand add-result (adding) ()
  (:run  1)
  ;; Wrong: adds the result, a variable during generation, to a number.
  (:next :total (+ total result)))

(define-test a-fault-of-the-model-is-not-flaky
  ;; The scenario of the documentation: a :NEXT clause that computes with
  ;; the result.
  (let* ((result (quiet-check (tc:for-all ((cmds (st:commands 'adding)))
                                (st:run-commands cmds))
                              :seed 1))
         (failure (tc:result-failure result)))
    (is eq :falsified (tc:failure-class failure))
    (is equal '(:specification-error add-result) (failure-detail result))
    (is equal '((add-result)) (calls (minimal-sequence result)))
    ;; No system call is made for a case the model cannot describe.
    (multiple-value-bind (passed trace)
        (st:run-commands (minimal-sequence result))
      (false passed)
      (false (st:trace-entry-executed (st:execution-trace-failure trace))))))

(define-test a-faulty-case-is-not-saved-as-data
  ;; A fault met before a step was made cannot be rebuilt from the steps;
  ;; the entry falls back to the seed.
  (is equal '(nil nil)
      (multiple-value-list
       (tc:pinned-value-data-form
        (faulty-sequence (st:commands 'adding))))))

;;; Findings of the review

(st:defmodel reckless ()
  ((items :initform '())))

(st:defcommand grab (reckless) ((i (gen:integer 0 (1- (length items)))))
  ;; No weight and no precondition guard the empty state.
  (:run  i))

(define-test an-error-in-an-argument-form-is-a-specification-error
  ;; During fresh generation the fault is the model's, and the error names
  ;; the command.
  (let ((condition (st:sequence-fault
                    (faulty-sequence (st:commands 'reckless)))))
    (of-type st:specification-error condition)
    (is eq :condition (st:specification-error-kind condition))
    (is eq 'st:arguments (st:specification-error-operation condition))
    (of-type grab (st:specification-error-command condition))
    (true (contains-p "GRAB" (princ-to-string condition)))))

(defclass weighty (st:model) ())
(defclass light (st:command) ())
(defclass heavy (st:command) ())
(st:register-command 'weighty 'light :weight 0.1d0)
(st:register-command 'weighty 'heavy :weight 600)

(define-test float-weights
  ;; 0.1d0 is not a small rational; the weights still fit one choice.
  (let* ((sequences (sample-sequences (st:commands 'weighty) :size 60))
         (names (mapcan #'command-names sequences)))
    (true (> (count 'heavy names) (* 50 (count 'light names))))
    (true (plusp (count 'heavy names))))
  (is equal '(1 6000) (st::integer-weights '(0.1d0 600)))
  (is equal '(1 2 3) (st::integer-weights '(1 2 3)))
  (is equal '(1 2) (st::integer-weights '(1/2 1)))
  ;; Proportions that would need a huge total are rounded.
  (let ((weights (st::integer-weights (list 1 (expt 10 12) 1/3))))
    (true (every (lambda (weight) (typep weight '(integer 1))) weights))
    (true (<= (reduce #'+ weights) (+ (expt 2 32) (length weights))))))

(define-test unknown-names-in-the-filters-are-errors
  ;; A typo would otherwise give empty sequences and a passing property.
  (dolist (options '((:only (bmup)) (:only bmup) (:except (peek bmup))
                     (:weights (bmup 3)) (:weights ((bmup . 3)))
                     ;; A command of another model.
                     (:only (create))))
    (let ((text (handler-case (progn (apply #'st:commands 'tally options) nil)
                  (error (condition) (princ-to-string condition)))))
      (true (stringp text))
      (true (contains-p "is not a command of the model TALLY" text))
      (true (contains-p "BUMP, PEEK, CLEAR" text))))
  (true (st:commands 'tally :only '(bump) :except '(peek)
                            :weights '(clear 2))))

(st:defmodel peeping ()
  ((n :initform 0)))

(st:defcommand peep (peeping) ()
  ;; Wrong: a precondition has no context to read.
  (:pre  (or (st:context) t))
  (:run  :ok))

(define-test the-context-is-unbound-during-generation-whoever-bound-it
  ;; Inside ST:WITH-CONTEXT, or a property run from a command, the caller
  ;; has a context; generation must not see it (5.1).
  (let ((st:*context* :outer))
    (is eq :unbound-context
        (st:specification-error-kind
         (st:sequence-fault (faulty-sequence (st:commands 'peeping)))))
    (is eq :outer st:*context*)
    ;; Validation likewise.
    (true (signals-specification-error
           :unbound-context
           (lambda ()
             (st::validate-steps (make-instance 'peeping)
                                 (vector (make-test-step 1 'peep))))))))

;;; A case belongs to the model it was generated for

(st:defmodel left-model ()
  ((n :initform 0)))

(st:defmodel right-model ()
  ((n :initform 0)))

(st:defcommand left-op (left-model) ()
  (:run :left)
  (:next :n (1+ n)))

(st:defcommand right-op (right-model) ((x (gen:integer 0 3)))
  (:run (when (= x 3) (error "The right model's bug.")) :right)
  (:next :n (1+ n)))

(defvar *foreign-commands* '()
  "The commands a property met that its model does not have.")

(tc:defproperty either-model ((model (gen:element '(left-model right-model)))
                              (cmds (st:commands model)))
  (dolist (name (command-names cmds))
    (unless (st:registered-weight model name)
      (push (list model name) *foreign-commands*)))
  (st:run-commands cmds))

(define-test a-pinned-case-is-not-reused-for-another-model
  ;; Validated for another model, a case becomes that model's simplest
  ;; case; none of its steps is run against a model it was not made for.
  (let* ((sequence (find-if (lambda (sequence)
                              (plusp (st:sequence-length sequence)))
                            (sample-sequences (st:commands 'right-model))))
         (other (st::make-draw-context (st::make-commands-spec 'left-model)
                                       30))
         (repaired (tc:validate-pinned-value sequence other)))
    (is eq 'left-model (st::sequence-model repaired))
    (is eql 0 (st:sequence-length repaired))
    (of-type left-model (st:sequence-initial-state repaired))
    (true (tc:pinned-value-less-p repaired sequence))
    ;; The original is untouched.
    (is eq 'right-model (st::sequence-model sequence)))
  ;; The model is generated, and the shrinker tries the other one with the
  ;; commands it has: that candidate must not fail on RIGHT-OP.
  (let* ((*foreign-commands* '())
         (result (quiet-check 'either-model :seed 3 :cases 300))
         (minimal (minimal-sequence result)))
    (false (tc:result-passed-p result))
    (is equal '() *foreign-commands*)
    (is eq 'right-model (st::sequence-model minimal))
    (is equal '((right-op 3)) (calls minimal))))

(define-test a-pinned-case-keeps-only-the-commands-its-generator-allows
  ;; Two generators of one model that differ in :ONLY or :EXCEPT.
  (let* ((sequence (find-if (lambda (sequence)
                              (and (member 'bump (command-names sequence))
                                   (member 'peek (command-names sequence))))
                            (sample-sequences (st:commands 'tally))))
         (only (tc:validate-pinned-value
                sequence
                (st::make-draw-context
                 (st::make-commands-spec 'tally :only '(bump)) 30)))
         (except (tc:validate-pinned-value
                  sequence
                  (st::make-draw-context
                   (st::make-commands-spec 'tally :except '(bump)) 30))))
    (is equal (remove 'bump (command-names sequence) :test-not #'eq)
        (command-names only))
    (false (member 'bump (command-names except)))
    (true (valid-sequence-p except))
    ;; A saved case with a command the generator excludes is stale.
    (multiple-value-bind (form savedp) (tc:pinned-value-data-form sequence)
      (true savedp)
      (fail (tc:load-pinned-value
             'st:commands form
             (st::make-draw-context
              (st::make-commands-spec 'tally :only '(bump)) 30))
          'tc:stale-entry))))

(define-test the-largest-total-weight-is-a-constant-that-loads-twice
  ;; A bignum where fixnums are narrow; DEFCONSTANT would refuse to load
  ;; the file a second time there.
  (is = (expt 2 32) st::+max-total-weight+)
  (true (constantp 'st::+max-total-weight+))
  (finish (eval '(alexandria:define-constant st::+max-total-weight+
                  (expt 2 32) :test #'=))))
