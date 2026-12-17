;;;; report-tests.lisp --- reports of sequential failures (PLAN 5.10)

(in-package #:test.check.stateful.tests)

(defun printed-form (text &optional (package *package*))
  "The form of a case as a report TEXT prints it, read in PACKAGE."
  (let ((*package* (find-package package))
        (*read-eval* nil))
    (read-from-string text t nil :start (search "(let* " text))))

(defun failing-queue-result (bug &optional (seed 1))
  (let ((buffer:*bug* bug))
    (quiet-check 'test.check.stateful.tests.queue:queue-sequential
                 :seed seed :cases 300)))

;;; The report of a failing case

(define-test the-report-of-a-sequential-failure
  (let* ((result (failing-queue-result :size-modulo-capacity))
         (failure (tc:result-failure result))
         (text (report-text failure)))
    ;; The heading: what failed, and what shrinking did.
    (true (contains-p "✗ QUEUE-SEQUENTIAL falsified: postcondition of SIZE after"
                      text))
    (true (contains-p (format nil "; shrunk ~D → 3 commands ("
                              (st:sequence-length (original-sequence result)))
                      text))
    (true (contains-p " attempts, " text))
    ;; The case as a form, with the results from the observation.
    (true (contains-p "(let* ((q (new 1)))" text))
    (true (contains-p "(put q 0) " text))
    (true (contains-p "(size q)) " text))
    (true (contains-p "; => 0   ✗ postcondition" text))
    ;; The check that failed, with its assertion record.
    (true (contains-p "The postcondition of size does not hold." text))
    (true (contains-p "expected: 1" text))
    (true (contains-p "actual:   0" text))
    ;; The model state before the failing step.
    (true (contains-p "model before SIZE: #<QUEUE :ptr " text))
    (true (contains-p ":capacity 1 :items (0)>" text))
    ;; How to run it, and what the pasted form does not do.
    (true (contains-p "inside (st:with-context (queue) ...)." text))
    (true (contains-p "it checks no postcondition" text))
    (true (contains-p
           "(tc:recheck 'test.check.stateful.tests.queue:queue-sequential)"
           text))
    (true (contains-p "(st:step-through tc:*last-failure*)" text))
    (true (contains-p "replay: (tc:check " text))
    ;; The result of a mutable object is shown as it was when the step ran.
    (true (contains-p ":INPUT 0 :OUTPUT 0" text))
    ;; The report of the run ends with the command-frequency table.
    (let ((text (report-text result)))
      (true (contains-p "commands: " text))
      (true (contains-p "% PUT" text)))))

(define-test the-printed-case-runs-when-pasted
  (dolist (bug buffer:*bugs*)
    (let* ((result (failing-queue-result bug))
           (form (printed-form (report-text (tc:result-failure result))
                               '#:test.check.stateful.tests.queue))
           (entry (st:execution-trace-failure
                   (tc:observation-note
                    (tc:failure-minimal-observation (tc:result-failure result))
                    (minimal-sequence result)))))
      (is eq 'let* (first form))
      ;; Pasted inside ST:WITH-CONTEXT, with the bug still there, the form
      ;; makes the same calls and returns what the failing step returned.
      (is eql (st:trace-entry-result entry)
          (let ((buffer:*bug* bug))
            (eval `(st:with-context (test.check.stateful.tests.queue:queue)
                     ,form))))
      ;; It reproduces the calls, not the verdict: with the bug fixed it
      ;; runs just the same, and returns the right size.
      (is eql (length (slot-value (st:trace-entry-state-before entry)
                                  'test.check.stateful.tests.queue:items))
          (eval `(st:with-context (test.check.stateful.tests.queue:queue)
                   ,form))))))

(tc:defproperty vault-sequential ((cmds (st:commands 'vault)))
  (st:run-commands cmds))

(define-test a-step-with-an-expected-condition-is-printed-with-catching
  ;; The vault never opens.  While it is locked the model expects WITHDRAW
  ;; to signal; after UNLOCK it expects the money.
  (let* ((*vault-opens* nil)
         (result (quiet-check 'vault-sequential :seed 1 :only-if-needed nil
                                                :allow-other-keys t))
         (text (report-text (tc:result-failure result))))
    (is equal '(:postcondition withdraw) (failure-detail result))
    (is equal '((unlock) (withdraw 1)) (calls (minimal-sequence result)))
    (true (contains-p (as-printed "(st:catching (withdraw 1))") text))
    (true (contains-p "#<signalled VAULT-LOCKED>" text))
    ;; The pasted form runs to its end and returns the signalled object.
    (let ((value (eval `(st:with-context (vault) ,(printed-form text)))))
      (true (st:signalled-p value))
      (is eq 'vault-locked (st:signalled-type value)))))

(define-test a-step-that-signalled-unexpectedly-is-printed-bare
  (let* ((result (quiet-check 'vault-sequential :seed 1 :cases 300))
         (failure (tc:result-failure result))
         (text (report-text failure)))
    (is equal '(:unexpected-condition rattle simple-error)
        (failure-detail result))
    (is eq :signalled (tc:failure-class failure))
    (is equal '((rattle)) (calls (minimal-sequence result)))
    (true (contains-p "✗ VAULT-SEQUENTIAL failed: RATTLE signalled SIMPLE-ERROR"
                      text))
    (true (contains-p "(rattle)) " text))
    (false (contains-p "st:catching" text))
    (true (contains-p "✗ signalled" text))
    (true (contains-p "The door fell off." text))
    ;; Pasted, the case stops in the debugger at the failure.
    (fail (eval `(st:with-context (vault) ,(printed-form text))) 'simple-error)))

(tc:defproperty sleeper-sequential ((cmds (st:commands 'sleeper)))
  (st:run-commands cmds))

(define-test the-report-of-a-timeout
  (let* ((result (quiet-check 'sleeper-sequential :seed 1))
         (failure (tc:result-failure result))
         (text (report-text failure)))
    (is eq :timeout (tc:failure-class failure))
    (is equal '(:timeout nap) (failure-detail result))
    (true (contains-p "✗ SLEEPER-SEQUENTIAL timed out in NAP" text))
    (true (contains-p "✗ timeout (" text))
    (true (contains-p "its timeout is 0.01 s" text))))

;;; The form of a case

(define-test results-are-bound-where-they-are-used
  (flet ((form-of (&rest steps)
           (printed-form
            (with-output-to-string (stream)
              (st:write-sequence-form
               (st::make-command-sequence (st::make-commands-spec 'registry)
                                          10 steps :validated t)
               stream)))))
    ;; A result is named after the argument it is passed as.  One that is
    ;; bound only because a later binding follows it is declared ignorable.
    (is equal '(let* ((v1 (create))
                      (id (create)))
                 (declare (ignorable v1))
                 (use id))
        (form-of (make-test-step 1 'create)
                 (make-test-step 2 'create)
                 (make-test-step 3 'use :id (v 2))))
    ;; Two results with one name.
    (is equal '(let* ((id (create))
                      (id2 (create)))
                 (use id)
                 (use id2))
        (form-of (make-test-step 1 'create)
                 (make-test-step 2 'create)
                 (make-test-step 3 'use :id (v 1))
                 (make-test-step 4 'use :id (v 2))))
    ;; No result is used: everything is body.
    (is equal '(let* () (create) (create))
        (form-of (make-test-step 1 'create) (make-test-step 2 'create)))
    (is equal '(let* ()) (form-of))
    ;; The last step is a binding only when a variable is unbound.
    (is equal '(let* ((id (create))) (use id))
        (form-of (make-test-step 1 'create)
                 (make-test-step 2 'use :id (v 1))))))

(defclass varied (st:model) ())
(defclass varied-call (st:command)
  ((a :initarg :a) (b :initarg :b) (c :initarg :c) (d :initarg :d)))

(define-test arguments-are-printed-as-forms
  (let* ((sequence
           (st::make-command-sequence
            (st::make-commands-spec 'varied) 10
            (list (make-test-step 1 'varied-call :a 1 :b "two" :c :three
                                                 :d 'four)
                  (make-test-step 2 'varied-call
                                  :a '(1 (2 x)) :b (list 1 (v 1))
                                  :c (st:call 'car (v 1)) :d nil))
            :validated t))
         (form (printed-form (with-output-to-string (stream)
                               (st:write-sequence-form sequence stream)))))
    ;; Literals evaluate to themselves or are quoted; a variable is the
    ;; name of its binding; a symbolic call is the call.
    (is equal '(let* ((v1 (varied-call 1 "two" :three 'four)))
                 (varied-call '(1 (2 x)) (list 1 v1) (car v1) nil))
        form)))

(define-test print-pinned-value
  (let* ((result (failing-queue-result :size-modulo-capacity))
         (sequence (minimal-sequence result))
         (text (with-output-to-string (stream)
                 (tc:print-pinned-value sequence stream))))
    (is equal '(let* ((test.check.stateful.tests.queue::q
                       (test.check.stateful.tests.queue:new 1)))
                 (test.check.stateful.tests.queue:put
                  test.check.stateful.tests.queue::q 0)
                 (test.check.stateful.tests.queue:size
                  test.check.stateful.tests.queue::q))
        (printed-form text))
    (false (contains-p "=>" text))
    ;; The type is there in whatever case the Lisp prints it.
    (true (search "COMMAND-SEQUENCE" (prin1-to-string sequence)
                  :test #'char-equal))))

;;; A case that starts from a given state (D23)

(tc:defproperty tally-from-a-generated-state
    ((start (gen:integer 0 5))
     (cmds (st:commands 'tally
                        :initial-state (make-instance 'tally :total start))))
  (st:run-commands cmds))

(define-test the-report-prints-a-given-initial-state
  (let* ((*tally-ceiling* 7)
         (result (quiet-check 'tally-from-a-generated-state :seed 1 :cases 300))
         (failure (tc:result-failure result))
         (sequence (minimal-sequence result))
         (state (st:sequence-initial-state sequence))
         (text (report-text failure)))
    (false (tc:result-passed-p result))
    (true (st:sequence-initial-state-given-p sequence))
    (true (contains-p (format nil "initial state: #<TALLY :total ~D>"
                              (tally-total state))
                      text))
    (true (contains-p "(st:with-context (tally :initial-state ...) ...)" text))
    (true (contains-p "given the initial state above" text))
    ;; Pasted with that state, the form reproduces the failing call.
    (is eql 7 (eval `(st:with-context (tally :initial-state ,state)
                       ,(printed-form text))))))

;;; Strings and characters in the forms of a report

(st:defmodel report-greeter ()
  ())

(st:defcommand report-greet (report-greeter) ()
  (:run  "Hello BOB")
  (:post (tc:is (and (string= result "Hello World")
                     (char= #\H (char result 0)))
                "Name Was WRONG")))

(tc:defproperty report-greeter-sequential
    ((cmds (st:commands 'report-greeter)))
  (st:run-commands cmds))

(define-test a-report-prints-strings-and-characters-as-they-are
  ;; Symbols are printed in lower case; a string or a character inside a
  ;; form is not a symbol.
  (let* ((*package* (find-package '#:test.check.stateful.tests))
         (result (quiet-check 'report-greeter-sequential :seed 1 :cases 20))
         (text (report-text (tc:result-failure result))))
    (true (contains-p (as-printed (format nil "(tc:is (and (string= result \"Hello ~
World\") (char= #\\H (char result 0)))) was false: Name Was WRONG"))
                      text))
    (false (contains-p "hello world" text))
    (true (contains-p "; => \"Hello BOB\"" text))
    (true (contains-p "The postcondition of report-greet does not hold."
                      text))
    (true (contains-p "(st:with-context (report-greeter) ...)" text))))

;;; A case inside a larger value

(tc:defproperty tally-in-a-tuple
    ((pair (gen:tuple (st:commands 'tally) (gen:integer 0 3))))
  (st:run-commands (first pair)))

(define-test a-sequence-inside-another-value-is-still-reported
  (let* ((*tally-ceiling* 4)
         (result (quiet-check 'tally-in-a-tuple :seed 1 :cases 300))
         (text (report-text (tc:result-failure result))))
    (false (tc:result-passed-p result))
    (true (contains-p "commands:" text))
    (true (contains-p "✗ postcondition" text))
    (true (contains-p "model before BUMP" text))))

(define-test a-model-state-prints-its-slots
  (is string= "#<TALLY :total 3>"
      (prin1-to-string (make-instance 'tally :total 3)))
  (true (contains-p ":ptr #<var 1>"
                    (string-downcase
                     (prin1-to-string
                      (st:update (make-instance 'queue) :ptr (v 1)))))))

;;; Findings of the review

(define-test the-printed-form-reads-back-under-any-printer-settings
  (let* ((sequence
           (st::make-command-sequence
            (st::make-commands-spec 'varied) 10
            (list (make-test-step 1 'varied-call
                                  :a '(1 2 3 4 5 6) :b (vector 1 2 3)
                                  :c 255 :d '((((1)))))
                  (make-test-step 2 'varied-call
                                  :a 1.5d0 :b "Text" :c 'four :d (v 1)))
            :validated t))
         (expected '(let* ((d (varied-call '(1 2 3 4 5 6) #(1 2 3) 255
                                           '((((1))))))) 
                      (varied-call 1.5d0 "Text" 'four d))))
    (flet ((form ()
             (printed-form (with-output-to-string (stream)
                             (st:write-sequence-form sequence stream)))))
      (is equalp expected (form))
      (let ((*print-length* 3)) (is equalp expected (form)))
      (let ((*print-level* 2)) (is equalp expected (form)))
      (let ((*print-array* nil)) (is equalp expected (form)))
      (let ((*print-base* 16)) (is equalp expected (form)))
      (let ((*print-radix* t)) (is equalp expected (form)))
      (let ((*print-case* :capitalize)) (is equalp expected (form)))
      (let ((*print-pretty* t) (*print-right-margin* 20))
        (is equalp expected (form)))
      (let ((*read-default-float-format* 'double-float))
        (is equalp expected (form))))))

(define-test printing-a-case-interns-nothing
  ;; The made-up names of unnamed results are not left in the package.
  (let* ((package (make-package (gensym "REPORT-SCRATCH") :use '()))
         (sequence (st::make-command-sequence
                    (st::make-commands-spec 'registry) 10
                    (list (make-test-step 1 'create)
                          (make-test-step 2 'create)
                          (make-test-step 3 'use :id (v 2)))
                    :validated t)))
    (unwind-protect
         (let ((text (let ((*package* package))
                       (with-output-to-string (stream)
                         (st:write-sequence-form sequence stream)))))
           (true (contains-p "(v1 " text))
           (false (contains-p "#:" text))
           (is eql nil (find-symbol "V1" package)))
      (delete-package package))))

(define-test a-users-detail-does-not-get-a-stateful-heading
  ;; A detail of the same shape that a user's own assertion supplied.
  (let* ((result (quiet-check
                  (tc:for-all ((x (gen:integer 0 3)))
                    (tc:record-assertion nil :form '(mine)
                                             :detail '(:mine thing)))
                  :seed 1))
         (text (report-text (tc:result-failure result))))
    (is equal '(:mine thing) (failure-detail result))
    (false (contains-p "failed: mine" text))
    (true (contains-p "falsified" text))))

(define-test a-case-that-was-minimal-already-is-not-shrunk-from-n-to-n
  ;; A replayed entry holds the minimal case; the heading must not say
  ;; "shrunk 3 → 3 commands".  The pasteable forms name the property with
  ;; its package, as the core's replay line does.
  (with-temporary-database ()
    (let ((buffer:*bug* :size-modulo-capacity)
          (property 'test.check.stateful.tests.queue:queue-sequential))
      (tc:check property :seed 1 :cases 300 :reporter nil)
      (let ((text (report-text
                   (tc:result-failure (tc:recheck property :reporter nil)))))
        (true (contains-p "; 3 commands, no smaller case found (" text))
        (false (contains-p "shrunk 3 → 3" text))
        (true (contains-p
               "(tc:recheck 'test.check.stateful.tests.queue:queue-sequential)"
               text))
        (true (contains-p
               "(tc:check 'test.check.stateful.tests.queue:queue-sequential"
               text))))))
