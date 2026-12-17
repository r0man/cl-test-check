;;;; database-tests.lisp --- saved cases (PLAN 4.6, 5.4, phases 2 and 4)

(in-package #:test.check.stateful.tests)

(defun database-check (property &rest arguments)
  "Run PROPERTY with the failure database on and no report."
  (apply #'tc:check property (append arguments (list :reporter nil))))

(defun database-recheck (property &rest arguments)
  (apply #'tc:recheck property (append arguments (list :reporter nil))))

(defun entry-file-text ()
  "The text of the entry file in the temporary database, in upper case."
  (let ((files (directory (merge-pathnames "*.sexp" tc:*database-directory*))))
    (and files
         (string-upcase (alexandria:read-file-into-string (first files))))))

;;; A failure replays from its pinned sequence

(define-test a-failure-replays-from-its-saved-sequence
  (with-temporary-database ()
    (let* ((property 'test.check.stateful.tests.queue:queue-sequential)
           (first-run (let ((buffer:*bug* :negative-remainder))
                        (database-check property :seed 1 :cases 300)))
           (minimal (calls (minimal-sequence first-run))))
      (false (tc:result-passed-p first-run))
      (is eql 5 (length minimal))
      ;; The entry holds the symbolic sequence as data.
      (let ((text (entry-file-text)))
        (true (contains-p ":COMMANDS" text))
        (true (contains-p "(:VAR 1)" text))
        (true (contains-p ":STEP" text)))
      (let ((buffer:*bug* :negative-remainder))
        ;; RECHECK replays the entry: the same failure, the same commands.
        (let ((result (database-recheck property)))
          (is equal '(:fails) (tc:result-entry-statuses result))
          (is equal '(:postcondition test.check.stateful.tests.queue:size)
              (failure-detail result))
          (is equal minimal (calls (minimal-sequence result))))
        ;; So does every later run, before it generates anything.
        (let ((result (database-check property :seed 99)))
          (is equal '(:fails) (tc:result-entry-statuses result))
          (is eql 0 (tc:result-cases result))
          (is equal minimal (calls (minimal-sequence result)))))
      ;; With the bug fixed the entry passes, and stays: a regression case.
      (let ((result (database-recheck property)))
        (is equal '(:passes) (tc:result-entry-statuses result))
        (true (tc:result-passed-p result)))
      (true (entry-file-text)))))

(define-test a-case-with-dependent-arguments-replays
  ;; The second argument's generator uses the first (D20).
  (with-temporary-database ()
    (let ((*span-limit* 5))
      (let ((result (database-check 'spans-sequential :seed 1 :cases 300)))
        (is equal '((width 0 5)) (calls (minimal-sequence result))))
      (let ((result (database-recheck 'spans-sequential)))
        (is equal '(:fails) (tc:result-entry-statuses result))
        (is equal '((width 0 5)) (calls (minimal-sequence result)))))))

;;; Arguments that only the data syntax of the core can write

(st:defmodel oddities ()
  ((fed :initform 0)))

(defvar *oddities-fed* '()
  "What the system of ODDITIES was fed, latest first.")

(defun oddity-values ()
  "A complex number, an infinite float where the Lisp has one, and a bit
vector."
  (list #c(1 2)
        (or (tc::special-float 'double-float :positive-infinity) 1d300)
        #*0110))

(st:defcommand feed (oddities)
    ((z (gen:return (first (oddity-values))))
     (f (gen:return (second (oddity-values))))
     (bits (gen:return (copy-seq (third (oddity-values))))))
  (:run (push (list z f bits) *oddities-fed*)
        :fed)
  (:next :fed (1+ fed))
  ;; The system takes one feeding and no more.
  (:post (tc:is (< fed 1))))

(tc:defproperty oddities-sequential ((cmds (st:commands 'oddities)))
  (st:run-commands cmds))

(tc:defproperty oddities-parallel ((cmds (st:parallel-commands 'oddities)))
  (st:run-parallel-commands cmds :repeat 1))

(define-test a-case-with-complex-infinite-and-bit-vector-arguments-replays
  (dolist (property '(oddities-sequential oddities-parallel))
    (with-temporary-database ()
      (let* ((first-run (database-check property :seed 1 :cases 300))
             (minimal (calls (minimal-sequence first-run)))
             (signature (tc:failure-signature (tc:result-failure first-run))))
        (false (tc:result-passed-p first-run))
        (is equalp (list (cons 'feed (oddity-values))
                         (cons 'feed (oddity-values)))
            minimal)
        ;; The entry holds the case, with every argument in the data syntax.
        (let ((text (entry-file-text)))
          (true (contains-p (if (eq property 'oddities-parallel)
                                ":PARALLEL-COMMANDS"
                                ":COMMANDS")
                            text))
          (true (contains-p "#C(1 2)" text))
          (true (contains-p "#*0110" text))
          (when (tc::special-float 'double-float :positive-infinity)
            (true (contains-p "DOUBLE-FLOAT-POSITIVE-INFINITY" text))))
        ;; RECHECK replays it: the same failure with the same arguments,
        ;; of the types they had.
        (let* ((*oddities-fed* '())
               (result (database-recheck property)))
          (is equal '(:fails) (tc:result-entry-statuses result))
          (is equal signature
              (tc:failure-signature (tc:result-failure result)))
          (is equalp minimal (calls (minimal-sequence result)))
          (true *oddities-fed*)
          (true (every (lambda (fed)
                         (destructuring-bind (z f bits) fed
                           (and (eql z #c(1 2))
                                (eql f (second (oddity-values)))
                                (typep bits 'simple-bit-vector)
                                (equal bits #*0110))))
                       *oddities-fed*)))
        ;; So does the next run, before it generates anything.
        (let ((result (database-check property :seed 99)))
          (is equal '(:fails) (tc:result-entry-statuses result))
          (is eql 0 (tc:result-cases result)))))))

(define-test a-case-from-a-generated-initial-state-replays
  ;; SETUP builds the real tally from the initial state (D23), which comes
  ;; from a value the property generated before the commands.
  (with-temporary-database ()
    (let ((*tally-ceiling* 7))
      (let* ((result (database-check 'tally-from-a-generated-state
                                     :seed 1 :cases 300))
             (failure (tc:result-failure result))
             (sequence (minimal-sequence result))
             (start (aref (tc:observation-values
                           (tc:failure-minimal-observation failure))
                          0)))
        (false (tc:result-passed-p result))
        ;; It ran from the generated state, and it shrank: one BUMP that
        ;; takes the total over the ceiling.
        (is eql start (tally-total (st:sequence-initial-state sequence)))
        (is eql 1 (st:sequence-length sequence))
        (true (> (+ start (second (first (calls sequence)))) 7))
        (true (<= (st:sequence-length sequence)
                  (st:sequence-length (original-sequence result))))
        (let ((replayed (database-recheck 'tally-from-a-generated-state)))
          (is equal '(:fails) (tc:result-entry-statuses replayed))
          (is equal (calls sequence) (calls (minimal-sequence replayed)))
          (is eql start
              (tally-total (st:sequence-initial-state
                            (minimal-sequence replayed)))))))))

;;; A loaded case still shrinks

(define-test a-case-loaded-from-the-database-still-shrinks-its-arguments
  (with-temporary-database ()
    (let ((*pusher-bug* (lambda (x) (>= x 50))))
      ;; Saved unshrunk.
      (let* ((result (database-check 'pusher-sequential :seed 1 :cases 300
                                                        :shrink nil))
             (saved (calls (minimal-sequence result))))
        (true (or (> (length saved) 1)
                  (> (second (first saved)) 50)))
        ;; Loaded from its data form, the case shrinks like a fresh one:
        ;; the step buffers are saved beside the sequence.
        (let ((rechecked (database-recheck 'pusher-sequential)))
          (is equal '(:fails) (tc:result-entry-statuses rechecked))
          (is equal '((push-above 50)) (calls (minimal-sequence rechecked)))
          (true (plusp (tc:failure-shrink-attempts
                        (tc:result-failure rechecked)))))
        ;; The entry now holds the smaller case.
        (let ((again (database-recheck 'pusher-sequential :shrink nil)))
          (is equal '((push-above 50)) (calls (minimal-sequence again))))))))

;;; Stale entries

(st:defmodel ledger ()
  ((balance :initform 0)))

(defvar *ledger-bug* nil)

(st:defcommand credit (ledger) ((amount (gen:integer 1 9)))
  (:run  (if (and *ledger-bug* (>= amount 5)) :lost amount))
  (:next :balance (+ balance amount))
  (:post (tc:is= amount result)))

(st:defcommand audit (ledger) ()
  (:run  :audited))

(tc:defproperty ledger-sequential ((cmds (st:commands 'ledger)))
  (st:run-commands cmds))

(define-test an-entry-whose-command-is-gone-is-stale
  (with-temporary-database ()
    (let ((*ledger-bug* t))
      (let ((result (database-check 'ledger-sequential :seed 1 :cases 300)))
        (is equal '((credit 5)) (calls (minimal-sequence result))))
      ;; The command is no longer registered for the model.
      (st:unregister-command 'ledger 'credit)
      (unwind-protect
           (let* ((result (database-recheck 'ledger-sequential))
                  (text (report-text result)))
             ;; The saved case cannot be rebuilt.  The case from its seed
             ;; has no CREDIT any more and passes, so the entry is stale;
             ;; it is never reported as passing.
             (is equal '(:stale) (tc:result-entry-statuses result))
             (true (contains-p "no longer matches the model" text))
             (true (some (lambda (warning)
                           (contains-p "no longer matches the model" warning))
                         (tc:result-warnings result))))
        (st:register-command 'ledger 'credit)))
    ;; Registered again, the entry is as good as before.
    (let ((*ledger-bug* t))
      (is equal '(:fails)
          (tc:result-entry-statuses (database-recheck 'ledger-sequential))))))

;;; A fresh image

(defun fresh-image-queue (database &rest forms)
  "Run FORMS in a fresh image with the queue model of *MODEL-FILE-TEXT*
loaded from MODEL-FILE and the failure database in DATABASE."
  (apply #'run-fresh-image
         (format nil "(setf test.check:*database-directory* ~S
                            test.check:*database-mode* :read-write)"
                 (namestring database))
         forms))

(defparameter *print-minimal-case*
  "(let ((failure (test.check:result-failure *result*))
         (*print-pretty* nil))
     (format t \"~&STATUSES ~S~%\" (test.check:result-entry-statuses *result*))
     (when failure
       (format t \"~&MINIMAL ~S~%\"
               (test.check:pinned-value-data-form
                (test.check:pin-entry-value
                 (aref (test.check:test-case-pins
                        (test.check:failure-minimal-case failure))
                       0))))))"
  "Prints the entry statuses and the minimal case of *RESULT* as data.")

(defun line-after (marker text)
  "The rest of the line of TEXT that starts with MARKER."
  (let ((start (search marker text)))
    (and start
         (subseq text (+ start (length marker))
                 (position #\Newline text :start start)))))

(define-test a-saved-failure-rechecks-to-the-same-commands-in-a-fresh-image
  (with-temporary-directory (directory)
    (let ((source (merge-pathnames "model.lisp" directory))
          (renamed (merge-pathnames "renamed.lisp" directory))
          (database (merge-pathnames "database/" directory))
          (bug "(setf test.check.fixtures.circular-buffer:*bug*
                      :negative-remainder)"))
      (alexandria:write-string-into-file *model-file-text* source)
      (flet ((image (&rest forms)
               ;; An image that died says why, instead of leaving the
               ;; assertions below to fail on an empty output.
               (multiple-value-bind (output code)
                   (apply #'fresh-image-queue database forms)
                 (is eql 0 code "A fresh image exited with code ~D:~%~A"
                     code output)
                 output)))
      ;; The same model, with the command GET renamed to FETCH.
      (alexandria:write-string-into-file
       (let ((text *model-file-text*))
         (loop for (old . new) in '(("(st:defcommand get (queue)"
                                     . "(st:defcommand fetch (queue)")
                                    ("(:shadow #:get)" . ""))
               do (let ((start (search old text)))
                    (setf text (concatenate 'string
                                            (subseq text 0 start)
                                            new
                                            (subseq text
                                                    (+ start (length old)))))))
         text)
       renamed)
      (let ((first-image
              (image
               (format nil "(load ~S)" (namestring source))
               bug
               "(defvar *result*
                  (test.check:check 'fresh-image-model::queue-property
                                    :seed 1 :cases 300 :reporter nil))"
               *print-minimal-case*))
            (second-image
              (image
               (format nil "(load ~S)" (namestring source))
               bug
               "(defvar *result*
                  (test.check:recheck 'fresh-image-model::queue-property
                                      :reporter nil))"
               *print-minimal-case*)))
        ;; The first image found, shrank and saved the failure.
        (true (line-after "MINIMAL " first-image))
        (true (contains-p "FRESH-IMAGE-MODEL::GET" first-image))
        (true (probe-file (merge-pathnames "fresh-image-model__queue-property.sexp"
                                           database)))
        ;; The second, which never generated it, rechecks to the same
        ;; minimal commands.
        (is equal "(:FAILS)" (line-after "STATUSES " second-image))
        (is equal (line-after "MINIMAL " first-image)
            (line-after "MINIMAL " second-image)))
      ;; A third image has no command GET: the entry is stale.  The case
      ;; from its seed is generated with FETCH in its place, fails, and is
      ;; shrunk again.
      (let ((third-image
              (image
               (format nil "(load ~S)" (namestring renamed))
               bug
               "(defvar *result*
                  (test.check:recheck 'fresh-image-model::queue-property
                                      :reporter nil))"
               *print-minimal-case*
               "(format t \"~&NOTES ~S~%\"
                        (test.check:failure-notes
                         (test.check:result-failure *result*)))")))
        (is equal "(:STALE-FAILS)" (line-after "STATUSES " third-image))
        (true (contains-p "FRESH-IMAGE-MODEL::FETCH"
                          (line-after "MINIMAL " third-image)))
        (false (contains-p "MODEL::GET" (line-after "MINIMAL " third-image)))
        (is eql 5 (count-substrings ":STEP" (line-after "MINIMAL " third-image)))
        (true (contains-p "no longer matches the model"
                          (line-after "NOTES " third-image))))))))

(defun count-substrings (needle text)
  (loop with start = 0
        for position = (search needle text :start2 start)
        while position
        count t
        do (setf start (1+ position))))

;;; Nothing is left behind

(define-test the-suite-leaves-no-database-in-the-repository
  (false (probe-file (repository-file ".test-check/"))))

;;; Findings of the review

(defvar *stepper-limit* 100)
(defvar *stepper-calls* 0)

(st:defmodel stepper-model ()
  ((n :initform 0)))

(st:defcommand step-on (stepper-model) ()
  (:pre  (< n *stepper-limit*))
  ;; The system fails on its fourth call.
  (:run  (if (>= (incf *stepper-calls*) 4) :broken :ok))
  (:next :n (1+ n))
  (:post (tc:is (eq result :ok))))

(tc:defproperty stepper-sequential ((cmds (st:commands 'stepper-model)))
  (setf *stepper-calls* 0)
  (st:run-commands cmds))

(define-test a-saved-case-the-model-no-longer-accepts-is-stale
  (with-temporary-database ()
    (let ((result (database-check 'stepper-sequential :seed 1 :cases 300)))
      (is equal '(step-on step-on step-on step-on)
          (command-names (minimal-sequence result))))
    ;; The model's precondition is tightened: the saved case has steps the
    ;; model would now drop.  It must not be replayed shortened and
    ;; reported as passing.
    (let* ((*stepper-limit* 2)
           (result (database-recheck 'stepper-sequential)))
      (is equal '(:stale) (tc:result-entry-statuses result))
      (true (some (lambda (warning)
                    (contains-p "no longer matches the model" warning))
                  (tc:result-warnings result))))
    ;; With the old model the entry is as good as before.
    (is equal '(:fails)
        (tc:result-entry-statuses (database-recheck 'stepper-sequential)))))

;;; A model that looks symbolic values up by identity

(defstruct badge id)

(defvar *next-badge* 0)

(st:defmodel badges ()
  ((ids :initform '())))

(st:defcommand issue-badge (badges) ()
  (:run (make-badge :id (incf *next-badge*)))
  (:next :ids (append ids (list (st:call 'badge-id result)))))

(st:defcommand check-badge (badges) ((id (st:one-of-known ids)))
  (:weight (if ids 2 0))
  ;; MEMBER compares with EQL: the symbolic call in the argument must be
  ;; the very object the state holds, also when the shrinker computes the
  ;; state again and when the case comes from the database.
  (:pre (member id ids))
  (:run (if (> id 3) :lost (* 2 id)))
  (:next :ids (cons id (remove id ids)))
  (:post (tc:is (integerp result))))

(tc:defproperty badges-sequential ((cmds (st:commands 'badges)))
  (setf *next-badge* 0)
  (st:run-commands cmds))

(defclass lockers (st:model)
  ((open :initarg :open :initform '() :reader lockers-open)))
(defclass open-locker (st:command) ())
(defclass close-locker (st:command) ((locker :initarg :locker)))
(st:register-command 'lockers 'open-locker)
(st:register-command 'lockers 'close-locker)

(defvar *locker-count* 0)

(defmethod st:execute ((command open-locker) context)
  (declare (ignore context))
  (incf *locker-count*))

(defmethod st:next-state ((state lockers) (command open-locker) result)
  ;; The variable itself is stored.
  (st:update state :open (cons result (lockers-open state))))

(defmethod st:weight ((state lockers) (command close-locker))
  (if (lockers-open state) 1 0))

(defmethod st:arguments ((state lockers) (command close-locker))
  (list :locker (st:one-of-known (lockers-open state))))

(defmethod st:precondition and ((state lockers) (command close-locker))
  (member (slot-value command 'locker) (lockers-open state)))

(defmethod st:execute ((command close-locker) context)
  (declare (ignore context))
  (if (= 3 (slot-value command 'locker)) :jammed :closed))

(defmethod st:next-state ((state lockers) (command close-locker) result)
  (st:update state :open (remove (slot-value command 'locker)
                                 (lockers-open state))))

(defmethod st:postcondition and ((state lockers) (command close-locker)
                                 result)
  (eq result :closed))

(tc:defproperty lockers-sequential ((cmds (st:commands 'lockers)))
  (setf *locker-count* 0)
  (st:run-commands cmds))

(define-test a-model-that-finds-symbolic-values-by-identity-shrinks-and-replays
  ;; Symbolic calls: four badges and the check of the fourth.
  (with-temporary-database ()
    (let* ((result (database-check 'badges-sequential :seed 1 :cases 300))
           (minimal (minimal-sequence result)))
      (is equal '(:postcondition check-badge) (failure-detail result))
      (is equal '(issue-badge issue-badge issue-badge issue-badge check-badge)
          (command-names minimal))
      (true (< (st:sequence-length minimal)
               (st:sequence-length (original-sequence result))))
      (true (contains-p "(:CALL" (entry-file-text)))
      ;; The saved case is still a case of the model: not stale.
      (let ((again (database-recheck 'badges-sequential)))
        (is equal '(:fails) (tc:result-entry-statuses again))
        (is equal (command-names minimal)
            (command-names (minimal-sequence again))))))
  ;; Variables: three lockers and the closing of the third.
  (with-temporary-database ()
    (let* ((result (database-check 'lockers-sequential :seed 1 :cases 300))
           (minimal (minimal-sequence result)))
      (is equal '(open-locker open-locker open-locker close-locker)
          (command-names minimal))
      ;; It is the third locker that is closed.
      (let ((steps (st:sequence-steps minimal)))
        (is eq (st:step-var (svref steps 2))
            (slot-value (st:step-command (svref steps 3)) 'locker)))
      (true (< (st:sequence-length minimal)
               (st:sequence-length (original-sequence result))))
      (let ((again (database-recheck 'lockers-sequential)))
        (is equal '(:fails) (tc:result-entry-statuses again))
        (is equal (calls minimal) (calls (minimal-sequence again)))))))
