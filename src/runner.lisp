;;;; runner.lisp --- check, recheck, and the restarts of a failure

(in-package #:test.check)

(defvar *default-cases* 100
  "How many cases `check` runs when it is not told.")

(defvar *default-max-size* 100
  "The size the last case of a run is generated at when `check` is not
told.  Sizes ramp from 0 to this across the run.")

(defvar *break-on-failure* nil
  "When true, `check` enters the debugger with a `property-failed`
condition when a property fails, so that the restarts DEBUG-MINIMAL,
SHOW-ORIGINAL, SHRINK-MORE and CONTINUE can be chosen by hand.")

(defconstant +max-rejection-ratio+ 10
  "A run gives up once it has rejected this many cases for every case it
was asked to run.")

;;; Results

(defstruct (result (:copier nil))
  "The result of running a property with `check` or `recheck`."
  (property nil :type property :read-only t)
  (failures '() :type list)
  (seed nil :read-only t)
  (cases 0 :type (integer 0))
  (rejected 0 :type (integer 0))
  (stats nil :type (or null statistics))
  (warnings '() :type list)
  (outcomes '() :type list)
  ;; True when the entry file could not be read; it is then not written.
  (database-unusable nil :type boolean)
  ;; What the bodies stored with `run-datum`, a property list.
  (data '() :type list)
  ;; True for the result of `recheck`, which reports every saved entry.
  (recheck nil :type boolean :read-only t)
  ;; True when the run removes the passing and the stale entries.
  (pruned nil :type boolean :read-only t))

(document-functions
  result-property "The property that RESULT is the result of."
  result-failures
  "The failures of the run: at most one for a newly generated case, or
one for each saved entry that failed on replay."
  result-seed "The seed of the run."
  result-cases "How many cases of the run passed."
  result-rejected "How many cases of the run were rejected."
  result-warnings
  "Remarks about the run that are not failures, a list of strings.")

(defun result-passed-p (result)
  "True when the run that gave RESULT had no failure."
  (null (result-failures result)))

(defun result-failure (result)
  "The first failure of RESULT, or NIL when the run passed."
  (first (result-failures result)))

(defun result-statistics (result)
  "What the run collected with `classify`, `collect` and `cover`: a
property list with the number of cases counted under :CASES and
association lists from label or value to count under :LABELS and
:VALUES, most frequent first."
  (let ((statistics (result-stats result)))
    (when statistics
      (list :cases (statistics-cases statistics)
            :labels (sorted-counts (statistics-labels statistics))
            :values (sorted-counts (statistics-values statistics))))))

(defun result-datum (result key &optional default)
  "The value the bodies of the run that gave RESULT stored under KEY
with `run-datum`, or DEFAULT."
  (getf (result-data result) key default))

(defun result-entry-statuses (result)
  "For each saved entry the run replayed, in order, what the replay
showed: :FAILS, :CHANGED, :PASSES, :DID-NOT-REPRODUCE, :STALE or
:STALE-FAILS."
  (mapcar #'outcome-status (result-outcomes result)))

;;; Turning a failing case into a failure object

(defun same-failure-again-p (run status signature)
  "True when RUN's latest case, which ended with STATUS, failed with
SIGNATURE."
  (and (eq status :fail)
       (equal signature (observation-signature (run-observation run)))))

(defun investigate-failure
    (run size &key seed case-number (shrink t)
                (shrink-attempts *default-shrink-attempts*)
                (shrink-seconds *default-shrink-seconds*))
  "Make the failure object for the case RUN has just failed at SIZE:
shrink it, and run the minimal case of a deterministic property once more
to capture the backtrace.  If it passes then, the failure is flaky.  The
observations of the failure get the values their cases generate, in case
the body changed them.

A case that failed while a pinned value was being generated has no record
to replay, because the choices for a pinned value are kept in the value.
It is run again from its seed instead, and it is not shrunk."
  (let* ((original (source-test-case (run-source run)))
         (observation (failing-observation run))
         (signature (observation-signature observation))
         (class (signature-class signature))
         (unfinished (observation-unfinished-pin observation))
         (settled (or (eq class :overrun) (observation-no-shrink observation)))
         (shrinker (when (and shrink (not settled) (not unfinished))
                     (shrink run size original observation
                             :max-attempts shrink-attempts
                             :max-seconds shrink-seconds)))
         (minimal (if shrinker (shrinker-best shrinker) original))
         (minimal-observation (if shrinker
                                  (shrinker-observation shrinker)
                                  observation))
         (notes '()))
    (flet ((run-again (thunk)
             ;; Once more, for the backtrace and to see that it fails.
             (setf (run-capture-backtrace run) t
                   (run-expected-signature run) signature)
             (let ((status (unwind-protect (funcall thunk)
                             (setf (run-capture-backtrace run) nil
                                   (run-expected-signature run) nil))))
               (if (same-failure-again-p run status signature)
                   (setf minimal-observation (failing-observation run))
                   (setf class :flaky)))))
      (when unfinished
        (push (format nil "The failure arose while the pinned value ~S ~
                           was being generated, so the case has no record ~
                           to replay: it is reproduced from its seed and ~
                           was not shrunk."
                      (first unfinished))
              notes))
      (cond ((or settled
                 (not (run-deterministic run))
                 (eq class :timeout)
                 ;; An attempt forbade running anything more.
                 (and shrinker
                      (eq :no-shrink (shrinker-stopped-by shrinker)))))
            (unfinished
             (let ((case-seed (run-case-seed run)))
               (run-again (lambda ()
                            (start-case-from-seed run case-seed)
                            (run-case run size)))))
            ((and shrinker (not (shrinker-reproduced shrinker)))
             (setf class :flaky))
            (t (run-again (lambda () (replay-case run size minimal))))))
    (let ((property (run-property run)))
      (restore-generated-values property size original observation)
      (unless (eq minimal-observation observation)
        (restore-generated-values property size minimal minimal-observation))
      (when shrinker
        (dolist (secondary (shrinker-secondary shrinker))
          (restore-generated-values
           property size (secondary-failure-case secondary)
           (secondary-failure-observation secondary)))))
    (make-instance (failure-class-name class)
                   :property (run-property run)
                   :seed seed
                   :case-number case-number
                   :case-seed (run-case-seed run)
                   :size size
                   :signature signature
                   :original-case original
                   :original-observation observation
                   :minimal-case minimal
                   :minimal-observation minimal-observation
                   :secondary-failures (and shrinker
                                            (shrinker-secondary shrinker))
                   :shrink-attempts (if shrinker
                                        (shrinker-attempts shrinker)
                                        0)
                   :shrink-accepted (if shrinker
                                        (shrinker-accepted shrinker)
                                        0)
                   :shrink-seconds (if shrinker
                                       (shrinker-seconds shrinker)
                                       0)
                   :shrink-stopped-by (and shrinker
                                           (shrinker-stopped-by shrinker))
                   :deterministic (run-deterministic run)
                   :notes notes)))

;;; Generating cases

(defun case-size (attempt cases max-size)
  "The size of case number ATTEMPT in a run of CASES cases: a ramp from 0
to MAX-SIZE, which stays at MAX-SIZE for the cases that rejections add."
  (cond ((<= cases 1) (min attempt max-size))
        ;; The usual case stays in fixnum arithmetic; this runs once for
        ;; every case.
        ((and (typep attempt '(unsigned-byte 30))
              (typep max-size '(unsigned-byte 30))
              (typep cases '(unsigned-byte 60)))
         (min max-size (floor (* attempt max-size) (1- cases))))
        (t (min max-size (floor (* attempt max-size) (1- cases))))))

(defun generate-cases (run result investigate
                       &key cases seed max-size time-budget)
  "Generate and run cases until CASES of them have passed, one fails, the
time budget ends or too many are rejected.  Record the outcome in
RESULT."
  (declare (type u64 seed))
  (let ((property (run-property run))
        (deadline (and time-budget
                       (+ (monotonic-time)
                          (round (* time-budget
                                    internal-time-units-per-second)))))
        (passed 0)
        (rejected 0)
        (attempt 0))
    (declare (type (integer 0 #.most-positive-fixnum) passed rejected attempt))
    ;; Without a timeout nobody asks how long a fresh case took.  The
    ;; attempts of the shrinker and every replay are timed all the same.
    (setf (run-untimed run) (null (run-timeout run)))
    (loop while (< passed cases)
          do (when (and deadline (>= (monotonic-time) deadline))
               (push (format nil "The time budget of ~A s ended after ~D ~
                                  of ~D cases."
                             time-budget passed cases)
                     (result-warnings result))
               (return))
             (let ((size (case-size attempt cases max-size)))
               (start-fresh-case run seed attempt)
               (ecase (run-case run size)
                 (:pass
                  (commit-case-statistics run)
                  (incf passed))
                 (:reject
                  (incf rejected)
                  (when (> rejected (* +max-rejection-ratio+ cases))
                    (push (make-instance
                           'gave-up
                           :property property :seed seed
                           :signature (list :gave-up)
                           :notes (list (format nil "~D cases were rejected ~
                                                     and only ~D passed.  ~
                                                     Generate valid values ~
                                                     directly instead of ~
                                                     filtering them."
                                                rejected passed)))
                          (result-failures result))
                    (return)))
                 (:fail
                  (setf (run-untimed run) nil)
                  (push (funcall investigate size (1+ attempt))
                        (result-failures result))
                  (return))))
             (incf attempt))
    (setf (run-untimed run) nil)
    (setf (result-cases result) passed
          (result-rejected result) rejected)))

(defun run-single-case (run result investigate case-seed size)
  "Run the one case with CASE-SEED at SIZE and record the outcome
in RESULT."
  (start-case-from-seed run case-seed)
  (ecase (run-case run size)
    (:pass (commit-case-statistics run)
     (setf (result-cases result) 1))
    (:reject (setf (result-rejected result) 1)
     (push "The case was rejected." (result-warnings result)))
    (:fail (push (funcall investigate size 1) (result-failures result)))))

(defun check-coverage (run result)
  "Fail RESULT when no case failed but a class required with `cover` is
under-represented."
  (let ((shortfalls (coverage-shortfalls (run-statistics run))))
    (when (and shortfalls (result-passed-p result))
      (push (make-instance
             'insufficient-coverage
             :property (run-property run)
             :seed (result-seed result)
             :signature (list :insufficient-coverage)
             :notes (loop for (label required actual) in shortfalls
                          collect (format nil "~A: ~,1F% of the cases, at ~
                                               least ~D% required."
                                          label actual required)))
            (result-failures result)))))

;;; Saved entries

(defun describe-entry (entry)
  "What ENTRY saved, as a string for a warning."
  (with-standard-io-syntax
    (let ((*print-readably* nil) (*print-pretty* nil))
      (format nil "signature ~S, case seed ~D, size ~D~:[~;, values ~:*~S~]"
              (entry-signature entry) (entry-case-seed entry)
              (entry-size entry)
              (and (listp (entry-values entry)) (entry-values entry))))))

(defun note-outcome (result outcome)
  "Record in RESULT what the replay of a saved entry showed."
  (let ((entry (outcome-entry outcome))
        (failure (outcome-failure outcome)))
    (flet ((remark (control &rest arguments)
             (when failure
               (push (apply #'format nil control arguments)
                     (failure-notes failure)))))
      (when failure
        (push failure (result-failures result))
        (remark "This is a saved regression case."))
      (ecase (outcome-status outcome)
        ((:fails :passes :did-not-reproduce)
         (when (outcome-regenerated outcome)
           (remark "The saved entry held no case, because a pinned value ~
                    could not be written as data or could not be ~
                    generated; the case was generated again from its ~
                    seed.")))
        (:changed
         (remark "It used to fail with the signature ~S."
                 (entry-signature entry)))
        (:stale-fails
         (remark "The saved case no longer matches ~A (~A); it was ~
                  generated again from its seed, and it still fails."
                 (outcome-reason outcome) (describe-entry entry)))
        (:stale
         (push (format nil "A saved case no longer matches ~A, and the ~
                            case from its seed passes.  It is not known ~
                            to pass.  Saved: ~A.  Remove it with ~
                            (tc:recheck ... :prune t)."
                       (outcome-reason outcome) (describe-entry entry))
               (result-warnings result)))))))

(defun failure-reports-string (result)
  "The reports of the failures of RESULT as the terminal reporter writes
them, without what is said about the run."
  (with-output-to-string (stream)
    (let ((reporter (make-instance 'terminal-reporter :stream stream)))
      (dolist (failure (result-failures result))
        (report failure reporter)
        (terpri stream)))))

(defun failure-ends-run-p (failure)
  "True when nothing more may be run after FAILURE: its case, or an
attempt to shrink it, failed with a record that says NO-SHRINK."
  (or (eq :no-shrink (failure-shrink-stopped-by failure))
      (let ((observation (failure-minimal-observation failure)))
        (and observation (observation-no-shrink observation)))))

(defun replay-entries (run result entries investigate &key (repeat 1))
  "Replay the saved ENTRIES in order and record the outcomes in RESULT.
A failure after which nothing more may be run ends the replay."
  (dolist (entry entries)
    (let ((outcome (replay-entry run entry investigate :repeat repeat)))
      (push outcome (result-outcomes result))
      (note-outcome result outcome)
      (when (and (outcome-failure outcome)
                 (failure-ends-run-p (outcome-failure outcome)))
        (return))))
  (setf (result-outcomes result) (reverse (result-outcomes result))))

(defun load-entries (result)
  "The saved entries of RESULT's property.  When the entry file cannot
be used, RESULT gets a warning and is marked so that the run leaves the
file alone."
  (multiple-value-bind (entries problem)
      (read-entries (result-property result))
    (when problem
      (push problem (result-warnings result))
      (setf (result-database-unusable result) t))
    entries))

(defun save-run (result entries &key prune)
  "Save what the run that gave RESULT learned to the failure database.
ENTRIES are the entries it read.  Nothing is written when no entry
changes; with PRUNE the passing and the stale entries are removed."
  (let* ((property (result-property result))
         (outcomes (result-outcomes result))
         (replayed (mapcar #'outcome-failure outcomes))
         (kept (if prune
                   (loop for entry in entries
                         for outcome = (find entry outcomes
                                             :key #'outcome-entry)
                         unless (and outcome
                                     (member (outcome-status outcome)
                                             '(:passes :stale)))
                           collect entry)
                   entries))
         (merged (merge-entries kept outcomes
                                (remove-if (lambda (failure)
                                             (member failure replayed))
                                           (result-failures result)))))
    (when (entries-changed-p entries merged)
      (save-entries property merged))
    ;; The report file goes with the entries: it is the report of the
    ;; latest failures, and it goes when no entry is left.
    (cond ((null merged) (delete-report property))
          ((result-failures result)
           (save-report property (failure-reports-string result))))))

;;; Restarts

(defun debug-failure (failure)
  "Run the minimal case of FAILURE again with the debugger enabled: a
condition from the body is not handled, and a false assertion breaks."
  (let ((run (make-property-run (failure-property failure))))
    (setf (run-debug run) t
          (run-expected-signature run) (failure-signature failure)
          (run-case-seed run) (or (failure-case-seed failure) 0))
    (replay-case run (failure-size failure) (failure-minimal-case failure))))

(defun shrink-failure-more (failure &key (attempts *default-shrink-attempts*)
                                      (seconds *default-shrink-seconds*))
  "Go on shrinking the minimal case of FAILURE with a fresh budget, and
update FAILURE with what was found."
  (let ((run (make-property-run (failure-property failure))))
    (setf (run-deterministic run) (failure-deterministic-p failure)
          (run-case-seed run) (or (failure-case-seed failure) 0))
    (let ((shrinker (shrink run (failure-size failure)
                            (failure-minimal-case failure)
                            (failure-minimal-observation failure)
                            :max-attempts attempts :max-seconds seconds)))
      (with-slots (minimal-case minimal-observation shrink-attempts
                   shrink-accepted shrink-seconds shrink-stopped-by)
          failure
        (setf minimal-case (shrinker-best shrinker)
              minimal-observation (restore-generated-values
                                   (failure-property failure)
                                   (failure-size failure)
                                   (shrinker-best shrinker)
                                   (shrinker-observation shrinker))
              shrink-attempts (+ shrink-attempts (shrinker-attempts shrinker))
              shrink-accepted (+ shrink-accepted (shrinker-accepted shrinker))
              shrink-seconds (+ shrink-seconds (shrinker-seconds shrinker))
              shrink-stopped-by (shrinker-stopped-by shrinker)))
      failure)))

(defun signal-failure (result failure reporter break)
  "Signal `property-failed` for FAILURE with the restarts CONTINUE,
DEBUG-MINIMAL, SHOW-ORIGINAL and SHRINK-MORE active; the last three only
when the failure has a minimal case.  With BREAK, enter the debugger and
come back to it after every restart but CONTINUE."
  (let ((condition (make-condition 'property-failed
                                   :failure failure :result result))
        (case-p (and (failure-minimal-case failure) t)))
    (loop
      (restart-case
          (progn
            (signal condition)
            (when break
              (invoke-debugger condition))
            (return))
        (continue ()
          :report "Return the result of the run."
          (return))
        (debug-minimal ()
          :report "Run the minimal case again with the debugger enabled."
          :test (lambda (c) (declare (ignore c)) case-p)
          (debug-failure failure))
        (show-original ()
          :report "Show the first failing case, as it was before shrinking."
          :test (lambda (c) (declare (ignore c)) case-p)
          (when reporter
            (let ((*package* (report-package failure)))
              (format (report-stream reporter)
                      "~&The first failing case of ~A:~%~%"
                      (property-label (failure-property failure)))
              (report-case failure :original reporter))))
        (shrink-more ()
          :report "Go on shrinking the minimal case with a fresh budget."
          :test (lambda (c) (declare (ignore c)) case-p)
          (shrink-failure-more failure)
          (when reporter
            (report failure reporter))))
      (unless break
        (return)))))

;;; check

(defun configure-run (property timeout interrupt)
  "A fresh run of PROPERTY with the per-case TIMEOUT in seconds."
  (let ((run (make-property-run property)))
    (setf (run-statistics run) (make-statistics)
          (run-timeout run) (and timeout
                                 (round (* timeout
                                           internal-time-units-per-second)))
          (run-interrupt run) (and interrupt t))
    run))

(defun finish-run (result entries &key reporter database break prune)
  "Do what follows the cases of a run: save to the database, report,
signal the failure."
  (setf (result-failures result) (reverse (result-failures result))
        (result-warnings result) (reverse (result-warnings result)))
  (alexandria:when-let ((failure (result-failure result)))
    (setf *last-failure* failure))
  (when (and (eq database :read-write)
             (not (result-database-unusable result))
             (database-active-p (result-property result) database))
    ;; A failure that cannot be saved, because a value of it has no
    ;; data form after all or the directory cannot be written, is still
    ;; a failure to report.
    (handler-case (save-run result entries :prune prune)
      (error (condition)
        (setf (result-warnings result)
              (append (result-warnings result)
                      (list (format nil "~:[The failure database could not ~
                                           be updated~;The failure could not ~
                                           be saved~]: ~A"
                                    (result-failure result)
                                    (handler-case (princ-to-string condition)
                                      (error ()
                                        (type-of condition))))))))))
  (when reporter
    (report result reporter))
  (alexandria:when-let ((failure (result-failure result)))
    (signal-failure result failure reporter break))
  result)

(defun check-property (property &key (cases *default-cases*)
                                seed
                                (max-size *default-max-size*)
                                time-budget
                                (shrink t)
                                (shrink-attempts *default-shrink-attempts*)
                                (shrink-seconds *default-shrink-seconds*)
                                case-seed size timeout interrupt
                                (reporter *reporter*)
                                (database *database-mode*)
                                (break-on-failure *break-on-failure*))
  "Run PROPERTY with all options resolved; see `check`."
  (check-type cases (integer 0 #.most-positive-fixnum))
  (check-type seed (or null u64))
  (check-type max-size size)
  (check-type case-seed (or null u64))
  (let* ((seed (or seed (fresh-seed)))
         (run (configure-run property timeout interrupt))
         (result (make-result :property property :seed seed
                              :stats (run-statistics run)))
         (investigate (lambda (size &optional case-number)
                        (investigate-failure
                         run size :seed seed :case-number case-number
                                  :shrink shrink
                                  :shrink-attempts shrink-attempts
                                  :shrink-seconds shrink-seconds)))
         (entries (and (database-active-p property database)
                       (load-entries result))))
    ;; Saved regression cases come first.  If one fails, no new case is
    ;; generated.  A run of one case by its seed replays none, but it
    ;; still has to know them when it saves its failure beside them.
    (unless case-seed
      (replay-entries run result entries investigate))
    (cond ((result-failures result))
          (case-seed
           (run-single-case run result investigate case-seed
                            (or size max-size)))
          (t
           (generate-cases run result investigate
                           :cases cases :seed seed :max-size max-size
                           :time-budget time-budget)
           (check-coverage run result)))
    (setf (result-data result) (run-data run))
    (finish-run result entries :reporter reporter :database database
                               :break break-on-failure)))

(defun check (property &rest options
              &key cases seed max-size time-budget shrink shrink-attempts
                shrink-seconds case-seed size timeout interrupt reporter
                database break-on-failure)
  "Run PROPERTY, a property or the name of one, and return a `result`.

The run first replays the property's saved regression cases (see
`recheck`); if one fails, it reports those failures and generates no new
case.  Otherwise it generates CASES cases (default `*default-cases*`) at
sizes that ramp from 0 to MAX-SIZE (default `*default-max-size*`), and
stops at the first that fails.  That case is shrunk and reported, and
`*last-failure*` is set.

SEED seeds the run, and NIL, the default, stands for a fresh random
seed; every case has a seed of its own, derived from SEED and the case
number.  CASE-SEED, with SIZE, runs that one case
again and nothing else.

TIMEOUT is a number of seconds for one case.  The duration is measured,
and a case that returns late fails as `timeout`.  With INTERRUPT
true a case still running at the timeout is interrupted, which is unsafe
for code that holds locks or connections.  TIME-BUDGET is a number of
seconds for the whole run, checked between cases.

SHRINK NIL turns shrinking off; SHRINK-ATTEMPTS and SHRINK-SECONDS bound
it (defaults `*default-shrink-attempts*`, `*default-shrink-seconds*`);
NIL for either means no limit.

REPORTER writes the report (default `*reporter*`; NIL for none).
DATABASE is the mode of the failure database for this run (default
`*database-mode*`).  When the property fails, `property-failed` is
signalled with the restarts DEBUG-MINIMAL, SHOW-ORIGINAL, SHRINK-MORE and
CONTINUE; with BREAK-ON-FAILURE true (default `*break-on-failure*`) the
debugger is entered.

Options given in the property's definition are the defaults for a run of
that property."
  (declare (ignore cases seed max-size time-budget shrink shrink-attempts
                   shrink-seconds case-seed size timeout interrupt reporter
                   database break-on-failure))
  (let ((property (if (property-p property)
                      property
                      (find-property property))))
    (apply #'check-property property
           (append options (property-options property)))))

;;; recheck

(defun recheck (property &key prune (repeat 100) (shrink t)
                           (shrink-attempts *default-shrink-attempts*)
                           (shrink-seconds *default-shrink-seconds*)
                           timeout
                           (reporter *reporter*)
                           (database *database-mode*)
                           (break-on-failure *break-on-failure*))
  "Replay every saved regression case of PROPERTY, a property or the
name of one, and return a `result`; `result-entry-statuses` says what
each replay showed.

An entry that still fails is shrunk again and reported, and the entry is
updated in place when shrinking found a smaller case.  An entry that now
fails with another signature is reported as changed and updated.  A
deterministic entry that passes is reported as passing and kept: it is a
regression case.  A nondeterministic or timeout entry is replayed
up to REPEAT times; if none fails, it \"did not reproduce\", the report
that was saved with it is shown, and the entry is kept.  An entry that
can no longer be rebuilt is stale; the case from its seed is run instead
and replaces the entry if it fails.

PRUNE true removes the passing and the stale entries.  Under the
database mode :READ-ONLY nothing is written, and under :OFF nothing is
read either: there are then no saved cases.  The remaining arguments are
those of `check`."
  (let* ((property (if (property-p property)
                       property
                       (find-property property)))
         (run (configure-run property
                             (or timeout
                                 (getf (property-options property) :timeout))
                             nil))
         (result (make-result :property property :recheck t
                              :pruned (and prune
                                           (eq database :read-write))
                              :stats (run-statistics run)))
         (investigate (lambda (size &optional case-number)
                        (investigate-failure
                         run size :case-number case-number :shrink shrink
                                  :shrink-attempts shrink-attempts
                                  :shrink-seconds shrink-seconds)))
         (entries (and (database-active-p property database)
                       (load-entries result))))
    (replay-entries run result entries investigate :repeat repeat)
    (setf (result-data result) (run-data run))
    (finish-run result entries :reporter reporter :database database
                               :break break-on-failure :prune prune)))

;;; Reporting a result

(defun outcome-line (outcome pruned)
  "One line that says what the replay of a saved entry showed.  PRUNED
is true when the run removes the passing and the stale entries."
  (ecase (outcome-status outcome)
    (:fails "still fails")
    (:changed (format nil "fails with another signature than the saved ~
                           one, ~S"
                      (entry-signature (outcome-entry outcome))))
    (:passes (if pruned
                 "passes; removed"
                 "passes; kept as a regression case"))
    (:did-not-reproduce "did not reproduce; kept")
    (:stale (format nil "is stale: it no longer matches ~A~:[~;; removed~]"
                    (outcome-reason outcome) pruned))
    (:stale-fails (format nil "no longer matched ~A; the case from its ~
                               seed fails"
                          (outcome-reason outcome)))))

(defmethod report ((result result) (reporter terminal-reporter))
  (let* ((stream (report-stream reporter))
         (property (result-property result))
         (outcomes (result-outcomes result))
         (statistics (result-stats result)))
    (when (result-recheck result)
      (format stream "~&~A: ~[no saved cases~:;~:*~D saved case~:P~]~%"
              (property-label property) (length outcomes))
      (loop for outcome in outcomes
            for number from 1
            do (format stream "  ~D: ~A~%" number
                       (outcome-line outcome (result-pruned result))))
      (when (and (member :did-not-reproduce outcomes :key #'outcome-status)
                 (property-name property))
        (alexandria:when-let ((text (saved-report property)))
          (format stream "~&~%The report that was saved with the failure:~%~%")
          (print-indented text 2 stream))))
    (dolist (failure (result-failures result))
      (report failure reporter)
      (terpri stream))
    (when (and (result-passed-p result) (not (result-recheck result)))
      (format stream "~&✓ ~A passed ~D case~:P~@[, ~D rejected~] (seed ~D)~
                      ~[~:;~:*; ~D saved case~:P replayed~]~%"
              (property-label property)
              (result-cases result)
              (and (plusp (result-rejected result)) (result-rejected result))
              (result-seed result)
              (length outcomes)))
    (when (and statistics (result-passed-p result))
      (report-statistics statistics reporter))
    (loop for (key value) on (result-data result) by #'cddr
          do (report-run-datum key value result reporter))
    (dolist (warning (result-warnings result))
      (format stream "~&  Warning: ~A~%" warning))
    result))
