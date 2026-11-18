;;;; challenge.lisp --- the shrinking-challenge problems: definition, runner
;;;; and report
;;;;
;;;; The problems are those of github.com/jlink/shrinking-challenge, written
;;;; down from memory.  Each file in this directory defines one of them and
;;;; says where the author is unsure of the original definition.
;;;;
;;;; A challenge is a property that fails, together with a predicate that
;;;; recognises the known-minimal counterexample.  The runner checks the
;;;; property under many seeds and records how often shrinking reached the
;;;; minimum, how many attempts it took, and what else came out.

(in-package #:test.check.bench)

(defstruct (challenge (:copier nil))
  "One shrinking-challenge problem."
  (name nil :type symbol)
  (description "" :type string)
  ;; The known-minimal counterexample, printed.
  (minimal "" :type string)
  ;; Where this implementation may differ from the original, or NIL.
  (caveat nil :type (or null string))
  ;; Why the shrinker misses the minimum, when it is known to, or NIL.
  (weakness nil :type (or null string))
  ;; A function of no arguments that returns the property.
  (property nil :type function)
  ;; A function of the generated values, in binding order, that is true
  ;; for the minimal counterexample.
  (minimal-p nil :type function)
  (cases 2000 :type fixnum))

(defvar *challenges* '()
  "The challenges, in the order of their definition.")

(defmacro define-challenge (name (&key description minimal caveat weakness
                                   (cases 2000))
                            property-form lambda-list &body minimal-p)
  "Define the challenge NAME.  PROPERTY-FORM evaluates to the property.
LAMBDA-LIST receives the generated values of a shrunk counterexample, and
the body MINIMAL-P is true when they are the known-minimal one."
  `(progn
     (setf *challenges*
           (append (remove ',name *challenges* :key #'challenge-name)
                   (list (make-challenge
                          :name ',name
                          :description ,description
                          :minimal ,minimal
                          :caveat ,caveat
                          :weakness ,weakness
                          :cases ,cases
                          :property (lambda () ,property-form)
                          :minimal-p (lambda ,lambda-list ,@minimal-p)))))
     ',name))

;;; Running

(defstruct (challenge-result (:copier nil))
  "What the runs of one challenge under many seeds gave."
  (challenge nil :type challenge)
  (runs 0 :type fixnum)
  ;; Runs in which the property failed at all.
  (found 0 :type fixnum)
  (minimal 0 :type fixnum)
  ;; Runs in which a shrink budget ended.
  (stopped 0 :type fixnum)
  (attempts '() :type list)
  (seconds '() :type list)
  ;; An alist from the printed non-minimal result to its count.
  (others '() :type list))

(defun print-values (values)
  "The generated VALUES of a case, printed on one line."
  (let ((*print-pretty* nil) (*print-length* 30) (*print-level* 8)
        (*package* (find-package '#:test.check.bench)))
    (format nil "~{~S~^ ~}" values)))

(defun run-challenge (challenge &key (seeds 100))
  "Check CHALLENGE's property under the seeds 0 below SEEDS."
  (let ((result (make-challenge-result :challenge challenge :runs seeds))
        (property (funcall (challenge-property challenge))))
    (dotimes (seed seeds result)
      (let* ((run (tc:check property :seed seed
                                     :cases (challenge-cases challenge)
                                     :reporter nil :database :off))
             (failure (tc:result-failure run)))
        (when failure
          (let ((values (coerce (tc:observation-values
                                 (tc:failure-minimal-observation failure))
                                'list)))
            (incf (challenge-result-found result))
            (push (tc:failure-shrink-attempts failure)
                  (challenge-result-attempts result))
            (push (tc:failure-shrink-seconds failure)
                  (challenge-result-seconds result))
            (when (tc:failure-shrink-stopped-by failure)
              (incf (challenge-result-stopped result)))
            (if (apply (challenge-minimal-p challenge) values)
                (incf (challenge-result-minimal result))
                (let* ((text (print-values values))
                       (entry (assoc text (challenge-result-others result)
                                     :test #'string=)))
                  (if entry
                      (incf (cdr entry))
                      (push (cons text 1)
                            (challenge-result-others result)))))))))))

(defun run-shrinking-challenge (&key (seeds 100) names)
  "Run the challenges named NAMES, by default all, under SEEDS seeds
each.  Return the list of results."
  (loop for challenge in *challenges*
        when (or (null names) (member (challenge-name challenge) names))
          collect (run-challenge challenge :seeds seeds)))

;;; Reporting

(defun median (numbers)
  "The median of the list NUMBERS, or NIL when it is empty."
  (when numbers
    (let ((sorted (sort (copy-list numbers) #'<)))
      (nth (floor (length sorted) 2) sorted))))

(defun quantile (numbers fraction)
  "The value below which FRACTION of the list NUMBERS lies, or NIL."
  (when numbers
    (let ((sorted (sort (copy-list numbers) #'<)))
      (nth (min (1- (length sorted)) (floor (* fraction (length sorted))))
           sorted))))

(defun typical-others (result &optional (count 3))
  "The COUNT most frequent non-minimal results of RESULT, as an alist
from the printed result to its count, most frequent first; among equally
frequent ones the shortest first."
  (let ((sorted (sort (copy-list (challenge-result-others result))
                      (lambda (a b)
                        (or (> (cdr a) (cdr b))
                            (and (= (cdr a) (cdr b))
                                 (or (< (length (car a)) (length (car b)))
                                     (and (= (length (car a)) (length (car b)))
                                          (string< (car a) (car b))))))))))
    (subseq sorted 0 (min count (length sorted)))))

(defun shorten (text &optional (limit 70))
  "TEXT cut to LIMIT characters."
  (if (> (length text) limit)
      (concatenate 'string (subseq text 0 (- limit 3)) "...")
      text))

(defun write-results-table (results stream)
  "Write RESULTS as a Markdown table to STREAM."
  (format stream "| Challenge | Failed | Minimal | Attempts: median | 90% | ~
                  max | Budget ended |~%")
  (format stream "|---|---:|---:|---:|---:|---:|---:|~%")
  (dolist (result results)
    (let ((attempts (challenge-result-attempts result)))
      (format stream "| `~(~A~)` | ~D/~D | ~D/~D | ~@[~D~] | ~@[~D~] | ~@[~D~] ~
                      | ~D |~%"
              (challenge-name (challenge-result-challenge result))
              (challenge-result-found result) (challenge-result-runs result)
              (challenge-result-minimal result) (challenge-result-found result)
              (median attempts) (quantile attempts 9/10)
              (and attempts (reduce #'max attempts))
              (challenge-result-stopped result)))))

(defun write-results-details (results stream)
  "Write the definition and the non-minimal results of each of RESULTS
to STREAM in Markdown."
  (dolist (result results)
    (let ((challenge (challenge-result-challenge result)))
      (format stream "~%### `~(~A~)`~%~%~A~%~%- Known minimum: `~A`~%"
              (challenge-name challenge)
              (challenge-description challenge)
              (challenge-minimal challenge))
      (format stream "~@[- Unsure: ~A~%~]" (challenge-caveat challenge))
      (let ((others (typical-others result))
            (missed (- (challenge-result-found result)
                       (challenge-result-minimal result))))
        (if (zerop missed)
            (format stream "- Every failing run reached the minimum.~%")
            (progn
              (format stream "- ~D of ~D failing runs ended elsewhere, in ~D ~
                              distinct result~:P.  Most frequent:~%"
                      missed (challenge-result-found result)
                      (length (challenge-result-others result)))
              (loop for (text . count) in others
                    do (format stream "  - ~D×: `~A`~%" count
                               (shorten text)))))))))

(defun print-results (results &optional (stream *standard-output*))
  "Print RESULTS as plain text to STREAM."
  (format stream "~&~28A ~8@A ~9@A ~8@A ~6@A ~6@A ~8@A~%"
          "challenge" "failed" "minimal" "median" "90%" "max" "ms(med)")
  (dolist (result results)
    (let ((attempts (challenge-result-attempts result)))
      (format stream "~(~28A~) ~8@A ~9@A ~8@A ~6@A ~6@A ~8@A~%"
              (challenge-name (challenge-result-challenge result))
              (format nil "~D/~D" (challenge-result-found result)
                      (challenge-result-runs result))
              (format nil "~D/~D" (challenge-result-minimal result)
                      (challenge-result-found result))
              (or (median attempts) "-") (or (quantile attempts 9/10) "-")
              (if attempts (reduce #'max attempts) "-")
              (let ((seconds (median (challenge-result-seconds result))))
                (if seconds (format nil "~,1F" (* 1000 seconds)) "-")))
      (loop for (text . count) in (typical-others result)
            do (format stream "    ~3D× ~A~%" count (shorten text 100))))))

(defparameter *report-preface*
  "# Shrinking-challenge results

Generated by `make shrinking-challenge`; do not edit by hand.

The problems are those of the public shrinking challenge
\(github.com/jlink/shrinking-challenge).  They were written down from
memory, without access to the repository, as properties in
`bench/shrinking-challenge/`.  Where the exact original definition is in
doubt, the section of the problem says so under \"Unsure\".

Each property is checked under the run seeds 0 to ~D with the default
shrink budget (~D attempts, ~D seconds).  The table counts:

- **Failed**: runs in which the property failed at all.
- **Minimal**: failing runs whose shrunk counterexample is the known
  minimum of the problem, as the challenge states it.
- **Attempts**: how often shrinking ran the property.
- **Budget ended**: runs in which a shrink budget stopped shrinking.

Integers here are drawn with the sign in the low bit of the choice, so
among values of one magnitude the positive one is the simpler: where the
challenge lists `-1` before `1`, the minimum is taken with `1` first.

")

(defun write-shrinking-challenge-report (path &key (seeds 100))
  "Run every challenge under SEEDS seeds and write the report to PATH
in Markdown.  Also print the plain table."
  (let ((results (run-shrinking-challenge :seeds seeds)))
    (print-results results)
    (ensure-directories-exist path)
    (with-open-file (stream path :direction :output :if-exists :supersede
                                 :external-format :utf-8)
      (format stream *report-preface* (1- seeds)
              tc:*default-shrink-attempts* tc:*default-shrink-seconds*)
      (format stream "## Results~%~%~A ~A, test-check ~A.~%~%"
              (lisp-implementation-type) (lisp-implementation-version)
              (asdf:component-version (asdf:find-system "test-check")))
      (write-results-table results stream)
      (format stream "~%## Problems~%")
      (write-results-details results stream)
      (format stream "~%## Weak spots~%~%")
      (let ((weak (remove-if (lambda (result)
                               (= (challenge-result-minimal result)
                                  (challenge-result-found result)
                                  (challenge-result-runs result)))
                             results)))
        (if (null weak)
            (format stream "None: every run of every problem failed and ~
                            shrank to the known minimum.~%")
            (dolist (result weak)
              (format stream "- `~(~A~)`: ~D of ~D runs failed, ~D of them ~
                              reached the minimum.~@[  ~A~]~%"
                      (challenge-name (challenge-result-challenge result))
                      (challenge-result-found result)
                      (challenge-result-runs result)
                      (challenge-result-minimal result)
                      (challenge-weakness
                       (challenge-result-challenge result)))))))
    results))
