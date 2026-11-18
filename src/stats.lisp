;;;; stats.lisp --- classify, collect, cover (plan 4.4)
;;;;
;;;; A case records its labels in the run as it executes.  They are added
;;;; to the totals only when the case passes and was freshly generated, so
;;;; rejected cases and shrink attempts do not distort the distribution.

(in-package #:test.check)

(defstruct (statistics (:copier nil))
  "The totals of one run: how many cases were counted, how often each
label of `classify` and each value of `collect` occurred, and the
coverage each label of `cover` requires."
  (cases 0 :type (integer 0))
  (labels (make-hash-table :test 'equal) :type hash-table :read-only t)
  (values (make-hash-table :test 'equal) :type hash-table :read-only t)
  (requirements (make-hash-table :test 'equal) :type hash-table :read-only t))

(defun record-case-event (kind datum)
  "Remember the statistics event (KIND . DATUM) for the running case."
  (let ((run *run*))
    (when (and run (not (run-shrinking run)))
      (push (cons kind datum) (run-case-events run)))))

(defun classify (condition label)
  "Count the running case under LABEL when CONDITION is true, and return
CONDITION.  The report of the run shows what share of the cases each
label took.  Labels are compared with EQUAL."
  (when condition
    (record-case-event :label label))
  condition)

(defun collect (value)
  "Count the running case under VALUE, and return VALUE.  The report of
the run shows the distribution of the collected values, which are
compared with EQUAL."
  (record-case-event :value value)
  value)

(defun cover (percentage condition label)
  "Like `classify`, and require that at least PERCENTAGE percent of the
cases of the run satisfy CONDITION.  A run in which no case fails but
LABEL is under-represented fails as `insufficient-coverage`."
  (check-type percentage (real 0 100))
  (record-case-event :requirement (cons label percentage))
  (classify condition label))

(defun commit-case-statistics (run)
  "Add what the case RUN has just passed recorded to the totals."
  (let ((statistics (run-statistics run)))
    (incf (statistics-cases statistics))
    (loop for (kind . datum) in (run-case-events run)
          do (ecase kind
               (:label (incf (gethash datum (statistics-labels statistics) 0)))
               (:value (incf (gethash datum (statistics-values statistics) 0)))
               (:requirement
                (setf (gethash (car datum)
                               (statistics-requirements statistics))
                      (cdr datum)))))))

(defun sorted-counts (table)
  "The entries of the hash table TABLE as a list of (key . count), most
frequent first; ties in the order of the printed keys."
  (sort (alexandria:hash-table-alist table)
        (lambda (a b)
          (or (> (cdr a) (cdr b))
              (and (= (cdr a) (cdr b))
                   (string< (prin1-to-string (car a))
                            (prin1-to-string (car b))))))))

(defun statistics-percentage (statistics count)
  "COUNT as a percentage of the cases STATISTICS counted."
  (if (zerop (statistics-cases statistics))
      0
      (/ (* 100 count) (statistics-cases statistics))))

(defun coverage-shortfalls (statistics)
  "The coverage requirements STATISTICS does not meet, as a list of
\(label required-percentage actual-percentage)."
  (loop for (label . required)
          in (sort (alexandria:hash-table-alist
                    (statistics-requirements statistics))
                   #'string<
                   :key (lambda (entry) (prin1-to-string (car entry))))
        for actual = (statistics-percentage
                      statistics
                      (gethash label (statistics-labels statistics) 0))
        when (< actual required)
          collect (list label required actual)))
