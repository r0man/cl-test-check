;;;; report.lisp --- the report protocol and the terminal reporter (plan 4.6)
;;;;
;;;; Reports are rendered from the observations a failure stores, never
;;;; from a second run (D13).

(in-package #:test.check)

(defclass reporter ()
  ((stream :initarg :stream :initform nil :accessor reporter-stream
           :documentation
           "The stream to write to; NIL stands for the value that
*STANDARD-OUTPUT* has when the report is written."))
  (:documentation "The base class of reporters."))

(document-functions
  reporter-stream
  "The stream REPORTER writes to; NIL stands for the value that
*STANDARD-OUTPUT* has when the report is written.")

(defclass terminal-reporter (reporter) ()
  (:documentation "Writes reports as plain text for a terminal."))

(defvar *reporter* (make-instance 'terminal-reporter)
  "The reporter `check` and `recheck` use by default.  NIL turns
reporting off.")

(defun report-stream (reporter)
  "The stream REPORTER writes to."
  (or (reporter-stream reporter) *standard-output*))

(defgeneric report (object reporter)
  (:documentation
   "Write the report of OBJECT, the `result` of a run or a `failure`,
with REPORTER.  The methods for failures dispatch on the failure class
and on the reporter."))

(defgeneric report-heading (failure reporter)
  (:documentation
   "Write the heading of the report of FAILURE: which property failed,
how, and what shrinking did."))

(defgeneric report-case (failure which reporter)
  (:documentation
   "Write one case of FAILURE with its observation: the generated values,
the false assertions, the condition.  WHICH is :MINIMAL or :ORIGINAL."))

(defgeneric report-binding (name value observation reporter)
  (:documentation
   "Write the generated VALUE of the binding NAME of a failing case.
OBSERVATION is the observation of that case.  The default method for the
terminal writes \"name = value\", with a pinned value printed by
`print-pinned-value`.  A layer specialises this on the class of its
values to render them from the observation, as the stateful layer does
for a command sequence and its trace."))

(defgeneric report-note (key value observation reporter)
  (:documentation
   "Write what the body recorded under KEY with `observe`.  Called for
every note of the observation of a reported case.  The default method
for the terminal writes \"key: value\"; a layer specialises on KEY with
an EQL specialiser, and writes nothing for a note that its
`report-binding` method has already rendered."))

(defgeneric report-statistics (statistics reporter)
  (:documentation
   "Write the distribution of the labels and values a run collected with
`classify`, `collect` and `cover`."))

(defgeneric report-run-datum (key value result reporter)
  (:documentation
   "Write what the bodies of a run stored under KEY with `run-datum`.
Called once for every stored datum when the RESULT of the run is
reported, after the statistics and before the warnings, whether the run
passed or failed.  A layer specialises on KEY with an EQL specialiser.
The default method writes nothing.")
  (:method (key value result reporter)
    (declare (ignore key value result reporter))
    nil))

;;; Helpers of the terminal reporter

(defvar *reported-pins* '()
  "The pinned values of the case that is being reported.")

(defun print-value (value stream)
  "Print the generated VALUE to STREAM, bounded in length and depth."
  (let ((*print-length* 100)
        (*print-level* 12)
        (*print-pretty* nil)
        (*print-readably* nil))
    (if (member value *reported-pins* :test #'eq)
        (print-pinned-value value stream)
        (prin1 value stream))))

(defun report-label (label)
  "The text a report writes for LABEL, the name of a binding or the key of
a note: \"xs\" for the symbol XS.

A symbol is written by the printer in lower case and without its package,
so that one whose name is not all upper case stays what it is: |Foo| is
written as \"|Foo|\", not as \"foo\".  A string is written as it is, and
anything else as PRIN1 prints it, with its symbols in lower case."
  (let ((*print-case* :downcase)
        (*print-pretty* nil)
        (*print-readably* nil)
        (*print-length* 100)
        (*print-level* 12))
    (typecase label
      (string label)
      ;; A symbol of the same name without a package prints as the name
      ;; alone, with the escapes the name needs and no prefix.
      (symbol (let ((*print-gensym* nil)
                    (*print-escape* t))
                (prin1-to-string (make-symbol (symbol-name label)))))
      (t (prin1-to-string label)))))

(defun print-indented (text indent stream)
  "Write TEXT to STREAM with every line indented by INDENT spaces."
  (with-input-from-string (input text)
    (loop for line = (read-line input nil)
          while line
          do (format stream "~&~v@T~A~%" indent line))))

(defun format-seconds (seconds)
  "SECONDS as a short string: milliseconds below one second."
  (if (< seconds 1)
      (format nil "~D ms" (round (* 1000 seconds)))
      (format nil "~,1F s" seconds)))

(defun property-label (property)
  "The name of PROPERTY for a report."
  (or (property-name property) "anonymous property"))

(defun qualified-name (symbol)
  "The name of SYMBOL with its package, in lower case where the reader
allows it: \"my-package::my-property\".  This is how a report writes a
symbol in a form that is meant to be pasted, so that the form reads the
same from any package."
  (let ((*package* (find-package "KEYWORD"))
        (*print-case* :downcase)
        (*print-readably* nil)
        (*print-escape* t))
    (prin1-to-string symbol)))

(defun replay-form-string (failure)
  "The form that runs the failing case of FAILURE again, as a string."
  (let ((name (property-name (failure-property failure))))
    (when (and name (failure-case-seed failure))
      (format nil "(tc:check '~A :case-seed ~D :size ~D)"
              (qualified-name name) (failure-case-seed failure)
              (failure-size failure)))))

;;; Headings

(defun shrink-summary (failure)
  "What shrinking did for FAILURE, as a string for the heading."
  (if (plusp (failure-shrink-attempts failure))
      (format nil "; shrunk in ~D attempt~:P, ~D accepted (~A)"
              (failure-shrink-attempts failure)
              (failure-shrink-accepted failure)
              (format-seconds (failure-shrink-seconds failure)))
      ""))

(defun heading-line (failure reporter verdict)
  "Write the first line of a heading: the property, VERDICT, the case
count and the shrink summary."
  (format (report-stream reporter) "~&✗ ~A ~A~@[ after ~D case~:P~]~A~%"
          (property-label (failure-property failure))
          verdict
          (failure-case-number failure)
          (shrink-summary failure)))

(defmethod report-heading ((failure falsified) (reporter terminal-reporter))
  (heading-line failure reporter "falsified"))

(defmethod report-heading ((failure signalled) (reporter terminal-reporter))
  (heading-line failure reporter
                (format nil "signalled ~S"
                        (second (failure-signature failure)))))

(defmethod report-heading ((failure timeout) (reporter terminal-reporter))
  (heading-line failure reporter "timed out"))

(defmethod report-heading ((failure overrun) (reporter terminal-reporter))
  (heading-line failure reporter
                (format nil "overran the limit of ~D choices in one case"
                        *max-choices*)))

(defmethod report-heading ((failure flaky) (reporter terminal-reporter))
  (heading-line failure reporter "is flaky")
  (format (report-stream reporter)
          "~&  The case failed (~{~S~^ ~}) and then passed when it was ~
           replayed.~%  The property depends on something other than ~
           its generated values.~%"
          (failure-signature failure)))

(defmethod report-heading ((failure gave-up) (reporter terminal-reporter))
  (format (report-stream reporter) "~&✗ ~A gave up~%"
          (property-label (failure-property failure))))

(defmethod report-heading ((failure insufficient-coverage)
                           (reporter terminal-reporter))
  (format (report-stream reporter) "~&✗ ~A has insufficient coverage~%"
          (property-label (failure-property failure))))

;;; Cases

(defmethod report-binding (name value observation (reporter terminal-reporter))
  (declare (ignore observation))
  (let ((stream (report-stream reporter)))
    (format stream "~&  ~A = " (report-label name))
    (print-value value stream)
    (terpri stream)))

(defmethod report-note (key value observation (reporter terminal-reporter))
  (declare (ignore observation))
  (let ((stream (report-stream reporter)))
    (format stream "~&  ~A: " (report-label key))
    (print-value value stream)
    (terpri stream)))

(defun report-assertion-record (record stream)
  "Write the false assertion RECORD to STREAM."
  (let ((*print-pretty* nil)
        ;; Symbols in lower case; strings and characters as written.
        (*print-case* :downcase)
        (arguments (assertion-record-arguments record)))
    (format stream "~&  ~S was false~@[: ~A~]~%"
            (assertion-record-form record)
            (assertion-record-message record))
    (cond ((null arguments))
          ((and (eq 'is= (assertion-record-operator record))
                (= 2 (length arguments)))
           (format stream "    expected: ")
           (print-value (first arguments) stream)
           (format stream "~%    actual:   ")
           (print-value (second arguments) stream)
           (terpri stream))
          (t
           (format stream "    with:")
           (dolist (argument arguments)
             (write-char #\Space stream)
             (print-value argument stream))
           (terpri stream)))))

(defun report-observation (failure observation reporter)
  "Write what OBSERVATION holds beyond the generated values."
  (let ((stream (report-stream reporter))
        (failures (observation-failures observation))
        (condition (observation-condition observation))
        (signature (observation-signature observation)))
    (dolist (record failures)
      (report-assertion-record record stream))
    (when (equal signature '(:falsified :result))
      (format stream
              "~&  The body returned NIL, and no assertion ran.~%  ~
               If the return value is not meant to count, end the body ~
               with T,~%  or define the property with (:result nil).~%"))
    (when condition
      (format stream "~&  ~:[The body signalled~;Then the body signalled~] ~
                      ~S:~%"
              failures (class-name (class-of condition)))
      (print-indented (handler-case (princ-to-string condition)
                        (error () "(the condition could not be printed)"))
                      4 stream))
    (when (and (eq :timeout (signature-class signature))
               (null failures) (null condition))
      (format stream "~&  The case took ~A.~%"
              (format-seconds (observation-seconds observation))))
    (loop for (key value) on (observation-notes observation) by #'cddr
          do (report-note key value observation reporter))
    (when (observation-backtrace observation)
      (format stream "~&  backtrace:~%")
      (print-indented (observation-backtrace observation) 4 stream))
    failure))

(defun report-case-values (property case observation reporter)
  "Write the generated values of CASE, a `test-case` of PROPERTY."
  (let ((*reported-pins* (and case
                              (map 'list #'pin-entry-value
                                   (test-case-pins case)))))
    (loop for name in (property-binding-names property)
          for value across (observation-values observation)
          unless (eq value +unbound-value+)
            do (report-binding name value observation reporter))))

(defmethod report-case ((failure failure) which (reporter terminal-reporter))
  (multiple-value-bind (case observation)
      (ecase which
        (:minimal (values (failure-minimal-case failure)
                          (failure-minimal-observation failure)))
        (:original (values (failure-original-case failure)
                           (failure-original-observation failure))))
    (when observation
      (report-case-values (failure-property failure) case observation
                          reporter)
      (terpri (report-stream reporter))
      (report-observation failure observation reporter))))

;;; Whole reports

(defun report-footer (failure reporter)
  "Write the seeds, the replay form, the remarks and the secondary
failures of FAILURE."
  (let ((stream (report-stream reporter)))
    (when (failure-case-seed failure)
      ;; A replayed entry has no run seed.
      (format stream "~&~%  ~@[seed ~D, ~]case seed ~D, size ~D~%"
              (failure-seed failure) (failure-case-seed failure)
              (failure-size failure)))
    (alexandria:when-let ((form (replay-form-string failure)))
      (format stream "  replay: ~A~%" form))
    (case (failure-shrink-stopped-by failure)
      (:attempts (format stream "  Shrinking stopped when its budget of ~
                                 attempts ended; the case may not be ~
                                 minimal.~%"))
      (:time (format stream "  Shrinking stopped when its time budget ~
                             ended; the case may not be minimal.~%"))
      (:no-shrink (format stream "  Shrinking stopped because an attempt ~
                                  could not be shrunk safely, and nothing ~
                                  was run after it; the case may not be ~
                                  minimal.~%")))
    (dolist (note (failure-notes failure))
      (format stream "  ~A~%" note))
    (dolist (secondary (failure-secondary-failures failure))
      (format stream "~&~%  Shrinking also met another failure, ~
                      (~{~S~^ ~}):~%~%"
              (secondary-failure-signature secondary))
      (report-case-values (failure-property failure)
                          (secondary-failure-case secondary)
                          (secondary-failure-observation secondary)
                          reporter)
      (report-observation failure (secondary-failure-observation secondary)
                          reporter))))

(defun report-package (failure)
  "The package to print the report of FAILURE in: the one its property
was defined in, so that the forms read as they were written."
  (let ((name (property-package (failure-property failure))))
    (or (and name (find-package name)) *package*)))

(defmethod report ((failure failure) (reporter terminal-reporter))
  (let ((*package* (report-package failure)))
    (report-heading failure reporter)
    (terpri (report-stream reporter))
    (report-case failure :minimal reporter)
    (report-footer failure reporter))
  failure)

(defmethod report-statistics ((statistics statistics)
                              (reporter terminal-reporter))
  (let ((stream (report-stream reporter))
        (*print-pretty* nil))
    (flet ((table (counts)
             (loop for (key . count) in counts
                   do (format stream "~&  ~5,1F% ~A~@[ (at least ~D% ~
                                      required)~]~%"
                              (statistics-percentage statistics count)
                              (if (stringp key) key (prin1-to-string key))
                              (gethash key (statistics-requirements
                                            statistics))))))
      (table (sorted-counts (statistics-labels statistics)))
      (table (sorted-counts (statistics-values statistics))))))
