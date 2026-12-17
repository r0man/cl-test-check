;;;; failure.lisp --- observations, failure objects, the failure condition
;;;; (plan 4.5, 4.6)

(in-package #:test.check)

;;; Assertion records

(defstruct (assertion-record (:copier nil))
  "What one false assertion recorded in its scope.

FORM is the source form of the assertion and OPERATOR its operator.
ARGUMENTS are the values the assertion compared.  MESSAGE is an optional
string for the report.  DETAIL, when non-NIL, replaces the printed form
as the detail of the failure signature (D18).  FAILURE-CLASS is the class
a case fails with when this record is its first failing event."
  (form nil :read-only t)
  (operator nil :read-only t)
  (arguments '() :type list :read-only t)
  (message nil :read-only t)
  (detail nil :read-only t)
  (failure-class :falsified :type keyword :read-only t)
  (no-shrink nil :read-only t))

(document-functions
  assertion-record-form "The source form of the assertion, as written."
  assertion-record-operator
  "The operator of the assertion, a symbol such as `is=`."
  assertion-record-arguments
  "The values the assertion compared, a list.  For `is=` these are the
expected and the actual value."
  assertion-record-message "A string for the report, or NIL."
  assertion-record-detail
  "The detail a layer supplied for the failure signature, or NIL when
the printed form serves."
  assertion-record-failure-class
  "The failure class, a keyword, of a case whose first failing event
this assertion is.")

;;; Observations

(defstruct (observation (:copier %copy-observation))
  "What one attempt at a case showed (D13).  Reports are rendered from
the observation of the last failing attempt, never from a second run.

FAILURES holds the records of the false assertions in the order they
were evaluated (at most 16), and ASSERTION-COUNT the number of assertions
evaluated.  CONDITION is the condition the body signalled, if any, and
BACKTRACE its backtrace as a string when one was captured.  RESULT is the
value the body returned, when it returned.  VALUES holds the generated
values of the property's bindings in order; in the observations of a
failure they are generated again from the case, so that they are as the
generators made them even when the body changed them.  NOTES is a property
list of what the body recorded with `observe`.  SECONDS is how long the
attempt took.  SIGNATURE is the failure signature, or NIL for an attempt
that passed."
  (failures '() :type list)
  (assertion-count 0 :type fixnum)
  (condition nil)
  (backtrace nil)
  (result nil)
  (returned nil :type boolean)
  (values (vector) :type simple-vector)
  (notes '() :type list)
  (seconds 0 :type real)
  (signature nil :type list)
  (no-shrink nil)
  ;; The label, in a list, of the pin whose value was being generated
  ;; from the PRNG when the attempt ended; such a case has no record to
  ;; replay and is reproduced from its seed.
  (unfinished-pin nil :type list))

(document-functions
  observation-failures
  "The records of the false assertions of the attempt, in the order they
were evaluated; at most 16 are kept."
  observation-assertion-count
  "How many assertions the attempt evaluated in the scope of the body."
  observation-condition "The condition the body signalled, or NIL."
  observation-backtrace
  "The backtrace of the condition as a string, or NIL when none was
captured."
  observation-result
  "The value the body returned; NIL when it did not return."
  observation-values
  "The generated values of the property's bindings, a simple vector in
binding order.  In the observations of a failure they are as the
generators made them, whatever the body did to the values it was given;
only a pinned value is the object the body saw."
  observation-notes
  "What the body recorded with `observe`, a property list."
  observation-seconds
  "How long the attempt took, in seconds.  A freshly generated case of a
run without a timeout is not timed, and its observation holds 0; the
attempts of the shrinker and every replay are timed."
  observation-signature
  "The failure signature of the attempt (D18), or NIL when it passed.")

(defun observation-note (observation key &optional default)
  "The value the body recorded under KEY with `observe`, or DEFAULT."
  (getf (observation-notes observation) key default))

(defun snapshot-observation (observation values)
  "A copy of OBSERVATION that owns a copy of the generated VALUES."
  (let ((copy (%copy-observation observation)))
    (setf (observation-values copy) (copy-seq values))
    copy))

;;; Failure signatures (D18)

(defun signature-class (signature)
  "The failure class of SIGNATURE, a keyword."
  (first signature))

(defun print-form-stably (form)
  "FORM printed so that the text is the same in every session: under
standard syntax, with every symbol package-qualified whatever the current
package can see."
  (with-standard-io-syntax
    (let ((*print-readably* nil)
          (*print-pretty* nil)
          (*print-circle* t)
          (*package* (find-package "KEYWORD")))
      (prin1-to-string form))))

(defun record-signature (record)
  "The failure signature of a case whose first failing event is the
false assertion RECORD: its class, then the detail the layer supplied or
else the printed source form."
  (list (assertion-record-failure-class record)
        (or (assertion-record-detail record)
            (print-form-stably (assertion-record-form record)))))

;;; Failure objects

(defstruct (secondary-failure (:copier nil))
  "A failure with another signature that shrinking met on the way.
It is reported after the main failure and is not shrunk further."
  (signature nil :type list :read-only t)
  (case nil :read-only t)
  (observation nil :read-only t))

(document-functions
  secondary-failure-signature "The failure signature of SECONDARY-FAILURE."
  secondary-failure-case "The `test-case` that failed."
  secondary-failure-observation
  "The observation of the attempt that failed.")

(defclass failure ()
  ((property :initarg :property :reader failure-property
             :documentation "The property that failed.")
   (seed :initarg :seed :initform nil :reader failure-seed
         :documentation "The seed of the run.")
   (case-number :initarg :case-number :initform nil
                :reader failure-case-number
                :documentation
                "How many cases the run had started when this one failed.")
   (case-seed :initarg :case-seed :initform nil :reader failure-case-seed
              :documentation "The seed of the failing case (D12).")
   (size :initarg :size :initform nil :reader failure-size
         :documentation "The size the failing case was generated at.")
   (signature :initarg :signature :initform nil :reader failure-signature
              :documentation
              "The failure signature (D18): the failure class as a
keyword, then the detail.")
   (original-case :initarg :original-case :initform nil
                  :reader failure-original-case
                  :documentation "The first failing `test-case`.")
   (minimal-case :initarg :minimal-case :initform nil
                 :reader failure-minimal-case
                 :documentation "The smallest failing `test-case` found.")
   (original-observation :initarg :original-observation :initform nil
                         :reader failure-original-observation
                         :documentation
                         "The observation of the first failing attempt.")
   (minimal-observation :initarg :minimal-observation :initform nil
                        :reader failure-minimal-observation
                        :documentation
                        "The observation of the last failing attempt at
the minimal case.")
   (secondary-failures :initarg :secondary-failures :initform '()
                       :reader failure-secondary-failures
                       :documentation
                       "The `secondary-failure` objects, at most 8.")
   (shrink-attempts :initarg :shrink-attempts :initform 0
                    :reader failure-shrink-attempts
                    :documentation "How many times shrinking ran the property.")
   (shrink-accepted :initarg :shrink-accepted :initform 0
                    :reader failure-shrink-accepted
                    :documentation "How many candidates shrinking accepted.")
   (shrink-seconds :initarg :shrink-seconds :initform 0
                   :reader failure-shrink-seconds
                   :documentation "How long shrinking took.")
   (shrink-stopped-by :initarg :shrink-stopped-by :initform nil
                      :reader failure-shrink-stopped-by
                      :documentation
                      "NIL when shrinking ran to its end, else what ended
it: :ATTEMPTS, :TIME or :NO-SHRINK.")
   (deterministic :initarg :deterministic :initform t
                  :reader failure-deterministic-p
                  :documentation
                  "False when the property was marked nondeterministic.")
   (notes :initarg :notes :initform '() :accessor failure-notes
          :documentation "Remarks for the report, a list of strings."))
  (:documentation
   "A failed property run.  The subclasses are the failure classes;
`report` dispatches on them."))

(document-functions
  failure-property "The property that failed."
  failure-seed "The seed of the run, or NIL for a replayed entry."
  failure-case-number
  "How many cases the run had started when this one failed."
  failure-case-seed "The seed of the failing case (D12)."
  failure-size "The size the failing case was generated at."
  failure-signature
  "The failure signature (D18): a list of the failure class as a keyword
and the detail.  A flaky failure keeps the signature it failed with."
  failure-original-case "The first failing `test-case`."
  failure-minimal-case "The smallest failing `test-case` found."
  failure-original-observation
  "The observation of the first failing attempt."
  failure-minimal-observation
  "The observation of the last failing attempt at the minimal case."
  failure-secondary-failures
  "The failures with other signatures that shrinking met: a list of at
most 8 `secondary-failure` objects."
  failure-shrink-attempts "How many times shrinking ran the property."
  failure-shrink-accepted "How many candidates shrinking accepted."
  failure-shrink-seconds "How long shrinking took, in seconds."
  failure-shrink-stopped-by
  "NIL when shrinking ran to its end, else what ended it: the budget
:ATTEMPTS or :TIME, or :NO-SHRINK when an attempt failed in a way after
which nothing more may be run."
  failure-deterministic-p
  "False when the property was marked nondeterministic (D13)."
  failure-notes "Remarks for the report, a list of strings.")

(defclass falsified (failure) ()
  (:documentation
   "An assertion was false, or a boolean-style body returned false."))

(defclass signalled (failure) ()
  (:documentation "The body signalled a condition."))

(defclass timeout (failure) ()
  (:documentation "The case returned after its timeout, or was
interrupted when it reached it."))

(defclass gave-up (failure) ()
  (:documentation "Too many cases were rejected."))

(defclass flaky (failure) ()
  (:documentation
   "A deterministic property failed and then passed when the same case
was replayed."))

(defclass overrun (failure) ()
  (:documentation "A case drew more choices than `*max-choices*`."))

(defclass insufficient-coverage (failure) ()
  (:documentation
   "No case failed, but a class required with `cover` was
under-represented."))

(defun failure-class-name (keyword)
  "The name of the failure class that the keyword KEYWORD stands for."
  (ecase keyword
    (:falsified 'falsified)
    (:signalled 'signalled)
    (:timeout 'timeout)
    (:gave-up 'gave-up)
    (:flaky 'flaky)
    (:overrun 'overrun)
    (:insufficient-coverage 'insufficient-coverage)))

(defgeneric failure-class (failure)
  (:documentation "The failure class of FAILURE as a keyword: :FALSIFIED,
:SIGNALLED, :TIMEOUT, :GAVE-UP, :FLAKY, :OVERRUN or
:INSUFFICIENT-COVERAGE.")
  (:method ((failure failure))
    (intern (symbol-name (class-name (class-of failure))) "KEYWORD")))

(defmethod print-object ((failure failure) stream)
  (print-unreadable-object (failure stream :type t)
    (format stream "~S" (failure-signature failure))))

(defvar *last-failure* nil
  "The most recent failure of any property run, or NIL.")

;;; The failure condition and its restarts

(define-condition property-failed (condition)
  ((failure :initarg :failure :reader property-failed-failure
            :documentation "The `failure` object.")
   (result :initarg :result :reader property-failed-result
           :documentation "The `result` of the run."))
  (:report (lambda (condition stream)
             (format stream "Property failed: ~S"
                     (property-failed-failure condition))))
  (:documentation
   "Signalled by `check` when a property fails.  It is not an error: an
unhandled signal returns, and `check` returns its result.  While it is
signalled the restarts DEBUG-MINIMAL, SHOW-ORIGINAL, SHRINK-MORE and
CONTINUE are active.  With `*break-on-failure*` true, `check` enters the
debugger with this condition."))

(document-functions
  property-failed-failure "The `failure` object of the failed run."
  property-failed-result "The `result` of the failed run.")

(defun debug-minimal (&optional condition)
  "Invoke the DEBUG-MINIMAL restart: run the minimal case again with the
debugger enabled, so that the failing frame is live."
  (alexandria:when-let ((restart (find-restart 'debug-minimal condition)))
    (invoke-restart restart)))

(defun show-original (&optional condition)
  "Invoke the SHOW-ORIGINAL restart: report the first failing case, as
it was before shrinking."
  (alexandria:when-let ((restart (find-restart 'show-original condition)))
    (invoke-restart restart)))

(defun shrink-more (&optional condition)
  "Invoke the SHRINK-MORE restart: go on shrinking the minimal case with
a fresh budget."
  (alexandria:when-let ((restart (find-restart 'shrink-more condition)))
    (invoke-restart restart)))
