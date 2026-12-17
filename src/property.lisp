;;;; property.lisp --- properties, assertions and the running of one case
;;;; (plan 4.4)

(in-package #:test.check)

;;; Properties

(defstruct (property (:copier nil))
  "A property: generators for its bindings and a body to run on the
generated values.  Made by `defproperty` and `for-all`."
  (name nil :type symbol :read-only t)
  (documentation nil :type (or null string) :read-only t)
  ;; The name of the package the definition was read in; reports print
  ;; forms and values relative to it.
  (package nil :type (or null string) :read-only t)
  (binding-names '() :type list :read-only t)
  ;; A function of no arguments that returns a vector with one entry per
  ;; binding: the generator, or NIL for a binding whose generator form
  ;; uses an earlier binding and is therefore evaluated in every case.
  (generators-function nil :type function :read-only t)
  ;; A function (source size generators values) that draws the bindings,
  ;; stores them into VALUES and runs the body.
  (function nil :type function :read-only t)
  ;; A function (source size generators values) that draws the bindings
  ;; and stores them into VALUES as FUNCTION does, without running the
  ;; body; or NIL.  A failure is reported with the values this yields for
  ;; its case, whatever the body did to the ones it was given.
  (values-function nil :type (or null function) :read-only t)
  ;; When the body's return value counts (D19): :ALWAYS, :NEVER, or
  ;; :UNLESS-ASSERTED, in a case that evaluated no assertion.
  (result-mode :unless-asserted
   :type (member :always :never :unless-asserted) :read-only t)
  (deterministic t :type boolean :read-only t)
  ;; Default keyword arguments for `check`.
  (options '() :type list :read-only t))

(document-functions
  property-name "The name of PROPERTY, a symbol; NIL for an anonymous one.")

(defmethod print-object ((property property) stream)
  (print-unreadable-object (property stream :type t :identity t)
    (format stream "~S" (property-name property))))

(defvar *properties* (make-hash-table :test 'eq)
  "The properties defined with `defproperty`, by name.")

(defun find-property (name &optional (errorp t))
  "The property named NAME.  When there is none, signal an error, or
return NIL if ERRORP is false."
  (or (gethash name *properties*)
      (and errorp (error "There is no property named ~S." name))))

(defun register-property (property)
  "Make PROPERTY the property of its name and return the name."
  (setf (gethash (property-name property) *properties*) property)
  (property-name property))

;;; Assertion operators and the style of a body (D19)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *assertion-operators* (make-hash-table :test 'eq)
    "The names of the assertion operators."))

(defun assertion-operator-p (name)
  "True when the symbol NAME is registered as an assertion operator."
  (values (gethash name *assertion-operators*)))

(defmacro define-assertion-operator (name)
  "Register the symbol NAME as an assertion operator.

`defproperty` searches the source of a body, without expanding macros,
for the names of assertion operators.  A body that mentions one is in
assertion style, and its return value is ignored; otherwise its return
value counts (D19).  A layer registers every operator of its own that
records an assertion with `record-assertion`.  The registration takes
effect at compile time, so it must come before the properties that use
the operator, in an earlier file or form."
  (check-type name symbol)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setf (gethash ',name *assertion-operators*) t)
     ',name))

(defun mentions-assertion-operator-p (form)
  "True when the name of an assertion operator occurs anywhere in FORM."
  (cond ((symbolp form) (assertion-operator-p form))
        ((consp form)
         (loop for tail = form then (cdr tail)
               while (consp tail)
               thereis (mentions-assertion-operator-p (car tail))
               finally (return (and tail
                                    (mentions-assertion-operator-p tail)))))
        (t nil)))

;;; The run

(defstruct (scope (:copier nil))
  "An assertion scope: where assertions record."
  (count 0 :type fixnum)
  (failures '() :type list)
  (failure-count 0 :type fixnum)
  ;; True for the scope of a property body.
  (top-level nil :type boolean :read-only t))

(defvar *scope* nil
  "The innermost assertion scope of the current thread, or NIL outside
every scope.  It is always bound per thread and never set globally, so a
scope is only ever touched by the thread that opened it.")

(defvar *case-running* nil
  "True while some thread is running a case.  Never bound, so that every
thread sees it.  With several runs in several threads it is only a hint;
it serves to warn about an assertion made in a thread without a scope.")

(defconstant +max-recorded-failures+ 16
  "How many false assertions one scope keeps a record of.")

(defstruct (run (:copier nil))
  "The state of one call to `check`: everything a case needs, allocated
once and used again for every case."
  (property nil :type property :read-only t)
  (source (make-source) :type source :read-only t)
  (generators (vector) :type simple-vector :read-only t)
  (values (vector) :type simple-vector :read-only t)
  (observation (make-observation) :type observation :read-only t)
  (scope (make-scope :top-level t) :type scope :read-only t)
  (deterministic t :type boolean)
  (capture-backtrace nil :type boolean)
  (debug nil :type boolean)
  (shrinking nil :type boolean)
  ;; The signature of the failure under investigation, or NIL.
  (expected-signature nil :type list)
  ;; The timeout of a case in internal time units, or NIL.
  (timeout nil :type (or null (integer 0)))
  (interrupt nil :type boolean)
  ;; True while the runner generates fresh cases and nothing needs their
  ;; duration: the clock is then not read at all.
  (untimed nil :type boolean)
  ;; True only while a case that may be interrupted is running, so that
  ;; an interrupt which arrives late finds nothing to do.
  (interruptible nil :type boolean)
  (case-seed 0 :type u64)
  (size 0 :type size)
  ;; Statistics: what the running case recorded, and the totals.
  (case-events '() :type list)
  (statistics nil)
  ;; What bodies keep for the whole run with `run-datum`, a property list.
  (data '() :type list))

(defmethod print-object ((run run) stream)
  (print-unreadable-object (run stream :type t :identity t)
    (format stream "~S" (property-name (run-property run)))))

(defvar *run* nil
  "The run whose case is executing, or NIL.")

(defvar *signalled-condition-type* '(or error stack-exhausted)
  "The type of the conditions that make a case fail as `signalled` when
the body signals them and does not handle them.  Other conditions
propagate.  The runner cannot tell `error` from `signal`: a condition of
this type that is signalled with `signal` and left unhandled fails the
case too, although `signal` would have returned.")

(alexandria:define-constant +unbound-value+ '%unbound :test #'eq
  :documentation
  "Stands in a run's value vector for a binding not generated yet.")

(defun make-property-run (property)
  "A fresh run of PROPERTY."
  (let ((generators (funcall (property-generators-function property))))
    (make-run :property property
              :generators generators
              :values (make-array (length generators)
                                  :initial-element +unbound-value+)
              :deterministic (property-deterministic property))))

(defun shrinking-p ()
  "True while the running case is an attempt of the shrinker rather than
a freshly generated case."
  (and *run* (run-shrinking *run*)))

(defun shrinking-signature ()
  "The failure signature that the running case is expected to fail with,
or NIL when it is a freshly generated case or no case is running.

It is the (class detail) signature of the failure under investigation: in
every attempt of the shrinker (D18), in the one run of the minimal case
for the report, and in the runs that the SHRINK-MORE and DEBUG-MINIMAL
restarts make.  A body that can fail in several ways in one run, as one
that repeats an execution can, uses it to decide which failure counts."
  (and *run* (run-expected-signature *run*)))

(defun current-case-seed ()
  "The seed of the running case, an (unsigned-byte 64).  A body that
needs random numbers which are not choices derives them from this.
Signals an error when no case is running in the current thread."
  (run-case-seed (or *run*
                     (error "No case is running in this thread."))))

(defun current-size ()
  "The size the running case was generated at.  Signals an error when no
case is running in the current thread."
  (run-size (or *run*
                (error "No case is running in this thread."))))

(defun mark-nondeterministic ()
  "Mark the running property as nondeterministic for the rest of its run
\(D13), as a body does whose outcome depends on thread scheduling.

A failure of such a property is never classed `flaky`: its report is
rendered from the observation of the failing attempt and no replay is
made for it, a backtrace is captured on every failing attempt, and
`recheck` repeats its saved entries.  Has the same effect as defining the
property with (:deterministic nil)."
  (when *run*
    (setf (run-deterministic *run*) nil))
  nil)

(defun run-datum (key &optional default)
  "The value stored under KEY for the run whose case is executing, or
DEFAULT.  SETF-able.

The storage lives for one call to `check` or `recheck` and is shared by
all its cases, shrink attempts included; consult `shrinking-p` to leave
those out.  A layer accumulates in it what it reports at the end of the
run, such as how often each command ran; see `result-datum` and
`report-run-datum`.  Keys are compared with EQ.  Outside a run the reader
returns DEFAULT and the writer does nothing."
  (if *run*
      (getf (run-data *run*) key default)
      default))

(defun (setf run-datum) (value key &optional default)
  (declare (ignore default))
  (when *run*
    (setf (getf (run-data *run*) key) value))
  value)

(defun observe (key value)
  "Record VALUE under KEY in the observation of the running case and
return VALUE.  The failure keeps the observation of the last failing
attempt at each case, and reports are rendered from it (D13); see
`observation-note` and `report-note`.  Outside a case this does
nothing."
  (when *run*
    (setf (getf (observation-notes (run-observation *run*)) key) value))
  value)

;;; Assertions (D15)

(declaim (inline note-passed-assertion))
(defun note-passed-assertion ()
  "Count one true assertion in the innermost scope and return T."
  (let ((scope *scope*))
    (when scope
      (incf (scope-count scope))))
  t)

(defun note-failed-assertion (record)
  "Record the false assertion RECORD in the innermost scope and return
NIL."
  (let ((scope *scope*))
    (when (and (null scope) *case-running*)
      ;; Scopes belong to the thread that opened them.  A false assertion
      ;; in another thread would be lost without a word.
      (warn "The assertion ~S was false in a thread that has no assertion ~
             scope, so it fails nothing.  Evaluate it inside ~
             tc:with-assertion-scope in that thread and record the ~
             verdict in the thread of the property."
            (assertion-record-form record)))
    (when scope
      (incf (scope-count scope))
      (when (< (scope-failure-count scope) +max-recorded-failures+)
        (push record (scope-failures scope)))
      (incf (scope-failure-count scope))
      (when (and (scope-top-level scope) *run* (run-debug *run*))
        ;; The DEBUG-MINIMAL restart is running the case: stop here, where
        ;; the frame of the assertion is live.
        (with-simple-restart (continue "Go on with the case.")
          (invoke-debugger
           (make-condition
            'simple-condition
            :format-control "Assertion ~S was false~@[: ~A~]~@[ with ~
                             ~{~S~^, ~}~]."
            :format-arguments (list (assertion-record-form record)
                                    (assertion-record-message record)
                                    (assertion-record-arguments record))))))))
  nil)

(defun record-assertion (passed &key form operator arguments message detail
                                  (failure-class :falsified) no-shrink)
  "Record an assertion that held if PASSED is true, in the innermost
assertion scope, and return T or NIL accordingly.  Never transfers
control (D15).  This is the function behind `is`, `is=` and `is<`, and
the way a layer records a verdict of its own.

FORM is the source form shown in reports, OPERATOR its operator,
ARGUMENTS the list of values that were compared, and MESSAGE a string for
the report.  The remaining arguments matter when the assertion is false
and is the first failing event of a case (D21):

DETAIL replaces the printed FORM as the detail of the failure signature
\(D18); it must be comparable with EQUAL and printable readably.
FAILURE-CLASS is the class the case fails with, by default :FALSIFIED.
NO-SHRINK true makes the runner report the case as it is, without
shrinking, and start no further case."
  (if passed
      (note-passed-assertion)
      (note-failed-assertion
       (make-assertion-record :form form :operator operator
                              :arguments arguments :message message
                              :detail detail :failure-class failure-class
                              :no-shrink no-shrink))))

(defun function-call-form-p (form environment)
  "True when FORM is a call to a global function, so that its arguments
can be evaluated first and shown when an assertion on it is false."
  (and (consp form)
       (symbolp (car form))
       (alexandria:proper-list-p form)
       (fboundp (car form))
       (not (macro-function (car form) environment))
       (not (special-operator-p (car form)))))

(defmacro is (form &optional message &environment environment)
  "Assert that FORM is true.  Return T or NIL; never transfer control.

The assertion is recorded in the innermost assertion scope, and a false
one fails the case whose body is that scope.  When FORM is a call to a
function, the values of its arguments are recorded and shown in the
report.  MESSAGE is an optional string for the report.

An assertion is not a predicate: (or (is a) (is b)) fails when A is
false.  Write (is (or a b)).

A scope belongs to the thread that opened it.  An assertion evaluated in
another thread, one the body started, records nowhere: it only returns
its boolean, and a false one warns.  To check something in such a thread,
return what it saw and assert in the thread of the property, or use
`with-assertion-scope` in the thread and hand its records back."
  (if (function-call-form-p form environment)
      (let ((arguments (loop for nil in (cdr form) collect (gensym "ARG"))))
        `(let ,(mapcar #'list arguments (cdr form))
           (if (,(car form) ,@arguments)
               (note-passed-assertion)
               (note-failed-assertion
                (make-assertion-record :form '(is ,form) :operator 'is
                                       :arguments (list ,@arguments)
                                       :message ,message)))))
      `(if ,form
           (note-passed-assertion)
           (note-failed-assertion
            (make-assertion-record :form '(is ,form) :operator 'is
                                   :message ,message)))))

(defmacro is= (expected actual &key (test '(function equal)) message)
  "Assert that EXPECTED and ACTUAL are the same under TEST, by default
EQUAL.  Return T or NIL; never transfer control.  Both values are
recorded and shown in the report of a failure."
  (alexandria:with-gensyms (expected-value actual-value)
    `(let ((,expected-value ,expected)
           (,actual-value ,actual))
       (if (funcall ,test ,expected-value ,actual-value)
           (note-passed-assertion)
           (note-failed-assertion
            (make-assertion-record
             :form '(is= ,expected ,actual) :operator 'is=
             :arguments (list ,expected-value ,actual-value)
             :message ,message))))))

(defmacro is< (first second &rest more)
  "Assert that the real numbers FIRST, SECOND and MORE are strictly
increasing.  Return T or NIL; never transfer control.  The values are
recorded and shown in the report of a failure."
  (let* ((forms (list* first second more))
         (values (loop for nil in forms collect (gensym "VALUE"))))
    `(let ,(mapcar #'list values forms)
       (if (< ,@values)
           (note-passed-assertion)
           (note-failed-assertion
            (make-assertion-record :form '(is< ,@forms) :operator 'is<
                                   :arguments (list ,@values)))))))

(define-assertion-operator is)
(define-assertion-operator is=)
(define-assertion-operator is<)

(defmacro with-assertion-scope (&body body)
  "Evaluate BODY in a nested assertion scope of its own.

Return three values: the primary value of BODY, the list of the
`assertion-record` objects of the assertions that were false in the
scope, in the order they were evaluated (at most 16; NIL when none was
false), and the number of assertions the scope evaluated.

Nothing is recorded in any enclosing scope, so a false assertion in BODY
fails nothing by itself.  Code that evaluates a check speculatively uses
this and decides itself what a false assertion means; it reports its own
verdict with `record-assertion`.

The scope is bound in the current thread only.  This is also how code in
another thread asserts: it opens a scope there, and the thread of the
property records a verdict from the records that come back."
  (alexandria:with-gensyms (scope value)
    `(let* ((,scope (make-scope))
            (,value (let ((*scope* ,scope))
                      ,@body)))
       (values ,value
               (reverse (scope-failures ,scope))
               (scope-count ,scope)))))

(defun assume (condition)
  "Reject the running case unless CONDITION is true.  A rejected case
counts neither as passed nor as failed; a run in which rejections
dominate ends as \"gave up\"."
  (unless condition
    (reject))
  t)

;;; Running one case

(defun trim-backtrace (text)
  "The part of the backtrace TEXT between the frames of the runner: from
the frame after the runner's condition handler up to, and without, the
frame that called the property.  All of TEXT when those frames are not
found."
  (let* ((marker "CALL-PROPERTY-FUNCTION")
         (lines (with-input-from-string (in text)
                  (loop for line = (read-line in nil)
                        while line
                        collect line)))
         (handler (position-if (lambda (line) (search marker line)) lines))
         (caller (and handler
                      (position-if (lambda (line) (search marker line)) lines
                                   :start (1+ handler)))))
    (if caller
        (format nil "~{~A~^~%~}" (subseq lines (1+ handler) caller))
        text)))

(defun note-condition (run condition)
  "Store CONDITION, which the body of RUN's case signalled, in the
observation.  The backtrace is taken here, at the signalling frame."
  (let ((observation (run-observation run)))
    (setf (observation-condition observation) condition)
    ;; No backtrace for an exhausted stack: printing one needs stack.
    (when (and (or (run-capture-backtrace run) (not (run-deterministic run)))
               (not (typep condition 'stack-exhausted)))
      (alexandria:when-let ((backtrace (impl:backtrace-string)))
        (setf (observation-backtrace observation)
              (trim-backtrace backtrace))))))

(declaim (inline funcall-property))
(defun funcall-property (run size)
  "Call the function of RUN's property on RUN's source at SIZE."
  (funcall (property-function (run-property run))
           (run-source run) size (run-generators run) (run-values run)))

(defun call-property-function (run size)
  "Call the function of RUN's property and return its value.  Exits
non-locally to the catch tags of `run-case` when the case is rejected,
overruns, signals or is interrupted."
  (handler-bind ((serious-condition
                   (lambda (condition)
                     (when (and (not (run-debug run))
                                (typep condition *signalled-condition-type*))
                       (note-condition run condition)
                       (throw '%exit :signalled)))))
    (if (and (run-interrupt run) (run-timeout run))
        (unwind-protect
             (progn
               (setf (run-interruptible run) t)
               (call-with-interrupt
                (/ (run-timeout run) internal-time-units-per-second)
                (lambda () (funcall-property run size))
                (lambda ()
                  ;; The interrupt may be delivered after the case has
                  ;; ended, when the catch tag is gone.
                  (when (run-interruptible run)
                    (setf (run-interruptible run) nil)
                    (throw '%exit :interrupted)))))
          (setf (run-interruptible run) nil))
        (funcall-property run size))))

(defun case-signature (run exit elapsed)
  "The failure signature of the case RUN has just finished, or NIL when
it passed.  EXIT says how the body ended and ELAPSED how long it took, in
internal time units.  The first failing event decides (D21)."
  (let* ((observation (run-observation run))
         (scope (run-scope run))
         (first-record (first (observation-failures observation))))
    (cond (first-record
           (setf (observation-no-shrink observation)
                 (assertion-record-no-shrink first-record))
           (record-signature first-record))
          ((eq exit :signalled)
           (list :signalled
                 (class-name (class-of (observation-condition observation)))))
          ((eq exit :overrun) (list :overrun))
          ((eq exit :interrupted) (list :timeout))
          ((and (null (observation-result observation))
                (ecase (property-result-mode (run-property run))
                  (:always t)
                  (:never nil)
                  (:unless-asserted (zerop (scope-count scope)))))
           (list :falsified :result))
          ((and (run-timeout run) (> elapsed (run-timeout run)))
           (list :timeout))
          (t nil))))

(defun run-case (run size)
  "Run one case of RUN's property at SIZE from RUN's source, which the
caller has prepared.  Return :PASS, :FAIL or :REJECT; the details are in
RUN's observation."
  (declare (type run run) (type size size))
  (let ((observation (run-observation run))
        (scope (run-scope run))
        (values (run-values run)))
    (setf (observation-failures observation) '()
          (observation-assertion-count observation) 0
          (observation-condition observation) nil
          (observation-backtrace observation) nil
          (observation-result observation) nil
          (observation-returned observation) nil
          (observation-notes observation) '()
          (observation-signature observation) nil
          (observation-no-shrink observation) nil
          (scope-count scope) 0
          (scope-failures scope) '()
          (scope-failure-count scope) 0
          (run-case-events run) '()
          (run-size run) size)
    (fill values +unbound-value+)
    (let* ((timed (or (not (run-untimed run))
                      (run-timeout run)
                      (run-shrinking run)
                      (run-capture-backtrace run)))
           ;; Two readings of the clock are a tenth of the time of a small
           ;; case, so a case that nothing times reads none.
           (start (if timed (monotonic-time) 0))
           ;; The flag is cleared however the case ends: a condition that
           ;; is not handled here, or a restart, may leave through `check`.
           (exit (unwind-protect
                      (let ((*run* run)
                            (*scope* scope))
                        (setf *case-running* t)
                        (catch '%overrun
                          (catch '%reject
                            (catch '%exit
                              (setf (observation-result observation)
                                    (call-property-function run size)
                                    (observation-returned observation) t)
                              :returned))))
                   (setf *case-running* nil)))
           (elapsed (if timed (- (monotonic-time) start) 0)))
      (declare (type fixnum start elapsed))
      (setf (observation-failures observation) (reverse (scope-failures scope))
            (observation-assertion-count observation) (scope-count scope)
            (observation-seconds observation) elapsed
            (observation-unfinished-pin observation)
            (source-unfinished-pin (run-source run)))
      (if (eq exit :reject)
          :reject
          (let ((signature (case-signature run exit elapsed)))
            (setf (observation-signature observation) signature)
            (if signature :fail :pass))))))

(defun failing-observation (run)
  "A snapshot of the observation of the case RUN has just failed, with
its duration in seconds."
  (let ((snapshot (snapshot-observation (run-observation run)
                                        (run-values run))))
    (setf (observation-seconds snapshot)
          (/ (observation-seconds snapshot)
             (float internal-time-units-per-second 1d0)))
    snapshot))

;;; The generated values of a failing case
;;;
;;; A body may change the values it is given: it sorts a list in place or
;;; fills a vector.  The values vector of the run then no longer holds what
;;; the generators made.  A failure is therefore reported, and saved, with
;;; the values its case yields when the generators alone are run on it once
;;; more.  This happens for a failing case only, never for a passing one.

(defun generated-values (property size case)
  "The values the generators of PROPERTY yield for CASE, a `test-case`,
at SIZE: a fresh vector in binding order, in which a binding that the
generation did not reach holds the unbound marker.  The body is not run.
NIL when PROPERTY has no function that generates without its body.

The generators run in a run of their own, so that what they record
with `run-datum` or `observe` is not counted twice."
  (alexandria:when-let ((function (property-values-function property)))
    (let* ((run (make-property-run property))
           (source (run-source run))
           (values (run-values run)))
      (setf (run-size run) size
            (run-shrinking run) t)
      (reset-source source :replay (test-case-choices case)
                           :replay-pins (test-case-pins case))
      (let ((*run* run)
            (*scope* (run-scope run)))
        (catch '%overrun
          (catch '%reject
            (handler-case
                (funcall function source size (run-generators run) values)
              ((or error stack-exhausted) () nil)))))
      values)))

(defun restore-generated-values (property size case observation)
  "Replace the values in OBSERVATION, the snapshot of a failing attempt
at CASE, by the values the generators yield for CASE, and return
OBSERVATION.  The body may have changed the values it was given.

A pinned value stays the object the body saw: the case holds that very
object, and so does a value under which the body recorded a note with
`observe`.  Nothing is replaced for a case that ended while a pinned value
was being generated, because it has no record to generate from."
  (let ((fresh (and case
                    (null (observation-unfinished-pin observation))
                    (generated-values property size case))))
    (when fresh
      (let ((kept (append (map 'list #'pin-entry-value (test-case-pins case))
                          (loop for key in (observation-notes observation)
                                  by #'cddr
                                collect key))))
        (setf (observation-values observation)
              (map 'simple-vector
                   (lambda (observed generated)
                     (if (or (eq observed +unbound-value+)
                             (eq generated +unbound-value+)
                             (member observed kept :test #'eq))
                         observed
                         generated))
                   (observation-values observation) fresh))))
    observation))

;;; Preparing the source for a case

(defun start-case-from-seed (run case-seed)
  "Prepare RUN's source to generate the case with the seed CASE-SEED."
  (declare (type run run) (type u64 case-seed))
  (setf (run-case-seed run) case-seed)
  (reset-source (run-source run))
  (seed-rng (source-rng (run-source run)) case-seed)
  run)

(defun start-fresh-case (run seed number)
  "Prepare RUN's source to generate case NUMBER of a run seeded with
SEED (D12).  The case seed stays an unboxed word on its way into the
generator."
  (declare (type run run) (type u64 seed)
           (type (integer 0 #.most-positive-fixnum) number))
  (let ((case-seed (case-seed-at seed number)))
    (declare (type u64 case-seed))
    (setf (run-case-seed run) case-seed)
    (reset-source (run-source run))
    (seed-rng (source-rng (run-source run)) case-seed))
  run)

(defun replay-case (run size case)
  "Run CASE, a `test-case`, again at SIZE.  Return the status as
`run-case` does."
  (reset-source (run-source run)
                :replay (test-case-choices case)
                :replay-pins (test-case-pins case))
  (run-case run size))

;;; Defining properties

(defun parse-property-body (body)
  "Split the BODY of a property definition into its documentation
string, its options as a property list, and its forms."
  (let ((documentation (when (and (stringp (first body)) (rest body))
                         (pop body)))
        (options '()))
    (loop while (and (consp (first body)) (keywordp (first (first body))))
          do (destructuring-bind (key value) (pop body)
               (setf options (append options (list key value)))))
    (values documentation options body)))

(defun check-boolean-option (key value)
  "Signal an error unless VALUE, given for the option KEY of a property
definition, is T or NIL.  These options are decided when the definition
is expanded, so they cannot be forms."
  (unless (member value '(t nil))
    (error "The property option (~S ~S) must be (~:*~S t) or (~:*~S nil): ~
            it is read when the definition is expanded and is not ~
            evaluated."
           key value)))

(defun property-form (name bindings body &optional environment)
  "The form that makes the property NAME from the BINDINGS and BODY of
a `defproperty` or `for-all` that is expanded in ENVIRONMENT."
  (multiple-value-bind (documentation options forms) (parse-property-body body)
    (multiple-value-bind (outer draw-forms)
        (hoist-generator-bindings bindings environment)
      (when (getf options :result)
        (check-boolean-option :result (getf options :result)))
      (check-boolean-option :deterministic (getf options :deterministic t))
      (let ((names (mapcar #'first bindings))
            (result-option (getf options :result '%unset))
            (deterministic (getf options :deterministic t))
            (run-options (alexandria:remove-from-plist
                          options :result :deterministic)))
        (alexandria:with-gensyms (source size generators values)
          (flet ((drawing-function (forms)
                   ;; A function that draws the bindings, stores them into
                   ;; the values vector and evaluates FORMS.
                   `(lambda (,source ,size ,generators ,values)
                      (declare (type source ,source) (type size ,size)
                               (type simple-vector ,generators ,values)
                               (ignorable ,source ,size ,generators ,values))
                      (let* ,(loop for name in names
                                   for form in draw-forms
                                   for index from 0
                                   collect `(,name
                                             (setf (svref ,values ,index)
                                                   (gen:draw
                                                    ,(if (assoc form outer)
                                                         `(svref ,generators
                                                                 ,index)
                                                         form)
                                                    ,source ,size))))
                        (declare (ignorable ,@names))
                        ,@forms))))
            `(make-property
              :name ',name
              :documentation ,documentation
              :package ,(package-name *package*)
              :binding-names ',names
              :generators-function
              (lambda ()
                (vector ,@(loop for form in draw-forms
                                collect (second (assoc form outer)))))
              :function ,(drawing-function forms)
              :values-function ,(drawing-function '(nil))
              :result-mode ,(cond ((eq result-option '%unset)
                                   (if (mentions-assertion-operator-p forms)
                                       :never
                                       :unless-asserted))
                                  (result-option :always)
                                  (t :never))
              :deterministic ,(and deterministic t)
              :options (list ,@run-options))))))))

(defmacro defproperty (name bindings &body body &environment environment)
  "Define the property NAME.

  (tc:defproperty reverse-involutive ((xs (gen:list (gen:integer))))
    (equal xs (reverse (reverse xs))))

  (tc:check 'reverse-involutive)

BINDINGS is a list of (VARIABLE GENERATOR-FORM).  The bindings are
generated in sequence, and a generator form may use the variables before
it.  BODY may start with a documentation string and with options, each a
list that starts with a keyword:

  (:result BOOLEAN)         whether the body's return value counts
  (:deterministic BOOLEAN)  NIL for a body that depends on scheduling
  (:cases N) (:max-size N) (:timeout SECONDS) ...
                            defaults for the arguments of `check`

A case passes when the body signals nothing and no assertion in it was
false.  The return value counts only in boolean style (D19): when the
source of BODY names no assertion operator (`is`, `is=`, `is<`, and what
`define-assertion-operator` registered), and then only in a case that
evaluated no assertion.  (:result t) makes it count always, (:result nil)
never."
  (check-type name symbol)
  `(register-property ,(property-form name bindings body environment)))

(defmacro for-all (bindings &body body &environment environment)
  "An anonymous property, to be passed to `check`.  BINDINGS and BODY
are those of `defproperty`.

  (tc:check (tc:for-all ((x (gen:integer))) (= x (- (- x)))))"
  (property-form nil bindings body environment))
