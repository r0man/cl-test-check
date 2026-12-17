;;;; report.lisp --- reports of sequential stateful failures
;;;;
;;;; PLAN 5.10.  A failing case is printed as the form that makes its
;;;; calls, annotated from the trace in the observation (D13); no second
;;;; run is made for a report.
;;;;
;;;; SEAM.  The parallel layer renders its own value class with a method on
;;;; `tc:report-binding`; `write-sequence-form` prints its prefix and, with
;;;; a trace, the "fails without concurrency" report.

(in-package #:test.check.stateful)

(defun reporter-output (reporter)
  "The stream REPORTER writes to."
  (or (tc:reporter-stream reporter) *standard-output*))

;;; ------------------------------------------------------------------
;;; Model states
;;; ------------------------------------------------------------------

(defmethod print-object ((state model) stream)
  ;; Reports show model states; the slots say more than an address.
  (if *print-readably*
      (call-next-method)
      (print-unreadable-object (state stream)
        (format stream "~S" (class-name (class-of state)))
        (dolist (name (instance-slot-names (class-of state)))
          (format stream " :~(~A~) " name)
          (if (slot-boundp state name)
              (prin1 (slot-value state name) stream)
              (write-string "#<unbound>" stream))))))

;;; ------------------------------------------------------------------
;;; The form of a case
;;; ------------------------------------------------------------------

(defun step-variables (step)
  "The numbers of the variables STEP mentions: in the arguments of its
command and in the patterns and answers of its callouts."
  (union (variables-of (step-command step))
         (variables-of (step-callouts step))))

(defun step-variable-names (steps)
  "Decide how the steps of a case are printed.  Return a hash table from
variable number to the symbol that names the result of that step, for the
steps printed as LET* bindings, and the number of such steps.

The bindings are the steps up to the last one whose result a later step
uses, in an argument or in a callout.  A result is named after the
argument it is first passed as, like Q in (put q 0); an unused or
unnameable one, such as one that only a callout pattern mentions, is called
V and its number."
  (let ((names (make-hash-table :test 'eql))
        (taken '())
        (bindings 0))
    (loop for step across steps
          for index from 0
          do (dolist (id (step-variables step))
               (let ((position (position id steps
                                         :key (lambda (step)
                                                (var-id (step-var step))))))
                 (when (and position (< position index))
                   (setf bindings (max bindings (1+ position)))))))
    (loop for index below bindings
          for step = (svref steps index)
          for id = (var-id (step-var step))
          do (let ((name
                     (loop for later across (subseq steps (1+ index))
                           thereis (loop for (key value)
                                           on (command-arguments
                                               (step-command later))
                                         by #'cddr
                                         for slot = (find-argument-slot
                                                     (step-command later) key)
                                         thereis (and (var-p value)
                                                      (= id (var-id value))
                                                      slot)))))
               (when (or (null name)
                         (member name taken :test #'string=))
                 ;; A made-up name is not interned anywhere: printing a
                 ;; report leaves no symbol behind.  It is printed without
                 ;; a package prefix and read as a symbol of the reader's
                 ;; package.
                 (setf name (make-symbol
                             (format nil "~:[V~;~:*~A~]~D"
                                     (and name (symbol-name name)) id))))
               (push name taken)
               (setf (gethash id names) name)))
    (values names bindings)))

(defun value-form (value names)
  "A form that evaluates to VALUE, an argument of a step.  NAMES maps
variable numbers to the symbols their results are bound to."
  (labels ((symbolic-inside-p (value)
             (and (variables-of value) t))
           (form (value)
             (cond ((var-p value)
                    (or (gethash (var-id value) names)
                        value))
                   ((symbolic-call-p value)
                    (cons (symbolic-call-function value)
                          (mapcar #'form (symbolic-call-arguments value))))
                   ((%signalled-p value)
                    `(make-signalled :type ',(%signalled-type value)))
                   ((or (null value) (eq value t) (keywordp value)) value)
                   ((symbolp value) `(quote ,value))
                   ((consp value)
                    (cond ((not (or (symbolic-inside-p value)
                                    (contains-call-p value)))
                           `(quote ,value))
                          ((proper-list-p value)
                           `(list ,@(mapcar #'form value)))
                          (t `(cons ,(form (car value)) ,(form (cdr value))))))
                   ((and (general-vector-p value)
                         (or (symbolic-inside-p value)
                             (contains-call-p value)))
                    `(vector ,@(map 'list #'form value)))
                   (t value)))
           (contains-call-p (value)
             (cond ((or (symbolic-p value) (%signalled-p value)) t)
                   ((consp value) (or (contains-call-p (car value))
                                      (contains-call-p (cdr value))))
                   ((general-vector-p value) (some #'contains-call-p value))
                   (t nil))))
    (form value)))

(defun step-form (step names &optional entry)
  "The form that makes the call of STEP.  With ENTRY, the step's trace
entry, a call whose result was an expected condition is wrapped in
`st:catching`; a step with callout answers is wrapped in
`st:with-answers`."
  (let* ((command (step-command step))
         (call (cons (command-function-name command)
                     (loop for (nil value) on (command-arguments command)
                             by #'cddr
                           collect (value-form value names)))))
    (when (and entry
               (trace-entry-executed entry)
               (%signalled-p (trace-entry-result entry))
               ;; Not what failed the step: an unexpected condition, or
               ;; the error of a mock that refused a call (5.8).
               (not (member (trace-entry-verdict entry)
                            '(:unexpected-condition :unexpected-call
                              :argument-mismatch))))
      (setf call `(catching ,call)))
    ;; Every mocked function of the step is named, also one that is
    ;; expected not to be called, so the form mocks what the run mocked.
    (when (step-callouts step)
      (setf call `(with-answers
                      ,(callout-binding-forms
                        (step-callouts step)
                        (lambda (value) (value-form value names)))
                    ,call)))
    call))

(defun entry-comment (entry)
  "What the trace ENTRY adds to the line of its step, or NIL."
  (when entry
    (let ((verdict (trace-entry-verdict entry)))
      (with-output-to-string (out)
        (cond ((eq verdict :skipped)
               (write-string "skipped" out))
              ((trace-entry-executed entry)
               (format out "=> ~A"
                       (or (trace-entry-result-text entry)
                           (one-line (trace-entry-result entry)))))
              (t
               (write-string "not executed" out)))
        (case verdict
          ((:ok :skipped))
          (:postcondition (write-string "   ✗ postcondition" out))
          (:invariant (write-string "   ✗ invariant" out))
          (:unexpected-condition (write-string "   ✗ signalled" out))
          (:timeout (format out "   ✗ timeout (~,3F s)"
                            (trace-entry-seconds entry)))
          (:specification-error
           (write-string "   ✗ specification error" out))
          (t (format out "   ✗ ~(~A~)" verdict)))))))

(defun write-sequence-form (sequence stream &key trace (indent 0) end)
  "Write the command sequence SEQUENCE to STREAM as the form that makes
its calls: each result that a later step uses is a LET* binding, and the
other steps are the body.  With TRACE, an `st:execution-trace` of the
sequence, each line ends in a comment with the result of its step and the
check that failed, if one did.  Every line is indented by INDENT.  With
END only the first END steps are written, named as the whole sequence
names them; the prefix of a parallel case is printed this way.

Comments aside, the text reads as one form, and with commands defined by
`st:defcommand` it runs as it stands inside `st:with-context`."
  (let ((steps (sequence-steps sequence))
        (entries (and trace (execution-trace-entries trace)))
        (package *package*))
   ;; The form must read back whatever the user's printer settings are,
   ;; *PRINT-LENGTH* and *PRINT-BASE* included: standard syntax, relative
   ;; to the current package, in lower case.
   (with-standard-io-syntax
    (let ((*package* package)
          (*print-readably* nil)
          (*print-pretty* nil)
          (*print-case* :downcase)
          (*print-gensym* nil))
    (multiple-value-bind (names bindings) (step-variable-names steps)
      (let* ((end (or end (length steps)))
             (bindings (min bindings end))
             (lines '())
             (ignorable '()))
        (flet ((line (text entry)
                 (push (cons text (entry-comment entry)) lines))
               (entry-of (step)
                 (find step entries :key #'trace-entry-step)))
          (loop for index below bindings
                for step = (svref steps index)
                for name = (gethash (var-id (step-var step)) names)
                for entry = (entry-of step)
                do (unless (loop for later across (subseq steps (1+ index))
                                 thereis (member (var-id (step-var step))
                                                 (step-variables later)))
                     (push name ignorable))
                   (line (format nil "~:[       ~;(let* (~](~S ~S)~:[~;)~]"
                                 (zerop index) name
                                 (step-form step names entry)
                                 (= index (1- bindings)))
                         entry))
          (when (zerop bindings)
            (line "(let* ()" nil))
          (when ignorable
            (line (format nil "  (declare (ignorable~{ ~S~}))"
                          (reverse ignorable))
                  nil))
          (loop for index from bindings below end
                for step = (svref steps index)
                for entry = (entry-of step)
                do (line (format nil "  ~S~:[~;)~]"
                                 (step-form step names entry)
                                 (= index (1- end)))
                         entry))
          (when (= bindings end)
            ;; No body form: close the LET* on the last line.
            (setf (car (first lines))
                  (concatenate 'string (car (first lines)) ")"))))
        (let* ((lines (nreverse lines))
               (width (min 60 (reduce #'max lines
                                      :key (lambda (line) (length (car line)))
                                      :initial-value 0))))
          (loop for (text . comment) in lines
                do (if comment
                       (format stream "~&~v@T~A~v@T; ~A~%"
                               indent text
                               (max 2 (- (+ width 4) (length text)))
                               comment)
                       (format stream "~&~v@T~A~%" indent text))))))))))

(defmethod tc:print-pinned-value ((value command-sequence) stream)
  (fresh-line stream)
  (write-sequence-form value stream :indent 4))

;;; ------------------------------------------------------------------
;;; A failing case
;;; ------------------------------------------------------------------

(defvar *reported-failure* nil
  "The failure whose report is being written, or NIL.")

(defvar *rendered-sequences* '()
  "The command sequences whose trace `tc:report-binding` has rendered in
the report that is being written.")

(defun write-assertion-record (record stream)
  "Write the false assertion RECORD to STREAM."
  ;; Symbols in lower case through the printer, not through ~(: the form
  ;; may hold strings and characters, which must be shown as they are.
  (let ((*print-pretty* nil)
        (*print-case* :downcase)
        (arguments (tc:assertion-record-arguments record)))
    (format stream "~&    ~S was false~@[: ~A~]~%"
            (tc:assertion-record-form record)
            (tc:assertion-record-message record))
    (cond ((null arguments))
          ((and (eq 'tc:is= (tc:assertion-record-operator record))
                (= 2 (length arguments)))
           (format stream "      expected: ~A~%      actual:   ~A~%"
                   (one-line (first arguments))
                   (one-line (second arguments))))
          (t
           (format stream "      with:~{ ~A~}~%"
                   (mapcar #'one-line arguments))))))

(defun write-indented (text indent stream)
  "Write TEXT to STREAM with every line indented by INDENT spaces."
  (with-input-from-string (input text)
    (loop for line = (read-line input nil)
          while line
          do (format stream "~&~v@T~A~%" indent line))))

(defun write-failure-details (trace stream)
  "Write what the failing step of TRACE showed: the false assertions or
the condition, and the model state before the step."
  (let ((entry (execution-trace-failure trace)))
    (when entry
      (let ((name (command-name (trace-entry-command entry))))
        (terpri stream)
        (case (trace-entry-verdict entry)
          ((:postcondition :invariant)
           ;; The names in lower case through the printer, and only the
           ;; first letter changed: ~@( would also change what the
           ;; sentence quotes.
           (let ((sentence (let ((*print-case* :downcase))
                             (failure-sentence entry))))
             (format stream "~&  ~A.~%"
                     (string-upcase sentence
                                    :end (min 1 (length sentence))))))
          (:unexpected-condition
           (format stream "~&  ~A~%" (trace-entry-message entry)))
          (:timeout
           (format stream "~&  ~A~%" (trace-entry-message entry)))
          (:specification-error
           (format stream "~&  The model is at fault here, not the system ~
                           under test:~%")
           (write-indented (trace-entry-message entry) 2 stream))
          (t
           (format stream "~&  ~S failed: ~(~A~)~@[; ~A~]~%" name
                   (trace-entry-verdict entry) (trace-entry-message entry))))
        (dolist (record (trace-entry-records entry))
          (write-assertion-record record stream))
        (format stream "~&  model before ~S: ~A~%" name
                (or (trace-entry-state-text entry)
                    (one-line (trace-entry-state-before entry) 400)))))))

(defun write-reproduction-notes (sequence stream)
  "Write how the printed form of SEQUENCE is run, and what it does not
check."
  (let ((property (and *reported-failure*
                       (tc:property-name
                        (tc:failure-property *reported-failure*))))
        (*print-pretty* nil))
    (when (sequence-initial-state-given-p sequence)
      (format stream "~&  initial state: ~A~%"
              (one-line (sequence-initial-state sequence) 400)))
    (format stream "~&  The form runs as it stands inside ~
                    (st:with-context (~A~:[~; :initial-state ...~]) ...)~
                    ~:*~:[.~;,~%  given the initial state above.~]~%"
            (let ((*print-case* :downcase))
              (prin1-to-string (sequence-model sequence)))
            (sequence-initial-state-given-p sequence))
    (format stream "~&  It reproduces the calls and their results, not the ~
                    model's verdict: it checks no postcondition.~%")
    (when property
      ;; The property is named as the core's replay line names it: with
      ;; its package and in lower case, so that the form works from any
      ;; package.
      (format stream "~&  To run the case against the model: (tc:recheck ~
                      '~A) or (st:step-through tc:*last-failure*).~%"
              (tc:qualified-name property)))))

(defun write-sequence-report (sequence trace stream)
  "Write SEQUENCE with what TRACE, its trace or NIL, showed."
  (write-sequence-form sequence stream :trace trace :indent 2)
  (when trace
    (write-failure-details trace stream))
  (write-reproduction-notes sequence stream))

(defmethod tc:report-binding (name (value command-sequence) observation
                              (reporter tc:terminal-reporter))
  (let ((stream (reporter-output reporter))
        (trace (tc:observation-note observation value)))
    (format stream "~&  ~(~A~) =~%" name)
    (write-sequence-report value trace stream)
    (when trace
      (push value *rendered-sequences*))))

(defmethod tc:report-note ((key command-sequence) value observation
                           (reporter tc:terminal-reporter))
  (declare (ignore observation))
  ;; The trace of a sequence, stored under the sequence itself.  The
  ;; binding has rendered it, unless the sequence is part of a larger value.
  (if (member key *rendered-sequences* :test #'eq)
      (setf *rendered-sequences* (remove key *rendered-sequences* :test #'eq))
      (let ((stream (reporter-output reporter)))
        (format stream "~&  commands:~%")
        (write-sequence-report key value stream))))

;;; ------------------------------------------------------------------
;;; Headings
;;; ------------------------------------------------------------------

(defun stateful-detail (failure)
  "The signature detail of FAILURE when the stateful layer supplied it:
a list that starts with the kind of check that failed.  Else NIL."
  (let ((detail (second (tc:failure-signature failure))))
    (cond ((and (consp detail) (keywordp (first detail))
                (symbolp (second detail))
                ;; Only the kinds of check this layer knows; a detail a
                ;; user passed to TC:RECORD-ASSERTION may look the same.
                (compute-applicable-methods #'step-failure-class
                                            (list (first detail))))
           detail)
          ;; A specification error met while a case was generated.
          ((eq detail 'specification-error)
           (list :specification-error nil))
          (t nil))))

(defun case-command-count (case)
  "The number of steps in the command sequences of the test case CASE, or
NIL when it holds none."
  (when case
    (let ((sequences (loop for pin across (tc:test-case-pins case)
                           for value = (tc:pin-entry-value pin)
                           when (typep value 'command-sequence)
                             collect value)))
      (and sequences
           (reduce #'+ sequences :key #'sequence-length)))))

(defmethod tc:report-heading :around ((failure tc:failure)
                                      (reporter tc:terminal-reporter))
  (let ((detail (stateful-detail failure)))
    (if (null detail)
        (call-next-method)
        (destructuring-bind (kind &optional command condition) detail
          (let ((stream (reporter-output reporter))
                (before (case-command-count
                         (tc:failure-original-case failure)))
                (after (case-command-count (tc:failure-minimal-case failure)))
                (seconds (tc:failure-shrink-seconds failure))
                (*print-pretty* nil))
            (format stream "~&✗ ~A ~A~@[ after ~D case~:P~]"
                    (or (tc:property-name (tc:failure-property failure))
                        "anonymous property")
                    (case kind
                      (:postcondition
                       (format nil "falsified: postcondition of ~S" command))
                      (:invariant
                       (format nil "falsified: invariant after ~S" command))
                      (:unexpected-condition
                       (format nil "failed: ~S signalled ~S" command condition))
                      (:timeout (format nil "timed out in ~S" command))
                      (:no-interleaving "failed: no valid interleaving")
                      (:threaded
                       (format nil "failed in a threaded run: ~(~A~)~@[ in ~
                                    ~S~]"
                               command condition))
                      (:branch-timeout
                       "timed out: a parallel branch did not finish")
                      (:specification-error
                       (format nil "has a specification error~@[ at ~S~]"
                               command))
                      (t (format nil "failed: ~(~A~)~@[ in ~S~]"
                                 kind command)))
                    (tc:failure-case-number failure))
            (when (plusp (tc:failure-shrink-attempts failure))
              ;; A case that was minimal already, a replayed entry for
              ;; instance, was not shrunk from N to N commands.
              (format stream ";~:[ shrunk~@[ ~D →~]~@[ ~D command~:P~]~;~
                              ~* ~D command~:P, no smaller case found~] ~
                              (~D attempt~:P, ~A)"
                      (and before after (= before after))
                      (and before after before) after
                      (tc:failure-shrink-attempts failure)
                      (if (< seconds 1)
                          (format nil "~D ms" (round (* 1000 seconds)))
                          (format nil "~,1F s" seconds))))
            (terpri stream)
            (when (typep failure 'tc:flaky)
              (format stream "~&  The case failed and then passed when it ~
                              was replayed: the system or the model depends ~
                              on something other than the case.~%")))))))

(defmethod tc:report :around ((failure tc:failure)
                              (reporter tc:terminal-reporter))
  (let ((*reported-failure* failure)
        (*rendered-sequences* '()))
    (call-next-method)))

;;; ------------------------------------------------------------------
;;; The statistics of a run
;;; ------------------------------------------------------------------

(defconstant +stuck-warning-percentage+ 20
  "A run warns when more than this share of its command sequences ended
because no command could be generated.")

(defmethod tc:report-run-datum ((key (eql 'command-statistics)) value result
                                (reporter tc:terminal-reporter))
  (declare (ignore result))
  (let* ((stream (reporter-output reporter))
         (steps (run-statistics-steps value))
         (cases (run-statistics-cases value))
         (stuck (run-statistics-stuck value))
         (counts (sort (loop for name being the hash-keys
                               of (run-statistics-commands value)
                                 using (hash-value count)
                             collect (cons name count))
                       (lambda (a b)
                         (or (> (cdr a) (cdr b))
                             (and (= (cdr a) (cdr b))
                                  (string< (symbol-name (car a))
                                           (symbol-name (car b)))))))))
    (when (plusp cases)
      (format stream "~&  commands: ~D in ~D sequence~:P~%" steps cases)
      (loop for (name . count) in counts
            do (format stream "~&  ~5,1F% ~A~%" (/ (* 100 count) steps) name))
      (when (> (* 100 stuck) (* +stuck-warning-percentage+ cases))
        (format stream "~&  Warning: ~D of ~D command sequences (~D%) ended ~
                        early because no command could be generated in ~
                        their last state.~%  Give the commands a weight of ~
                        0 or a precondition for the states they cannot run ~
                        in, or generate arguments that fit.~%"
                stuck cases (round (* 100 stuck) cases))))))

(defun stuck-ratio (result)
  "The share of the command sequences generated in the run that gave
RESULT which ended because no command could be generated: a real from 0
to 1, or NIL when the run generated none."
  (let ((statistics (tc:result-datum result 'command-statistics)))
    (when (and statistics (plusp (run-statistics-cases statistics)))
      (/ (run-statistics-stuck statistics)
         (run-statistics-cases statistics)))))

(defun command-frequencies (result)
  "How often each command occurs in the command sequences generated in
the run that gave RESULT: an alist from command name to count, most
frequent first."
  (let ((statistics (tc:result-datum result 'command-statistics)))
    (when statistics
      (sort (loop for name being the hash-keys
                    of (run-statistics-commands statistics)
                      using (hash-value count)
                  collect (cons name count))
            #'> :key #'cdr))))
