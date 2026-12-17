;;;; step-tests.lisp --- the stepper and trace mode (PLAN 5.9, phase 5)

(in-package #:test.check.stateful.tests)

(defmacro stepping ((&rest options) failure &body handler)
  "Step through FAILURE without a debugger.  HANDLER is the body of a
function of the stop condition, called STOP, that drives the stepper.
Returns the trace, the output and the list of stops as (phase index)."
  (let ((output (gensym "OUTPUT"))
        (stops (gensym "STOPS"))
        (trace (gensym "TRACE")))
    `(let* ((,stops '())
            (,trace nil)
            (,output
              (with-output-to-string (stream)
                (setf ,trace
                      (handler-bind
                          ((st:stepper-stop
                             (lambda (stop)
                               (declare (ignorable stop))
                               (push (list (st:stepper-stop-phase stop)
                                           (st:stepper-stop-index stop))
                                     ,stops)
                               ,@handler)))
                        (st:step-through ,failure :stream stream
                                                  :interactive nil
                                                  ,@options))))))
       (values ,trace ,output (reverse ,stops)))))

(defmacro in-queue-package (&body body)
  "Evaluate BODY with the package of the queue model current, so that the
stepper prints its commands without a prefix."
  `(let ((*package* (find-package '#:test.check.stateful.tests.queue)))
     ,@body))

(defun queue-sequence (&rest steps)
  "A case of the queue model; each of STEPS is (:new choice), (:put choice),
:get or :size."
  (apply #'sequence-from-buffers 'test.check.stateful.tests.queue:queue
         (loop for step in steps
               collect (if (consp step)
                           (cons (ecase (first step)
                                   (:new 'test.check.stateful.tests.queue:new)
                                   (:put 'test.check.stateful.tests.queue:put))
                                 (rest step))
                           (list (ecase step
                                   (:get 'test.check.stateful.tests.queue:get)
                                   (:size
                                    'test.check.stateful.tests.queue:size)))))))

;;; ------------------------------------------------------------------
;;; Phase 5: the stepper walks the minimal and the original case
;;; ------------------------------------------------------------------

(define-test the-stepper-walks-the-minimal-case
  (let* ((result (failing-queue-result :size-modulo-capacity))
         (failure (tc:result-failure result)))
    (is equal '((test.check.stateful.tests.queue:new 1)
                (test.check.stateful.tests.queue:put (:var 1) 0)
                (test.check.stateful.tests.queue:size (:var 1)))
        (calls (minimal-sequence result)))
    (multiple-value-bind (trace output stops)
        (in-queue-package
          (let ((buffer:*bug* :size-modulo-capacity))
            (stepping () failure
              (when (eq :before (st:stepper-stop-phase stop))
                ;; Every restart of a stop before a command is there.
                (dolist (name '(st:next st:run-to-failure st:step-into
                                st:restart-from-start st:skip st:use-arguments
                                st:inspect-model st:stop-stepping))
                  (true (find-restart name stop)))
                (st:next stop)))))
      ;; It stopped before each command, and once more after the failure.
      (is equal '((:before 0) (:before 1) (:before 2) (:failed 2)) stops)
      (is eq :postcondition
          (st:trace-entry-verdict (st:execution-trace-failure trace)))
      ;; Before a command: the step, the command form and the model.
      (true (contains-p "Stepping through 3 commands of the model QUEUE."
                        output))
      (true (contains-p "Step 1 of 3: (new 1)" output))
      (true (contains-p "  model: #<QUEUE :ptr NIL :capacity 0 :items NIL>"
                        output))
      (true (contains-p "Step 2 of 3: (put q 0)" output))
      (true (contains-p "  call:  (PUT #S(" output))
      ;; After the call: the result, the diff of the model, the verdict.
      (true (contains-p "  => 0" output))
      (true (contains-p "    capacity: 0 -> 1" output))
      (true (contains-p "    items: NIL -> (0)" output))
      (true (contains-p "  postcondition: holds" output))
      (true (contains-p "Step 3 of 3: (size q)" output))
      (true (contains-p "✗ postcondition: does not hold" output))
      (true (contains-p "expected: 1" output))
      (true (contains-p "actual:   0" output))
      (true (contains-p (format nil "The case fails at step 3: the ~
postcondition of SIZE does not hold.") output)))))

(define-test the-stepper-walks-the-original-case
  (let* ((result (failing-queue-result :negative-remainder))
         (failure (tc:result-failure result))
         (original (original-sequence result))
         (length (st:sequence-length original)))
    (true (< (st:sequence-length (minimal-sequence result)) length))
    ;; One command at a time.
    (multiple-value-bind (trace output stops)
        (in-queue-package
          (let ((buffer:*bug* :negative-remainder))
            (stepping (:case :original) failure
              (when (eq :before (st:stepper-stop-phase stop))
                (st:next stop)))))
      (let* ((failed (st:execution-trace-failure trace))
             (index (position (st:trace-entry-step failed)
                              (st:sequence-steps original))))
        (true failed)
        (is equal (append (loop for i from 0 to index collect (list :before i))
                          (list (list :failed index)))
            stops)
        (is eq :postcondition (st:trace-entry-verdict failed))
        (true (contains-p (format nil "Step ~D of ~D: (size "
                                  (1+ index) length)
                          output))
        ;; Straight to the failure: one stop, then the stop at the failure.
        (multiple-value-bind (trace output stops)
            (in-queue-package
              (let ((buffer:*bug* :negative-remainder))
                (stepping (:case :original) failure
                  (when (eq :before (st:stepper-stop-phase stop))
                    (st:run-to-failure stop)))))
          (declare (ignore output))
          (is equal (list '(:before 0) (list :failed index)) stops)
          (is eq (st:trace-entry-step failed)
              (st:trace-entry-step (st:execution-trace-failure trace))))))
    ;; The minimal case is the default; a result is accepted for its failure.
    (multiple-value-bind (trace output stops)
        (let ((buffer:*bug* :negative-remainder))
          (stepping () result))
      (declare (ignore output))
      (is eql 5 (length (st:execution-trace-entries trace)))
      ;; Without a handler that takes a restart every stop goes on.
      (is equal '((:before 0) (:before 1) (:before 2) (:before 3) (:before 4)
                  (:failed 4))
          stops))
    ;; With the bug gone the same case passes under the stepper.
    (multiple-value-bind (trace output)
        (stepping () failure)
      (true (st:execution-trace-passed-p trace))
      (true (contains-p "The case passes: 5 of 5 steps ran." output)))))

;;; ------------------------------------------------------------------
;;; Phase 5: RESTART-FROM-START picks up a recompiled fix
;;; ------------------------------------------------------------------

(defvar *meter-setups* 0
  "How often the context of the meter model was set up.")

(declaim (notinline meter-add))
(defun meter-add (meter n)
  (incf (car meter) n))

(defparameter *buggy-meter-add*
  '(lambda (meter n)
     ;; Forgets every third unit.
     (incf (car meter) (if (>= n 3) (1- n) n)))
  "The definition of METER-ADD with its bug.")

(defparameter *fixed-meter-add*
  '(lambda (meter n)
     (incf (car meter) n))
  "The definition of METER-ADD after the fix.")

(st:defmodel meter-model ()
  ((total :initform 0)))

(defmethod st:setup ((model meter-model) state)
  (declare (ignore state))
  (incf *meter-setups*)
  (list 0))

(defvar *meter-cleanups* 0
  "How often the context of the meter model was cleaned up.")

(defmethod st:cleanup ((model meter-model) context)
  (declare (ignore context))
  (incf *meter-cleanups*))

(st:defcommand add-units (meter-model) ((n (gen:integer 0 5)))
  (:run  (meter-add (st:context) n))
  (:next :total (+ total n))
  (:post (tc:is= (+ total n) result)))

(tc:defproperty meter-sequential ((cmds (st:commands 'meter-model)))
  (st:run-commands cmds))

(defun install-meter-add (definition)
  "Compile DEFINITION and make it the definition of METER-ADD, as
recompiling the function in the editor does."
  (setf (fdefinition 'meter-add) (compile nil definition)))

(define-test restart-from-start-picks-up-a-recompiled-fix
  (let ((original #'meter-add))
   (unwind-protect
       (progn
         (install-meter-add *buggy-meter-add*)
         (let* ((result (quiet-check 'meter-sequential :seed 1 :cases 300))
                (failure (tc:result-failure result))
                (failed-stops 0))
           (false (tc:result-passed-p result))
           (is equal '((add-units 3)) (calls (minimal-sequence result)))
           ;; The original case has steps before the failing one.
           (setf *meter-setups* 0)
           (multiple-value-bind (trace output stops)
               (stepping (:case :original) failure
                 (ecase (st:stepper-stop-phase stop)
                   (:before (st:run-to-failure stop))
                   (:failed
                    ;; Fix the system while the stepper is stopped at the
                    ;; failure, then replay.
                    (incf failed-stops)
                    (install-meter-add *fixed-meter-add*)
                    (st:restart-from-start stop))))
             (is eql 1 failed-stops)
             ;; The replay stopped before the step that had failed, and
             ;; from there the fixed code ran to the end.
             (let ((failed-index (second (second stops))))
               (is equal (list '(:before 0)
                               (list :failed failed-index)
                               (list :before failed-index))
                   stops)
               (true (contains-p
                      (format nil "Restarting from the start; replaying to ~
step ~D." (1+ failed-index))
                      output)))
             ;; Setup ran again for the replay.
             (is eql 2 *meter-setups*)
             (true (st:execution-trace-passed-p trace))
             (true (contains-p "✗ postcondition: does not hold" output))
             (true (contains-p "The case passes" output)))
           ;; The same from a stop before a command, on the minimal case.
           (install-meter-add *buggy-meter-add*)
           (setf *meter-setups* 0)
           (let ((restarted nil))
             (multiple-value-bind (trace output stops)
                 (stepping () failure
                   (when (and (eq :before (st:stepper-stop-phase stop))
                              (not restarted))
                     (setf restarted t)
                     (install-meter-add *fixed-meter-add*)
                     (st:restart-from-start stop)))
               (declare (ignore output))
               (is equal '((:before 0) (:before 0)) stops)
               (is eql 2 *meter-setups*)
               (true (st:execution-trace-passed-p trace))))))
     ;; The function the file defined, with its name and its source.
     (setf (fdefinition 'meter-add) original))))

;;; ------------------------------------------------------------------
;;; The other restarts
;;; ------------------------------------------------------------------

(define-test skip-warns-about-later-steps
  ;; Without the PUT the GET has nothing to take.
  (let ((sequence (queue-sequence '(:new 0) '(:put 3) :get :size)))
    (multiple-value-bind (trace output stops)
        (in-queue-package
          (stepping () sequence
            (when (and (eq :before (st:stepper-stop-phase stop))
                       (= 1 (st:stepper-stop-index stop)))
              (st:skip stop))))
      (is equal '((:before 0) (:before 1) (:before 2) (:failed 2)) stops)
      (true (contains-p "  skipped" output))
      (true (contains-p (format nil "Warning: without this step 1 later step ~
no longer fits the model:") output))
      (true (contains-p "    step 3 (get q): its precondition no longer holds"
                        output))
      (is equal '(:ok :skipped :specification-error)
          (mapcar #'st:trace-entry-verdict
                  (st:execution-trace-entries trace)))))
  ;; Without the NEW every later step misses its queue.
  (let ((sequence (queue-sequence '(:new 0) '(:put 3) :size)))
    (multiple-value-bind (trace output)
        (in-queue-package
          (stepping () sequence
            (when (and (eq :before (st:stepper-stop-phase stop))
                       (= 0 (st:stepper-stop-index stop)))
              (st:skip stop))))
      (true (contains-p (format nil "without this step 2 later steps no ~
longer fit the model:") output))
      (true (contains-p "step 2 (put q 3): uses a result that is missing"
                        output))
      (true (contains-p "step 3 (size q): uses a result that is missing"
                        output))
      (is eq :specification-error
          (st:trace-entry-verdict (st:execution-trace-failure trace)))))
  ;; A step nothing depends on is dropped without a warning.
  (let ((sequence (queue-sequence '(:new 0) :size '(:put 3))))
    (multiple-value-bind (trace output)
        (in-queue-package
          (stepping () sequence
            (when (and (eq :before (st:stepper-stop-phase stop))
                       (= 1 (st:stepper-stop-index stop)))
              (st:skip stop))))
      (true (st:execution-trace-passed-p trace))
      (false (contains-p "Warning" output))
      (true (contains-p "The case passes: 2 of 3 steps ran, 1 skipped."
                        output)))))

(define-test use-arguments-runs-the-step-with-other-arguments
  (let ((sequence (queue-sequence '(:new 0) '(:put 3) :get)))
    (multiple-value-bind (trace output)
        (in-queue-package
          (stepping () sequence
            (when (and (eq :before (st:stepper-stop-phase stop))
                       (= 1 (st:stepper-stop-index stop)))
              (st:use-arguments '(:x 7) stop))))
      (true (st:execution-trace-passed-p trace))
      (true (contains-p "  with:  (PUT #S(" output))
      (is equal '(7 7)
          (mapcar #'st:trace-entry-result
                  (rest (st:execution-trace-entries trace))))
      (true (contains-p "    items: NIL -> (7)" output)))
    ;; A mistyped argument does not end the session: the stepper says
    ;; what is wrong and stops at the same place again.
    (dolist (arguments '((:no-such-argument 7) (:x)))
      (let ((tries 0))
        (multiple-value-bind (trace output stops)
            (in-queue-package
              (stepping () sequence
                (when (and (eq :before (st:stepper-stop-phase stop))
                           (= 1 (st:stepper-stop-index stop)))
                  (case (incf tries)
                    (1 (st:use-arguments arguments stop))
                    (2 (st:use-arguments '(:x 9) stop))))))
          (is equal '((:before 0) (:before 1) (:before 1) (:before 2)) stops)
          (true (st:execution-trace-passed-p trace))
          (true (contains-p "Cannot build the command PUT" output))
          (true (contains-p "The arguments of PUT are :Q, :X." output))
          (is equal '(9 9)
              (mapcar #'st:trace-entry-result
                      (rest (st:execution-trace-entries trace)))))))))

(define-test use-arguments-recomputes-the-callouts
  ;; Other arguments call for other callouts (D24): the charge is expected
  ;; with the new amount, and keeps its answer.
  (let ((*package* (find-package '#:test.check.stateful.tests))
        (sequence (sequence-from-buffers 'shop-model
                                         '(checkout 0 0) '(check-balance))))
    (is equal '((checkout 1) (check-balance)) (calls sequence))
    (multiple-value-bind (trace output)
        (stepping () sequence
          (when (and (eq :before (st:stepper-stop-phase stop))
                     (= 0 (st:stepper-stop-index stop)))
            (st:use-arguments '(:amount 5) stop)))
      (true (st:execution-trace-passed-p trace))
      (false (contains-p "argument-mismatch" output))
      (is equal '(:paid 5)
          (mapcar #'st:trace-entry-result (st:execution-trace-entries trace)))
      (is equal '((charge :ok) (receipt :sent))
          (st:command-answers
           (st:trace-entry-command
            (first (st:execution-trace-entries trace))))))))

(define-test a-new-choice-at-a-step-replaces-the-old-one
  ;; USE-ARGUMENTS at step 2 makes it fail; after a restart from the
  ;; start NEXT is chosen there instead.  A later restart must replay
  ;; that choice, not the arguments that were given up.
  (let ((sequence (sequence-from-buffers 'meter-model
                                         '(add-units 1) '(add-units 2)
                                         '(add-units 3)))
        (script '()))
    (multiple-value-bind (trace output stops)
        (stepping (:check-model nil) sequence
          (let ((phase (st:stepper-stop-phase stop))
                (index (st:stepper-stop-index stop)))
            (push (list phase index) script)
            (case (length script)
              ;; before 1: next; before 2: other arguments -> fails
              (2 (st:use-arguments (list :n "two") stop))
              ;; failed 2: restart
              (3 (st:restart-from-start stop))
              ;; before 2 again: next; before 3: restart
              (5 (st:restart-from-start stop)))))
      (is equal '((:before 0) (:before 1) (:failed 1) (:before 1) (:before 2)
                  (:before 2))
          stops)
      (true (st:execution-trace-passed-p trace))
      (is equal '(1 3 6)
          (mapcar #'st:trace-entry-result (st:execution-trace-entries trace)))
      (true (contains-p "Restarting from the start; replaying to step 3."
                        output)))))

(define-test inspect-model-stops-at-the-same-place-again
  (let ((sequence (queue-sequence '(:new 0) '(:put 3)))
        (inspected '())
        (asked nil))
    (multiple-value-bind (trace output stops)
        (stepping (:inspector (lambda (state) (push state inspected)))
            sequence
          (when (and (eq :before (st:stepper-stop-phase stop))
                     (= 1 (st:stepper-stop-index stop))
                     (not asked))
            (setf asked t)
            (st:inspect-model stop)))
      (declare (ignore output))
      (true (st:execution-trace-passed-p trace))
      (is equal '((:before 0) (:before 1) (:before 1)) stops)
      (is eql 1 (length inspected))
      (true (typep (first inspected) 'test.check.stateful.tests.queue:queue))
      (is eql 1 (slot-value (first inspected)
                            'test.check.stateful.tests.queue:capacity)))))

(define-test step-into-runs-the-command-through-the-step-function
  (let ((sequence (queue-sequence '(:new 0) '(:put 3) :get))
        (stepped '()))
    (multiple-value-bind (trace output stops)
        (stepping (:step-function (lambda (thunk)
                                    (let ((value (funcall thunk)))
                                      (push value stepped)
                                      value)))
            sequence
          (when (and (eq :before (st:stepper-stop-phase stop))
                     (= 1 (st:stepper-stop-index stop)))
            (st:step-into stop)))
      (true (st:execution-trace-passed-p trace))
      ;; Only the one command went through it, and the stepper stopped
      ;; before the next one.
      (is equal '(3) stepped)
      (is equal '((:before 0) (:before 1) (:before 2)) stops)
      (true (contains-p "stepping into the command" output)))))

(define-test stop-stepping-leaves-the-stepper
  (setf *meter-setups* 0
        *meter-cleanups* 0)
  (let ((sequence (sequence-from-buffers 'meter-model
                                         '(add-units 1) '(add-units 2))))
    (multiple-value-bind (trace output stops)
        (stepping () sequence
          (when (= 1 (st:stepper-stop-index stop))
            ;; The context is still there at the stop.
            (is eql 1 *meter-setups*)
            (is eql 0 *meter-cleanups*)
            (st:stop-stepping stop)))
      (false trace)
      (is equal '((:before 0) (:before 1)) stops)
      (true (contains-p "Stepping stopped." output)))
    ;; Leaving the stepper cleaned the context up.
    (is eql 1 *meter-setups*)
    (is eql 1 *meter-cleanups*)
    ;; So does a restart from the start, and an error that leaves it.
    (let ((restarted nil))
      (stepping () sequence
        (when (and (= 1 (st:stepper-stop-index stop)) (not restarted))
          (setf restarted t)
          (st:restart-from-start stop))))
    (is eql 3 *meter-setups*)
    (is eql 3 *meter-cleanups*)
    (fail (stepping () sequence
            (when (= 1 (st:stepper-stop-index stop))
              (error "The handler gives up."))))
    (is eql 4 *meter-setups*)
    (is eql 4 *meter-cleanups*)
    ;; Outside a stop the restarts are not there.
    (fail (st:next))
    (fail (st:stop-stepping))))

(define-test step-into-does-not-depend-on-a-method-a-user-can-replace
  ;; The tracing method that D3 advertises; it must not disable STEP-INTO.
  (let* ((seen 0)
         (method (defmethod st:execute :around ((command st:command) context)
                   (declare (ignorable context))
                   (incf seen)
                   (call-next-method)))
         (stepped 0))
    (unwind-protect
         (multiple-value-bind (trace)
             (stepping (:step-function (lambda (thunk)
                                         (incf stepped)
                                         (funcall thunk)))
                 (queue-sequence '(:new 0) '(:put 3) :get)
               (when (eq :before (st:stepper-stop-phase stop))
                 (st:step-into stop)))
           (true (st:execution-trace-passed-p trace))
           (is eql 3 stepped)
           (is eql 3 seen))
      (remove-method #'st:execute method)))
  ;; The library itself puts no method around ST:EXECUTE.
  (is equal '()
      (remove-if-not #'method-qualifiers
                     (closer-mop:generic-function-methods #'st:execute))))

(define-test an-image-without-a-debugger-is-not-ended
  ;; :INTERACTIVE is the default; where INVOKE-DEBUGGER would end the
  ;; image, as under make or in CI, the stepper says so and goes on.
  (when (test.check.impl:debugger-disabled-p)
    (let* ((trace nil)
           (output (with-output-to-string (stream)
                     (setf trace (st:step-through
                                  (queue-sequence '(:new 0) '(:put 3))
                                  :stream stream)))))
      (true (st:execution-trace-passed-p trace))
      (true (contains-p "The debugger is disabled in this image" output))
      (true (contains-p "The case passes" output))))
  ;; A debugger hook of the user's is a debugger.
  (let ((*debugger-hook* (lambda (condition hook)
                           (declare (ignore condition hook))
                           nil)))
    #+sbcl
    (let ((sb-ext:*invoke-debugger-hook* *debugger-hook*))
      (false (test.check.impl:debugger-disabled-p)))))

(define-test a-restart-from-the-start-replays-skips-and-arguments
  (let ((sequence (queue-sequence '(:new 1) '(:put 3) :size '(:put 4)))
        (restarted nil))
    (multiple-value-bind (trace output stops)
        (in-queue-package
          (stepping () sequence
            (when (eq :before (st:stepper-stop-phase stop))
              (case (st:stepper-stop-index stop)
                (1 (unless restarted
                     (st:use-arguments '(:x 8) stop)))
                (2 (unless restarted
                     (st:skip stop)))
                (3 (unless restarted
                     (setf restarted t)
                     (st:restart-from-start stop)))))))
      ;; The replay ran step 2 with the supplied argument and skipped
      ;; step 3 again, without stopping, and stopped before step 4.
      (is equal '((:before 0) (:before 1) (:before 2) (:before 3) (:before 3))
          stops)
      (is equal '(:ok :ok :skipped :ok)
          (mapcar #'st:trace-entry-verdict (st:execution-trace-entries trace)))
      (is eql 8 (st:trace-entry-result
                 (second (st:execution-trace-entries trace))))
      (true (contains-p "Restarting from the start; replaying to step 4."
                        output)))))

(define-test an-interactive-stop-enters-the-debugger
  ;; With :INTERACTIVE the stop is handed to the debugger, where the
  ;; restarts are the stepper's commands.  The debugger hook stands in for
  ;; the person at the debugger.
  (let* ((sequence (queue-sequence '(:new 0) '(:put 3) :get))
         (entered '())
         (trace nil)
         (output
           (with-output-to-string (stream)
             (let* ((debugger
                      (lambda (condition hook)
                        (declare (ignore hook))
                        (cond ((not (typep condition 'st:stepper-stop))
                               (abort))
                              ((= 1 (st:stepper-stop-index condition))
                               (push :use-arguments entered)
                               ;; As the debugger does: the restart asks for
                               ;; its arguments.
                               (with-input-from-string (input "(list :x 6)")
                                 (let ((*query-io* (make-two-way-stream
                                                    input
                                                    (make-broadcast-stream))))
                                   (invoke-restart-interactively
                                    (find-restart 'st:use-arguments
                                                  condition)))))
                              (t
                               (push :next entered)
                               (st:next condition)))))
                    (*debugger-hook* debugger)
                    ;; SBCL asks this hook first; without a debugger it
                    ;; would end the image.
                    #+sbcl (sb-ext:*invoke-debugger-hook* debugger))
               (setf trace (st:step-through sequence :stream stream))))))
    (is equal '(:next :use-arguments :next) (reverse entered))
    (true (st:execution-trace-passed-p trace))
    (is equal '(6 6) (mapcar #'st:trace-entry-result
                             (rest (st:execution-trace-entries trace))))
    (true (contains-p "The case passes" output))))

;;; ------------------------------------------------------------------
;;; Trace mode, mocked steps, cases that cannot be stepped
;;; ------------------------------------------------------------------

(define-test trace-mode-shares-the-hook
  (let ((sequence (queue-sequence '(:new 0) '(:put 3) :get)))
    ;; STEP-THROUGH with :TRACE never stops.
    (multiple-value-bind (trace output stops)
        (in-queue-package (stepping (:trace t) sequence))
      (true (st:execution-trace-passed-p trace))
      (is equal '() stops)
      (true (contains-p "Tracing 3 commands of the model QUEUE." output))
      (true (contains-p "Step 3 of 3: (get q)" output))
      (true (contains-p "  => 3" output))
      (true (contains-p "    items: (3) -> NIL" output)))
    ;; The same hook traces an ordinary run.
    (let ((output (with-output-to-string (stream)
                    (let ((st:*step-hook* (st:make-trace-hook stream))
                          (*package* (find-package
                                      '#:test.check.stateful.tests.queue)))
                      (true (st:run-commands sequence))))))
      (true (contains-p "Step 1 of 3: (new 1)" output))
      (true (contains-p "Step 2 of 3: (put q 3)" output))
      (true (contains-p "    items: NIL -> (3)" output))
      (true (contains-p "  postcondition: holds" output)))
    ;; Normal runs have no hook.
    (false st:*step-hook*)))

(define-test the-stepper-shows-a-mocked-step
  (let ((*package* (find-package '#:test.check.stateful.tests))
        (result (failing-shop-result :charge-on-timeout)))
    (multiple-value-bind (trace output stops)
        (let ((*shop-bug* :charge-on-timeout))
          (stepping () result))
      (is equal '((:before 0) (:before 1) (:failed 1)) stops)
      (is eq :postcondition
          (st:trace-entry-verdict (st:execution-trace-failure trace)))
      ;; The answers are part of the step, and they are served.
      (true (contains-p (as-printed (format nil "Step 1 of 2: (st:with-answers ((charge ~
(create-charge st:_ 1) (st:make-signalled :type (quote ~
gateway-timeout))) (receipt (send-mail))) (checkout 1))"))
                        output))
      (true (contains-p "  => :DECLINED" output))
      (true (contains-p "  model: unchanged" output)))
    ;; A mock failure is shown with what the mock saw.
    (let ((sequence (sequence-from-buffers 'shop-model '(checkout 0 0))))
      (multiple-value-bind (trace output)
          (let ((*shop-bug* :no-receipt))
            (stepping () sequence))
        (is eq :missing-call
            (st:trace-entry-verdict (st:execution-trace-failure trace)))
        (true (contains-p "✗ missing-call" output))
        (true (contains-p "did not call (SEND-MAIL _ _ 1)" output))))))

(define-test a-parallel-case-is-stepped-as-one-interleaving
  ;; A prefix of one step and two branches: (add 1) | (add 2) (add 3) and
  ;; (add 4).
  (let* ((steps (st:sequence-steps
                 (sequence-from-buffers 'meter-model
                                        '(add-units 1) '(add-units 2)
                                        '(add-units 3) '(add-units 4))))
         (case (st::make-parallel-case
                (st::make-commands-spec 'meter-model) 30
                (list (svref steps 0))
                (list (list (svref steps 1) (svref steps 2))
                      (list (svref steps 3)))
                :validated t)))
    (flet ((amounts (trace)
             (loop for entry in (st:execution-trace-entries trace)
                   collect (st:command-argument (st:trace-entry-command entry)
                                                'n))))
      ;; By default: the order in which the case runs without concurrency.
      (multiple-value-bind (trace output stops) (stepping () case)
        (true (st:execution-trace-passed-p trace))
        (is equal '(1 2 3 4) (amounts trace))
        (is eql 4 (length stops))
        (true (contains-p (format nil "A parallel case, run sequentially as ~
one interleaving: the prefix, then the branch steps in the order ~
they were generated.")
                          output)))
      ;; A chosen interleaving: branch 2 first, then branch 1.
      (multiple-value-bind (trace output)
          (stepping (:interleaving '(2 1 1)) case)
        (true (st:execution-trace-passed-p trace))
        (is equal '(1 4 2 3) (amounts trace))
        (is equal '(1 5 7 10)
            (mapcar #'st:trace-entry-result (st:execution-trace-entries trace)))
        (true (contains-p "the branches in the order (2 1 1)" output)))
      (multiple-value-bind (trace) (stepping (:interleaving '(1 2 1)) case)
        (is equal '(1 2 4 3) (amounts trace)))
      ;; What is no interleaving of the branches is refused.
      (fail (stepping (:interleaving '(1 1 1)) case))
      (fail (stepping (:interleaving '(1 2)) case))
      (fail (stepping (:interleaving '(3 1 1)) case))
      (fail (stepping (:interleaving '(1))
                (sequence-from-buffers 'meter-model '(add-units 1)))))))

(define-test a-parallel-failure-is-stepped-in-its-closest-rejected-order
  ;; The dispenser race: two parallel TAKE calls were handed ticket 1.
  (let* ((result (quiet-check 'par-dispenser-parallel :seed 1))
         (failure (tc:result-failure result))
         (case (case-sequence (tc:failure-minimal-case failure)))
         (execution (tc:observation-note
                     (tc:failure-minimal-observation failure) case))
         (rejection (first (st::parallel-execution-rejections execution)))
         (rejected-branch
           (1+ (position-if
                (lambda (branch)
                  (find (st::outcome-step (st::rejection-outcome rejection))
                        branch))
                (st::parallel-case-branches case)))))
    (is equal '(:no-interleaving) (failure-detail result))
    (is equal '(1 1) (mapcar #'length (st::parallel-case-branches case)))
    ;; The order the stepper takes from the observation ends with the
    ;; step the model rejected.
    (is equal (list (- 3 rejected-branch) rejected-branch)
        (st::closest-rejected-interleaving
         case (tc:failure-minimal-observation failure)))
    (multiple-value-bind (trace output stops) (stepping () failure)
      (is equal '((:before 0) (:before 1)) stops)
      (is equal (list (- 3 rejected-branch) rejected-branch)
          (mapcar (lambda (entry)
                    (1+ (position-if
                         (lambda (branch)
                           (find (st:trace-entry-step entry) branch))
                         (st::parallel-case-branches case))))
                  (st:execution-trace-entries trace)))
      (true (contains-p (format nil "the branches in the order ~S"
                                (list (- 3 rejected-branch) rejected-branch))
                        output))
      (true (contains-p (format nil "This is the order that came closest ~
to explaining the failing run; there the model rejected step 2, which ~
returned 1.")
                        output))
      ;; Without threads there is no race: the second TAKE gets ticket 2.
      (true (st:execution-trace-passed-p trace))
      (is equal '(1 2) (mapcar #'st:trace-entry-result
                               (st:execution-trace-entries trace))))
    ;; :INTERLEAVING still chooses.
    (multiple-value-bind (trace output)
        (stepping (:interleaving (list rejected-branch (- 3 rejected-branch)))
            failure)
      (true (st:execution-trace-passed-p trace))
      (false (contains-p "came closest" output)))))

(define-test a-case-without-commands-cannot-be-stepped
  (let ((result (quiet-check (tc:for-all ((x (gen:integer 0 5)))
                               (tc:is (< x 0)))
                             :cases 5)))
    (false (tc:result-passed-p result))
    (fail (st:step-through result :interactive nil
                                  :stream (make-broadcast-stream)))
    (fail (st:step-through (tc:result-failure result)
                           :case :smallest :interactive nil
                           :stream (make-broadcast-stream)))))

(define-test a-step-that-fails-before-it-is-announced-gets-its-own-header
  ;; Without the NEW the PUT cannot resolve its queue: it fails before the
  ;; stepper was told about it.  Its failure belongs under its own header,
  ;; not under that of the skipped step.
  (let ((sequence (queue-sequence '(:new 0) '(:put 3) :size)))
    (multiple-value-bind (trace output stops)
        (in-queue-package
          (stepping () sequence
            (when (and (eq :before (st:stepper-stop-phase stop))
                       (= 0 (st:stepper-stop-index stop)))
              (st:skip stop))))
      (is equal '((:before 0) (:failed 1)) stops)
      (is equal '(:skipped :specification-error)
          (mapcar #'st:trace-entry-verdict
                  (st:execution-trace-entries trace)))
      (let ((first-header (search "Step 1 of 3: (new 1)" output))
            (skipped (search "  skipped" output))
            (second-header (search "Step 2 of 3: (put q 3)" output))
            (failure (search "✗ specification error" output)))
        (true (and first-header skipped second-header failure))
        (true (< first-header skipped second-header failure)))
      (is eql 1 (count-substrings "Step 2 of 3" output))
      (true (contains-p "  not executed" output))))
  ;; A step that was announced is not announced again when it fails.
  (let ((sequence (queue-sequence '(:new 0) '(:put 3) :get :size)))
    (multiple-value-bind (trace output)
        (in-queue-package
          (stepping () sequence
            (when (and (eq :before (st:stepper-stop-phase stop))
                       (= 1 (st:stepper-stop-index stop)))
              (st:skip stop))))
      (declare (ignore trace))
      (is eql 1 (count-substrings "Step 3 of 4" output))))
  ;; Trace mode shares the hook, and the rule.
  (let* ((sequence (st::make-command-sequence
                    (st::make-commands-spec 'registry) 10
                    (list (make-test-step 1 'create)
                          (make-test-step 2 'use :id (v 7)))
                    :validated t))
         (output (with-output-to-string (stream)
                   (st:execute-sequence
                    sequence :step-hook (st:make-trace-hook stream)))))
    (is eql 1 (count-substrings "Step 1 of 2" output))
    (is eql 1 (count-substrings "Step 2 of 2" output))
    (true (< (search "Step 2 of 2" output)
             (search "specification error" output)))))
