;;;; parachute.lisp --- test-check properties as Parachute tests (plan 6)

(defpackage #:test.check.parachute
  (:documentation
   "Runs test-check properties as Parachute tests.

`define-property-test` defines a property and a Parachute test of the
same name.  `check-property` is the tester to use inside an existing
`parachute:define-test`.  A failing property fails the Parachute test
with the full test-check report as its description.")
  (:use #:common-lisp)
  (:local-nicknames (#:tc #:test.check))
  (:export #:define-property-test
           #:check-property
           #:property-result))

(in-package #:test.check.parachute)

(defclass property-result (parachute:value-result)
  ((property :initarg :property :reader property-result-property
             :documentation "The property to run, or its name.")
   (check-arguments :initarg :check-arguments :initform '()
                    :reader property-result-check-arguments
                    :documentation
                    "The keyword arguments the property is run with."))
  (:documentation
   "The Parachute result of running a property with `tc:check`.  Its
value, read with `parachute:value`, is the `tc:result` of the run, from
which the failure object can be had with `tc:result-failure`."))

(defun report-text (result)
  "The report of the `tc:result` RESULT as the terminal reporter writes
it."
  (string-right-trim
   '(#\Newline #\Space)
   (with-output-to-string (stream)
     (tc:report result (make-instance 'tc:terminal-reporter :stream stream)))))

(defun run-property (result interactive)
  "Run the property of the Parachute result RESULT and return the
`tc:result`.  The run writes no report of its own.  With INTERACTIVE the
debugger is entered when the property fails, so that the restarts of
test-check can be chosen before Parachute offers its own."
  (apply #'tc:check (property-result-property result)
         (append (property-result-check-arguments result)
                 (list :reporter nil :break-on-failure interactive))))

(defmethod parachute:eval-in-context (context (result property-result))
  (let ((check-result (run-property result
                                    (typep context 'parachute:interactive))))
    (setf (parachute:value result) check-result)
    (unless (tc:result-passed-p check-result)
      (setf (parachute:description result) (report-text check-result)
            (parachute:status result) :failed))
    check-result))

(defmethod parachute:format-result ((result property-result)
                                    (type (eql :extensive)))
  (format nil "The property ~A failed.~@[~%~%~A~]"
          (let ((property (property-result-property result)))
            (or (if (symbolp property) property (tc:property-name property))
                "(anonymous)"))
          (parachute:description result)))

(defmacro check-property (property &rest check-arguments)
  "Run PROPERTY, a property or the name of one, as one Parachute result;
for use inside `parachute:define-test`.

  (parachute:define-test arithmetic
    (check-property 'addition-commutes :cases 500)
    (check-property (tc:for-all ((x (gen:integer))) (= x (- (- x))))))

CHECK-ARGUMENTS are keyword arguments for `tc:check`.  The result passes
when the property does.  When it fails, the result fails and its
description is the full test-check report.  Returns the `tc:result`.

Under Parachute's INTERACTIVE report a failing property enters the
debugger with the restarts DEBUG-MINIMAL, SHOW-ORIGINAL, SHRINK-MORE and
CONTINUE; after CONTINUE, Parachute offers its own restarts for the
failed result."
  `(parachute:eval-in-context
    parachute:*context*
    (make-instance 'property-result
                   :expression '(check-property ,property ,@check-arguments)
                   :body nil
                   :property ,property
                   :check-arguments (list ,@check-arguments))))

(defun split-test-options (body)
  "Split BODY into the keyword options at its head, which are meant for
`parachute:define-test`, and the rest.  A documentation string may come
before the options; it stays at the head of the rest."
  (let ((documentation (when (and (stringp (first body)) (rest body))
                         (list (pop body)))))
    (loop while (and (keywordp (first body)) (rest body))
          append (list (pop body) (pop body)) into options
          finally (return (values options (append documentation body))))))

(defmacro define-property-test (name bindings &body body)
  "Define the property NAME as `tc:defproperty` does, and a Parachute
test of the same name that runs it.

  (define-property-test reverse-involutive ((xs (gen:list (gen:integer))))
    :parent lists
    (:cases 500)
    (equal xs (reverse (reverse xs))))

BINDINGS and BODY are those of `tc:defproperty`.  Keyword options at the
head of BODY, such as :PARENT or :DEPENDS-ON, go to
`parachute:define-test`; a documentation string may come before or after
them.  Run options for `tc:check` are written as property options, like
(:cases 500) above."
  (multiple-value-bind (test-options property-body) (split-test-options body)
    `(progn
       (tc:defproperty ,name ,bindings ,@property-body)
       (parachute:define-test ,name
         ,@test-options
         (check-property ',name)))))
