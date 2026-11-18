;;;; calculator.lisp --- an expression that divides by zero

(in-package #:test.check.bench)

(defun expression-generator ()
  "A generator of arithmetic expressions: an integer, (+ a b) or
\(/ a b)."
  (gen:recursive (gen:integer)
                 (lambda (inner)
                   (gen:let ((operator (gen:element #(+ /)))
                             (left inner)
                             (right inner))
                     (list operator left right)))
                 :max-depth 4))

(defun literal-division-by-zero-p (expression)
  "True when EXPRESSION divides by the literal 0 somewhere."
  (and (consp expression)
       (or (and (eq '/ (first expression)) (eql 0 (third expression)))
           (literal-division-by-zero-p (second expression))
           (literal-division-by-zero-p (third expression)))))

(defun evaluate-expression (expression)
  "The value of EXPRESSION with integer division."
  (if (consp expression)
      (let ((left (evaluate-expression (second expression)))
            (right (evaluate-expression (third expression))))
        (ecase (first expression)
          (+ (+ left right))
          (/ (truncate left right))))
      expression))

(define-challenge calculator
    (:description
     "An arithmetic expression over integers with `+` and `/`, in which
no divisor is the literal 0.  The property says that evaluating it does
not divide by zero.  It fails when a divisor is a compound expression of
value 0."
     :minimal "(/ 0 (+ 0 0))"
     :caveat "the depth and the shape of the expression generator."
     :weakness "`(/ 0 (/ 0 1))` is a local minimum: turning the inner
division into an addition needs the operator and the 1 changed in one
step.")
    (tc:for-all ((expression (gen:such-that
                              (lambda (expression)
                                (not (literal-division-by-zero-p expression)))
                              (expression-generator))))
      (handler-case (progn (evaluate-expression expression) t)
        (division-by-zero () nil)))
    (expression)
  (equal expression '(/ 0 (+ 0 0))))
