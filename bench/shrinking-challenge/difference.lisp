;;;; difference.lisp --- three properties over the difference of two numbers

(in-package #:test.check.bench)

(defun positive-integer ()
  "A generator of positive integers up to ten thousand.  The range is
bounded so that uniform draws meet the conditions below within a run:
two draws are equal once in ten thousand cases."
  (gen:integer 1 10000))

(defconstant +difference-cases+ 300000
  "How many cases a run of a difference property generates at most.")

(define-challenge difference-must-not-be-zero
    (:description
     "Two positive integers.  The property fails when the first is at
least 10 and the two are equal."
     :minimal "10 10"
     :caveat "the range of the integers; the original draws any positive
integer, with a distribution that favours equal and small values.  Here
they are uniform in 1 to 10000 and a run generates up to 300 000 cases."
     :cases +difference-cases+)
    (tc:for-all ((x (positive-integer))
                 (y (positive-integer)))
      (or (< x 10) (/= x y)))
    (x y)
  (and (= x 10) (= y 10)))

(define-challenge difference-must-not-be-small
    (:description
     "Two positive integers.  The property fails when the first is at
least 10 and they differ by 1 to 4."
     :minimal "10 6"
     :caveat "the range of the integers, as above."
     :cases +difference-cases+)
    (tc:for-all ((x (positive-integer))
                 (y (positive-integer)))
      (or (< x 10) (not (<= 1 (abs (- x y)) 4))))
    (x y)
  (and (= x 10) (= y 6)))

(define-challenge difference-must-not-be-one
    (:description
     "Two positive integers.  The property fails when the first is at
least 10 and they differ by exactly 1."
     :minimal "10 9"
     :caveat "the range of the integers, as above."
     :cases +difference-cases+)
    (tc:for-all ((x (positive-integer))
                 (y (positive-integer)))
      (or (< x 10) (/= 1 (abs (- x y)))))
    (x y)
  (and (= x 10) (= y 9)))
