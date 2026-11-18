;;;; nestedlists.lisp --- lists whose lengths add up to more than ten

(in-package #:test.check.bench)

(define-challenge nestedlists
    (:description
     "A list of lists of integers.  The property says that the lengths
of the inner lists add up to at most 10.  The minimum needs the inner
lists joined into one, which no deletion of a span does."
     :minimal "((0 0 0 0 0 0 0 0 0 0 0))")
    (tc:for-all ((lists (gen:list (gen:list (gen:integer)))))
      (<= (reduce #'+ lists :key #'length) 10))
    (lists)
  (equal lists '((0 0 0 0 0 0 0 0 0 0 0))))
