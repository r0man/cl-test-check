;;;; distinct.lisp --- a list with three distinct elements

(in-package #:test.check.bench)

(define-challenge distinct
    (:description
     "A list of integers.  The property says that it holds fewer than
three distinct elements."
     :minimal "(0 1 -1)"
     :caveat "the order of the elements in the normal form; any order of
0, 1 and -1 counts here.")
    (tc:for-all ((xs (gen:list (gen:integer))))
      (< (length (remove-duplicates xs)) 3))
    (xs)
  (equal '(-1 0 1) (sort (copy-list xs) #'<)))
