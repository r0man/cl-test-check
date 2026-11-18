;;;; large-union-list.lisp --- a list of lists with five distinct elements

(in-package #:test.check.bench)

(define-challenge large-union-list
    (:description
     "A list of lists of integers.  The property says that fewer than
five distinct integers occur in all of them together.  The minimum needs
the lists joined into one and the elements made small and distinct at the
same time."
     :minimal "((0 1 -1 2 -2))"
     :caveat "the order of the elements in the normal form; any order of
the five simplest integers in one list counts here.")
    (tc:for-all ((lists (gen:list (gen:list (gen:integer)))))
      (< (length (remove-duplicates (apply #'append lists))) 5))
    (lists)
  (and (= 1 (length lists))
       (equal '(-2 -1 0 1 2) (sort (copy-list (first lists)) #'<))))
