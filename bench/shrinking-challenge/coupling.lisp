;;;; coupling.lisp --- a list of indices with a cycle of length two

(in-package #:test.check.bench)

(define-challenge coupling
    (:description
     "A list of integers between 0 and 10 in which every element is a
valid index into the list.  The property says that no two distinct
positions point at each other.  Deleting an element can make another one
an invalid index, so the filter rejects many candidates.  From `(0 2 1)`
the minimum needs the first element deleted and the two others lowered by
one in the same step, which the pass that deletes an element and
renumbers the others does."
     :minimal "(1 0)")
    (tc:for-all ((xs (gen:such-that
                      (lambda (xs)
                        (let ((length (length xs)))
                          (every (lambda (x) (< x length)) xs)))
                      (gen:list (gen:integer 0 10)))))
      (loop for x in xs
            for index from 0
            never (and (/= x index) (= index (nth x xs)))))
    (xs)
  (equal xs '(1 0)))
