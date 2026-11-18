;;;; lengthlist.lisp --- a list whose length is drawn first

(in-package #:test.check.bench)

(define-challenge length-list
    (:description
     "A length between 1 and 100 is drawn first, then a list of that many
integers between 0 and 1000.  The property says that the maximum is below
900.  The length is a choice of its own, so an element cannot go without
the length going down with it.  (The challenge lists this problem as
`lengthlist`; `length_list` is the same problem.)"
     :minimal "(900)")
    (tc:for-all ((xs (gen:bind (gen:integer 1 100)
                               (lambda (length)
                                 (gen:list (gen:integer 0 1000)
                                           :length length)))))
      (< (reduce #'max xs) 900))
    (xs)
  (equal xs '(900)))
