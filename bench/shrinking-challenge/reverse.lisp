;;;; reverse.lisp --- a list equals its reverse

(in-package #:test.check.bench)

(define-challenge reverse
    (:description
     "A list of integers equals its reverse.  False for any list that is
not a palindrome."
     :minimal "(0 1)")
    (tc:for-all ((xs (gen:list (gen:integer))))
      (equal xs (reverse xs)))
    (xs)
  (equal xs '(0 1)))
