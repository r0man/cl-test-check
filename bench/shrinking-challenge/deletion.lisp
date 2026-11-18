;;;; deletion.lisp --- removing an element that occurs twice

(in-package #:test.check.bench)

(define-challenge deletion
    (:description
     "A non-empty list of integers and one of its elements.  The
property says that the list no longer contains the element once its first
occurrence is removed.  It fails when the element occurs twice.  The
minimum needs two elements made equal."
     :minimal "(0 0) 0"
     :caveat "how the element is picked; here by an index into the
list.")
    (tc:for-all ((xs (gen:list (gen:integer) :min-length 1))
                 (x (gen:fmap (lambda (index) (nth index xs))
                              (gen:integer 0 (1- (length xs))))))
      (not (member x (remove x xs :count 1))))
    (xs x)
  (and (equal xs '(0 0)) (eql x 0)))
