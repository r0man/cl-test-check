;;;; bound5.lisp --- five bounded lists whose total overflows

(in-package #:test.check.bench)

(defun wrap-int16 (integer)
  "INTEGER reduced to a signed 16-bit integer, as addition with wraparound
does."
  (- (mod (+ integer 32768) 65536) 32768))

(defun int16-sum (integers)
  "The sum of INTEGERS in 16-bit arithmetic with wraparound."
  (let ((sum 0))
    (dolist (integer integers sum)
      (setf sum (wrap-int16 (+ sum integer))))))

(defun bounded-list ()
  "A generator of lists of 16-bit integers whose 16-bit sum is below
256."
  (gen:such-that (lambda (xs) (< (int16-sum xs) 256))
                 (gen:list (gen:integer -32768 32767) :max-length 10)))

(define-challenge bound5
    (:description
     "Five lists of signed 16-bit integers, each with a sum below 256.
The property says that the sum of all the elements, in 16-bit arithmetic
with wraparound, is below 5 * 256.  It fails when negative elements wrap
around.  The filter on each list makes most single deletions invalid."
     :minimal "two elements in all, -32768 and -1, each in a list of its own"
     :caveat "whether the filter on one list sums with wraparound (done
here), and the greatest length of a list (10 here).")
    (tc:for-all ((a (bounded-list))
                 (b (bounded-list))
                 (c (bounded-list))
                 (d (bounded-list))
                 (e (bounded-list)))
      (< (int16-sum (append a b c d e)) (* 5 256)))
    (&rest lists)
  (and (equal '(-32768 -1) (sort (copy-list (apply #'append lists)) #'<))
       (every (lambda (list) (<= (length list) 1)) lists)))
