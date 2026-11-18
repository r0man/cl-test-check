;;;; random.lisp --- tests of the random number generator (plan 4.1)

(in-package #:test.check.tests)

(define-test random)

(define-test splitmix64-known-answer
  :parent random
  ;; The first outputs of the reference splitmix64 for the seed 0.
  (p:is = #xE220A8397B1DCDAF (tc:case-seed-at 0 0))
  (p:is = #x6E789E6AA1B965F4 (tc:case-seed-at 0 1))
  (p:is = #x06C45D188009454F (tc:case-seed-at 0 2)))

(define-test xoshiro256**-known-answer
  :parent random
  ;; The reference implementation started from the state (1 2 3 4).
  (let ((rng (tc::make-rng)))
    (setf (tc::rng-s0 rng) 1 (tc::rng-s1 rng) 2
          (tc::rng-s2 rng) 3 (tc::rng-s3 rng) 4)
    (p:is equal '(11520 0 1509978240 1215971899390074240)
          (loop repeat 4 collect (tc::rng-next rng)))))

(define-test seeding-is-deterministic
  :parent random
  (flet ((stream (seed)
           (let ((rng (tc::make-rng)))
             (tc::seed-rng rng seed)
             (loop repeat 8 collect (tc::rng-next rng)))))
    (p:is equal (stream 42) (stream 42))
    (true (not (equal (stream 42) (stream 43))))
    (true (every (lambda (word) (typep word '(unsigned-byte 64)))
                 (stream (1- (expt 2 64)))))))

(define-test bounded-draws-stay-in-range
  :parent random
  (let ((rng (tc::make-rng)))
    (tc::seed-rng rng 7)
    (dolist (max (list 0 1 2 5 100 (1- (expt 2 63)) (1- (expt 2 64))))
      (true (loop repeat 200 always (<= 0 (tc::rng-below rng max) max))))
    ;; Every value of a small range turns up.
    (let ((seen (make-array 6 :initial-element nil)))
      (loop repeat 500 do (setf (aref seen (tc::rng-below rng 5)) t))
      (true (every #'identity seen)))))

(define-test case-seeds-do-not-depend-on-earlier-cases
  :parent random
  ;; D12: the seed of case I is a function of the run seed and I alone.
  (p:is = (tc:case-seed-at 99 5) (tc:case-seed-at 99 5))
  (true (/= (tc:case-seed-at 99 5) (tc:case-seed-at 99 6)))
  (true (/= (tc:case-seed-at 99 5) (tc:case-seed-at 98 5))))
