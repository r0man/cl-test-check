;;;; random.lisp --- xoshiro256** seeded through splitmix64 (plan 4.1)

(in-package #:test.check)

(defstruct (rng (:constructor make-rng ()) (:copier nil) (:predicate nil))
  "The state of a xoshiro256** generator: four 64-bit words."
  (s0 0 :type u64)
  (s1 0 :type u64)
  (s2 0 :type u64)
  (s3 0 :type u64))

(declaim (inline splitmix64-mix))
(defun splitmix64-mix (z)
  "The output function of splitmix64 applied to the state word Z."
  (declare (type u64 z))
  (let* ((z (u64* (logxor z (u64>> z 30)) #xBF58476D1CE4E5B9))
         (z (u64* (logxor z (u64>> z 27)) #x94D049BB133111EB)))
    (declare (type u64 z))
    (logxor z (u64>> z 31))))

(alexandria:define-constant +splitmix64-gamma+ #x9E3779B97F4A7C15
  :test #'=
  :documentation "The increment of the splitmix64 state.")

(declaim (inline seed-rng))
(defun seed-rng (rng seed)
  "Seed RNG from the 64-bit SEED through a splitmix64 stream."
  (declare (type rng rng) (type u64 seed))
  (let ((state seed))
    (declare (type u64 state))
    (macrolet ((next ()
                 `(progn (setf state (u64+ state +splitmix64-gamma+))
                         (splitmix64-mix state))))
      (setf (rng-s0 rng) (next)
            (rng-s1 rng) (next)
            (rng-s2 rng) (next)
            (rng-s3 rng) (next))))
  rng)

(declaim (inline rng-next))
(defun rng-next (rng)
  "The next 64-bit word of RNG."
  (declare (type rng rng))
  (let* ((s0 (rng-s0 rng))
         (s1 (rng-s1 rng))
         (s2 (rng-s2 rng))
         (s3 (rng-s3 rng))
         (result (u64* (u64-rotate-left (u64* s1 5) 7) 9))
         (tmp (u64<< s1 17)))
    (declare (type u64 s0 s1 s2 s3 result tmp))
    (setf s2 (logxor s2 s0)
          s3 (logxor s3 s1)
          s1 (logxor s1 s2)
          s0 (logxor s0 s3)
          s2 (logxor s2 tmp)
          s3 (u64-rotate-left s3 45))
    (setf (rng-s0 rng) s0
          (rng-s1 rng) s1
          (rng-s2 rng) s2
          (rng-s3 rng) s3)
    result))

(declaim (inline rng-below))
(defun rng-below (rng max)
  "A uniformly distributed integer in [0, MAX], MAX included."
  (declare (type rng rng) (type u64 max))
  ;; Rejection sampling under the smallest all-ones mask that covers MAX:
  ;; unbiased, and at most two draws on average.
  (let ((mask (ash #xFFFFFFFFFFFFFFFF (- (integer-length max) 64))))
    (declare (type u64 mask))
    (loop
      (let ((value (logand (rng-next rng) mask)))
        (when (<= value max)
          (return value))))))

(declaim (inline case-seed-at))
(defun case-seed-at (run-seed index)
  "The seed of case number INDEX (from 0) in a run seeded with RUN-SEED:
the INDEX-th output of a splitmix64 stream started from RUN-SEED (D12)."
  (declare (type u64 run-seed) (type (integer 0 #.most-positive-fixnum) index))
  (splitmix64-mix
   (u64+ run-seed (u64* (ldb (byte 64 0) (1+ index)) +splitmix64-gamma+))))

(defun fresh-seed ()
  "A seed for a run that was given none."
  (random (ash 1 64) (make-random-state t)))
