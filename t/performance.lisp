;;;; performance.lisp --- tests of speed and memory (plan 1, 4.1, 4.5, 8)
;;;;
;;;; The thresholds are fixed; a regression fails the suite.

(in-package #:test.check.tests)

(define-test performance)

(defmacro bytes-consed-by (&body body)
  "The least number of bytes BODY allocates in one of four runs, each
after a garbage collection.  BODY is evaluated four times.

One reading of the implementation's counter is no measurement: the
counter is global, it moves in steps of an allocation region, and a
garbage collection that falls inside the measured stretch shifts it
although nothing was allocated.  Collecting first leaves no collection
due during the stretch, and an allocation of the code under test shows in
every round, where a disturbance does not.  (`perf-bytes` in
performance-tests.lisp measures in the same way.)"
  (let ((before (gensym "BEFORE")))
    `(loop repeat 4
           minimize (progn
                      #+sbcl (sb-ext:gc)
                      (let ((,before (tc::bytes-consed)))
                        ,@body
                        (- (tc::bytes-consed) ,before))))))

(defun allocation-exact-p ()
  "True when a test may demand that code allocates nothing at all: the
library and this suite were both compiled under a compiler policy that
nothing restricts.  Under a restricted policy, as after
SB-EXT:RESTRICT-COMPILER-POLICY with a high SAFETY or DEBUG, the compiler
boxes numbers that it otherwise keeps in registers."
  (not (or (tc::compiled-under-restricted-policy-p)
           (tc::compiler-policy-restricted-p))))

(defmacro with-exact-allocation (&body tests)
  "Evaluate TESTS, which demand that code allocates nothing at all or
stays within a bound that was measured under the default compiler policy.
Where that cannot be expected (see `allocation-exact-p`) the tests run all
the same, and Parachute reports them as skipped instead of failed."
  (let ((thunk (gensym "THUNK")))
    `(flet ((,thunk () ,@tests))
       (if (allocation-exact-p)
           (,thunk)
           (p:skip "The compiler policy is restricted, so the allocation ~
                    is not what was measured."
             (,thunk))))))

#+sbcl
(define-test the-generator-conses-nothing
  :parent performance
  (let ((rng (tc::make-rng))
        (sum 0))
    (declare (type fixnum sum))
    (tc::seed-rng rng 1)
    (with-exact-allocation
      (p:is = 0 (bytes-consed-by
                  (dotimes (i 100000)
                    (setf sum (logxor sum (tc::rng-below rng 1000))))))
      (p:is = 0 (bytes-consed-by
                  (dotimes (i 100000)
                    (setf sum (logxor sum
                                      (logand (tc::rng-next rng) 1023)))))))))

#+sbcl
(define-test drawing-integers-conses-nothing
  :parent performance
  ;; Requirement 7: no consing by the engine in the generation hot path.
  ;; (A range wider than 60 bits is drawn with generic arithmetic.)
  (let ((source (tc::make-source))
        (generators (list (gen:integer) (gen:integer 0 100)
                          (gen:integer -50 50) (gen:natural)
                          (gen:integer (- (expt 2 59)) (1- (expt 2 59)))
                          (gen:boolean) (gen:element #(1 2 3))
                          (gen:one-of (gen:integer) (gen:natural))))
        (sink 0))
    (tc::seed-rng (tc::source-rng source) 42)
    ;; Warm up, so that the buffer has grown to its final length.
    (dolist (generator generators)
      (tc::reset-source source)
      (dotimes (i 20000)
        (gen:draw generator source 100)))
    (with-exact-allocation
      (dolist (generator generators)
        (p:is = 0 (bytes-consed-by
                    (dotimes (round 10)
                      (tc::reset-source source)
                      (dotimes (i 10000)
                        (when (eql 0 (gen:draw generator source 100))
                          (incf sink))))))))))

#+sbcl
(define-test running-a-case-conses-nothing
  :parent performance
  ;; A whole case of a property over integers: seeding, generation, the
  ;; body with its assertions, the verdict.
  (let* ((property (tc:for-all ((x (gen:integer))
                                (y (gen:integer 0 1000)))
                     (tc:is (<= (- x) (+ (abs x) y)))
                     (tc:is= x x)))
         (run (tc::make-property-run property)))
    (flet ((cases (count)
             (dotimes (i count)
               (tc::start-fresh-case run 5 i)
               (unless (eq :pass (tc::run-case run 100))
                 (error "The case failed.")))))
      (cases 1000)
      (with-exact-allocation
        (p:is = 0 (bytes-consed-by (cases 10000)))))))

(define-test cases-per-second-for-a-trivial-property
  :parent performance
  (let ((start (get-internal-real-time)))
    (true (tc:result-passed-p
           (quiet-check (tc:for-all ((x (gen:integer))) (integerp x))
                        :cases 200000)))
    ;; Well over a million cases per second on SBCL; the bound leaves room
    ;; for slow machines.
    (true (< (/ (- (get-internal-real-time) start)
                internal-time-units-per-second)
             #+sbcl 2 #-sbcl 20))))

#+sbcl
(defun live-bytes ()
  "The dynamic space in use after a full garbage collection."
  (sb-ext:gc :full t)
  (sb-kernel:dynamic-usage))

#+sbcl
(define-test shrinking-a-long-list-stays-under-a-heap-bound
  :parent performance
  ;; A failing list of more than 10 000 elements.  No candidate tree is
  ;; ever held: live data is the best case, one candidate and a bounded
  ;; cache.  The live heap is sampled from inside the property, at every
  ;; tenth attempt of the shrinker.
  (let* ((baseline (live-bytes))
         (peak 0)
         (calls 0)
         (result
           (quiet-check
            (tc:for-all ((xs (gen:resize 20000
                                         (gen:list (gen:integer 0 1000)
                                                   :min-length 10000))))
              (when (and (tc:shrinking-p) (zerop (mod (incf calls) 10)))
                (setf peak (max peak (live-bytes))))
              (< (count-if (lambda (x) (>= x 10)) xs) 2))
            :seed 1 :cases 1))
         (failure (tc:result-failure result))
         (original (svref (tc:observation-values
                           (tc:failure-original-observation failure))
                          0))
         (minimal (first (minimal-values result))))
    (true (>= (length original) 10000))
    (p:is = 10000 (length minimal))
    (p:is = 2 (count 10 minimal))
    (p:is = 9998 (count 0 minimal))
    (false (tc:failure-shrink-stopped-by failure))
    (true (> calls 50))
    (true (< (- peak baseline) (* 16 1024 1024))
          "The live heap grew by ~D bytes." (- peak baseline))))

(define-test shrinking-is-iterative
  :parent performance
  ;; No recursion grows with the case: a deep case shrinks on a small
  ;; control stack as well.
  (let ((result (quiet-check
                 (tc:for-all ((xs (gen:resize 30000 (gen:list (gen:boolean)))))
                   (< (length xs) 5000))
                 :cases 3 :seed 1)))
    (p:is = 5000 (length (first (minimal-values result))))
    (false (tc:failure-shrink-stopped-by (tc:result-failure result)))))
