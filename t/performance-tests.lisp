;;;; performance-tests.lisp --- recorded thresholds for speed, allocation
;;;; and shrink quality: thresholds are recorded, and regressions fail CI
;;;;
;;;; The figures in the comments were measured with `make bench` and
;;;; `make shrinking-challenge` on SBCL 2.6.4, aarch64, on 2026-11-18.
;;;; Each bound leaves a wide margin, and wherever possible it is on a
;;;; count (bytes allocated, attempts of the shrinker, candidates tested)
;;;; rather than on wall time, so that a loaded machine does not fail the
;;;; suite.  The few bounds on time are an order of magnitude above the
;;;; measurement.

(in-package #:test.check.tests)

(define-test performance-regressions)

;;; Measuring allocation
;;;
;;; The implementation's counter of bytes allocated is global and coarse.
;;; It moves in steps of an allocation region (64 kB on SBCL); it counts
;;; what every thread allocates; and a garbage collection that falls
;;; inside the measured stretch shifts it although nothing was allocated
;;; (measured: 34 to 96 kB with young data alive, and once in a few runs of
;;; the suite 800 kB and more, the size of a choice buffer at its limit
;;; that an earlier test had left behind).  One reading is therefore no
;;; measurement.  `perf-bytes` collects garbage first, so that the young
;;; generation is empty and no collection is due during the stretch, runs
;;; the stretch several times and takes the least reading: an allocation
;;; of the code under test shows in every round, a disturbance does not.

(defconstant +perf-rounds+ 4
  "How many times `perf-bytes` runs its body.")

(defun perf-collect-garbage ()
  "Empty the young generation, where the implementation can."
  #+sbcl (sb-ext:gc)
  nil)

(defmacro perf-bytes (&body body)
  "The least number of bytes BODY allocates in one of `+perf-rounds+`
runs, each after a garbage collection.  BODY is evaluated that many
times."
  (let ((before (gensym "BEFORE")))
    `(loop repeat +perf-rounds+
           minimize (progn
                      (perf-collect-garbage)
                      (let ((,before (tc::bytes-consed)))
                        ,@body
                        (- (tc::bytes-consed) ,before))))))

(defun perf-draw (generator source size batches batch)
  "Draw BATCHES times BATCH values from GENERATOR at SIZE in record
mode, resetting SOURCE before each batch as the runner does before each
case."
  (dotimes (i batches)
    (tc::reset-source source)
    (dotimes (j batch)
      (gen:draw generator source size))))

(defun perf-replay (generator source size batches batch recorded)
  "Replay the choice vector RECORDED through GENERATOR, BATCH draws at a
time, with span recording on, as an attempt of the shrinker does."
  (dotimes (i batches)
    (tc::reset-source source :replay recorded :record-spans t)
    (dotimes (j batch)
      (gen:draw generator source size))))

;;; Allocation in the generation hot path (requirement 7)

(defun perf-immediate-generators ()
  "Generators whose values are immediate objects, by name: a draw from
one of them must allocate nothing."
  (list (cons "boolean" (gen:boolean))
        (cons "natural" (gen:natural))
        (cons "integer" (gen:integer))
        (cons "integer 0 100" (gen:integer 0 100))
        (cons "integer -1000 1000" (gen:integer -1000 1000))
        (cons "element" (gen:element #(a b c d e f g h)))
        (cons "character" (gen:character))
        (cons "character ascii" (gen:character :ascii))
        (cons "one-of" (gen:one-of (gen:integer) (gen:natural) (gen:boolean)))
        (cons "frequency" (gen:frequency (3 (gen:integer 0 9))
                                         (1 (gen:boolean))))
        (cons "fmap" (gen:fmap #'1+ (gen:natural)))
        (cons "resize" (gen:resize 10 (gen:integer)))
        (cons "scale" (gen:scale (lambda (size) (floor size 2)) (gen:natural)))
        (cons "no-shrink" (gen:no-shrink (gen:integer)))
        (cons "let of three" (gen:let ((a (gen:integer 0 100))
                                       (b (gen:boolean))
                                       (c (gen:element #(1 2 3))))
                               (if b a c)))))

#+sbcl
(define-test a-draw-of-an-immediate-value-conses-nothing
  :parent performance-regressions
  ;; Measured: 0 bytes for each.  The bound is 0: one boxed word per draw
  ;; would show as 16 bytes times 50 000.
  (let ((source (tc::make-source)))
    (tc::seed-rng (tc::source-rng source) 1)
    (with-exact-allocation
      (loop for (name . generator) in (perf-immediate-generators)
            do (perf-draw generator source 100 50 100)
               (let ((bytes (perf-bytes
                              (perf-draw generator source 100 500 100))))
                 (p:is = 0 bytes "~A allocated ~D bytes in 50 000 draws."
                       name bytes))))))

#+sbcl
(define-test a-replay-with-spans-conses-nothing
  :parent performance-regressions
  ;; Measured: 0 bytes for each.  Spans go into preallocated vectors,
  ;; so a shrink attempt allocates the generated value only.
  (let ((source (tc::make-source)))
    (tc::seed-rng (tc::source-rng source) 2)
    (with-exact-allocation
      (loop for (name . generator) in (perf-immediate-generators)
            do (tc::reset-source source)
               (dotimes (j 100)
                 (gen:draw generator source 100))
               (let ((recorded (tc:source-choices source)))
                 (perf-replay generator source 100 20 100 recorded)
                 (let ((bytes (perf-bytes
                                (perf-replay generator source 100 500 100
                                             recorded))))
                   (p:is = 0 bytes "~A allocated ~D bytes in 50 000 replays."
                         name bytes)))))))

(defun perf-collection-bytes (generator count-elements)
  "Draw 20 000 values from GENERATOR at size 30.  Return the bytes this
allocated, the number of elements the values hold together, as
COUNT-ELEMENTS says for each, and the number of draws."
  (let ((source (tc::make-source))
        (elements 0)
        (draws 0))
    (tc::seed-rng (tc::source-rng source) 3)
    (perf-draw generator source 30 100 20)
    (let ((bytes (perf-bytes
                   (setf elements 0
                         draws 0)
                   (tc::seed-rng (tc::source-rng source) 3)
                   (dotimes (i 1000)
                     (tc::reset-source source)
                     (dotimes (j 20)
                       (incf elements
                             (funcall count-elements
                                      (gen:draw generator source 30)))
                       (incf draws))))))
      (values bytes elements draws))))

#+sbcl
(define-test a-collection-conses-little-more-than-its-value
  :parent performance-regressions
  ;; Measured per element, headers included: a list of integers 15.9
  ;; bytes, which is its conses and nothing else; a simple vector 9.2, a
  ;; string 5.5 and octets 2.4, which is the collection itself, made in
  ;; one piece from the scratch stack of the source.  (Collected in a list
  ;; first, as they were, they cost 25.6, 21.5 and 18.7.)  The bounds are
  ;; about half as much again, plus 64 bytes a draw.
  (flet ((check (name generator bytes-per-element)
           (multiple-value-bind (bytes elements draws)
               (perf-collection-bytes generator #'length)
             (true (<= bytes (+ (* bytes-per-element elements) (* 64 draws)))
                   "~A allocated ~D bytes for ~D elements in ~D draws."
                   name bytes elements draws))))
    (check "list" (gen:list (gen:integer)) 24)
    (check "vector" (gen:vector (gen:integer)) 12)
    (check "string" (gen:string) 8)
    (check "ascii-string" (gen:ascii-string) 8)
    (check "octets" (gen:octets) 4)))

#+sbcl
(define-test a-run-of-a-trivial-property-conses-a-fixed-amount
  :parent performance-regressions
  ;; Measured: less than one allocation region (64 kB) for the whole run,
  ;; whatever the number of cases: the run, its source and the result.
  ;; One boxed word per case would be 3 MB here.
  (let ((property (tc:for-all ((x (gen:integer))
                               (y (gen:integer 0 1000)))
                    (<= (- x) (+ (abs x) y)))))
    (quiet-check property :cases 1000 :seed 1)
    (let* ((result nil)
           (bytes (perf-bytes
                    (setf result (quiet-check property :cases 200000 :seed 1)))))
      (true (tc:result-passed-p result))
      (true (< bytes (* 256 1024))
            "200 000 cases allocated ~D bytes." bytes))))

(defun perf-composite-generator ()
  "A mid-sized composite generator: a list of records with a keyword, a
string, a number of either kind and a list of tagged integers."
  (gen:list
   (gen:let ((id (gen:integer 1 100000))
             (kind (gen:element #(:user :group :token :session)))
             (name (gen:ascii-string :max-length 12))
             (score (gen:one-of (gen:integer) (gen:double :min 0 :max 1)))
             (tags (gen:list (gen:tuple (gen:element #(:a :b :c))
                                        (gen:integer 0 9))
                             :max-length 4)))
     (list :id id :kind kind :name name :score score :tags tags))
   :max-length 10))

#+sbcl
(define-test a-composite-generator-stays-within-its-allocation
  :parent performance-regressions
  ;; Measured: 3.3 kB a case, which is the generated records.  The bound
  ;; is 10 kB.
  (let ((property (tc:for-all ((records (perf-composite-generator)))
                    (every #'consp records))))
    (quiet-check property :cases 100 :seed 1)
    (let* ((result nil)
           (bytes (perf-bytes
                    (setf result (quiet-check property :cases 2000 :seed 1)))))
      (true (tc:result-passed-p result))
      (true (< bytes (* 2000 10240))
            "2000 cases allocated ~D bytes." bytes))))

(define-test a-long-run-of-symbols-interns-a-bounded-number
  :parent performance-regressions
  ;; Symbols come from a pool of 18 278 names, so a long run cannot fill a
  ;; package: an interned symbol is never collected.  300 000 draws reach
  ;; nearly every name of the pool.
  (let ((package (make-package "TEST.CHECK.TESTS.SYMBOL-POOL" :use '())))
    (unwind-protect
         (let ((generator (gen:symbol :package package))
               (source (tc::make-source))
               (longest 0))
           (tc::seed-rng (tc::source-rng source) 4)
           (dotimes (i 3000)
             (tc::reset-source source)
             (dotimes (j 100)
               (let ((symbol (gen:draw generator source 100)))
                 (unless (eq package (symbol-package symbol))
                   (setf longest most-positive-fixnum))
                 (setf longest (max longest (length (symbol-name symbol)))))))
           (let ((interned 0))
             (do-symbols (symbol package)
               (incf interned))
             (p:is = 3 longest)
             (true (< 10000 interned 18279) "~D symbols." interned)))
      (delete-package package))))

;;; Speed

(define-test a-fresh-case-is-timed-only-when-something-asks
  :parent performance-regressions
  ;; Reading the clock twice was a tenth of the time of a small case.  A
  ;; freshly generated case of a run without a timeout reads none, and its
  ;; observation holds 0; the replays of the shrinker are timed, and so is
  ;; every case of a run with a timeout.
  (flet ((failure (&rest options)
           (tc:result-failure
            (apply #'quiet-check
                   (tc:for-all ((x (gen:integer 5 9)))
                     (sleep 0.01)
                     (< x 5))
                   :cases 5 :seed 1 options))))
    (let ((untimed (failure)))
      (p:is = 0 (tc:observation-seconds
                 (tc:failure-original-observation untimed)))
      (true (>= (tc:observation-seconds
                 (tc:failure-minimal-observation untimed))
                0.009)))
    (let ((timed (failure :timeout 30)))
      (p:is eq :falsified (tc:failure-class timed))
      (true (>= (tc:observation-seconds
                 (tc:failure-original-observation timed))
                0.009)))))

(defun perf-best-seconds (rounds thunk)
  "The least time, in seconds, one of ROUNDS calls of THUNK took.  On a
loaded machine the minimum is the stable figure."
  (loop repeat rounds
        minimize (let ((start (get-internal-real-time)))
                   (funcall thunk)
                   (/ (- (get-internal-real-time) start)
                      internal-time-units-per-second))))

#+sbcl
(define-test a-trivial-property-runs-a-million-cases-a-second
  :parent performance-regressions
  ;; Measured: 12 million cases a second.  The bound is a twelfth of that.
  (let* ((property (tc:for-all ((x (gen:integer))) (integerp x)))
         (cases 300000)
         (seconds (perf-best-seconds
                   5 (lambda () (quiet-check property :cases cases :seed 1)))))
    (true (< seconds (/ cases 1000000))
          "~D cases took ~,3F s." cases (float seconds))))

#+sbcl
(define-test a-thousand-composite-cases-run-in-a-fraction-of-a-second
  :parent performance-regressions
  ;; Measured: 2 ms.  The bound is 150 times that.
  (let* ((property (tc:for-all ((records (perf-composite-generator)))
                     (every #'consp records)))
         (seconds (perf-best-seconds
                   3 (lambda () (quiet-check property :cases 1000 :seed 1)))))
    (true (< seconds 3/10) "1000 cases took ~,3F s." (float seconds))))

;;; The shrink loop

(defun perf-long-list-failure (length)
  "The failure of a property over a list of LENGTH or more integers that
fails when two of them are 10 or more."
  (tc:result-failure
   (quiet-check
    (tc:for-all ((xs (gen:resize (* 2 length)
                                 (gen:list (gen:integer 0 1000)
                                           :min-length length))))
      (< (count-if (lambda (x) (>= x 10)) xs) 2))
    :seed 1 :cases 1)))

(define-test shrinking-a-long-list-takes-few-attempts
  :parent performance-regressions
  ;; Measured for 10 000 elements: 228 attempts, 0.15 s (0.68 s before the
  ;; passes stopped copying and hashing the whole vector for every one of
  ;; a row of equal elements, and stopped sorting the spans with a
  ;; comparison sort after every accepted candidate).  The number of
  ;; attempts grows with the logarithm of the length.
  (let* ((failure (perf-long-list-failure 10000))
         (minimal (svref (tc:observation-values
                          (tc:failure-minimal-observation failure))
                         0)))
    (p:is = 10000 (length minimal))
    (p:is = 2 (count 10 minimal))
    (p:is = 9998 (count 0 minimal))
    (false (tc:failure-shrink-stopped-by failure))
    (true (< (tc:failure-shrink-attempts failure) 600)
          "~D attempts." (tc:failure-shrink-attempts failure))
    ;; ECL, which compiles through C, takes thirty times as long as SBCL
    ;; here and would pass or fail with the load of the machine.
    (p:skip-on ((not sbcl)) "The bound on the time was measured on SBCL."
      (true (< (tc:failure-shrink-seconds failure) 5)
            "~,2F s." (tc:failure-shrink-seconds failure)))))

(define-test deleting-a-row-of-equal-elements-tests-one-candidate
  :parent performance-regressions
  ;; A list of 5000 zeros that must keep its length.  Deleting any one of
  ;; the elements gives the same vector, so a thorough round of the
  ;; deletion pass has one candidate to test, not 5000, each of which
  ;; would cost a copy and a hash of the whole vector.
  ;; Measured: 1 candidate.
  (let ((generator (gen:list (gen:integer 0 1000) :min-length 5000))
        (candidates 0))
    (multiple-value-bind (value canonical spans status)
        (tc:replay-generator generator (tc:choices) 100 :record-spans t)
      (p:is eq :ok status)
      (p:is = 5000 (length value))
      (let ((target (tc::make-target canonical spans
                                     (lambda (scratch length)
                                       (declare (ignore scratch length))
                                       (incf candidates)
                                       nil))))
        (setf (tc::target-thorough target) t)
        (tc::delete-spans-pass target)
        (true (<= 1 candidates 16) "~D candidates." candidates)))))

(define-test the-spans-are-ordered-largest-first-and-stably
  :parent performance-regressions
  ;; The counting sort that orders the spans for the deletion pass gives
  ;; what a stable comparison sort gives.
  (let ((result
          (quiet-check
           (tc:for-all ((choices (gen:fmap
                                  (lambda (words) (apply #'tc:choices words))
                                  (gen:list (gen:integer 0 3)))))
             (multiple-value-bind (value canonical spans)
                 (tc:replay-generator
                  (gen:list (gen:one-of (gen:integer)
                                        (gen:list (gen:integer 0 5))))
                  choices 30 :record-spans t)
               (declare (ignore value))
               (let* ((info (tc::compute-span-info spans (length canonical)))
                      (order (tc::span-info-order info))
                      (starts (tc::spans-starts spans))
                      (ends (tc::spans-ends spans)))
                 (flet ((size (span)
                          (- (aref ends span) (aref starts span))))
                   (tc:is (equalp order
                                  (stable-sort (sort (copy-seq order) #'<)
                                               #'> :key #'size)))))))
           :cases 300 :seed 5)))
    (true (tc:result-passed-p result))))

;;; Shrink quality
;;;
;;; Problems of the public shrinking challenge (the full set, over 100
;;; seeds, is in bench/shrinking-challenge/ and in the manual's appendix,
;;; doc/shrinking-challenge.texi).
;;; Each is run here under the seeds 0 to 19.  The floor is the number of
;;; runs that must reach the known minimum, and the ceiling bounds the
;;; attempts of any one run.

(define-test shrink-quality
  :parent performance-regressions)

(defun perf-shrink-quality (property minimal-p &key (cases 2000) (seeds 20))
  "Check PROPERTY under the seeds 0 below SEEDS.  Return the number of
runs whose minimal values satisfy MINIMAL-P, the greatest number of shrink
attempts, and the list of the other results."
  (let ((minimal 0) (attempts 0) (others '()))
    (dotimes (seed seeds)
      (let* ((result (quiet-check property :seed seed :cases cases))
             (failure (tc:result-failure result)))
        (cond ((null failure) (push :passed others))
              (t
               (setf attempts (max attempts
                                   (tc:failure-shrink-attempts failure)))
               (let ((values (minimal-values result)))
                 (if (apply minimal-p values)
                     (incf minimal)
                     (push values others)))))))
    (values minimal attempts others)))

(defmacro define-shrink-quality-test (name (&key floor ceiling (cases 2000))
                                      property lambda-list &body minimal-p)
  "Define a test that runs PROPERTY under 20 seeds and expects at least
FLOOR runs to shrink to values for which MINIMAL-P, a body over
LAMBDA-LIST, is true, each within CEILING attempts."
  `(define-test ,name
     :parent shrink-quality
     (multiple-value-bind (minimal attempts others)
         (perf-shrink-quality ,property (lambda ,lambda-list ,@minimal-p)
                              :cases ,cases)
       (true (>= minimal ,floor)
             "~D of 20 runs reached the minimum; the others gave ~S."
             minimal others)
       (true (<= attempts ,ceiling) "~D attempts." attempts))))

;; Measured over 100 seeds: 100 minimal, at most 12 attempts.  Needs the
;; elements of a collection sorted.
(define-shrink-quality-test a-list-that-is-not-a-palindrome-shrinks-to-0-1
    (:floor 20 :ceiling 60)
    (tc:for-all ((xs (gen:list (gen:integer))))
      (equal xs (reverse xs)))
    (xs)
  (equal xs '(0 1)))

;; Measured: 100 minimal, at most 27 attempts.  Needs adjacent inner
;; lists joined.
(define-shrink-quality-test nested-lists-shrink-to-one-list
    (:floor 20 :ceiling 120)
    (tc:for-all ((lists (gen:list (gen:list (gen:integer)))))
      (<= (reduce #'+ lists :key #'length) 10))
    (lists)
  (equal lists '((0 0 0 0 0 0 0 0 0 0 0))))

;; Measured: 100 minimal, at most 84 attempts.
(define-shrink-quality-test a-large-union-shrinks-to-one-list-of-five
    (:floor 20 :ceiling 300)
    (tc:for-all ((lists (gen:list (gen:list (gen:integer)))))
      (< (length (remove-duplicates (apply #'append lists))) 5))
    (lists)
  (and (= 1 (length lists))
       (equal '(-2 -1 0 1 2) (sort (copy-list (first lists)) #'<))))

;; Measured: 100 minimal, at most 80 attempts.  Needs two choices lowered
;; together.
(define-shrink-quality-test two-numbers-that-must-stay-close-shrink-together
    (:floor 20 :ceiling 300 :cases 300000)
    (tc:for-all ((x (gen:integer 1 10000))
                 (y (gen:integer 1 10000)))
      (or (< x 10) (not (<= 1 (abs (- x y)) 4))))
    (x y)
  (and (= x 10) (= y 6)))

;; Measured: 100 minimal, at most 60 attempts.
(define-shrink-quality-test two-numbers-that-must-stay-equal-shrink-together
    (:floor 20 :ceiling 250 :cases 300000)
    (tc:for-all ((x (gen:integer 1 10000))
                 (y (gen:integer 1 10000)))
      (or (< x 10) (/= x y)))
    (x y)
  (and (= x 10) (= y 10)))

(defun perf-int16-sum (integers)
  "The sum of INTEGERS in 16-bit arithmetic with wraparound."
  (let ((sum 0))
    (dolist (integer integers sum)
      (setf sum (- (mod (+ sum integer 32768) 65536) 32768)))))

;; Measured: 100 minimal, at most 138 attempts.  Needs redistribution
;; between elements of different lists.
(define-shrink-quality-test five-bounded-lists-shrink-to-two-elements
    (:floor 20 :ceiling 500)
    (let ((bounded (gen:such-that
                    (lambda (xs) (< (perf-int16-sum xs) 256))
                    (gen:list (gen:integer -32768 32767) :max-length 10))))
      (tc:for-all ((a bounded) (b bounded) (c bounded) (d bounded) (e bounded))
        (< (perf-int16-sum (append a b c d e)) (* 5 256))))
    (&rest lists)
  (and (equal '(-32768 -1) (sort (copy-list (apply #'append lists)) #'<))
       (every (lambda (list) (<= (length list) 1)) lists)))

(defun perf-divides-by-zero-p (expression)
  "True when evaluating EXPRESSION, an integer or a list (+ a b) or
\(/ a b), divides by zero."
  (labels ((value (expression)
             (if (consp expression)
                 (let ((left (value (second expression)))
                       (right (value (third expression))))
                   (cond ((eq '+ (first expression)) (+ left right))
                         ;; Said here and not left to TRUNCATE: where the
                         ;; hardware divides by zero without a trap, as on
                         ;; ARM, ECL returns a quotient.
                         ((zerop right)
                          (error 'division-by-zero
                                 :operation 'truncate
                                 :operands (list left right)))
                         (t (truncate left right))))
                 expression)))
    (handler-case (progn (value expression) nil)
      (division-by-zero () t))))

(defun perf-literal-zero-divisor-p (expression)
  "True when EXPRESSION divides by the literal 0 somewhere."
  (and (consp expression)
       (or (and (eq '/ (first expression)) (eql 0 (third expression)))
           (perf-literal-zero-divisor-p (second expression))
           (perf-literal-zero-divisor-p (third expression)))))

;; Measured: 99 of 100 minimal, at most 71 attempts.  Needs an alternative
;; replaced by a simpler one of another length, and a node by its subtree.
(define-shrink-quality-test a-division-by-zero-shrinks-to-three-operations
    (:floor 18 :ceiling 300)
    (tc:for-all ((expression
                  (gen:such-that
                   (lambda (expression)
                     (not (perf-literal-zero-divisor-p expression)))
                   (gen:recursive
                    (gen:integer)
                    (lambda (inner)
                      (gen:let ((operator (gen:element #(+ /)))
                                (left inner)
                                (right inner))
                        (list operator left right)))))))
      (not (perf-divides-by-zero-p expression)))
    (expression)
  (equal expression '(/ 0 (+ 0 0))))

;; Measured: 100 minimal, at most 91 attempts.
(define-shrink-quality-test a-length-prefix-shrinks-with-its-list
    (:floor 20 :ceiling 300)
    (tc:for-all ((xs (gen:bind (gen:integer 1 100)
                               (lambda (length)
                                 (gen:list (gen:integer 0 1000)
                                           :length length)))))
      (< (reduce #'max xs) 900))
    (xs)
  (equal xs '(900)))

;; Measured: 100 minimal, at most 50 attempts (72 minimal before the pass
;; that deletes an element and renumbers the others).  Each element is an
;; index into the list, and the property says that no two positions point
;; at each other.
(define-shrink-quality-test a-list-of-indices-shrinks-by-renumbering
    (:floor 20 :ceiling 200)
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

;; The same pass on another collection of positions: the successor of
;; each node of a graph.  The property says that no node comes back to
;; itself after exactly three steps unless it is its own successor; the
;; smallest counterexample is the cycle of three nodes.  Without
;; renumbering, a cycle through high-numbered nodes keeps every node below
;; them.
(define-shrink-quality-test a-cycle-in-a-successor-list-shrinks-to-three-nodes
    (:floor 18 :ceiling 400)
    (tc:for-all ((successors
                  (gen:such-that
                   (lambda (xs)
                     (let ((length (length xs)))
                       (every (lambda (x) (< x length)) xs)))
                   (gen:list (gen:integer 0 11) :min-length 3))))
      (flet ((next (node)
               (nth node successors)))
        (loop for node below (length successors)
              never (and (/= node (next node))
                         (= node (next (next (next node))))))))
    (successors)
  (and (= 3 (length successors))
       (equal '(0 1 2) (sort (copy-list successors) #'<))))
