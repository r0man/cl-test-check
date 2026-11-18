;;;; shrink.lisp --- tests of shrinking (plan 4.5)

(in-package #:test.check.tests)

(define-test shrinking)

(defun shrunk (bindings-property &rest arguments)
  "The minimal values of the failure of BINDINGS-PROPERTY."
  (minimal-values (apply #'quiet-check bindings-property arguments)))

(define-test a-list-with-a-large-element-shrinks-to-one-element
  :parent shrinking
  (dolist (seed '(1 2 3 4 5))
    (p:is equal '((10))
          (shrunk (tc:for-all ((xs (gen:list (gen:integer))))
                    (every (lambda (x) (< x 10)) xs))
                  :seed seed))))

(define-test integers-shrink-to-the-boundary-from-any-start
  :parent shrinking
  ;; Fails for every integer >= 10: the minimum is 10.  Fails for every
  ;; integer <= -10: the minimum is -10, although its choice is odd and a
  ;; plain binary search on the choice would hop between signs.
  (dolist (seed '(1 2 3 4 5 6 7 8))
    (p:is equal '(10)
          (shrunk (tc:for-all ((x (gen:integer))) (< x 10))
                  :seed seed :cases 1000 :max-size 1000))
    (p:is equal '(-10)
          (shrunk (tc:for-all ((x (gen:integer))) (> x -10))
                  :seed seed :cases 1000 :max-size 1000))
    (p:is equal '(-10)
          (shrunk (tc:for-all ((x (gen:integer -5000 77))) (> x -10))
                  :seed seed :cases 1000))
    (p:is equal '(10)
          (shrunk (tc:for-all ((x (gen:integer -5 5000))) (< x 10))
                  :seed seed :cases 1000))))

(define-test every-starting-value-shrinks-to-the-boundary
  :parent shrinking
  ;; "From any starting value": replay each failing start and shrink it.
  (flet ((minimum (property start)
           (let ((run (tc::make-property-run property)))
             (tc::replay-case run 1000
                              (tc::make-test-case (tc:choices start) (vector)))
             (let ((shrinker (tc::shrink
                              run 1000
                              (tc::source-test-case (tc::run-source run))
                              (tc::failing-observation run))))
               (svref (tc:observation-values
                       (tc::shrinker-observation shrinker))
                      0)))))
    (let ((above (tc:for-all ((x (gen:integer))) (< x 10)))
          (below (tc:for-all ((x (gen:integer))) (> x -10))))
      ;; Choice 2m is +m and 2m+1 is -m.
      (true (loop for magnitude from 10 to 400
                  always (= 10 (minimum above (* 2 magnitude)))))
      (true (loop for magnitude from 10 to 400
                  always (= -10 (minimum below (1+ (* 2 magnitude)))))))))

(define-test a-sign-is-dropped-when-it-does-not-matter
  :parent shrinking
  (p:is equal '(10)
        (shrunk (tc:for-all ((x (gen:integer))) (< (abs x) 10))
                :seed 3 :cases 1000)))

(define-test classic-minima
  :parent shrinking
  (p:is equal '((0 0))
        (shrunk (tc:for-all ((xs (gen:list (gen:integer))))
                  (equal xs (remove-duplicates xs)))
                :seed 1 :cases 1000))
  (p:is equal '("aaa")
        (shrunk (tc:for-all ((s (gen:string))) (< (length s) 3)) :seed 1))
  (p:is equal '((0 0 0))
        (shrunk (tc:for-all ((xs (gen:list (gen:integer)))) (< (length xs) 3))
                :seed 1))
  (p:is equal '(3 2)
        (shrunk (tc:for-all ((x (gen:integer 0 100)) (y (gen:integer 0 100)))
                  (not (and (>= x 3) (>= y 2))))
                :seed 1 :cases 2000))
  ;; Reordering: the elements come out sorted when order does not matter.
  (p:is equal '((1 2 3))
        (shrunk (tc:for-all ((xs (gen:list (gen:integer 0 9))))
                  (not (subsetp '(1 2 3) xs)))
                :seed 1 :cases 5000))
  ;; Redistribution: a sum is moved into one element.  Neither element
  ;; can be lowered alone once the sum is 100, and the second cannot be 0.
  (dolist (seed '(1 2 3 4 5 6 7 8))
    (p:is equal '((0 100))
          (shrunk (tc:for-all ((xs (gen:list (gen:integer 0 1000) :length 2)))
                    (not (and (>= (reduce #'+ xs) 100)
                              (plusp (second xs)))))
                  :seed seed))))

(define-test dependent-bindings-shrink-together
  :parent shrinking
  ;; A later generator form uses an earlier binding.
  (p:is equal '(2 (2 2 2))
        (shrunk (tc:for-all ((n (gen:integer 0 10))
                             (xs (gen:list (gen:integer n 20))))
                  (not (and (>= n 2) (>= (length xs) 3))))
                :seed 2 :cases 2000)))

(define-test a-length-prefix-shrinks-with-its-elements
  :parent shrinking
  ;; Pass 4: lower the count and delete the element after it.
  (p:is equal '((1 (5)))
        (shrunk (tc:for-all ((v (gen:let ((n (gen:integer 0 8))
                                          (xs (gen:list (gen:integer 0 9)
                                                        :length n)))
                                  (list n xs))))
                  (not (member 5 (second v))))
                :seed 1 :cases 2000)))

(define-test two-failures-are-kept-apart
  :parent shrinking
  ;; D18: the first failure shrinks to its own minimum; the other is
  ;; listed as a secondary failure and is never mistaken for the first.
  (let* ((property (tc:for-all ((xs (gen:list (gen:integer 0 100))))
                     (tc:is (< (length xs) 4))
                     (when (find-if (lambda (x) (>= x 90)) xs)
                       (error 'test-condition))))
         (results (loop for seed from 1 to 40
                        collect (quiet-check property :seed seed :cases 300)))
         (falsified (find :falsified results :key #'failure-class-of))
         (signalled (find :signalled results :key #'failure-class-of))
         (with-secondary (find-if (lambda (result)
                                    (tc:failure-secondary-failures
                                     (tc:result-failure result)))
                                  results)))
    ;; Whichever failure a run met first, it shrank to that failure's own
    ;; minimum.
    (true falsified)
    (true signalled)
    (dolist (result results)
      (ecase (failure-class-of result)
        (:falsified (p:is equal '((0 0 0 0)) (minimal-values result)))
        (:signalled (p:is equal '((90)) (minimal-values result)))))
    ;; The other failure was met on the way and is reported as secondary.
    (true with-secondary)
    (let* ((failure (tc:result-failure with-secondary))
           (secondary (first (tc:failure-secondary-failures failure))))
      (true (not (equal (tc:failure-signature failure)
                        (tc:secondary-failure-signature secondary))))
      (true (typep (tc:secondary-failure-case secondary) 'tc:test-case))
      (true (tc:observation-signature
             (tc:secondary-failure-observation secondary)))
      (true (contains-p "Shrinking also met another failure"
                        (report-text with-secondary))))))

(define-test at-most-eight-secondary-failures-are-held
  :parent shrinking
  (let* ((result (quiet-check
                  (tc:for-all ((xs (gen:list (gen:integer 0 1000))))
                    ;; A different assertion detail for almost every case.
                    (tc:record-assertion (< (length xs) 2)
                                         :form '(short xs)
                                         :detail (list :sum (mod (reduce #'+ xs)
                                                                 50)))
                    nil)
                  :seed 1 :max-size 60))
         (failure (tc:result-failure result)))
    (p:is = 8 (length (tc:failure-secondary-failures failure)))
    ;; The case kept its own signature all the way.
    (p:is equal (tc:observation-signature
                 (tc:failure-original-observation failure))
          (tc:observation-signature (tc:failure-minimal-observation failure)))))

(define-test budgets-end-shrinking
  :parent shrinking
  (let ((property (tc:for-all ((xs (gen:list (gen:integer 0 1000)
                                             :min-length 50)))
                    (< (reduce #'+ xs) 1000))))
    (let ((failure (tc:result-failure
                    (quiet-check property :seed 1 :shrink-attempts 20))))
      (p:is eq :attempts (tc:failure-shrink-stopped-by failure))
      (p:is = 20 (tc:failure-shrink-attempts failure))
      (true (contains-p "budget of attempts"
                        (report-text failure))))
    (let ((failure (tc:result-failure
                    (quiet-check property :seed 1 :shrink-seconds 0))))
      (p:is eq :time (tc:failure-shrink-stopped-by failure)))
    (let ((failure (tc:result-failure
                    (quiet-check property :seed 1 :shrink nil))))
      (p:is = 0 (tc:failure-shrink-attempts failure))
      (p:is equalp
            (tc:test-case-choices (tc:failure-original-case failure))
            (tc:test-case-choices (tc:failure-minimal-case failure))))))

(define-test the-minimal-case-is-never-larger-than-the-original
  :parent shrinking
  (dolist (seed '(1 2 3 4 5 6))
    (let ((failure (tc:result-failure
                    (quiet-check
                     (tc:for-all ((xs (gen:list (gen:tuple (gen:integer)
                                                           (gen:string)))))
                       (< (length (remove-if-not #'plusp xs :key #'first)) 2))
                     :seed seed))))
      (false (tc:test-case< (tc:failure-original-case failure)
                            (tc:failure-minimal-case failure))))))

;;; Regressions from the review of the core

(define-test a-hash-collision-never-suppresses-a-candidate
  :parent shrinking
  ;; H4: the pinned value is a vector, and every vector of one length has
  ;; the same SXHASH.  The candidates must all be run.
  (let* ((generator (gen:make-generator
                     (lambda (source size)
                       (tc:pin source 'box
                               (lambda (child)
                                 (vector :box (gen:draw (gen:integer 0 100)
                                                        child size)))))))
         (result
           (progn
             (defmethod tc:pinned-value-less-p ((a vector) (b vector))
               (< (aref a 1) (aref b 1)))
             (defmethod tc:shrink-pinned-value ((box vector) try)
               (loop while (plusp (aref box 1))
                     do (let ((smaller (vector :box (1- (aref box 1)))))
                          (unless (setf box (funcall try smaller))
                            (return)))))
             (unwind-protect
                  (quiet-check (tc:for-all ((box generator))
                                 (tc:is (< (aref box 1) 5)))
                               :seed 1)
               (remove-method #'tc:pinned-value-less-p
                              (find-method #'tc:pinned-value-less-p '()
                                           (list (find-class 'vector)
                                                 (find-class 'vector))))
               (remove-method #'tc:shrink-pinned-value
                              (find-method #'tc:shrink-pinned-value '()
                                           (list (find-class 'vector)
                                                 (find-class t))))))))
    (p:is equalp '(#(:box 5)) (minimal-values result)))
  ;; The cache itself: equal hashes are not enough to count as tried.
  (let* ((run (tc::make-property-run (tc:for-all ((x (gen:integer))) x)))
         (case (tc::make-test-case (tc:choices 1) (vector)))
         (shrinker (tc::make-shrinker
                    :run run :best case
                    :observation (tc::make-observation))))
    (false (tc::tried-p shrinker (tc:choices 1 2 3) 3 (vector) 42))
    (false (tc::tried-p shrinker (tc:choices 1 2 4) 3 (vector) 42))
    (true (tc::tried-p shrinker (tc:choices 1 2 4) 3 (vector) 42))
    (false (tc::tried-p shrinker (tc:choices 1 2 4 9) 3
                        (vector (tc::make-pin-entry 'a (list 1 2))) 42))
    (true (tc::tried-p shrinker (tc:choices 1 2 4)  3
                       (vector (tc::make-pin-entry 'a (list 1 2))) 42))
    (false (tc::tried-p shrinker (tc:choices 1 2 4)  3
                        (vector (tc::make-pin-entry 'a (list 1 3))) 42))
    ;; It stays within its bound of choices.
    (dotimes (i 3000)
      (tc::tried-p shrinker (tc::make-choices 1000) 1000 (vector) i))
    (true (<= (tc::shrinker-tried-words shrinker) tc::+tried-cache-words+))
    (true (<= (reduce #'+ (remove nil (tc::shrinker-tried shrinker))
                      :key (lambda (held)
                             (length (tc::tried-case-choices held))))
              tc::+tried-cache-words+))))

(define-test the-default-pin-hash-and-equality-cover-the-whole-value
  :parent shrinking
  (true (/= (tc:pinned-value-hash #(1 2 3)) (tc:pinned-value-hash #(1 2 4))))
  (true (/= (tc:pinned-value-hash '(1 2 3 4 5 6 7 8 9 10 11 12))
            (tc:pinned-value-hash '(1 2 3 4 5 6 7 8 9 10 11 99))))
  (p:is = (tc:pinned-value-hash (list 1 "a" #(:b)))
        (tc:pinned-value-hash (list 1 "a" #(:b))))
  (true (tc:pinned-value-equal (list 1 "a" #(:b)) (list 1 "a" #(:b))))
  (false (tc:pinned-value-equal "a" "A"))
  (false (tc:pinned-value-equal #(1 2 3) #(1 2 4)))
  ;; Objects that are not plain data are equal only to themselves.
  (let ((object (make-opaque-thing)))
    (true (tc:pinned-value-equal object object))
    (false (tc:pinned-value-equal object (make-opaque-thing)))))

(defstruct opaque-thing)

(define-test no-shrink-holds-against-every-pass
  :parent shrinking
  ;; M1: lowering the count before a NO-SHRINK list must not delete its
  ;; elements.
  (dotimes (seed 40)
    (let* ((result (quiet-check
                    (tc:for-all ((v (gen:tuple
                                     (gen:integer 0 100)
                                     (gen:no-shrink
                                      (gen:list (gen:integer 0 100))))))
                      (let ((x (first v)) (xs (second v)))
                        (not (and xs (evenp (+ x (length xs)))))))
                    :seed seed))
           (failure (tc:result-failure result)))
      (p:is equal
            (second (svref (tc:observation-values
                            (tc:failure-original-observation failure))
                           0))
            (second (first (minimal-values result)))))))

(define-test wide-integers-shrink-across-limbs
  :parent shrinking
  ;; M4: the minimum needs a borrow from one limb into the next.
  (flet ((minimum (generator predicate)
           (first (minimal-values
                   (quiet-check (tc:for-all ((x generator))
                                  (funcall predicate x))
                                :seed 1 :cases 2000)))))
    (p:is = (- (expt 2 64))
          (minimum (gen:of-type '(signed-byte 128))
                   (lambda (x) (> x (- (expt 2 64))))))
    (p:is = (- (expt 2 70))
          (minimum (gen:integer (- (ash 1 200)) (ash 1 130))
                   (lambda (x) (> x (- (expt 2 70))))))
    (p:is = (- (* 3 (expt 2 64)) 5)
          (minimum (gen:of-type '(unsigned-byte 128))
                   (lambda (x) (< x (- (* 3 (expt 2 64)) 5)))))))

(define-test a-budget-of-nil-is-no-limit
  :parent shrinking
  ;; L7
  (let ((failure (tc:result-failure
                  (quiet-check (tc:for-all ((x (gen:integer))) (< x 10))
                               :shrink-seconds nil :shrink-attempts nil))))
    (p:is equal '(10)
          (coerce (tc:observation-values
                   (tc:failure-minimal-observation failure))
                  'list))
    (false (tc:failure-shrink-stopped-by failure))))

(define-test a-vanished-choice-ends-its-minimisation
  :parent shrinking
  ;; L9: with generation that is not a function of the choices alone, an
  ;; accepted vector can be shorter than the candidate.
  (let ((target (tc::make-target (tc:choices 5) (tc::make-empty-spans)
                                 (lambda (scratch length)
                                   (declare (ignore scratch length))
                                   nil))))
    (false (tc::minimize-magnitude target 3 0))
    (false (tc::minimize-magnitude target 3 1))))

;;; Hooks for the parallel runner

(define-test a-no-shrink-failure-in-an-attempt-ends-shrinking-and-the-run
  :parent shrinking
  ;; A failure that must not be shrunk, met in a shrink attempt (as a
  ;; branch timeout that leaves a thread behind is): nothing runs after
  ;; it, neither a further attempt nor the replay for the report.
  (let* ((attempts 0)
         (after 0)
         (stopped nil)
         (result
           (quiet-check
            (tc:for-all ((xs (gen:list (gen:integer 0 100))))
              (when stopped
                (incf after))
              (when (and (tc:shrinking-p) (= 3 (incf attempts)))
                (setf stopped t)
                (tc:record-assertion nil :form '(branch-finished)
                                         :failure-class :timeout
                                         :no-shrink t))
              (tc:is (< (length xs) 5)))
            :seed 1))
         (failure (tc:result-failure result)))
    (true stopped)
    (p:is = 0 after)
    (p:is eq :falsified (tc:failure-class failure))
    (p:is eq :no-shrink (tc:failure-shrink-stopped-by failure))
    (p:is = 3 (tc:failure-shrink-attempts failure))
    ;; The attempt is kept, with its observation, as a secondary failure.
    (p:is equal '((:timeout "(TEST.CHECK.TESTS::BRANCH-FINISHED)"))
          (mapcar #'tc:secondary-failure-signature
                  (tc:failure-secondary-failures failure)))
    (true (contains-p "could not be shrunk safely" (report-text result)))))

(define-test a-no-shrink-failure-ends-the-replay-of-saved-entries
  :parent shrinking
  (with-temporary-database ()
    (let ((runs 0) (unsafe nil))
      (tc::register-property
       (tc::make-property
        :name 'unsafe-property :binding-names '(x)
        :generators-function (lambda () (vector (gen:integer)))
        :function (lambda (source size generators values)
                    (let ((x (setf (svref values 0)
                                   (gen:draw (svref generators 0)
                                             source size))))
                      (incf runs)
                      (if unsafe
                          (tc:record-assertion nil :form '(stuck) :no-shrink t)
                          (tc:is (< (abs x) 10)))))
        :result-mode :never))
      ;; Two entries: one for 10 and one for -10.
      (let ((property (tc:find-property 'unsafe-property)))
        (tc:check 'unsafe-property :reporter nil :seed 1)
        (let ((entry (first (tc::read-entries property))))
          (tc::save-entries
           property
           (list entry
                 (tc::make-entry :signature (tc::entry-signature entry)
                                 :case-seed (tc::entry-case-seed entry)
                                 :size (tc::entry-size entry)
                                 :choices '(21) :values '("-10") :pins '()))))
        (p:is equal '(:fails :fails)
              (tc:result-entry-statuses
               (tc:recheck 'unsafe-property :reporter nil
                                            :database :read-only)))
        (setf unsafe t runs 0)
        (dolist (result (list (tc:recheck 'unsafe-property
                                          :reporter nil :database :read-only)
                              (tc:check 'unsafe-property
                                        :reporter nil :database :read-only)))
          (p:is equal '(:changed) (tc:result-entry-statuses result))
          (p:is = 1 (length (tc:result-failures result))))
        (p:is = 2 runs)))))

(define-test the-signature-under-investigation-is-known-to-the-body
  :parent shrinking
  (let* ((seen '())
         (property (tc:for-all ((x (gen:integer)))
                     (push (list (and (tc:shrinking-p) t)
                                 (tc:shrinking-signature))
                           seen)
                     (tc:is (< x 10))))
         (wanted '(:falsified
                   "(TEST.CHECK:IS (COMMON-LISP:< TEST.CHECK.TESTS::X 10))")))
    (false (tc:shrinking-signature))
    (let ((result (handler-bind ((tc:property-failed #'tc:shrink-more))
                    (quiet-check property :seed 1 :shrink-attempts 2))))
      (p:is equal wanted (tc:failure-signature (tc:result-failure result)))
      ;; Fresh cases expect nothing; every attempt of the shrinker does,
      ;; also under SHRINK-MORE; so does the run for the report.
      (true (member '(nil nil) seen :test #'equal))
      (true (member (list t wanted) seen :test #'equal))
      (true (member (list nil wanted) seen :test #'equal))
      (false (find-if (lambda (entry)
                        (and (first entry)
                             (not (equal wanted (second entry)))))
                      seen))
      (true (> (count (list t wanted) seen :test #'equal) 3)))
    ;; DEBUG-MINIMAL runs the minimal case expecting its signature.
    (setf seen '())
    (with-debugger-hook (#'continue)
      (handler-bind ((tc:property-failed
                       (lambda (condition)
                         (setf seen '())
                         (tc:debug-minimal condition))))
        (quiet-check property :seed 1)))
    (p:is equal (list (list nil wanted)) seen)
    (false (tc:shrinking-signature))))
