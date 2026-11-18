;;;; self.lisp --- the library tested with its own properties (plan 8)

(in-package #:test.check.tests)

(define-test self-properties)

(defun generator-under-test ()
  "A generator of generators with the predicates their values may fail:
pairs (generator . threshold-function)."
  (gen:element
   (list (gen:integer)
         (gen:integer -40 70)
         (gen:list (gen:integer 0 50))
         (gen:tuple (gen:natural) (gen:list (gen:boolean)))
         (gen:string :element (gen:character :alpha))
         (gen:vector (gen:integer -5 5) :max-length 6)
         (gen:one-of (gen:natural) (gen:list (gen:natural))))))

(defun weight (value)
  "A number that grows with the size and the magnitudes of VALUE."
  (etypecase value
    (integer (abs value))
    (null 0)
    ((eql t) 1)
    (character 1)
    (string (length value))
    (cons (+ 1 (weight (car value)) (weight (cdr value))))
    (vector (reduce #'+ value :key #'weight :initial-value (length value)))))

(tc:defproperty choice-buffers-round-trip
    ((generator (generator-under-test))
     (seed (gen:integer 0 1000000))
     (size (gen:integer 0 60)))
  "What a generator recorded replays to the same value and the same
choices."
  (let ((source (tc::make-source)))
    (tc::seed-rng (tc::source-rng source) seed)
    (let* ((value (gen:draw generator source size))
           (recorded (tc:source-choices source)))
      (multiple-value-bind (replayed canonical spans status)
          (tc:replay-generator generator recorded size)
        (declare (ignore spans))
        (tc:is (eq status :ok))
        (tc:is (equalp value replayed))
        (tc:is (equalp recorded canonical))))))

(tc:defproperty canonical-buffers-are-fixed-points
    ((generator (generator-under-test))
     (choices (gen:list (gen:integer 0 300) :max-length 30))
     (size (gen:integer 0 60)))
  "Replaying any vector gives a canonical vector that replays to itself
and to the same value."
  (multiple-value-bind (value canonical)
      (tc:replay-generator generator (apply #'tc:choices choices) size)
    (multiple-value-bind (again canonical-again)
        (tc:replay-generator generator canonical size)
      (tc:is (equalp value again))
      (tc:is (equalp canonical canonical-again)))))

(tc:defproperty the-shrinker-keeps-the-failure
    ((generator (generator-under-test))
     (threshold (gen:integer 1 25))
     (seed (gen:integer 0 100000)))
  "The shrinker never returns a passing case, and never one that is
larger than the case it was given."
  (let* ((runs '())
         (property (tc:for-all ((value generator))
                     (let ((passes (< (weight value) threshold)))
                       (push (cons value passes) runs)
                       passes)))
         (result (tc:check property :seed seed :cases 60 :max-size 60
                                    :reporter nil :database :off))
         (failure (tc:result-failure result)))
    (when failure
      (let ((minimal (svref (tc:observation-values
                             (tc:failure-minimal-observation failure))
                            0))
            (original (svref (tc:observation-values
                              (tc:failure-original-observation failure))
                             0)))
        ;; The minimal case fails.
        (tc:is (>= (weight minimal) threshold))
        (tc:is (eq :falsified (tc:failure-class failure)))
        ;; It is not larger than the original in the case order, and its
        ;; choice vector is no longer.
        (tc:is (not (tc:test-case< (tc:failure-original-case failure)
                                   (tc:failure-minimal-case failure))))
        (tc:is (<= (length (tc:test-case-choices
                            (tc:failure-minimal-case failure)))
                   (length (tc:test-case-choices
                            (tc:failure-original-case failure)))))
        (tc:is (>= (weight original) threshold))))
    t))

(tc:defproperty lowering-a-choice-never-raises-an-integer
    ((low (gen:integer -200 200))
     (width (gen:integer 0 400))
     (choice (gen:integer 1 900)))
  "In every integer range, a lower choice gives a value no further from
the bound nearest zero."
  (let* ((generator (gen:integer low (+ low width)))
         (nearest (cond ((> low 0) low)
                        ((< (+ low width) 0) (+ low width))
                        (t 0))))
    (flet ((distance (choice)
             (abs (- (tc:replay-generator generator (tc:choices choice) 0)
                     nearest))))
      (tc:is (<= (distance (1- choice)) (distance choice))))))

(define-test the-library-passes-its-own-properties
  :parent self-properties
  (dolist (name '(choice-buffers-round-trip canonical-buffers-are-fixed-points
                  lowering-a-choice-never-raises-an-integer))
    (let ((result (quiet-check name :cases 300)))
      (true (tc:result-passed-p result) "~A~%~A" name (report-text result))))
  (let ((result (quiet-check 'the-shrinker-keeps-the-failure :cases 150)))
    (true (tc:result-passed-p result) "~A" (report-text result))))
