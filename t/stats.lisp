;;;; stats.lisp --- tests of classify, collect and cover (plan 4.4)

(in-package #:test.check.tests)

(define-test statistics)

(define-test labels-and-values-are-counted
  :parent statistics
  (let* ((result (quiet-check (tc:for-all ((x (gen:integer 0 9)))
                                (tc:classify (evenp x) "even")
                                (tc:classify (> x 100) "huge")
                                (tc:collect (if (< x 5) :low :high))
                                t)
                              :cases 200 :seed 1))
         (statistics (tc:result-statistics result))
         (labels (getf statistics :labels))
         (values (getf statistics :values)))
    (p:is = 200 (getf statistics :cases))
    (true (< 60 (cdr (assoc "even" labels :test #'equal)) 140))
    (false (assoc "huge" labels :test #'equal))
    (p:is = 200 (+ (cdr (assoc :low values)) (cdr (assoc :high values))))
    (true (contains-p "% even" (report-text result)))
    (true (contains-p "% :LOW" (report-text result)))))

(define-test rejected-cases-and-shrink-attempts-are-not-counted
  :parent statistics
  (let ((result (quiet-check (tc:for-all ((x (gen:integer)))
                               (tc:collect :seen)
                               (tc:assume (evenp x))
                               t)
                             :cases 40)))
    (p:is equal '((:seen . 40)) (getf (tc:result-statistics result) :values))))

(define-test cover-fails-an-under-represented-class
  :parent statistics
  (let* ((result (quiet-check (tc:for-all ((x (gen:integer 0 99)))
                                (tc:cover 50 (< x 10) "small")
                                t)
                              :cases 200))
         (failure (tc:result-failure result)))
    (p:is eq :insufficient-coverage (tc:failure-class failure))
    (true (contains-p "insufficient coverage" (report-text result)))
    (true (contains-p "small" (report-text result))))
  (true (tc:result-passed-p
         (quiet-check (tc:for-all ((x (gen:integer 0 99)))
                        (tc:cover 5 (< x 50) "lower half")
                        t)
                      :cases 200))))
