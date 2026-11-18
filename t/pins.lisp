;;;; pins.lisp --- tests of the pinned-value protocol (plan 4.2)
;;;;
;;;; The fixture is a BAG: a list of small integers that a generator pins.
;;;; It implements the whole protocol the stateful layer codes against.

(in-package #:test.check.tests)

(define-test pins)

(defstruct (bag (:constructor make-bag (items &optional choices)))
  "A pinned list of integers with the choices that generated it."
  (items '() :type list)
  (choices nil))

(defvar *bag-generations* 0
  "How often the bag generator has generated, rather than replayed.")

(defvar *bag-validations* '()
  "The contexts `tc:validate-pinned-value` was called with.")

(defun bag-generator (&key limit (label 'bag))
  "A generator of pinned bags.  With LIMIT, no item is above it; LIMIT is
also the validation context, and items above it are dropped when a replay
reaches the pin."
  (let ((items (gen:list (gen:integer 0 (or limit 100)))))
    (gen:make-generator
     (lambda (source size)
       (tc:pin source label
               (lambda (child)
                 (incf *bag-generations*)
                 (let ((items (gen:draw items child size)))
                   (make-bag items (tc:source-choices child))))
               :context limit)))))

(defmethod tc:validate-pinned-value ((bag bag) limit)
  (push limit *bag-validations*)
  (if (and limit (some (lambda (item) (> item limit)) (bag-items bag)))
      (make-bag (remove-if (lambda (item) (> item limit)) (bag-items bag)))
      bag))

(defmethod tc:shrink-pinned-value ((bag bag) try)
  ;; Delete items one at a time, then lower each.
  (let ((current bag) (index 0))
    (loop while (< index (length (bag-items current)))
          do (let ((accepted
                     (funcall try (make-bag
                                   (append (subseq (bag-items current) 0 index)
                                           (nthcdr (1+ index)
                                                   (bag-items current)))))))
               (if accepted
                   (setf current accepted)
                   (incf index))))
    (dotimes (index (length (bag-items current)))
      (loop
        (let ((item (nth index (bag-items current))))
          (when (or (null item) (zerop item))
            (return))
          (let* ((items (copy-list (bag-items current)))
                 (accepted (progn (decf (nth index items))
                                  (funcall try (make-bag items)))))
            (if accepted
                (setf current accepted)
                (return))))))))

(defmethod tc:pinned-value-less-p ((a bag) (b bag))
  (let ((x (bag-items a)) (y (bag-items b)))
    (or (< (length x) (length y))
        (and (= (length x) (length y))
             (loop for i in x
                   for j in y
                   do (cond ((< i j) (return t))
                            ((> i j) (return nil))))))))

(defmethod tc:pinned-value-hash ((bag bag))
  (sxhash (bag-items bag)))

(defmethod tc:print-pinned-value ((bag bag) stream)
  (format stream "#<bag~{ ~D~}>" (bag-items bag)))

(defmethod tc:pinned-value-data-form ((bag bag))
  (values (list :bag (bag-items bag)) t))

(defmethod tc:load-pinned-value ((label (eql 'bag)) form context)
  (declare (ignore context))
  (unless (and (consp form) (eq :bag (first form))
               (every #'integerp (second form)))
    (error 'tc:stale-entry :reason "the bag"))
  (make-bag (second form)))

(defun minimal-bag (result)
  "The items of the first pinned value of RESULT's minimal case."
  (bag-items
   (tc:pin-entry-value
    (svref (tc:test-case-pins
            (tc:failure-minimal-case (tc:result-failure result)))
           0))))

(define-test a-pinned-value-is-stored-beside-the-buffer
  :parent pins
  (let* ((result (quiet-check (tc:for-all ((n (gen:integer 0 5))
                                           (bag (bag-generator)))
                                (declare (ignorable n))
                                (tc:is (< (length (bag-items bag)) 2)))
                              :seed 1))
         (failure (tc:result-failure result))
         (original (tc:failure-original-case failure)))
    (p:is eq :falsified (tc:failure-class failure))
    ;; The choices made for the bag are in the bag, not in the buffer:
    ;; the case drew one choice, for N.
    (p:is = 1 (length (tc:test-case-choices original)))
    (p:is = 1 (length (tc:test-case-pins original)))
    (p:is eq 'bag (tc:pin-entry-label (svref (tc:test-case-pins original) 0)))
    (true (plusp (length (bag-choices
                          (tc:pin-entry-value
                           (svref (tc:test-case-pins original) 0))))))))

(define-test the-shrink-passes-of-a-pinned-value-run
  :parent pins
  ;; Fails when the bag holds two items of at least 10: the bag's own
  ;; passes must delete the rest and lower these two.
  (let ((result (quiet-check
                 (tc:for-all ((bag (bag-generator)))
                   (tc:is (< (count-if (lambda (item) (>= item 10))
                                       (bag-items bag))
                             2)))
                 :seed 3)))
    (p:is equal '(10 10) (minimal-bag result))
    (true (contains-p "#<bag 10 10>" (report-text result)))))

(define-test replay-returns-the-pinned-value-without-generating
  :parent pins
  (let* ((property (tc:for-all ((bag (bag-generator)))
                     (tc:is (null (bag-items bag)))))
         (result (quiet-check property :seed 5))
         (failure (tc:result-failure result))
         (run (tc::make-property-run property)))
    (setf *bag-generations* 0)
    (p:is eq :fail (tc::replay-case run (tc:failure-size failure)
                                    (tc:failure-minimal-case failure)))
    (p:is = 0 *bag-generations*)
    (p:is equal '(0) (minimal-bag result))))

(define-test a-pin-under-another-label-is-generated-afresh
  :parent pins
  ;; Replaying a case whose pin 0 carries another label discards the
  ;; stored value; the generator runs on an empty buffer and yields its
  ;; simplest value.
  (let* ((stored (tc::make-test-case
                  (tc:choices)
                  (vector (tc::make-pin-entry 'other (make-bag '(1 2 3))))))
         (seen nil)
         (property (tc:for-all ((bag (bag-generator)))
                     (setf seen (bag-items bag))
                     t))
         (run (tc::make-property-run property)))
    (setf *bag-generations* 0)
    (p:is eq :pass (tc::replay-case run 10 stored))
    (p:is = 1 *bag-generations*)
    (p:is equal '() seen)
    ;; Under the right label the stored value comes back.
    (p:is eq :pass (tc::replay-case
                    run 10
                    (tc::make-test-case
                     (tc:choices)
                     (vector (tc::make-pin-entry 'bag (make-bag '(1 2 3)))))))
    (p:is equal '(1 2 3) seen)))

(define-test validation-repairs-a-pin-after-earlier-choices-changed
  :parent pins
  ;; The bag may only hold items up to LIMIT, which is generated before
  ;; it.  When shrinking lowers LIMIT, validation drops the items that no
  ;; longer fit, before the property sees the case.
  (let* ((violations 0)
         (result
           (quiet-check
            (tc:for-all ((limit (gen:integer 0 100))
                         (bag (bag-generator :limit limit)))
              (when (some (lambda (item) (> item limit)) (bag-items bag))
                (incf violations))
              (tc:is (< (length (bag-items bag)) 3)))
            :seed 11 :cases 300)))
    (p:is = 0 violations)
    (p:is equal '(0 (0 0 0))
          (list (first (minimal-values result)) (minimal-bag result)))
    (true (member 0 *bag-validations*))))

(define-test cases-compare-by-buffer-then-by-pins
  :parent pins
  (flet ((a-case (choices &rest bags)
           (tc::make-test-case
            (apply #'tc:choices choices)
            (map 'vector (lambda (items)
                           (tc::make-pin-entry 'bag (make-bag items)))
                 bags))))
    (true (tc:test-case< (a-case '(1) '(9 9 9)) (a-case '(2) '())))
    (true (tc:test-case< (a-case '(1) '(1)) (a-case '(1) '(2))))
    (true (tc:test-case< (a-case '(1) '(5) '(1)) (a-case '(1) '(5) '(2))))
    (false (tc:test-case< (a-case '(1) '(2)) (a-case '(1) '(2))))
    (false (tc:test-case< (a-case '(1) '(1 1)) (a-case '(1) '(9))))))

(define-test try-without-the-smaller-rule-accepts-an-equal-case
  :parent pins
  ;; With :SMALLER NIL a candidate that is not smaller is run, and taken
  ;; when it fails: the hook for bringing a value back in sync.
  (let ((offered '()))
    (defmethod tc:shrink-pinned-value :around ((bag bag) try)
      (when (equal (bag-items bag) '(7))
        (push (list (funcall try (make-bag '(7)))
                    (and (funcall try (make-bag '(7)) :smaller nil) t))
              offered))
      (call-next-method))
    (unwind-protect
         (quiet-check (tc:for-all ((bag (bag-generator)))
                        (tc:is (not (member 7 (bag-items bag)))))
                      :seed 2 :cases 500)
      (remove-method #'tc:shrink-pinned-value
                     (find-method #'tc:shrink-pinned-value '(:around)
                                  (list (find-class 'bag) (find-class t)))))
    (true (member '(nil t) offered :test #'equal))))

(define-test a-pin-cannot-nest
  :parent pins
  (let ((nested (gen:make-generator
                 (lambda (source size)
                   (tc:pin source 'outer
                           (lambda (child)
                             (gen:draw (bag-generator) child size)))))))
    (p:fail (gen:generate nested))))

(define-test pinned-choices-are-shrunk-with-the-core-passes
  :parent pins
  ;; `shrink-choices` offers the passes of the core shrinker for a choice
  ;; vector kept elsewhere, as a pinned value keeps its own.
  (let* ((generator (gen:list (gen:integer 0 1000)))
         (start (loop for seed from 0
                      do (multiple-value-bind (value choices)
                             (let ((source (tc::make-source)))
                               (tc::seed-rng (tc::source-rng source) seed)
                               (values (gen:draw generator source 50)
                                       (tc:source-choices source)))
                           (when (find-if (lambda (x) (>= x 10)) value)
                             (return choices)))))
         (current start)
         (shrunk (tc:shrink-choices
                  start nil
                  (lambda (candidate)
                    (multiple-value-bind (value canonical spans status)
                        (tc:replay-generator generator candidate 50
                                             :record-spans t)
                      (when (and (eq status :ok)
                                 (find-if (lambda (x) (>= x 10)) value)
                                 (tc:choices< canonical current))
                        (setf current canonical)
                        (values canonical spans)))))))
    (p:is equal '(10) (tc:replay-generator generator shrunk 50))
    (p:is equalp shrunk current)))

;;; A failure while a pinned value is generated

(defun failing-pin-generator ()
  "A generator whose pinned value cannot be generated when the integer
it draws for it is 3 or more: a deterministic error in generation."
  (gen:make-generator
   (lambda (source size)
     (tc:pin source 'fragile
             (lambda (child)
               (let ((n (gen:draw (gen:integer 0 100) child size)))
                 (when (>= n 3)
                   (error 'test-condition))
                 (make-bag (list n))))))))

(define-test an-error-while-a-pin-is-generated-is-not-flaky
  :parent pins
  ;; The choices made for a pinned value are kept in the value, so a case
  ;; whose pinned value was never finished cannot be replayed from its
  ;; record.  It is reproduced from its seed instead, and a failing
  ;; generator must never read as a flaky property.
  (dolist (seed '(1 2 3 4 5))
    (let* ((result (quiet-check (tc:for-all ((x (gen:integer))
                                             (bag (failing-pin-generator)))
                                  (declare (ignorable x))
                                  (tc:is (bag-p bag)))
                                :seed seed))
           (failure (tc:result-failure result))
           (text (report-text result)))
      (p:is eq :signalled (tc:failure-class failure))
      (p:is equal '(:signalled test-condition) (tc:failure-signature failure))
      (p:is = 0 (tc:failure-shrink-attempts failure))
      (true (contains-p "while the pinned value" text))
      (true (contains-p "FRAGILE" (string-upcase text)))
      (false (contains-p "flaky" text))
      ;; The value generated before the pin is shown.
      (true (contains-p "x = " text))
      #+sbcl (true (tc:observation-backtrace
                    (tc:failure-minimal-observation failure))))))

(define-test an-unfinished-pin-is-saved-as-seed-and-size
  :parent pins
  (with-temporary-database ()
    (let ((generator (failing-pin-generator)))
      (tc::register-property
       (tc::make-property
        :name 'fragile-property :binding-names '(bag)
        :generators-function (lambda () (vector generator))
        :function (lambda (source size generators values)
                    (tc:is (bag-p (setf (svref values 0)
                                        (gen:draw (svref generators 0)
                                                  source size)))))
        :result-mode :never))
      (p:is eq :signalled
            (failure-class-of (tc:check 'fragile-property :reporter nil
                                                          :seed 1)))
      (let ((entry (first (tc::read-entries
                           (tc:find-property 'fragile-property)))))
        (p:is eq :unsaved (tc::entry-choices entry)))
      (let ((result (tc:recheck 'fragile-property :reporter nil)))
        (p:is equal '(:fails) (tc:result-entry-statuses result))
        (p:is eq :signalled (failure-class-of result))))))
