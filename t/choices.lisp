;;;; choices.lisp --- tests of choice buffers, spans and replay (plan 4.2)

(in-package #:test.check.tests)

(define-test choices)

(define-test shortlex-order
  :parent choices
  (true (tc:choices< (tc:choices) (tc:choices 0)))
  (true (tc:choices< (tc:choices 9 9) (tc:choices 0 0 0)))
  (true (tc:choices< (tc:choices 1 2 3) (tc:choices 1 3 0)))
  (false (tc:choices< (tc:choices 1 2 3) (tc:choices 1 2 3)))
  (false (tc:choices< (tc:choices 2) (tc:choices 1))))

(define-test replay-clamps-out-of-range-choices
  :parent choices
  ;; A value out of range becomes the largest value in range, never
  ;; wrapped, and the canonical vector records the clamped choice.
  (multiple-value-bind (value canonical spans status)
      (tc:replay-generator (gen:integer 0 10) (tc:choices 1000) 5)
    (declare (ignore spans))
    (p:is = 10 value)
    (p:is equalp (tc:choices 10) canonical)
    (p:is eq :ok status)))

(define-test replay-past-the-end-yields-the-simplest-value
  :parent choices
  (p:is equal '(0 nil "" nil)
        (tc:replay-generator
         (gen:tuple (gen:integer) (gen:boolean) (gen:string)
                    (gen:list (gen:integer)))
         (tc:choices) 30))
  ;; A collection with a minimum length is padded with simplest elements.
  (p:is equal '(5 5 5)
        (tc:replay-generator (gen:list (gen:integer 5 9) :length 3)
                             (tc:choices) 30)))

(define-test replay-truncates-to-what-was-read
  :parent choices
  (multiple-value-bind (value canonical)
      (tc:replay-generator (gen:integer 0 100) (tc:choices 7 8 9) 5)
    (p:is = 7 value)
    (p:is equalp (tc:choices 7) canonical)))

(defun complexity (integer)
  "How complex the integer generators hold INTEGER to be."
  (abs integer))

(define-test lowering-a-choice-never-raises-the-value
  :parent choices
  (dolist (bounds '((0 100) (-100 0) (-50 50) (-3 100) (-100 3) (7 9)
                    (-9 -7) (nil nil)))
    (let ((generator (gen:integer (first bounds) (second bounds))))
      (true (loop for choice from 1 to 220
                  always (<= (complexity
                              (tc:replay-generator
                               generator (tc:choices (1- choice)) 100))
                             (complexity
                              (tc:replay-generator
                               generator (tc:choices choice) 100))))
            "~S" bounds))))

(define-test choice-zero-is-the-value-nearest-zero
  :parent choices
  (flet ((simplest (generator)
           (tc:replay-generator generator (tc:choices) 50)))
    (p:is = 0 (simplest (gen:integer)))
    (p:is = 0 (simplest (gen:integer -5 5)))
    (p:is = 3 (simplest (gen:integer 3 9)))
    (p:is = -3 (simplest (gen:integer -9 -3)))
    (p:is = (expt 10 30) (simplest (gen:integer (expt 10 30) (expt 10 40))))
    (p:is = 0 (simplest (gen:integer (- (expt 10 30)) (expt 10 40))))))

(define-test record-then-replay-round-trip
  :parent choices
  ;; What a generator records replays to the same value, and the replay
  ;; records the same choices.
  (let ((generator (gen:tuple (gen:list (gen:integer))
                              (gen:string)
                              (gen:double)
                              (gen:integer (- (expt 2 70)) (expt 2 70))
                              (gen:hash-table (gen:keyword) (gen:boolean))
                              (gen:one-of (gen:return :a) (gen:ratio)))))
    (dotimes (seed 50)
      (let ((source (tc::make-source)))
        (tc::seed-rng (tc::source-rng source) seed)
        (let* ((value (gen:draw generator source 30))
               (recorded (tc:source-choices source)))
          (multiple-value-bind (replayed canonical)
              (tc:replay-generator generator recorded 30)
            (true (equalp value replayed))
            (true (equalp recorded canonical))))))))

(define-test spans-are-recorded-only-on-request
  :parent choices
  (let ((generator (gen:list (gen:integer) :length 3)))
    (multiple-value-bind (value canonical spans)
        (tc:replay-generator generator (tc:choices) 10)
      (declare (ignore value canonical))
      (false spans))
    (multiple-value-bind (value canonical spans)
        (tc:replay-generator generator (tc:choices) 10 :record-spans t)
      (declare (ignore value))
      ;; Three elements: a forced "one more", a signed integer.  Then the
      ;; forced "no more".
      (p:is = 7 (length canonical))
      (p:is = 3 (count :element (tc::spans-labels spans)))
      (p:is = 3 (count :signed (tc::spans-labels spans)))
      ;; The element spans are siblings and tile the first six choices.
      (p:is equal '((0 . 2) (2 . 4) (4 . 6))
            (loop for label across (tc::spans-labels spans)
                  for start across (tc::spans-starts spans)
                  for end across (tc::spans-ends spans)
                  when (eq label :element)
                    collect (cons start end))))))

(define-test user-spans-nest
  :parent choices
  (let ((generator (gen:make-generator
                    (lambda (source size)
                      (declare (ignore size))
                      (tc:with-span (source :outer)
                        (list (tc:draw-choice source 9)
                              (tc:with-span (source :inner)
                                (tc:draw-boolean source))))))))
    (multiple-value-bind (value canonical spans)
        (tc:replay-generator generator (tc:choices 4 1) 0 :record-spans t)
      (p:is equal '(4 t) value)
      (p:is equalp (tc:choices 4 1) canonical)
      (p:is equalp #(:outer :inner) (tc::spans-labels spans))
      (p:is equalp #(-1 0) (tc::spans-parents spans))
      (p:is equalp #(0 1) (tc::spans-starts spans))
      (p:is equalp #(2 2) (tc::spans-ends spans)))))

(define-test the-buffer-grows-and-is-reused
  :parent choices
  (let ((source (tc::make-source))
        (generator (gen:list (gen:integer) :length 500)))
    (tc::seed-rng (tc::source-rng source) 1)
    (gen:draw generator source 10)
    (p:is = 1001 (length (tc:source-choices source)))
    (let ((buffer (tc::source-buffer source)))
      (tc::reset-source source)
      (gen:draw generator source 10)
      (true (eq buffer (tc::source-buffer source))))))

(define-test a-runaway-generator-overruns
  :parent choices
  (let ((tc:*max-choices* 1000)
        (forever (gen:make-generator
                  (lambda (source size)
                    (declare (ignore size))
                    (loop (tc:draw-choice source 1))))))
    (p:is eq :overrun
          (nth-value 3 (tc:replay-generator forever (tc:choices) 0)))
    (let ((result (quiet-check (tc:for-all ((x forever)) x))))
      (p:is eq :overrun (failure-class-of result))
      (true (contains-p "overran" (report-text result))))))

(define-test rejection-can-be-caught
  :parent choices
  (p:is equal '(nil t)
        (multiple-value-list (tc:catch-rejection (tc:reject) 1)))
  (p:is equal '(1 nil)
        (multiple-value-list (tc:catch-rejection 1)))
  (p:is eq :reject
        (nth-value 3 (tc:replay-generator
                      (gen:such-that #'plusp (gen:integer 0 5))
                      (tc:choices) 0))))

(define-test hashes-are-stable
  :parent choices
  ;; FNV-1a, so the values are the same in every implementation.
  (p:is = #xCBF29CE484222325 (tc:hash-string ""))
  (p:is = #xAF63DC4C8601EC8C (tc:hash-string "a"))
  (true (/= (tc:hash-choices (tc:choices 0))
            (tc:hash-choices (tc:choices 0 0))))
  (p:is = (tc:hash-choices (tc:choices 1 2 3))
        (tc:hash-choices (tc:choices 1 2 3 4) :end 3)))

(define-test a-small-choice-limit-is-enforced
  :parent choices
  ;; M5: also a limit below the first size of the buffer.
  (let ((tc:*max-choices* 10)
        (generator (gen:list (gen:integer) :length 15)))
    (p:is eq :overrun
          (failure-class-of (quiet-check (tc:for-all ((xs generator)) xs))))
    (p:is eq :overrun
          (nth-value 3 (tc:replay-generator generator (tc::make-choices 40) 5)))
    (p:is eq :ok
          (nth-value 3 (tc:replay-generator (gen:list (gen:integer) :length 4)
                                            (tc:choices) 5))))
  (let ((tc:*max-choices* 0))
    (p:is eq :overrun
          (nth-value 3 (tc:replay-generator (gen:integer) (tc:choices) 5)))
    (p:is eq :ok
          (nth-value 3 (tc:replay-generator (gen:return 1) (tc:choices) 5)))))
