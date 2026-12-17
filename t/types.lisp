;;;; types.lisp --- tests of generators from type specifiers (plan 4.3)

(in-package #:test.check.tests)

(define-test types)

(deftype small-even ()
  "A type defined with DEFTYPE, for `gen:of-type` to expand."
  '(member 0 2 4 6 8))

(define-test of-type-yields-values-of-the-type
  :parent types
  (dolist (type '((integer 0 100) (integer -5 5) (integer * 0)
                  (integer (0) (10))
                  integer fixnum (unsigned-byte 8) (signed-byte 8) unsigned-byte
                  bit (mod 7) boolean null
                  (or null string) (member :red :green :blue) (eql 42)
                  single-float double-float float (double-float -1d0 1d0)
                  short-float long-float (long-float -1l0 (1l0))
                  (single-float 0f0 (1f0)) (float 0 1)
                  rational ratio (rational 0 1) (rational 1/2) real (real -1 1)
                  number
                  character base-char standard-char
                  string simple-string (string 3) base-string
                  symbol keyword
                  list (cons integer string) sequence
                  vector simple-vector (vector integer) (vector bit 4)
                  (simple-vector 2) (array character (3))
                  (simple-array (unsigned-byte 8) (*)) bit-vector
                  (and integer (satisfies evenp)) (or (integer 0 3) keyword)
                  hash-table atom t small-even))
    (true (holds-p (gen:of-type type) (lambda (value) (typep value type))
                   :cases 60)
          "~S" type)))

(define-test rational-types-never-reject
  :parent types
  ;; A draw yields a value of the type at every size, the smallest
  ;; included, where only the simplest values are to be had; a generator
  ;; that filtered them would reject the case.
  (dolist (type '(ratio (rational (0) 1) (rational 0 (1)) (rational (0) (1))
                  (rational (0)) (rational * (0)) (rational 1/2)
                  (rational * 1/2) (rational (1/3) (1/2)) (rational 2 2)
                  rational))
    (let ((generator (gen:of-type type))
          (source (tc::make-source))
          (problems '()))
      (dolist (size '(0 1 2 30))
        (dotimes (seed 200)
          (tc::reset-source source)
          (tc::seed-rng (tc::source-rng source) seed)
          (multiple-value-bind (value status)
              (tc::call-with-case-exits
               (lambda () (gen:draw generator source size)))
            (unless (and (eq status :ok) (typep value type))
              (push (list size seed status value) problems)))))
      (false problems "~S" type)
      (true (typep (simplest generator 0) type) "~S" type)))
  (p:is = 10 (length (gen:sample (gen:of-type 'ratio))))
  (p:is = 1/2 (simplest (gen:of-type 'ratio)))
  ;; A type that has no member is refused.
  (p:fail (gen:of-type '(rational (1) 1)))
  (p:fail (gen:of-type '(rational 2 1))))

(define-test of-type-shrinks-like-its-generator
  :parent types
  (p:is = 0 (simplest (gen:of-type '(integer -5 5))))
  (p:is = 3 (simplest (gen:of-type '(integer 3 9))))
  (false (simplest (gen:of-type '(or null string))))
  (p:is eq :red (simplest (gen:of-type '(member :red :green :blue)))))

(define-test of-type-refuses-what-it-cannot-generate
  :parent types
  (p:fail (gen:of-type '(satisfies evenp)))
  (p:fail (gen:of-type 'no-such-type-anywhere))
  (p:fail (gen:of-type '(array integer (2 2)))))

(defstruct point x y)

(defmethod gen:type-generator ((name (eql 'point)) arguments)
  (declare (ignore arguments))
  (gen:let ((x (gen:integer)) (y (gen:integer)))
    (make-point :x x :y y)))

(define-test of-type-is-extensible
  :parent types
  (true (holds-p (gen:of-type 'point) #'point-p))
  (true (holds-p (gen:of-type '(or null point))
                 (lambda (value) (typep value '(or null point))))))
