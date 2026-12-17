;;;; generators.lisp --- tests of the generator library (plan 4.3)

(in-package #:test.check.tests)

(define-test generators)

(defun holds-p (generator predicate &key (cases 200))
  "True when every value GENERATOR yields satisfies PREDICATE."
  (tc:result-passed-p
   (quiet-check (tc:for-all ((value generator))
                  (funcall predicate value))
                :cases cases)))

(defun simplest (generator &optional (size 30))
  "The value GENERATOR yields from the empty choice vector."
  (values (tc:replay-generator generator (tc:choices) size)))

(defun shrinks-to (generator predicate &key (cases 500) (seed 1))
  "The minimal value of GENERATOR for which PREDICATE is false."
  (first (minimal-values
          (quiet-check (tc:for-all ((value generator))
                         (funcall predicate value))
                       :cases cases :seed seed))))

(define-test generators-are-deterministic
  :parent generators
  (let ((generator (gen:list (gen:tuple (gen:integer) (gen:string)))))
    (p:is equalp (gen:sample generator :seed 9) (gen:sample generator :seed 9))
    (p:is equalp (gen:generate generator :seed 4 :size 20)
          (gen:generate generator :seed 4 :size 20))
    (p:is = 10 (length (gen:sample generator)))))

(define-test integers
  :parent generators
  (true (holds-p (gen:integer) #'integerp))
  (true (holds-p (gen:integer 3 7) (lambda (x) (<= 3 x 7))))
  (true (holds-p (gen:integer -7 -3) (lambda (x) (<= -7 x -3))))
  (true (holds-p (gen:integer -3 100) (lambda (x) (<= -3 x 100))))
  (true (holds-p (gen:integer 5 nil) (lambda (x) (>= x 5))))
  (true (holds-p (gen:integer nil 5) (lambda (x) (<= x 5))))
  (true (holds-p (gen:natural) (lambda (x) (>= x 0))))
  (true (holds-p (gen:integer most-negative-fixnum most-positive-fixnum)
                 (lambda (x) (typep x 'fixnum))))
  ;; Both ends of a range turn up.
  (let ((seen (remove-duplicates (gen:sample (gen:integer -1 1) :count 200))))
    (p:is equal '(-1 0 1) (sort seen #'<)))
  (p:fail (gen:integer 5 3)))

(define-test big-integers
  :parent generators
  ;; A range wider than 64 bits: a sign, a limb count, then the limbs,
  ;; most significant first.
  (let* ((bound (expt 2 200))
         (generator (gen:integer (- bound) bound)))
    (true (holds-p generator (lambda (x) (<= (- bound) x bound))))
    (true (some (lambda (x) (> (abs x) (expt 2 64)))
                (gen:sample generator :count 200 :seed 1)))
    (p:is = (expt 2 64)
          (tc:replay-generator generator (tc:choices 0 2 1 0) 0))
    (p:is = (- -1 (expt 2 64))
          (tc:replay-generator generator (tc:choices 1 2 1 0) 0))
    ;; Limbs beyond the bound are clamped, not wrapped.
    (p:is = bound
          (tc:replay-generator
           generator
           (tc:choices 0 4 (1- (expt 2 64)) 0 0 0) 0))
    (p:is = (expt 10 25)
          (shrinks-to generator (lambda (x) (< x (expt 10 25)))))
    (p:is = (- (expt 10 25))
          (shrinks-to generator (lambda (x) (> x (- (expt 10 25))))))
    (true (holds-p (gen:integer (expt 10 30) (expt 10 40))
                   (lambda (x) (<= (expt 10 30) x (expt 10 40)))))))

(define-test primitives
  :parent generators
  (p:is eq :x (simplest (gen:return :x)))
  (true (holds-p (gen:boolean) (lambda (x) (member x '(t nil)))))
  (false (simplest (gen:boolean)))
  (true (holds-p (gen:ratio) #'rationalp))
  (p:is = 0 (simplest (gen:ratio)))
  (true (holds-p (gen:element '(a b c)) (lambda (x) (member x '(a b c)))))
  (p:is eq 'a (simplest (gen:element #(a b c))))
  (p:fail (gen:element '())))

(define-test floats
  :parent generators
  (true (holds-p (gen:double) (lambda (x) (typep x 'double-float))))
  (true (holds-p (gen:float) (lambda (x) (typep x 'single-float))))
  (true (holds-p (gen:double :min -1 :max 1) (lambda (x) (<= -1d0 x 1d0))))
  (true (holds-p (gen:float :min 2 :max 3) (lambda (x) (<= 2f0 x 3f0))))
  (true (holds-p (gen:double :min 5) (lambda (x) (>= x 5d0))))
  (true (holds-p (gen:double :max -5) (lambda (x) (<= x -5d0))))
  (p:is = 0d0 (simplest (gen:double)))
  (p:is = 0f0 (simplest (gen:float)))
  (p:is = 2f0 (simplest (gen:float :min 2 :max 3)))
  ;; Small non-negative integers order first.
  (p:is equal '(0d0 1d0 2d0 3d0)
        (loop for key below 4
              collect (tc:replay-generator (gen:double) (tc:choices 0 key) 0)))
  (p:is = -2d0 (tc:replay-generator (gen:double) (tc:choices 1 2) 0))
  (p:is = 10d0 (shrinks-to (gen:double) (lambda (x) (< x 9.5d0))))
  (p:is = 1f0 (shrinks-to (gen:float) (lambda (x) (< x 0.75f0))))
  ;; Fractions, large and small magnitudes all turn up.
  (let ((sample (gen:sample (gen:resize 50 (gen:double)) :count 300 :seed 3)))
    (true (some (lambda (x) (/= x (ffloor x))) sample))
    (true (some (lambda (x) (> (abs x) 1d100)) sample))
    (true (some (lambda (x) (< 0 (abs x) 1d-100)) sample))
    (true (some #'minusp sample))))

(define-test float-keys-round-trip
  :parent generators
  (dolist (layout (list tc::*double-layout* tc::*single-layout*))
    (let ((prototype (tc::float-layout-prototype layout)))
      (dolist (number '(0 1 2 1/2 3/4 1000 123456789/1000 1/1024 7/3))
        (let ((value (float number prototype)))
          (p:is = value
                (tc::key-float (tc::float-key value layout) layout))))))
  (p:is = most-positive-double-float
        (tc::key-float (tc::float-key most-positive-double-float
                                      tc::*double-layout*)
                       tc::*double-layout*))
  (p:is = least-positive-normalized-single-float
        (tc::key-float (tc::float-key least-positive-normalized-single-float
                                      tc::*single-layout*)
                       tc::*single-layout*)))

(define-test characters-and-text
  :parent generators
  (true (holds-p (gen:character) #'characterp))
  (true (holds-p (gen:character :ascii)
                 (lambda (c) (<= 32 (char-code c) 126))))
  (true (holds-p (gen:character :alphanumeric) #'alphanumericp))
  (true (holds-p (gen:character :digit) #'digit-char-p))
  (true (holds-p (gen:character "xyz") (lambda (c) (find c "xyz"))))
  (p:is char= #\a (simplest (gen:character)))
  (p:is char= #\x (simplest (gen:character "xyz")))
  (true (holds-p (gen:string) #'stringp))
  (true (holds-p (gen:ascii-string :max-length 5)
                 (lambda (s) (and (<= (length s) 5)
                                  (every #'standard-char-p s)))))
  (true (holds-p (gen:string :length 3) (lambda (s) (= 3 (length s)))))
  (p:is equal "" (simplest (gen:string)))
  (p:is equal "aaa" (simplest (gen:string :length 3)))
  (p:is equal "a" (shrinks-to (gen:string) (lambda (s) (zerop (length s)))))
  (true (some (lambda (s) (some (lambda (c) (> (char-code c) 127)) s))
              (gen:sample (gen:string) :count 100 :seed 2)))
  (true (holds-p (gen:keyword) #'keywordp))
  (true (holds-p (gen:symbol)
                 (lambda (s) (and (symbolp s)
                                  (string= "TEST.CHECK.SYMBOLS"
                                           (package-name
                                            (symbol-package s)))))))
  (p:is eq :a (simplest (gen:keyword)))
  (true (holds-p (gen:octets :max-length 9)
                 (lambda (v) (typep v '(simple-array (unsigned-byte 8) (*)))))))

(define-test collections
  :parent generators
  (true (holds-p (gen:list (gen:integer)) #'listp))
  (true (holds-p (gen:list (gen:integer) :min-length 2 :max-length 4)
                 (lambda (xs) (<= 2 (length xs) 4))))
  (true (holds-p (gen:list (gen:integer) :length 3)
                 (lambda (xs) (= 3 (length xs)))))
  (true (holds-p (gen:vector (gen:boolean)) #'simple-vector-p))
  (p:is equal '() (simplest (gen:list (gen:integer))))
  (p:is equalp #(nil nil) (simplest (gen:vector (gen:boolean) :length 2)))
  (true (holds-p (gen:tuple (gen:integer) (gen:boolean) (gen:string))
                 (lambda (x) (and (= 3 (length x)) (integerp (first x))
                                  (stringp (third x))))))
  ;; Lists grow with the size.
  (true (> (reduce #'max (mapcar #'length
                                 (gen:sample (gen:resize 50 (gen:list
                                                             (gen:boolean)))
                                             :count 50 :seed 1)))
           20))
  (p:fail (gen:list (gen:integer) :min-length 3 :max-length 2)))

(define-test unique-collections
  :parent generators
  (true (holds-p (gen:set (gen:integer 0 20))
                 (lambda (xs) (= (length xs)
                                 (length (remove-duplicates xs))))))
  (true (holds-p (gen:set (gen:integer 0 20) :min-length 3)
                 (lambda (xs) (>= (length xs) 3))))
  ;; Too few distinct values for the minimum length: the case is rejected.
  (p:is eq :gave-up
        (failure-class-of
         (quiet-check (tc:for-all ((xs (gen:set (gen:boolean) :min-length 3)))
                        xs)
                      :cases 5)))
  (true (holds-p (gen:alist (gen:keyword) (gen:integer))
                 (lambda (alist)
                   (= (length alist)
                      (length (remove-duplicates alist :key #'car))))))
  (true (holds-p (gen:plist (gen:keyword) (gen:integer))
                 (lambda (plist)
                   (and (evenp (length plist))
                        (loop for (key value) on plist by #'cddr
                              always (and (keywordp key) (integerp value)))))))
  (true (holds-p (gen:hash-table (gen:string) (gen:integer))
                 (lambda (table)
                   (and (hash-table-p table)
                        (eq 'equal (hash-table-test table))))))
  (true (holds-p (gen:hash-table (gen:integer) (gen:integer) :min-length 2)
                 (lambda (table) (>= (hash-table-count table) 2))))
  (p:is = 0 (hash-table-count
             (simplest (gen:hash-table (gen:integer) (gen:integer))))))

(define-test shuffle-and-subsequence
  :parent generators
  (true (holds-p (gen:shuffle '(1 2 3 4 5))
                 (lambda (xs) (equal '(1 2 3 4 5) (sort (copy-list xs) #'<)))))
  (true (holds-p (gen:shuffle "abc")
                 (lambda (s) (and (stringp s)
                                  (string= "abc" (sort (copy-seq s)
                                                       #'char<))))))
  (p:is equal '(1 2 3) (simplest (gen:shuffle '(1 2 3))))
  (true (> (length (remove-duplicates
                    (gen:sample (gen:shuffle '(1 2 3 4)) :count 50 :seed 1)
                    :test #'equal))
           5))
  (true (holds-p (gen:subsequence '(1 2 3 4 5))
                 (lambda (xs) (and (subsetp xs '(1 2 3 4 5))
                                   (equal xs (sort (copy-list xs) #'<))))))
  (p:is equal '() (simplest (gen:subsequence '(1 2 3)))))

(define-test combinators
  :parent generators
  (true (holds-p (gen:fmap #'1+ (gen:natural)) #'plusp))
  (true (holds-p (gen:bind (gen:integer 1 5)
                           (lambda (n) (gen:list (gen:boolean) :length n)))
                 (lambda (xs) (<= 1 (length xs) 5))))
  (true (holds-p (gen:such-that #'evenp (gen:integer)) #'evenp))
  (true (holds-p (gen:one-of (gen:return :a) (gen:return :b))
                 (lambda (x) (member x '(:a :b)))))
  (p:is eq :a (simplest (gen:one-of (gen:return :a) (gen:return :b))))
  (true (holds-p (gen:sized (lambda (size) (gen:integer 0 size)))
                 (lambda (x) (<= 0 x 100))))
  (true (holds-p (gen:resize 3 (gen:natural)) (lambda (x) (<= x 3))))
  (true (holds-p (gen:scale (lambda (size) (floor size 10)) (gen:natural))
                 (lambda (x) (<= x 10))))
  (p:fail (gen:one-of)))

(define-test frequency
  :parent generators
  (let* ((generator (gen:frequency (9 (gen:return :common))
                                   (1 (gen:return :rare))
                                   (0 (gen:return :never))))
         (sample (gen:sample generator :count 1000 :seed 1)))
    (p:is eq :common (simplest generator))
    (true (< 800 (count :common sample) 980))
    (true (< 20 (count :rare sample) 200))
    (p:is = 0 (count :never sample)))
  ;; The index of the alternative is recorded, so the first alternative
  ;; is choice 0 whatever its weight.
  (p:is eq :b
        (tc:replay-generator (gen:weighted (list (cons 1 (gen:return :a))
                                                 (cons 99 (gen:return :b))))
                             (tc:choices 1) 0))
  (p:fail (gen:weighted (list (cons 0 (gen:return :a))))))

(define-test recursive
  :parent generators
  (let ((trees (gen:recursive (gen:integer)
                              (lambda (inner) (gen:list inner :max-length 3)))))
    (labels ((tree-p (x) (or (integerp x) (and (listp x) (every #'tree-p x))))
             (depth (x) (if (listp x)
                            (1+ (reduce #'max (mapcar #'depth x)
                                        :initial-value 0))
                            0)))
      (true (holds-p trees #'tree-p))
      (true (holds-p trees (lambda (x) (<= (depth x) 4))))
      (true (some #'listp (gen:sample trees :count 50 :seed 1)))
      (p:is eql 0 (simplest trees)))))

(define-test let-draws-in-sequence
  :parent generators
  (true (holds-p (gen:let ((low (gen:integer 0 10))
                           (high (gen:integer low 20)))
                   (cons low high))
                 (lambda (pair) (<= 0 (car pair) (cdr pair) 20))))
  ;; A generator form that uses no earlier binding is evaluated once.
  (let* ((evaluations 0)
         (generator (gen:let ((x (progn (incf evaluations) (gen:integer)))
                              (y (gen:integer x nil)))
                      (list x y))))
    (gen:sample generator :count 20)
    (p:is = 1 evaluations)))

(defmacro earlier-low ()
  "Expands to the name of a binding of the generators below."
  'low)

(define-test a-macro-may-expand-to-an-earlier-binding
  :parent generators
  ;; The form of HIGH names LOW only once it is expanded.  It must not be
  ;; evaluated ahead of the draws, where there is no LOW.
  #+sbcl
  (progn
    (true (holds-p (gen:let ((low (gen:integer 0 10))
                             (high (gen:integer (earlier-low) 20)))
                     (cons low high))
                   (lambda (pair) (<= 0 (car pair) (cdr pair) 20))))
    (true (tc:result-passed-p
           (quiet-check (tc:for-all ((low (gen:integer 0 10))
                                     (high (gen:integer (earlier-low) 20)))
                          (<= 0 low high 20)))))
    (true (holds-p (symbol-macrolet ((bound low))
                     (gen:let ((low (gen:integer 0 10))
                               (high (gen:integer bound 20)))
                       (cons low high)))
                   (lambda (pair) (<= 0 (car pair) (cdr pair) 20)))))
  ;; A form that is a macro call and uses no binding is still evaluated
  ;; once.
  (let* ((evaluations 0)
         (generator (gen:let ((x (gen:integer))
                              (y (prog1 (gen:integer)
                                   (incf evaluations))))
                      (list x y))))
    (gen:sample generator :count 20)
    (p:is = 1 evaluations)))

(define-test bind-shrinks-both-parts
  :parent generators
  ;; The length and the elements depend on each other through BIND, and
  ;; both shrink: to the shortest list that can hold a 7.
  (let ((generator (gen:bind (gen:integer 0 20)
                             (lambda (n)
                               (gen:tuple (gen:return n)
                                          (gen:list (gen:integer 0 100)
                                                    :length n))))))
    (p:is equal '(1 (7))
          (shrinks-to generator
                      (lambda (value) (not (find-if (lambda (x) (>= x 7))
                                                    (second value))))))
    (p:is equal '(3 (0 0 0))
          (shrinks-to generator (lambda (value) (< (first value) 3))))))

(define-test no-shrink-keeps-its-choices
  :parent generators
  (let* ((result (quiet-check
                  (tc:for-all ((pair (gen:tuple (gen:no-shrink
                                                 (gen:integer 0 1000))
                                                (gen:integer 0 1000))))
                    (< (+ (first pair) (second pair)) 500))
                  :seed 7))
         (failure (tc:result-failure result))
         (original (svref (tc:observation-values
                           (tc:failure-original-observation failure))
                          0))
         (minimal (first (minimal-values result))))
    (p:is = (first original) (first minimal))
    (p:is = (max 0 (- 500 (first original))) (second minimal))))

(define-test bounded-floats-start-at-the-bound-nearest-zero
  :parent generators
  ;; L5: choice 0 is the simplest value in range, as for integers.
  (p:is = -1d0 (simplest (gen:double :min -5 :max -1)))
  (p:is = 1d0 (simplest (gen:double :min 1 :max 2)))
  (p:is = 0d0 (simplest (gen:double :min -5 :max 2)))
  (p:is = -3f0 (simplest (gen:float :max -3)))
  (p:is = 3f0 (simplest (gen:float :min 3)))
  (p:is = -2d0 (shrinks-to (gen:double :min -5 :max -1)
                           (lambda (x) (> x -2))))
  (p:is = 4d0 (shrinks-to (gen:double :min 1) (lambda (x) (< x 3.5d0))))
  ;; The small keys step away from the bound; none goes back to it.
  (p:is equal '(1d0 2d0 2d0 2d0)
        (loop for key below 4
              collect (tc:replay-generator (gen:double :min 1 :max 2)
                                           (tc:choices 0 key) 0)))
  (true (holds-p (gen:double :min -5 :max -1) (lambda (x) (<= -5d0 x -1d0))))
  (true (holds-p (gen:float :min 1f30) (lambda (x) (>= x 1f30))))
  (true (holds-p (gen:double :max -1d300) (lambda (x) (<= x -1d300)))))

(define-test the-largest-float-keys-are-not-simple
  :parent generators
  ;; L5, L6
  (dolist (layout (list tc::*double-layout* tc::*single-layout*))
    (let* ((largest (if (eq layout tc::*double-layout*)
                        most-positive-double-float
                        most-positive-single-float))
           (bits (tc::float-layout-mantissa-bits layout)))
      (p:is = largest (tc::key-float (tc::float-layout-max-key layout) layout))
      ;; Integer keys stop at the integers the format holds exactly.
      (p:is = (float (1- (ash 1 (1+ bits))) largest)
            (tc::key-float (ash 1 (+ 3 bits)) layout))
      (p:is = (tc::key-float (1- (ash 1 (1+ bits))) layout)
            (tc::key-float (ash 1 (+ 3 bits)) layout)))))
