;;;; robustness-tests.lisp --- the engine fuzzed with itself
;;;;
;;;; A catalogue pairs every generator of the library, and `gen:of-type`
;;;; on a spread of type specifiers, with the domain its values must lie
;;;; in.  Properties over arbitrary choice vectors then check that
;;;;
;;;; - replaying any vector of 64-bit words (all zeros, all ones, cut
;;;;   short, overlong, anything) signals nothing and yields a value in
;;;;   the domain;
;;;; - the canonical form of a replay is a fixed point: replaying it gives
;;;;   the same value and the same choices;
;;;; - a value drawn from the PRNG lies in the domain, and its recorded
;;;;   choices replay to it;
;;;; - the shrink passes, driven by a predicate that accepts candidates
;;;;   without rhyme or reason, signal nothing and return what was last
;;;;   accepted.

(in-package #:test.check.tests)

(define-test robustness)

;;; The catalogue

(defvar *fuzz-catalogue* '()
  "The generators under test: a list of (name generator domain), where
DOMAIN is a function of a value and the size it was drawn at.")

(defmacro fuzz-entry (name generator (value size) &body domain)
  "Add GENERATOR to the catalogue under NAME.  DOMAIN is true when VALUE,
drawn at SIZE, is one the generator may yield."
  `(push (list ,name ,generator
               (lambda (,value ,size)
                 (declare (ignorable ,value ,size))
                 ,@domain))
         *fuzz-catalogue*))

(defun fuzz-length-p (sequence min max)
  "True when the length of SEQUENCE lies between MIN and MAX."
  (<= min (length sequence) max))

(defun fuzz-distinct-p (list &key (test #'equal) (key #'identity))
  "True when no two elements of LIST are the same."
  (= (length list) (length (remove-duplicates list :test test :key key))))

(defun fuzz-integer-in (value low high)
  "True when VALUE is an integer between LOW and HIGH."
  (and (integerp value) (<= low value high)))

(defun fuzz-nested-p (value)
  "True when VALUE is a digit or a list of at most three such values."
  (or (fuzz-integer-in value 0 9)
      (and (listp value)
           (fuzz-length-p value 0 3)
           (every #'fuzz-nested-p value))))

(defparameter *fuzz-types*
  '(integer (integer 0 100) (integer -5 5) (integer * 0) (integer 3 *)
    (integer (0) (10)) (integer -10 (0))
    fixnum unsigned-byte (unsigned-byte 8) (unsigned-byte 64)
    (unsigned-byte 100) signed-byte (signed-byte 8) (signed-byte 64)
    (signed-byte 1) bit (mod 7) (mod 1)
    single-float (single-float 0.0 1.0) (single-float (0.0) (1.0))
    (single-float -1.0) short-float double-float (double-float 0d0 1d0)
    (double-float (0d0) *) (double-float * (0d0)) long-float
    float (float 0 1) ratio rational (rational 0 1) (rational (0) (1))
    (rational 1/3) (rational * 1/3) real (real 0 1) (real -1 *) number
    boolean null symbol keyword character base-char standard-char
    string (string 3) simple-string (simple-string 0) base-string
    (base-string 2) simple-base-string
    vector (vector integer) (vector bit 4) (vector * 2) (vector character)
    (vector (unsigned-byte 8)) simple-vector (simple-vector 3)
    array (array integer (3)) (array * (*)) (array t 1)
    (simple-array fixnum (*)) (simple-array double-float (2))
    (simple-array character (*))
    bit-vector (bit-vector 5) simple-bit-vector (simple-bit-vector 0)
    list cons (cons integer) (cons integer string) (cons * null)
    (cons (member a b) (cons integer null)) sequence hash-table atom t
    (member :red :green :blue) (member 1) (eql 42) (eql nil)
    (or null string) (or integer (member :a :b) (cons integer null))
    (or (integer 0 3) (integer 10 13))
    (and integer (satisfies evenp)) (and (integer 0 100) (not (integer 10 90)))
    (and symbol (not null)) (and number))
  "The type specifiers `gen:of-type` is fuzzed on.")

(defparameter *fuzz-invalid-types*
  '((or) complex (satisfies evenp) (not integer) nil (function) pathname
    (integer 5 1) (mod 0) (string -1) (array integer (2 2)) (array * 2)
    (double-float 1d0 0d0))
  "Type specifiers for which `gen:of-type` must signal an error when the
generator is made, not when it is drawn from.")

(defun fill-fuzz-catalogue ()
  "Build the catalogue."
  (setf *fuzz-catalogue* '())
  (fuzz-entry "return" (gen:return 42) (v s) (eql v 42))
  (fuzz-entry "boolean" (gen:boolean) (v s) (member v '(t nil)))
  ;; Integers of every width.
  (fuzz-entry "integer" (gen:integer) (v s) (fuzz-integer-in v (- s) s))
  (fuzz-entry "integer 0 100" (gen:integer 0 100) (v s)
    (fuzz-integer-in v 0 100))
  (fuzz-entry "integer -50 50" (gen:integer -50 50) (v s)
    (fuzz-integer-in v -50 50))
  (fuzz-entry "integer -3 50" (gen:integer -3 50) (v s)
    (fuzz-integer-in v -3 50))
  (fuzz-entry "integer -50 3" (gen:integer -50 3) (v s)
    (fuzz-integer-in v -50 3))
  (fuzz-entry "integer 7 7" (gen:integer 7 7) (v s) (eql v 7))
  (fuzz-entry "integer -9 -2" (gen:integer -9 -2) (v s)
    (fuzz-integer-in v -9 -2))
  (fuzz-entry "integer 5 nil" (gen:integer 5 nil) (v s)
    (fuzz-integer-in v 5 (+ 5 s)))
  (fuzz-entry "integer nil 5" (gen:integer nil 5) (v s)
    (fuzz-integer-in v (- 5 s) 5))
  (fuzz-entry "integer -1 nil" (gen:integer -1 nil) (v s)
    (fuzz-integer-in v -1 (+ -1 s)))
  (fuzz-entry "integer fixnum"
      (gen:integer most-negative-fixnum most-positive-fixnum) (v s)
    (typep v 'fixnum))
  (fuzz-entry "integer near fixnum"
      (gen:integer (- most-positive-fixnum 5) (+ most-positive-fixnum 5)) (v s)
    (fuzz-integer-in v (- most-positive-fixnum 5) (+ most-positive-fixnum 5)))
  (fuzz-entry "integer 0 2^61" (gen:integer 0 (expt 2 61)) (v s)
    (fuzz-integer-in v 0 (expt 2 61)))
  (fuzz-entry "integer s64" (gen:integer (- (expt 2 63)) (1- (expt 2 63))) (v s)
    (typep v '(signed-byte 64)))
  (fuzz-entry "integer u64" (gen:integer 0 (1- (expt 2 64))) (v s)
    (typep v '(unsigned-byte 64)))
  (fuzz-entry "integer 0 2^64" (gen:integer 0 (expt 2 64)) (v s)
    (fuzz-integer-in v 0 (expt 2 64)))
  (fuzz-entry "integer -1 2^64-2" (gen:integer -1 (- (expt 2 64) 2)) (v s)
    (fuzz-integer-in v -1 (- (expt 2 64) 2)))
  (fuzz-entry "integer -2^63 2^63" (gen:integer (- (expt 2 63)) (expt 2 63))
      (v s)
    (fuzz-integer-in v (- (expt 2 63)) (expt 2 63)))
  (fuzz-entry "integer wide" (gen:integer (- (expt 10 40)) (expt 10 30)) (v s)
    (fuzz-integer-in v (- (expt 10 40)) (expt 10 30)))
  (fuzz-entry "integer wide positive" (gen:integer (expt 10 20) (expt 10 40))
      (v s)
    (fuzz-integer-in v (expt 10 20) (expt 10 40)))
  (fuzz-entry "integer wide negative"
      (gen:integer (- (expt 10 40)) (- (expt 10 20))) (v s)
    (fuzz-integer-in v (- (expt 10 40)) (- (expt 10 20))))
  (fuzz-entry "integer 2^70 nil" (gen:integer (expt 2 70) nil) (v s)
    (fuzz-integer-in v (expt 2 70) (+ (expt 2 70) s)))
  (fuzz-entry "natural" (gen:natural) (v s) (fuzz-integer-in v 0 s))
  (fuzz-entry "ratio" (gen:ratio) (v s) (and (rationalp v) (<= (- s) v s)))
  ;; Floats.
  (fuzz-entry "float" (gen:float) (v s) (typep v 'single-float))
  (fuzz-entry "float 0 1" (gen:float :min 0 :max 1) (v s)
    (and (typep v 'single-float) (<= 0 v 1)))
  (fuzz-entry "float min" (gen:float :min -2.5) (v s)
    (and (typep v 'single-float) (<= -2.5 v)))
  (fuzz-entry "float max" (gen:float :max 1e10) (v s)
    (and (typep v 'single-float) (<= v 1e10)))
  (fuzz-entry "float point" (gen:float :min 3.5 :max 3.5) (v s) (eql v 3.5))
  (fuzz-entry "float negative" (gen:float :min -1e30 :max -1e-30) (v s)
    (and (typep v 'single-float) (<= -1e30 v -1e-30)))
  (fuzz-entry "float min huge" (gen:float :min 1e38) (v s)
    (and (typep v 'single-float) (<= 1e38 v)))
  (fuzz-entry "float max huge" (gen:float :max -1e38) (v s)
    (and (typep v 'single-float) (<= v -1e38)))
  (fuzz-entry "double" (gen:double) (v s) (typep v 'double-float))
  (fuzz-entry "double 0 1" (gen:double :min 0 :max 1) (v s)
    (and (typep v 'double-float) (<= 0 v 1)))
  (fuzz-entry "double min huge" (gen:double :min 1d300) (v s)
    (and (typep v 'double-float) (<= 1d300 v)))
  (fuzz-entry "double max huge" (gen:double :max -1d300) (v s)
    (and (typep v 'double-float) (<= v -1d300)))
  (fuzz-entry "double min greatest"
      (gen:double :min most-positive-double-float) (v s)
    (eql v most-positive-double-float))
  (fuzz-entry "double max tiny" (gen:double :max -1d-300) (v s)
    (and (typep v 'double-float) (<= v -1d-300)))
  (fuzz-entry "double narrow"
      (gen:double :min 1d0 :max (+ 1d0 double-float-epsilon)) (v s)
    (and (typep v 'double-float) (<= 1d0 v (+ 1d0 double-float-epsilon))))
  (fuzz-entry "double whole range"
      (gen:double :min most-negative-double-float
                  :max most-positive-double-float)
      (v s)
    (typep v 'double-float))
  ;; Characters and text.
  (fuzz-entry "character" (gen:character) (v s) (characterp v))
  (fuzz-entry "character ascii" (gen:character :ascii) (v s)
    (and (characterp v) (< 31 (char-code v) 127)))
  (fuzz-entry "character alphanumeric" (gen:character :alphanumeric) (v s)
    (and (alphanumericp v) (< (char-code v) 127)))
  (fuzz-entry "character alpha" (gen:character :alpha) (v s)
    (and (alpha-char-p v) (< (char-code v) 127)))
  (fuzz-entry "character digit" (gen:character :digit) (v s)
    (digit-char-p v))
  (fuzz-entry "character of a string" (gen:character "xyz") (v s)
    (find v "xyz"))
  (fuzz-entry "element" (gen:element '(a b c)) (v s) (member v '(a b c)))
  (fuzz-entry "element of one" (gen:element #(only)) (v s) (eq v 'only))
  (fuzz-entry "string" (gen:string) (v s) (stringp v))
  (fuzz-entry "string bounds" (gen:string :min-length 2 :max-length 5) (v s)
    (and (stringp v) (fuzz-length-p v 2 5)))
  (fuzz-entry "string length"
      (gen:string :length 3 :element (gen:character :digit)) (v s)
    (and (stringp v) (= 3 (length v)) (every #'digit-char-p v)))
  (fuzz-entry "ascii-string" (gen:ascii-string :max-length 4) (v s)
    (and (stringp v) (fuzz-length-p v 0 4)
         (every (lambda (c) (< 31 (char-code c) 127)) v)))
  (fuzz-entry "symbol" (gen:symbol) (v s)
    (and (symbolp v)
         (eq (symbol-package v) (find-package "TEST.CHECK.SYMBOLS"))))
  (fuzz-entry "keyword" (gen:keyword) (v s) (keywordp v))
  (fuzz-entry "octets" (gen:octets) (v s)
    (typep v '(simple-array (unsigned-byte 8) (*))))
  (fuzz-entry "octets length" (gen:octets :length 4) (v s)
    (and (typep v '(simple-array (unsigned-byte 8) (*))) (= 4 (length v))))
  ;; Collections.
  (fuzz-entry "list" (gen:list (gen:integer)) (v s)
    (and (listp v) (every #'integerp v)))
  (fuzz-entry "list min" (gen:list (gen:boolean) :min-length 3) (v s)
    (and (listp v) (>= (length v) 3)))
  (fuzz-entry "list max" (gen:list (gen:boolean) :max-length 3) (v s)
    (and (listp v) (<= (length v) 3)))
  (fuzz-entry "list length" (gen:list (gen:natural) :length 5) (v s)
    (and (listp v) (= (length v) 5)))
  (fuzz-entry "list length 0" (gen:list (gen:natural) :length 0) (v s)
    (null v))
  (fuzz-entry "list of lists"
      (gen:list (gen:list (gen:integer 0 3) :max-length 3)) (v s)
    (and (listp v)
         (every (lambda (x) (and (listp x) (fuzz-length-p x 0 3))) v)))
  (fuzz-entry "vector" (gen:vector (gen:integer) :min-length 1 :max-length 6)
      (v s)
    (and (simple-vector-p v) (fuzz-length-p v 1 6)))
  (fuzz-entry "tuple" (gen:tuple (gen:integer) (gen:boolean) (gen:keyword))
      (v s)
    (and (= 3 (length v)) (integerp (first v)) (keywordp (third v))))
  (fuzz-entry "tuple of nothing" (gen:tuple) (v s) (null v))
  (fuzz-entry "plist" (gen:plist (gen:keyword) (gen:integer) :max-length 4)
      (v s)
    (and (listp v) (evenp (length v)) (<= (length v) 8)
         (fuzz-distinct-p (loop for key in v by #'cddr collect key))))
  (fuzz-entry "alist" (gen:alist (gen:integer 0 5) (gen:boolean) :min-length 2)
      (v s)
    (and (every #'consp v) (>= (length v) 2) (fuzz-distinct-p v :key #'car)))
  (fuzz-entry "alist of every key"
      (gen:alist (gen:integer 0 2) (gen:boolean) :length 3) (v s)
    (and (= (length v) 3) (fuzz-distinct-p v :key #'car)))
  (fuzz-entry "hash-table"
      (gen:hash-table (gen:keyword) (gen:integer) :max-length 5) (v s)
    (and (hash-table-p v) (<= (hash-table-count v) 5)))
  (fuzz-entry "hash-table eql"
      (gen:hash-table (gen:integer 0 10) (gen:integer)
                      :test 'eql :min-length 1)
      (v s)
    (and (hash-table-p v) (<= 1 (hash-table-count v))
         (eq 'eql (hash-table-test v))))
  (fuzz-entry "set" (gen:set (gen:integer 0 10)) (v s)
    (and (listp v) (fuzz-distinct-p v)))
  (fuzz-entry "set of every value" (gen:set (gen:integer 0 3) :min-length 4)
      (v s)
    (and (= 4 (length v)) (fuzz-distinct-p v)))
  (fuzz-entry "set under a function"
      (gen:set (gen:integer -5 5)
               :test (lambda (a b) (= (abs a) (abs b))) :max-length 4)
      (v s)
    (and (<= (length v) 4) (fuzz-distinct-p v :key #'abs)))
  (fuzz-entry "shuffle list" (gen:shuffle '(1 2 3 4 5)) (v s)
    (and (listp v) (equal '(1 2 3 4 5) (sort (copy-list v) #'<))))
  (fuzz-entry "shuffle vector" (gen:shuffle #(1 2 3)) (v s)
    (and (vectorp v) (equal '(1 2 3) (sort (coerce v 'list) #'<))))
  (fuzz-entry "shuffle string" (gen:shuffle "abcd") (v s)
    (and (stringp v) (string= "abcd" (sort (copy-seq v) #'char<))))
  (fuzz-entry "shuffle bit vector" (gen:shuffle #*1100) (v s)
    (and (bit-vector-p v) (= 4 (length v)) (= 2 (count 1 v))))
  (fuzz-entry "shuffle adjustable vector"
      (gen:shuffle (make-array 3 :adjustable t :fill-pointer 3
                                 :initial-contents '(1 2 3)))
      (v s)
    (and (vectorp v) (equal '(1 2 3) (sort (coerce v 'list) #'<))))
  (fuzz-entry "shuffle nothing" (gen:shuffle '()) (v s) (null v))
  (fuzz-entry "shuffle one" (gen:shuffle #(x)) (v s) (equalp v #(x)))
  (fuzz-entry "subsequence" (gen:subsequence '(1 2 3 4)) (v s)
    (and (listp v) (equal v (sort (copy-list v) #'<))
         (subsetp v '(1 2 3 4))))
  (fuzz-entry "subsequence of nothing" (gen:subsequence #()) (v s) (null v))
  ;; Vectors and strings are collected on a stack that nested collections
  ;; share; an element given up half-way must leave nothing on it.
  (fuzz-entry "vector of strings"
      (gen:vector (gen:string :element (gen:character :digit) :max-length 3))
      (v s)
    (and (simple-vector-p v)
         (every (lambda (x) (and (stringp x) (every #'digit-char-p x))) v)))
  (fuzz-entry "vector of vectors of octets"
      (gen:vector (gen:vector (gen:octets :max-length 2) :max-length 3)) (v s)
    (and (simple-vector-p v)
         (every (lambda (x)
                  (and (simple-vector-p x)
                       (every (lambda (y)
                                (typep y '(simple-array (unsigned-byte 8)
                                           (*))))
                              x)))
                v)))
  (fuzz-entry "vector with elements given up"
      (let ((inner (gen:vector (gen:such-that #'evenp (gen:integer 0 9)
                                              :max-tries 1))))
        (gen:vector
         (gen:make-generator
          (lambda (source size)
            (multiple-value-bind (value rejected)
                (tc:catch-rejection (gen:draw inner source size))
              (if rejected :given-up value))))
         :max-length 5))
      (v s)
    (and (simple-vector-p v)
         (every (lambda (x)
                  (or (eq x :given-up)
                      (and (simple-vector-p x)
                           (every (lambda (y) (and (integerp y) (evenp y)))
                                  x))))
                v)))
  (fuzz-entry "string of a rejecting element"
      (gen:string :element (gen:such-that #'alpha-char-p
                                          (gen:character :alphanumeric)
                                          :max-tries 2))
      (v s)
    (and (stringp v) (every #'alpha-char-p v)))
  (fuzz-entry "symbol in a package of its own"
      (gen:symbol :package "TEST.CHECK.TESTS.FUZZ-SYMBOLS") (v s)
    (and (symbolp v)
         (<= 1 (length (symbol-name v)) 3)
         (every #'upper-case-p (symbol-name v))))
  ;; Combinators.
  (fuzz-entry "fmap" (gen:fmap #'1+ (gen:natural)) (v s)
    (fuzz-integer-in v 1 (1+ s)))
  (fuzz-entry "bind"
      (gen:bind (gen:integer 0 5)
                (lambda (n) (gen:list (gen:boolean) :length n)))
      (v s)
    (fuzz-length-p v 0 5))
  (fuzz-entry "such-that" (gen:such-that #'evenp (gen:integer 0 100)) (v s)
    (and (integerp v) (evenp v)))
  (fuzz-entry "such-that never" (gen:such-that (constantly nil) (gen:integer))
      (v s)
    nil)
  (fuzz-entry "one-of"
      (gen:one-of (gen:integer 0 5) (gen:boolean) (gen:return :x)) (v s)
    (or (integerp v) (member v '(t nil :x))))
  (fuzz-entry "one-of one" (gen:one-of (gen:return 1)) (v s) (eql v 1))
  (fuzz-entry "frequency"
      (gen:frequency (3 (gen:return :a))
                     (1 (gen:integer))
                     (0 (gen:return :never)))
      (v s)
    (or (eq v :a) (integerp v)))
  (fuzz-entry "weighted"
      (gen:weighted (list (cons 0 (gen:return :never))
                          (cons 5 (gen:return :b))))
      (v s)
    (eq v :b))
  (fuzz-entry "sized" (gen:sized (lambda (n) (gen:integer 0 (* 2 n)))) (v s)
    (fuzz-integer-in v 0 (* 2 s)))
  (fuzz-entry "resize" (gen:resize 3 (gen:integer)) (v s)
    (fuzz-integer-in v -3 3))
  (fuzz-entry "resize 0" (gen:resize 0 (gen:list (gen:integer))) (v s)
    (listp v))
  (fuzz-entry "scale" (gen:scale (lambda (n) (/ n 2)) (gen:natural)) (v s)
    (fuzz-integer-in v 0 (floor s 2)))
  (fuzz-entry "scale below zero"
      (gen:scale (lambda (n) (- n 50)) (gen:natural)) (v s)
    (fuzz-integer-in v 0 (max 0 (- s 50))))
  (fuzz-entry "recursive"
      (gen:recursive (gen:integer 0 9)
                     (lambda (inner) (gen:list inner :max-length 3)))
      (v s)
    (fuzz-nested-p v))
  (fuzz-entry "recursive of depth 0"
      (gen:recursive (gen:boolean) (lambda (inner) (gen:tuple inner inner))
                     :max-depth 0)
      (v s)
    (member v '(t nil)))
  (fuzz-entry "no-shrink" (gen:no-shrink (gen:list (gen:integer 0 5))) (v s)
    (and (listp v) (every #'integerp v)))
  (fuzz-entry "let"
      (gen:let ((low (gen:integer 0 10))
                (high (gen:integer low 20)))
        (cons low high))
      (v s)
    (and (<= 0 (car v) 10) (<= (car v) (cdr v) 20)))
  ;; Types.
  (dolist (type *fuzz-types*)
    (let ((type type))
      (fuzz-entry (format nil "of-type ~S" type) (gen:of-type type) (v s)
        (typep v type))))
  (setf *fuzz-catalogue* (nreverse *fuzz-catalogue*)))

(defun fuzz-catalogue ()
  "The catalogue, built on first use."
  (or *fuzz-catalogue* (fill-fuzz-catalogue)))

;;; Choice vectors and sizes

(defparameter *fuzz-all-ones* (1- (expt 2 64))
  "The greatest choice.")

(defun fuzz-vector-generator ()
  "A generator of choice vectors: mixed small and large words, and rows
of all ones, of zeros and of ones."
  (gen:fmap (lambda (words) (apply #'tc:choices words))
            (gen:one-of
             (gen:list (gen:one-of
                        (gen:integer 0 3)
                        (gen:integer 0 300)
                        (gen:integer 0 *fuzz-all-ones*)
                        (gen:element (list *fuzz-all-ones*
                                           (expt 2 63) (1- (expt 2 63))
                                           (expt 2 62) (1- (expt 2 62))
                                           (expt 2 32)))))
             (gen:list (gen:return *fuzz-all-ones*))
             (gen:list (gen:return 0))
             (gen:list (gen:return 1)))))

(defparameter *fuzz-sizes* (list 0 1 2 3 30 100 1000 100000 most-positive-fixnum)
  "The sizes generators are replayed at.")

(defun fuzz-fixed-vectors ()
  "Choice vectors every generator is replayed on: the empty one, and
short and overlong rows of zeros, of ones and of all ones."
  (flet ((row (length word)
           (make-array length :element-type '(unsigned-byte 64)
                              :initial-element word)))
    (list (tc:choices)
          (row 1 0) (row 300 0)
          (row 1 1) (row 300 1)
          (row 1 *fuzz-all-ones*) (row 300 *fuzz-all-ones*))))

;;; The checks

(defun fuzz-spans-well-formed-p (spans length)
  "True when every span of SPANS lies within a choice vector of LENGTH
and within its parent, which comes before it."
  (or (null spans)
      (let ((starts (tc::spans-starts spans))
            (ends (tc::spans-ends spans))
            (parents (tc::spans-parents spans)))
        (loop for span below (tc::spans-count spans)
              for parent = (aref parents span)
              always (and (<= 0 (aref starts span) (aref ends span) length)
                          (< parent span)
                          (or (minusp parent)
                              (<= (aref starts parent) (aref starts span)
                                  (aref ends span) (aref ends parent))))))))

(defun fuzz-replay-problem (generator domain vector size)
  "Replay VECTOR through GENERATOR at SIZE.  Return NIL when all is
well, or a string that says what is not.  An error propagates."
  (multiple-value-bind (value canonical spans status)
      (tc:replay-generator generator vector size :record-spans t)
    (cond ((not (member status '(:ok :reject :overrun)))
           (format nil "the status ~S" status))
          ((not (fuzz-spans-well-formed-p spans (length canonical)))
           "malformed spans")
          ((not (eq status :ok)) nil)
          ((not (funcall domain value size))
           (format nil "the value ~S outside the domain" value))
          (t
           (multiple-value-bind (value-again canonical-again spans-again
                                 status-again)
               (tc:replay-generator generator canonical size)
             (declare (ignore spans-again))
             (cond ((not (eq status-again :ok))
                    (format nil "the canonical form ending as ~S"
                            status-again))
                   ((not (equalp canonical canonical-again))
                    "a canonical form that is not a fixed point")
                   ((not (equalp value value-again))
                    (format nil "the canonical form giving ~S, not ~S"
                            value-again value))
                   (t nil)))))))

(defun fuzz-record-problem (generator domain seed size)
  "Draw from GENERATOR at SIZE with a PRNG seeded with SEED, and replay
what was recorded.  Return NIL when all is well, or a string that says
what is not."
  (let ((source (tc::make-source)))
    (tc::seed-rng (tc::source-rng source) seed)
    (multiple-value-bind (value status)
        (tc::call-with-case-exits (lambda () (gen:draw generator source size)))
      (cond ((not (eq status :ok)) nil)
            ((not (funcall domain value size))
             (format nil "the value ~S outside the domain" value))
            (t
             (let ((recorded (tc:source-choices source)))
               (multiple-value-bind (replayed canonical spans replay-status)
                   (tc:replay-generator generator recorded size)
                 (declare (ignore spans))
                 (cond ((not (eq replay-status :ok))
                        (format nil "the recorded choices ending as ~S"
                                replay-status))
                       ((not (equalp recorded canonical))
                        "recorded choices that are not canonical")
                       ((not (equalp value replayed))
                        (format nil "the recorded choices giving ~S, not ~S"
                                replayed value))
                       (t nil)))))))))

(defun fuzz-shrink-problem (generator vector size modulus)
  "Shrink the canonical form of VECTOR under GENERATOR with a predicate
that accepts a candidate when its hash is not a multiple of MODULUS.
Return NIL when all is well, or a string that says what is not."
  (multiple-value-bind (value canonical spans status)
      (tc:replay-generator generator vector size :record-spans t)
    (declare (ignore value))
    (when (eq status :ok)
      (let* ((current canonical)
             (runs 0)
             (result
               (block shrinking
                 (tc:shrink-choices
                  canonical spans
                  (lambda (candidate)
                    (when (> (incf runs) 2000)
                      (return-from shrinking current))
                    (multiple-value-bind (candidate-value candidate-canonical
                                          candidate-spans candidate-status)
                        (tc:replay-generator generator candidate size
                                             :record-spans t)
                      (declare (ignore candidate-value))
                      (when (and (eq candidate-status :ok)
                                 (tc:choices< candidate-canonical current)
                                 (plusp (mod (tc:hash-choices
                                              candidate-canonical)
                                             modulus)))
                        (setf current candidate-canonical)
                        (values candidate-canonical candidate-spans))))))))
        (cond ((not (equalp result current))
               "a result that is not the vector accepted last")
              ((not (or (equalp result canonical)
                        (tc:choices< result canonical)))
               "a result larger than the start")
              (t nil))))))

(defun fuzz-failure-text (result)
  "What the failure of RESULT, a failed run of a fuzz property, found."
  (let* ((failure (tc:result-failure result))
         (observation (tc:failure-minimal-observation failure)))
    (format nil "~(~A~) with ~{~S~^, ~}~@[: ~A~]~@[; ~A~]"
            (tc:failure-class failure)
            (coerce (tc:observation-values observation) 'list)
            (tc:observation-note observation :problem)
            (tc:observation-condition observation))))

(defmacro fuzz-property (bindings problem-form)
  "A property over BINDINGS that fails when PROBLEM-FORM returns a
string, which goes into the observation."
  `(tc:for-all ,bindings
     (let ((problem ,problem-form))
       (when problem
         (tc:observe :problem problem))
       (null problem))))

;;; The tests

(define-test replaying-any-vector-yields-a-value-in-the-domain
  :parent robustness
  (loop for (name generator domain) in (fuzz-catalogue)
        do (let ((problem
                   (handler-case
                       (loop for size in *fuzz-sizes*
                               thereis (loop for vector in (fuzz-fixed-vectors)
                                               thereis (fuzz-replay-problem
                                                        generator domain
                                                        vector size)))
                     (error (condition)
                       (format nil "the error ~A" condition)))))
             (false problem "~A, on a fixed vector: ~A" name problem))
           (let ((result (quiet-check
                          (fuzz-property ((vector (fuzz-vector-generator))
                                          (size (gen:element *fuzz-sizes*)))
                            (fuzz-replay-problem generator domain vector size))
                          :cases 120 :seed 7 :shrink-attempts 300)))
             (true (tc:result-passed-p result)
                   "~A: ~A" name
                   (and (tc:result-failure result)
                        (fuzz-failure-text result))))))

(define-test a-fresh-value-lies-in-the-domain-and-replays
  :parent robustness
  (loop for (name generator domain) in (fuzz-catalogue)
        do (let ((result (quiet-check
                          (fuzz-property
                              ((seed (gen:integer 0 *fuzz-all-ones*))
                               (size (gen:element
                                      (list 0 1 30 100 5000
                                            most-positive-fixnum))))
                            (fuzz-record-problem generator domain seed size))
                          :cases 60 :seed 3 :shrink-attempts 100)))
             (true (tc:result-passed-p result)
                   "~A: ~A" name
                   (and (tc:result-failure result)
                        (fuzz-failure-text result))))))

(define-test the-shrink-passes-survive-an-arbitrary-predicate
  :parent robustness
  (loop for (name generator) in (fuzz-catalogue)
        do (let ((result (quiet-check
                          (fuzz-property ((vector (fuzz-vector-generator))
                                          (size (gen:element '(0 1 3 30 100)))
                                          (modulus (gen:element '(2 3 5 1000))))
                            (fuzz-shrink-problem generator vector size modulus))
                          :cases 25 :seed 11 :shrink-attempts 100)))
             (true (tc:result-passed-p result)
                   "~A: ~A" name
                   (and (tc:result-failure result)
                        (fuzz-failure-text result))))))

(define-test an-invalid-type-is-refused-when-the-generator-is-made
  :parent robustness
  (dolist (type *fuzz-invalid-types*)
    (fail (gen:of-type type) error "~S made a generator." type)))

;;; Failures the fuzzing found

(define-test a-float-bound-near-the-largest-float-does-not-overflow
  :parent robustness
  ;; Found by fuzzing: with one bound only, record mode added a random
  ;; magnitude to the bound in float arithmetic.  Near the largest float
  ;; that overflowed: an error on implementations that trap, an infinity
  ;; on the others, and then an error from decoding the infinity.
  (let ((bad '()))
    (loop for (generator low high)
            in (list (list (gen:double :min 1d300) 1d300 nil)
                     (list (gen:double :max -1d300) nil -1d300)
                     (list (gen:double :min most-positive-double-float)
                           most-positive-double-float nil)
                     (list (gen:float :min 1e38) 1e38 nil)
                     (list (gen:float :max -1e38) nil -1e38))
          do (dolist (size '(0 30 1000))
               (dotimes (seed 300)
                 (let ((value (handler-case
                                  (gen:generate generator :size size :seed seed)
                                (error (condition) condition))))
                   (unless (and (floatp value)
                                (or (null low) (<= low value))
                                (or (null high) (<= value high))
                                (<= (abs value)
                                    (if (typep value 'double-float)
                                        most-positive-double-float
                                        most-positive-single-float)))
                     (push (list value size seed) bad))))))
    (p:is equal '() bad)))
