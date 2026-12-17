;;;; types.lisp --- generators from type specifiers (plan 4.3)

(in-package #:test.check)

(defgeneric gen:type-generator (name arguments)
  (:documentation
   "Return a generator for the type specifier (NAME . ARGUMENTS), where a
type given as a bare symbol has no arguments.  `gen:of-type` calls this.
Methods specialise on NAME with an EQL specialiser; define one to teach
`gen:of-type` a type of your own.  The default method expands a type
defined with DEFTYPE and signals an error for anything else."))

(defun gen:of-type (type)
  "A generator of values of the type specifier TYPE.

  (gen:of-type '(integer 0 100))
  (gen:of-type '(or null string))
  (gen:of-type '(member :red :green :blue))

Supported are the numeric types with their bounds, BOOLEAN, NULL,
CHARACTER and its subtypes, STRING, SYMBOL, KEYWORD, LIST, CONS, VECTOR
and one-dimensional ARRAY types, HASH-TABLE, MEMBER, EQL, OR, AND, T, and
types defined with DEFTYPE that expand to these.  A binding form never
takes a bare type specifier; wrap it in this function."
  (if (consp type)
      (gen:type-generator (car type) (cdr type))
      (gen:type-generator type '())))

(defmethod gen:type-generator (name arguments)
  (let ((type (if arguments (cons name arguments) name)))
    (multiple-value-bind (expansion expanded) (expand-type type)
      (if expanded
          (gen:of-type expansion)
          (error "gen:of-type knows no generator for the type ~S.  Define ~
                  a method on gen:type-generator for ~S." type name)))))

(defmacro define-type-generator (name lambda-list &body body)
  "Define the method of `gen:type-generator` for the type named NAME.
LAMBDA-LIST destructures the arguments of the type specifier."
  (alexandria:with-gensyms (type-name arguments)
    `(defmethod gen:type-generator ((,type-name (eql ',name)) ,arguments)
       (destructuring-bind ,lambda-list ,arguments
         ,@body))))

;;; Numbers

(defun integer-bound (bound direction)
  "The inclusive integer bound for the type-specifier bound BOUND: * is
NIL, and an exclusive bound (N) moves one step in DIRECTION."
  (cond ((eq bound '*) nil)
        ((consp bound) (+ (car bound) direction))
        (t bound)))

(defun real-bounds-generator (generator low high)
  "GENERATOR restricted to the type-specifier bounds LOW and HIGH when
one of them is exclusive."
  (if (or (consp low) (consp high))
      (gen:such-that (lambda (value)
                       (and (or (not (consp low)) (> value (car low)))
                            (or (not (consp high)) (< value (car high)))))
                     generator)
      generator))

(defun bound-value (bound)
  "The number in the type-specifier bound BOUND, or NIL for *."
  (cond ((eq bound '*) nil)
        ((consp bound) (car bound))
        (t bound)))

(define-type-generator integer (&optional (low '*) (high '*))
  (gen:integer (integer-bound low 1) (integer-bound high -1)))

(define-type-generator fixnum ()
  (gen:integer most-negative-fixnum most-positive-fixnum))

(define-type-generator unsigned-byte (&optional (bits '*))
  (if (eq bits '*)
      (gen:natural)
      (gen:integer 0 (1- (ash 1 bits)))))

(define-type-generator signed-byte (&optional (bits '*))
  (if (eq bits '*)
      (gen:integer)
      (gen:integer (- (ash 1 (1- bits))) (1- (ash 1 (1- bits))))))

(define-type-generator bit ()
  (gen:integer 0 1))

(define-type-generator mod (modulus)
  (gen:integer 0 (1- modulus)))

(defun float-type-generator (constructor low high)
  "A float generator made by CONSTRUCTOR for the bounds LOW and HIGH."
  (real-bounds-generator
   (funcall constructor :min (bound-value low) :max (bound-value high))
   low high))

(define-type-generator single-float (&optional (low '*) (high '*))
  (float-type-generator #'gen:float low high))

(define-type-generator short-float (&optional (low '*) (high '*))
  (float-type-generator #'gen:float low high))

(define-type-generator double-float (&optional (low '*) (high '*))
  (float-type-generator #'gen:double low high))

(define-type-generator long-float (&optional (low '*) (high '*))
  (if (subtypep 'long-float 'double-float)
      (float-type-generator #'gen:double low high)
      ;; LONG-FLOAT is a format of its own here.  The values are those of
      ;; DOUBLE-FLOAT in that format, held to bounds that no double meets.
      (let ((min (bound-value low))
            (max (bound-value high)))
        (flet ((double-bound (bound)
                 (and bound
                      (max most-negative-double-float
                           (min most-positive-double-float
                                (rational bound))))))
          (real-bounds-generator
           (gen:fmap (lambda (value)
                       (let ((value (coerce value 'long-float)))
                         (cond ((and min (< value min))
                                (coerce min 'long-float))
                               ((and max (> value max))
                                (coerce max 'long-float))
                               (t value))))
                     (gen:double :min (double-bound min)
                                 :max (double-bound max)))
           low high)))))

(define-type-generator float (&optional (low '*) (high '*))
  (gen:one-of (float-type-generator #'gen:double low high)
              (float-type-generator #'gen:float low high)))

(define-type-generator ratio ()
  ;; An integer plus a proper fraction is never an integer, so every draw
  ;; yields a ratio, at size 0 as well.
  (gen:let ((whole (gen:integer))
            (denominator (gen:integer 2 nil))
            (numerator (gen:integer 1 (1- denominator))))
    (+ whole (/ numerator denominator))))

(define-type-generator rational (&optional (low '*) (high '*))
  ;; Every draw yields a value within the bounds, exclusive ones included:
  ;; nothing is filtered, so nothing is rejected at any size.
  (let ((min (bound-value low))
        (max (bound-value high))
        (above (if (consp low) 1 0))
        (below (if (consp high) 1 0)))
    (when (and min max
               (or (> min max)
                   (and (= min max) (or (consp low) (consp high)))))
      (error "gen:of-type: no rational number is of the type ~S."
             (list 'rational low high)))
    (cond ((and min max)
           ;; A fraction of the way from MIN to MAX that is above 0 when
           ;; MIN is excluded and always below 1.
           (gen:let ((numerator (gen:natural))
                     (extra (gen:natural)))
             (+ min (* (- max min)
                       (/ (+ numerator above)
                          (+ 1 numerator above extra))))))
          (min (gen:let ((numerator (gen:natural))
                         (denominator (gen:integer 1 nil)))
                 (+ min (/ (+ numerator above) denominator))))
          (max (gen:let ((numerator (gen:natural))
                         (denominator (gen:integer 1 nil)))
                 (- max (/ (+ numerator below) denominator))))
          (t (gen:ratio)))))

(define-type-generator real (&optional (low '*) (high '*))
  (gen:one-of (gen:type-generator 'rational (list low high))
              (gen:type-generator 'double-float (list low high))))

(define-type-generator number ()
  (gen:one-of (gen:integer) (gen:ratio) (gen:double)))

;;; Symbols and characters

(define-type-generator boolean ()
  (gen:boolean))

(define-type-generator null ()
  (gen:return nil))

(define-type-generator symbol ()
  (gen:symbol))

(define-type-generator keyword ()
  (gen:keyword))

(define-type-generator character ()
  (gen:character))

(define-type-generator base-char ()
  (gen:character :ascii))

(define-type-generator standard-char ()
  (gen:character :ascii))

;;; Sequences

(defun dimension-length (dimensions)
  "The exact length a one-dimensional array type asks for, or NIL."
  (cond ((eq dimensions '*) nil)
        ((integerp dimensions)
         (unless (= dimensions 1)
           (error "gen:of-type generates one-dimensional arrays only."))
         nil)
        ((and (consp dimensions) (null (cdr dimensions)))
         (if (eq (car dimensions) '*) nil (car dimensions)))
        (t (error "gen:of-type generates one-dimensional arrays only."))))

(defun typed-vector-generator (element-type length)
  "A generator of vectors specialised for ELEMENT-TYPE, of LENGTH
elements when LENGTH is an integer."
  (let ((element-type (if (eq element-type '*) t element-type)))
    (gen:fmap (lambda (elements)
                (make-array (length elements) :element-type element-type
                                              :initial-contents elements))
              (gen:list (gen:of-type element-type)
                        :length (if (eq length '*) nil length)))))

(define-type-generator string (&optional (length '*))
  (gen:string :length (if (eq length '*) nil length)))

(define-type-generator simple-string (&optional (length '*))
  (gen:string :length (if (eq length '*) nil length)))

(define-type-generator base-string (&optional (length '*))
  (gen:fmap (lambda (string) (coerce string 'simple-base-string))
            (gen:ascii-string :length (if (eq length '*) nil length))))

(define-type-generator simple-base-string (&optional (length '*))
  (gen:type-generator 'base-string (list length)))

(define-type-generator vector (&optional (element-type '*) (length '*))
  (typed-vector-generator element-type length))

(define-type-generator simple-vector (&optional (length '*))
  (typed-vector-generator t length))

(define-type-generator array (&optional (element-type '*) (dimensions '*))
  (typed-vector-generator element-type (dimension-length dimensions)))

(define-type-generator simple-array (&optional (element-type '*)
                                               (dimensions '*))
  (typed-vector-generator element-type (dimension-length dimensions)))

(define-type-generator bit-vector (&optional (length '*))
  (typed-vector-generator 'bit length))

(define-type-generator simple-bit-vector (&optional (length '*))
  (typed-vector-generator 'bit length))

(define-type-generator list ()
  (gen:list (gen:of-type t)))

(define-type-generator cons (&optional (car-type '*) (cdr-type '*))
  (gen:let ((car (gen:of-type (if (eq car-type '*) t car-type)))
            (cdr (gen:of-type (if (eq cdr-type '*) t cdr-type))))
    (cons car cdr)))

(define-type-generator sequence ()
  (gen:one-of (gen:of-type 'list) (gen:of-type 'vector)))

(define-type-generator hash-table ()
  (gen:hash-table (gen:of-type 'atom) (gen:of-type t)))

;;; Combinations

(define-type-generator member (&rest objects)
  (gen:element objects))

(define-type-generator eql (object)
  (gen:return object))

(define-type-generator or (&rest types)
  (apply #'gen:one-of (mapcar #'gen:of-type types)))

(define-type-generator and (first &rest more)
  (if more
      (let ((type `(and ,first ,@more)))
        (gen:such-that (lambda (value) (typep value type))
                       (gen:of-type first)))
      (gen:of-type first)))

(define-type-generator atom ()
  (gen:one-of (gen:integer) (gen:boolean) (gen:keyword) (gen:ascii-string)
              (gen:character) (gen:double)))

(define-type-generator t ()
  (gen:recursive (gen:of-type 'atom)
                 (lambda (inner) (gen:list inner :max-length 4))
                 :max-depth 2))
