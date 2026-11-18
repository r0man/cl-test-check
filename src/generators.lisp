;;;; generators.lisp --- the generator library (plan 4.3)
;;;;
;;;; Encoding rules that make shrinking work:
;;;;
;;;; - Choice 0 is the simplest value of every draw, and a lower choice
;;;;   never gives a more complex value.
;;;; - Integers are stored as their distance from the bound nearest zero,
;;;;   with the sign in the low bit.
;;;; - Collections draw a "one more?" choice before each element and no
;;;;   length prefix, so deleting an element's span deletes the element.
;;;; - Alternatives are stored by index, the first being the simplest.

(in-package #:test.check)

;;; Integers

(defmacro decode-range-choice (choice min max)
  "The integer in [MIN, MAX] that CHOICE stands for.  All three are
variables.  The values are numbered by their distance from the bound
nearest zero.  In a range that contains zero the choice is twice the
magnitude plus a sign in the low bit, 1 for negative: 0, -0, 1, -1, 2,
-2 ...  Once the shorter side is used up, the choices go on along the
longer one."
  `(cond ((>= ,min 0) (+ ,min ,choice))
         ((<= ,max 0) (- ,max ,choice))
         (t
          (let ((shorter (min (- ,min) ,max))
                (magnitude (ash ,choice -1)))
            (cond ((<= magnitude shorter)
                   (if (evenp ,choice) magnitude (- magnitude)))
                  ((> ,max shorter) (- ,choice shorter 1))
                  (t (- (+ shorter 1) ,choice)))))))

(deftype small-width ()
  "The width of an integer range whose arithmetic stays in fixnums."
  '(unsigned-byte 60))

(declaim (inline draw-fixnum-range))
(defun draw-fixnum-range (source min max)
  "Draw an integer in [MIN, MAX], fixnums no more than a `small-width`
apart, as one choice."
  (declare (type source source) (type fixnum min max))
  (let* ((width (- max min))
         (signed (< min 0 max))
         (span (if signed (span-start source :signed) -1))
         ;; A signed range has one choice more: both 0 and 1 mean zero.
         (choice (draw-choice source (if signed (1+ width) width))))
    (declare (type small-width width) (type (unsigned-byte 61) choice))
    (span-end source span)
    ;; The value lies between two fixnums.  Saying so spares the compiler
    ;; the code that boxes a sum too large for a fixnum.
    (the fixnum (decode-range-choice choice min max))))

(defun random-bits (rng count)
  "A uniformly distributed integer of at most COUNT bits."
  (let ((value 0))
    (loop while (>= count 64)
          do (setf value (logior (ash value 64) (rng-next rng)))
             (decf count 64))
    (if (plusp count)
        (logior (ash value count) (rng-below rng (1- (ash 1 count))))
        value)))

(defun draw-magnitude (source bound)
  "Draw an integer in [0, BOUND] as a limb count followed by that many
64-bit limbs, most significant first, so that shortlex order on the
choices follows the magnitude.  Bit lengths are uniformly distributed."
  (let ((max-limbs (ceiling (integer-length bound) 64)))
    (if (source-replaying-p source)
        (let ((count (draw-choice source max-limbs))
              (magnitude 0))
          (dotimes (i count)
            (setf magnitude
                  (logior (ash magnitude 64)
                          (draw-choice source #xFFFFFFFFFFFFFFFF))))
          (min magnitude bound))
        (let* ((rng (source-rng source))
               (bits (rng-below rng (integer-length bound)))
               (magnitude (min bound (random-bits rng bits)))
               (count (ceiling (integer-length magnitude) 64)))
          (draw-forced source count)
          (loop for limb from (1- count) downto 0
                do (draw-forced source (ldb (byte 64 (* 64 limb)) magnitude)))
          magnitude))))

(defun draw-integer-range (source min max)
  "Draw an integer in [MIN, MAX], whatever its width."
  (let ((width (- max min)))
    (cond ((and (typep min 'fixnum) (typep max 'fixnum)
                (typep width 'small-width))
           (draw-fixnum-range source min max))
          ((typep (1+ width) 'u64)
           (let* ((signed (< min 0 max))
                  (span (if signed (span-start source :signed) -1))
                  (choice (draw-choice source (if signed (1+ width) width))))
             (span-end source span)
             (decode-range-choice choice min max)))
          ;; Wider than one choice: a sign, a limb count, the limbs.
          ((>= min 0) (+ min (draw-magnitude source width)))
          ((<= max 0) (- max (draw-magnitude source width)))
          ((draw-boolean source) (- -1 (draw-magnitude source (- -1 min))))
          (t (draw-magnitude source max)))))

(defun gen:integer (&optional min max)
  "A generator of integers in [MIN, MAX], bounds included.

Without bounds the range is [-size, size].  With one bound, pass NIL for
the other; the range then reaches SIZE away from the bound given.
Bounds may be bignums.  Values shrink toward zero, or toward the bound
nearest zero, and a negative value shrinks toward its positive
counterpart."
  (check-type min (or null integer))
  (check-type max (or null integer))
  (cond ((and min max)
         (unless (<= min max)
           (error "gen:integer: the lower bound ~D is above the upper ~
                   bound ~D." min max))
         (if (and (typep min 'fixnum) (typep max 'fixnum)
                  (typep (- max min) 'small-width))
             (generator (source size)
               (draw-fixnum-range source min max))
             (generator (source size)
               (draw-integer-range source min max))))
        (min (generator (source size)
               (draw-integer-range source min (+ min size))))
        (max (generator (source size)
               (draw-integer-range source (- max size) max)))
        (t (generator (source size)
             (let* ((span (span-start source :signed))
                    (choice (draw-choice source (1+ (* 2 size))))
                    (magnitude (ash choice -1)))
               (declare (type (unsigned-byte 63) choice magnitude))
               (span-end source span)
               (if (evenp choice) magnitude (- magnitude)))))))

(defun gen:natural ()
  "A generator of integers in [0, size].  Values shrink toward 0."
  (generator (source size)
    (let ((choice (draw-choice source size)))
      (declare (type size choice))
      choice)))

(defun gen:boolean ()
  "A generator of T and NIL.  Values shrink toward NIL."
  (generator (source size)
    (draw-boolean source)))

(defun gen:ratio ()
  "A generator of rational numbers: an integer in [-size, size] over a
denominator in [1, size + 1].  A value whose denominator divides its
numerator is an integer.  Values shrink toward 0."
  (gen:let ((numerator (gen:integer))
            (denominator (gen:integer 1 nil)))
    (/ numerator denominator)))

(defun gen:element (sequence)
  "A generator of the elements of SEQUENCE, chosen uniformly.  Values
shrink toward the first element."
  (let* ((elements (coerce sequence 'simple-vector))
         (last (1- (length elements))))
    (when (minusp last)
      (error "gen:element needs a non-empty sequence."))
    (generator (source size)
      (svref elements (draw-choice source last)))))

;;; Floats
;;;
;;; A float is drawn as two choices: a sign and a 64-bit (32-bit for single
;;; floats) key in which small non-negative integers order first.  A key
;;; with its top bit clear is that integer.  With the top bit set, the key
;;; holds an exponent and a mantissa: exponents order 0, 1, 2 ... and then
;;; -1, -2 ..., and the fractional bits of the mantissa are reversed, so
;;; that a value with fewer fractional digits has the smaller key.  This
;;; is the encoding Hypothesis uses.  Subnormal numbers, infinities and
;;; NaNs are not generated.

(defstruct (float-layout (:constructor make-float-layout
                             (prototype mantissa-bits exponent-bits))
                         (:copier nil) (:predicate nil))
  "The shape of a binary floating-point format."
  (prototype 0d0 :type float :read-only t)
  (mantissa-bits 52 :type (integer 1 64) :read-only t)
  (exponent-bits 11 :type (integer 1 16) :read-only t))

(defun float-layout-bias (layout)
  "The largest exponent of a finite number in LAYOUT."
  (1- (ash 1 (1- (float-layout-exponent-bits layout)))))

(defun float-layout-max-key (layout)
  "The largest key of LAYOUT."
  (1- (ash 1 (+ 1 (float-layout-mantissa-bits layout)
                (float-layout-exponent-bits layout)))))

(defparameter *double-layout* (make-float-layout 1d0 52 11)
  "The layout of IEEE double precision.")

(defparameter *single-layout* (make-float-layout 1f0 23 8)
  "The layout of IEEE single precision.")

(defun reverse-bits (integer count)
  "INTEGER with its low COUNT bits in reverse order."
  (declare (type u64 integer) (type (integer 0 64) count))
  (let ((result 0))
    (declare (type u64 result))
    (dotimes (i count result)
      (setf result (logior (u64<< result 1) (ldb (byte 1 i) integer))))))

(defun reorder-mantissa (mantissa exponent bits)
  "Reverse the fractional bits of MANTISSA, a BITS-bit mantissa of a
number with the binary EXPONENT.  The operation is its own inverse."
  (cond ((minusp exponent) (reverse-bits mantissa bits))
        ((< exponent bits)
         (let ((fractional (- bits exponent)))
           (dpb (reverse-bits mantissa fractional) (byte fractional 0)
                mantissa)))
        (t mantissa)))

(defun key-float (key layout)
  "The non-negative float that KEY stands for in LAYOUT."
  (let* ((prototype (float-layout-prototype layout))
         (bits (float-layout-mantissa-bits layout))
         (exponent-bits (float-layout-exponent-bits layout))
         (bias (float-layout-bias layout)))
    (if (not (logbitp (+ bits exponent-bits) key))
        ;; An integer key.  Only the integers that the format holds
        ;; exactly have one; the keys above them all mean the largest.
        (float (min key (1- (ash 1 (1+ bits)))) prototype)
        (let* ((position (ldb (byte exponent-bits bits) key))
               (exponent (if (<= position bias) position (- bias position))))
          (if (>= position (* 2 bias))
              ;; The positions of subnormal numbers, infinities and NaNs
              ;; are the last ones.  They mean the largest finite number,
              ;; so that the largest keys do not give a simple value.
              (scale-float (float (1- (ash 1 (1+ bits))) prototype)
                           (- bias bits))
              (scale-float
               (float (+ (ash 1 bits)
                         (reorder-mantissa (ldb (byte bits 0) key)
                                           exponent bits))
                      prototype)
               (- exponent bits)))))))

(defun float-key (float layout)
  "The key that record mode writes for the non-negative, finite FLOAT in
LAYOUT: the integer key when FLOAT is an integer that the format holds
exactly, else the key made of its exponent and mantissa."
  (let* ((bits (float-layout-mantissa-bits layout))
         (exponent-bits (float-layout-exponent-bits layout))
         (bias (float-layout-bias layout)))
    (multiple-value-bind (integer fraction) (truncate float)
      (if (and (zerop fraction) (< integer (ash 1 (1+ bits))))
          integer
          (multiple-value-bind (significand scale) (integer-decode-float float)
            (if (< (integer-length significand) (1+ bits))
                0                       ; subnormal: not generated
                (let ((exponent (+ scale bits)))
                  (logior (ash 1 (+ bits exponent-bits))
                          (ash (if (minusp exponent) (- bias exponent) exponent)
                               bits)
                          (reorder-mantissa (- significand (ash 1 bits))
                                            exponent bits)))))))))

(defun random-magnitude (rng size layout)
  "A non-negative float for record mode: mostly small numbers with short
fractions, sometimes anything the format can hold."
  (let* ((prototype (float-layout-prototype layout))
         (bits (float-layout-mantissa-bits layout))
         (bias (float-layout-bias layout)))
    (case (rng-below rng 7)
      ((0 1 2) (float (rng-below rng size) prototype))
      ((3 4)
       (let ((digits (1+ (rng-below rng 15))))
         (float (+ (rng-below rng size)
                   (/ (rng-below rng (1- (ash 1 digits))) (ash 1 digits)))
                prototype)))
      (5 (scale-float (float (+ (ash 1 bits) (rng-below rng (1- (ash 1 bits))))
                             prototype)
                      (- (rng-below rng (1- (* 2 bias))) (1- bias) bits)))
      (t (let ((specials (if (typep prototype 'double-float)
                             (vector 0d0 1d0 0.5d0 double-float-epsilon
                                     least-positive-normalized-double-float
                                     most-positive-double-float)
                             (vector 0f0 1f0 0.5f0 single-float-epsilon
                                     least-positive-normalized-single-float
                                     most-positive-single-float))))
           (svref specials (rng-below rng (1- (length specials)))))))))

(defun offset-float (base offset prototype)
  "BASE plus OFFSET as a float of the format of PROTOTYPE.  The sum is
formed in rational arithmetic and held to the finite range of the format:
a float sum overflows for a bound near the largest float, which signals
an error or gives an infinity, depending on the implementation."
  (let ((largest (if (typep prototype 'double-float)
                     most-positive-double-float
                     most-positive-single-float))
        (sum (+ (rational base) (rational offset))))
    (cond ((> sum (rational largest)) largest)
          ((< sum (- (rational largest))) (- largest))
          (t (float sum prototype)))))

(defun random-float-in (rng size layout min max)
  "A float for record mode within the optional bounds MIN and MAX."
  (let ((prototype (float-layout-prototype layout)))
    (flet ((clamp (value)
             (cond ((and min (< value min)) min)
                   ((and max (> value max)) max)
                   (t value))))
      (cond ((and min max)
             (case (rng-below rng 9)
               (0 min)
               (1 max)
               (2 (clamp (float 0 prototype)))
               (t (clamp (float (+ (rational min)
                                   (* (- (rational max) (rational min))
                                      (/ (rng-below rng (1- (ash 1 53)))
                                         (ash 1 53))))
                                prototype)))))
            (min (clamp (offset-float min (random-magnitude rng size layout)
                                      prototype)))
            (max (clamp (offset-float max
                                      (- (random-magnitude rng size layout))
                                      prototype)))
            ((zerop (rng-below rng 1)) (random-magnitude rng size layout))
            (t (- (random-magnitude rng size layout)))))))

(defun float-generator (layout min max)
  "A generator of floats in LAYOUT within the optional bounds.

The key of a draw is the distance of the value from the simplest value
in range, which is zero when the range holds it and the bound nearest
zero otherwise.  Choice 0 is therefore that value, as for integers, and
a key too large for the range means the far bound."
  (let* ((prototype (float-layout-prototype layout))
         (min (and min (float min prototype)))
         (max (and max (float max prototype)))
         (max-key (float-layout-max-key layout))
         (base (cond ((and min (plusp min)) min)
                     ((and max (minusp max)) max)
                     (t (float 0 prototype))))
         (signed (zerop base))
         (direction (if (and max (minusp max)) -1 1)))
    (when (and min max (> min max))
      (error "The lower bound ~S is above the upper bound ~S." min max))
    (flet ((clamp (value)
             (cond ((and min (< value min)) min)
                   ((and max (> value max)) max)
                   (t value))))
      (generator (source size)
        ;; In record mode the value is decided first and then written as
        ;; choices; the result is always decoded from the choices.
        (let* ((recorded (unless (source-replaying-p source)
                           (random-float-in (source-rng source) size layout
                                            min max)))
               (negative (cond ((not signed) (draw-constrained source 0))
                               (recorded
                                (draw-forced source
                                             (if (minusp recorded) 1 0)))
                               (t (draw-choice source 1))))
               (key (if recorded
                        (draw-forced
                         source
                         (float-key (float (abs (- (rational recorded)
                                                   (rational base)))
                                           prototype)
                                    layout))
                        (draw-choice source max-key)))
               (distance (key-float key layout)))
          (clamp (offset-float base
                               (if (or (= negative 1) (= direction -1))
                                   (- distance)
                                   distance)
                               prototype)))))))

(defun gen:float (&key min max)
  "A generator of single floats within the optional bounds MIN and MAX.
Values shrink toward small non-negative integers and toward few
fractional digits.  Subnormal numbers, infinities and NaNs are not
generated."
  (float-generator *single-layout* min max))

(defun gen:double (&key min max)
  "A generator of double floats within the optional bounds MIN and MAX.
Values shrink toward small non-negative integers and toward few
fractional digits.  Subnormal numbers, infinities and NaNs are not
generated."
  (float-generator *double-layout* min max))

;;; Characters

(alexandria:define-constant +simple-characters+
    (concatenate 'string
                 "abcdefghijklmnopqrstuvwxyz"
                 "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
                 "0123456789"
                 " !\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~")
  :test #'string=
  :documentation
  "The printable ASCII characters, simplest first.")

(defun choice-character (choice)
  "The character CHOICE stands for: the printable ASCII characters in
the order of `+simple-characters+`, then the control characters, then
every other code point in code order, without the surrogates."
  (declare (type index choice))
  (cond ((< choice 95) (schar +simple-characters+ choice))
        ((< choice 127) (code-char (- choice 95)))
        (t (let ((code (if (< choice #xD800) choice (+ choice #x800))))
             (or (and (< code char-code-limit) (code-char code))
                 #\a)))))

(defun character-set (set)
  "The characters of the named character SET as a string, simplest
first, or NIL for :UNICODE."
  (etypecase set
    (string set)
    ((eql :unicode) nil)
    ((eql :ascii) +simple-characters+)
    ((eql :alphanumeric) (subseq +simple-characters+ 0 62))
    ((eql :alpha) (subseq +simple-characters+ 0 52))
    ((eql :digit) (subseq +simple-characters+ 52 62))))

(defun gen:character (&optional (set :unicode))
  "A generator of characters from SET: :UNICODE (every character the
implementation has, except surrogates), :ASCII (printable ASCII),
:ALPHANUMERIC, :ALPHA, :DIGIT, or a string of the characters to choose
from.  Values shrink toward #\\a, or toward the first character of the
string."
  (let ((characters (character-set set)))
    (if characters
        (gen:element characters)
        (let ((last (- (min char-code-limit #x110000) #x800 1)))
          (generator (source size)
            (choice-character
             (with-choice (source last)
               ;; Half printable ASCII, a quarter below U+0800, the rest
               ;; anywhere.
               (let ((rng (source-rng source)))
                 (case (rng-below rng 3)
                   ((0 1) (rng-below rng 94))
                   (2 (rng-below rng (min last #x7FF)))
                   (t (rng-below rng last)))))))))))

;;; Collections

(defmacro do-elements ((source size min max) &body body)
  "Run BODY once for each element of a collection of between MIN and MAX
elements drawn from SOURCE at SIZE.  BODY draws the element and returns
true when the collection took it; a duplicate that a set refuses returns
false and does not count.

Before each element the loop draws a \"one more?\" choice, and it marks
that choice and the element as one span.  In record mode the length is
picked up front, uniformly in [MIN, MIN + SIZE], without being a choice:
the choices only say \"one more\" until it is reached."
  (alexandria:with-gensyms (src low high count target stalls more span)
    `(let* ((,src ,source)
            (,low ,min)
            (,high ,max)
            (,count 0)
            (,stalls 0)
            (,target (if (source-replaying-p ,src)
                         0
                         (+ ,low (the size
                                      (rng-below (source-rng ,src)
                                                 (min ,size
                                                      (- ,high ,low))))))))
       (declare (type size ,low ,high ,count ,target ,stalls))
       (loop
         ;; The span of an element begins with its "one more?" choice.
         (let* ((,span (span-start ,src :element))
                (,more (cond ((< ,count ,low) (draw-constrained ,src 1))
                             ((>= ,count ,high) (draw-constrained ,src 0))
                             ((source-replaying-p ,src) (draw-choice ,src 1))
                             ((< ,count ,target) (draw-forced ,src 1))
                             (t (draw-forced ,src 0)))))
           (when (zerop ,more)
             (span-cancel ,src ,span)
             (return))
           (cond ((progn ,@body)
                  (setf ,count (1+ ,count)
                        ,stalls 0))
                 ;; Ten duplicates in a row: the element generator has
                 ;; probably run out of distinct values.
                 ((< (incf ,stalls) 10))
                 ((< ,count ,low) (reject))
                 (t (setf ,target ,count)))
           (span-end ,src ,span))))))

(defun length-bounds (length min-length max-length)
  "The least and the greatest length a collection may have, from the
keyword arguments of a collection generator."
  (let ((min (or length min-length 0))
        (max (or length max-length most-positive-fixnum)))
    (check-type min size)
    (check-type max size)
    (unless (<= min max)
      (error "The minimum length ~D is above the maximum length ~D." min max))
    (values min max)))

(defmacro collection-generator ((element min max) result-form)
  "A generator that collects the values of the generator ELEMENT into a
list of between MIN and MAX elements and yields RESULT-FORM, in which
ELEMENTS is bound to that list."
  `(generator (source size)
     (let* ((head (list nil))
            (tail head))
       (declare (dynamic-extent head))
       (do-elements (source size ,min ,max)
         (setf tail (setf (cdr tail)
                          (list (gen:draw ,element source size)))))
       (let ((elements (cdr head)))
         ,result-form))))

(defmacro stacked-collection-generator ((element min max)
                                        (scratch start count)
                                        &body result)
  "A generator that collects the values of the generator ELEMENT, between
MIN and MAX of them, on the scratch stack of the source and yields the
value of RESULT.  In RESULT, the COUNT elements are those of the simple
vector SCRATCH from the index START on.  RESULT makes the collection in
one piece from there; no list is built on the way.

The stack is shared by the collections that are being generated: one
that is an element of another lies above it and is gone when it is done."
  (alexandria:with-gensyms (base taken index)
    `(generator (source size)
       (let ((,base (source-scratch-fill source))
             (,taken 0))
         (declare (type index ,base ,taken))
         (do-elements (source size ,min ,max)
           ;; An element that was given up half-way, by a rejection caught
           ;; further in, may have left values above this collection.
           (setf (source-scratch-fill source) (+ ,base ,taken))
           (let ((value (gen:draw ,element source size))
                 (,index (+ ,base ,taken)))
             (when (>= ,index (length (source-scratch source)))
               (grow-scratch source ,index))
             (setf (svref (source-scratch source) ,index) value
                   ,taken (1+ ,taken)
                   (source-scratch-fill source) (+ ,base ,taken))
             t))
         (let ((,scratch (source-scratch source))
               (,start ,base)
               (,count ,taken))
           (declare (type index ,start ,count))
           (multiple-value-prog1 (progn ,@result)
             ;; Leave nothing behind for the collector to hold on to.
             (fill ,scratch nil :start ,base :end (+ ,base ,taken))
             (setf (source-scratch-fill source) ,base)))))))

(defun gen:list (element &key min-length max-length length)
  "A generator of lists of values of the generator ELEMENT.  The length
lies between MIN-LENGTH and MAX-LENGTH, or is exactly LENGTH; unbounded,
it grows with the size.  Lists shrink by dropping elements and by
shrinking the elements."
  (multiple-value-bind (min max) (length-bounds length min-length max-length)
    (collection-generator (element min max) elements)))

(defun gen:vector (element &key min-length max-length length)
  "A generator of simple vectors of values of the generator ELEMENT.
The length arguments are those of `gen:list`."
  (multiple-value-bind (min max) (length-bounds length min-length max-length)
    (stacked-collection-generator (element min max) (scratch start count)
      (let ((vector (make-array count)))
        (replace vector scratch :start2 start :end2 (+ start count))
        vector))))

(defun gen:string (&key (element (gen:character)) min-length max-length length)
  "A generator of strings of characters drawn from the generator
ELEMENT, by default any character.  The length arguments are those of
`gen:list`."
  (multiple-value-bind (min max) (length-bounds length min-length max-length)
    (stacked-collection-generator (element min max) (scratch start count)
      (let ((string (make-string count)))
        (dotimes (index count string)
          (setf (schar string index)
                (the character (svref scratch (+ start index)))))))))

(defun gen:ascii-string (&key min-length max-length length)
  "A generator of strings of printable ASCII characters.  The length
arguments are those of `gen:list`."
  (gen:string :element (gen:character :ascii)
              :min-length min-length :max-length max-length :length length))

(defun gen:octets (&key min-length max-length length)
  "A generator of vectors of element type (unsigned-byte 8).  The length
arguments are those of `gen:list`."
  (multiple-value-bind (min max) (length-bounds length min-length max-length)
    (let ((element (gen:integer 0 255)))
      (stacked-collection-generator (element min max) (scratch start count)
        (let ((octets (make-array count :element-type '(unsigned-byte 8))))
          (dotimes (index count octets)
            (setf (aref octets index)
                  (the (unsigned-byte 8) (svref scratch (+ start index))))))))))

(defun gen:tuple (&rest generators)
  "A generator of lists that hold one value of each of GENERATORS, in
order."
  (let ((generators (coerce generators 'simple-vector)))
    (generator (source size)
      (loop for generator across generators
            collect (gen:draw generator source size)))))

(defun make-seen-table (test)
  "A function of one key that returns true the first time it is called
with that key, under the equality TEST."
  (let ((name (if (functionp test)
                  (find test '(eq eql equal equalp) :key #'fdefinition)
                  test)))
    (if (member name '(eq eql equal equalp))
        (let ((table (make-hash-table :test name)))
          (lambda (key)
            (unless (gethash key table)
              (setf (gethash key table) t))))
        (let ((seen '()))
          (lambda (key)
            (unless (member key seen :test test)
              (push key seen)
              t))))))

(defun gen:set (element &key (test 'equal) min-length max-length length)
  "A generator of lists of distinct values of the generator ELEMENT,
compared with TEST.  The length arguments are those of `gen:list`.  The
case is rejected when ELEMENT does not yield enough distinct values for
the minimum length."
  (multiple-value-bind (min max) (length-bounds length min-length max-length)
    (generator (source size)
      (let ((new-p (make-seen-table test))
            (elements '()))
        (do-elements (source size min max)
          (let ((value (gen:draw element source size)))
            (when (funcall new-p value)
              (push value elements)
              t)))
        (nreverse elements)))))

(defun gen:alist (key value &key (test 'equal) min-length max-length length)
  "A generator of association lists with distinct keys (under TEST)
drawn from the generator KEY and values drawn from the generator VALUE.
The length arguments are those of `gen:list`."
  (multiple-value-bind (min max) (length-bounds length min-length max-length)
    (generator (source size)
      (let ((new-p (make-seen-table test))
            (pairs '()))
        (do-elements (source size min max)
          (let ((k (gen:draw key source size)))
            (when (funcall new-p k)
              (push (cons k (gen:draw value source size)) pairs)
              t)))
        (nreverse pairs)))))

(defun gen:plist (key value &key min-length max-length length)
  "A generator of property lists with distinct keys (under EQL) drawn
from the generator KEY and values drawn from the generator VALUE.  The
length arguments count the properties and are otherwise those of
`gen:list`."
  (gen:fmap (lambda (alist)
              (loop for (k . v) in alist
                    collect k
                    collect v))
            (gen:alist key value :test 'eql :min-length min-length
                                 :max-length max-length :length length)))

(defun gen:hash-table (key value
                       &key (test 'equal) min-length max-length length)
  "A generator of hash tables under TEST with keys drawn from the
generator KEY and values drawn from the generator VALUE.  The length
arguments count the entries and are otherwise those of `gen:list`."
  (gen:fmap (lambda (alist)
              (let ((table (make-hash-table :test test)))
                (loop for (k . v) in alist
                      do (setf (gethash k table) v))
                table))
            (gen:alist key value :test test :min-length min-length
                                 :max-length max-length :length length)))

(defun gen:shuffle (sequence)
  "A generator of permutations of SEQUENCE, of the same type as
SEQUENCE.  Values shrink toward the original order."
  (let ((length (length sequence)))
    (generator (source size)
      (let ((items (coerce (copy-seq sequence) 'simple-vector)))
        ;; Fisher-Yates.  Choice 0 leaves an element where it is.
        (dotimes (i (max 0 (1- length)))
          (rotatef (svref items i)
                   (svref items (+ i (draw-choice source (- length i 1))))))
        (if (listp sequence)
            (coerce items 'list)
            (coerce items (type-of sequence)))))))

(defun gen:subsequence (sequence)
  "A generator of subsequences of SEQUENCE: lists of some of its
elements in their original order.  Values shrink toward the empty
list."
  (let ((items (coerce sequence 'simple-vector)))
    (generator (source size)
      (loop for item across items
            when (draw-boolean source)
              collect item))))

;;; Text

(alexandria:define-constant +pool-letters+ "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
  :test #'string=
  :documentation "The letters the names of generated symbols are made of.")

(defconstant +symbol-pool-size+ (+ 26 (* 26 26) (* 26 26 26))
  "How many names generated symbols have: those of one, two and three
letters.")

(defun pool-symbol-name (index)
  "Name number INDEX of the pool: A to Z, then AA to ZZ, then AAA to
ZZZ."
  (let ((letters '()))
    (loop
      (multiple-value-bind (quotient remainder) (floor index 26)
        (push (schar +pool-letters+ remainder) letters)
        (when (zerop quotient)
          (return))
        (setf index (1- quotient))))
    (coerce letters 'string)))

(defun gen:symbol (&key (package "TEST.CHECK.SYMBOLS"))
  "A generator of symbols interned in PACKAGE.  The default package is
created on first use and holds nothing else.

The symbols come from a fixed pool of 18 278 names: A to Z, AA to ZZ and
AAA to ZZZ, each length equally often.  However long a run is, it
therefore interns no more than that many symbols in PACKAGE; names drawn
at random without a bound would fill the package for good, since an
interned symbol is never collected.  A symbol is one choice, the number of
its name, and shrinks toward A.  The size has no influence."
  (let ((last (1- +symbol-pool-size+))
        ;; The symbols interned so far, by the number of their name, and the
        ;; package they are in.
        (pool nil)
        (home nil))
    (generator (source size)
      (let ((index (with-choice (source last)
                     (let ((rng (source-rng source)))
                       (case (rng-below rng 2)
                         (0 (rng-below rng 25))
                         (1 (+ 26 (rng-below rng 675)))
                         (t (+ 702 (rng-below rng 17575))))))))
        ;; A deleted package has no name: start again in its successor.
        (unless (and home (package-name home))
          (setf home (or (find-package package)
                         (make-package package :use '()))
                pool (make-array +symbol-pool-size+ :initial-element nil)))
        (or (svref pool index)
            (setf (svref pool index)
                  (intern (pool-symbol-name index) home)))))))

(defun gen:keyword ()
  "A generator of keywords from a fixed pool of 18 278 names, :A to :ZZZ
(see `gen:symbol`).  Keywords shrink toward :A."
  (gen:symbol :package "KEYWORD"))
