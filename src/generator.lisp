;;;; generator.lisp --- the generator struct, draw, core combinators (plan 4.3)

(in-package #:test.check)

(deftype size ()
  "The size parameter of a draw: a bound on how large generated values
should be."
  '(integer 0 #.most-positive-fixnum))

(defstruct (gen:generator (:constructor %make-generator (function))
                          (:conc-name generator-)
                          (:predicate gen:generator-p)
                          (:copier nil))
  "A generator of test data: a closure of a source and a size.

A generator must be a pure function of the choices it draws and of the
size.  It takes every random decision through the source, so that the
case can be replayed and shrunk from its recorded choices."
  (function (error "A generator needs a function.")
   :type function :read-only t))

(document-functions
  gen:generator-p "True when OBJECT is a generator.")

(defmethod print-object ((generator gen:generator) stream)
  (print-unreadable-object (generator stream :type t :identity t)))

(defun gen:make-generator (function)
  "Make a generator from FUNCTION, a function of a source and a size
that returns the generated value.  FUNCTION draws from the source with
`gen:draw` on other generators, or with `tc:draw-choice` and
`tc:draw-boolean`."
  (%make-generator (coerce function 'function)))

(defmacro generator ((source size) &body body)
  "A generator whose function has the lambda list (SOURCE SIZE) and the
body BODY."
  `(%make-generator
    (lambda (,source ,size)
      (declare (type source ,source) (type size ,size)
               (ignorable ,source ,size))
      ,@body)))

(declaim (inline gen:draw))
(defun gen:draw (generator source size)
  "Draw one value from GENERATOR, taking choices from SOURCE at SIZE."
  (declare (type gen:generator generator))
  (funcall (generator-function generator) source size))

;;; Running a generator outside a property

(define-condition generation-failed (error)
  ((reason :initarg :reason :reader generation-failed-reason))
  (:report (lambda (condition stream)
             (format stream "The generator ~A."
                     (generation-failed-reason condition))))
  (:documentation "Signalled by `gen:generate` when no value came out."))

(defun call-with-case-exits (thunk)
  "Call THUNK where a case may be rejected or overrun.  Return its
primary value and :OK, or NIL and :REJECT or :OVERRUN."
  (catch '%overrun
    (catch '%reject
      (return-from call-with-case-exits (values (funcall thunk) :ok)))
    (return-from call-with-case-exits (values nil :reject)))
  (values nil :overrun))

(defun gen:generate (generator &key (size 30) (seed (fresh-seed)))
  "Generate one value from GENERATOR at SIZE, for use at the REPL.  The
same SEED gives the same value.  Signals an error when the generator
rejects ten cases in a row or overruns the choice limit."
  (let ((source (make-source)))
    (dotimes (attempt 10 (error 'generation-failed
                                :reason "rejected ten cases in a row"))
      (reset-source source)
      (seed-rng (source-rng source) (case-seed-at seed attempt))
      (multiple-value-bind (value status)
          (call-with-case-exits (lambda () (gen:draw generator source size)))
        (ecase status
          (:ok (return value))
          (:reject)
          (:overrun (error 'generation-failed
                           :reason "drew more choices than *max-choices*")))))))

(defun gen:sample (generator &key (count 10) (seed (fresh-seed)))
  "A list of COUNT values from GENERATOR at sizes 0, 1, 2 and so on."
  (loop for size below count
        collect (gen:generate generator
                              :size size :seed (case-seed-at seed size))))

(defun replay-generator (generator choices size &key record-spans)
  "Replay the choice vector CHOICES through GENERATOR at SIZE.

Return four values: the generated value; the canonical choice vector,
which holds the choices actually used, clamped and cut or padded to what
the generator read; a snapshot of the spans when RECORD-SPANS is true,
else NIL; and a status, :OK, :REJECT when the generator rejected the
draw, or :OVERRUN.  The value is NIL unless the status is :OK."
  (let ((source (make-replay-source choices :record-spans record-spans)))
    (multiple-value-bind (value status)
        (call-with-case-exits (lambda () (gen:draw generator source size)))
      (values value
              (source-choices source)
              (and record-spans (source-snapshot-spans source))
              status))))

;;; Core combinators

(defun gen:return (value)
  "A generator that always yields VALUE and draws nothing."
  (generator (source size) value))

(defun gen:fmap (function generator)
  "A generator that yields FUNCTION applied to a value of GENERATOR."
  (let ((function (coerce function 'function)))
    (generator (source size)
      (funcall function (gen:draw generator source size)))))

(defun gen:bind (generator function)
  "A generator that draws a value from GENERATOR, calls FUNCTION with it
to get a second generator, and draws from that.

Both draws shrink, because shrinking replays the choices.  This is the
one combinator that makes a generator per draw; `gen:let` does the same
job without."
  (let ((function (coerce function 'function)))
    (generator (source size)
      (gen:draw (funcall function (gen:draw generator source size))
                source size))))

(defun gen:such-that (predicate generator &key (max-tries 10))
  "A generator of the values of GENERATOR that satisfy PREDICATE.

It draws up to MAX-TRIES times and then rejects the case; a run in which
rejections dominate ends as \"gave up\".  Prefer a generator that builds
valid values directly."
  (let ((predicate (coerce predicate 'function)))
    (generator (source size)
      (dotimes (try max-tries (reject))
        (let* ((span (span-start source :retry))
               (value (gen:draw generator source size)))
          (span-end source span)
          (when (funcall predicate value)
            (return value)))))))

(defun gen:one-of (&rest generators)
  "A generator that draws from one of GENERATORS, chosen uniformly.
Values shrink toward the first generator, so list the simple cases
first."
  (let* ((alternatives (coerce generators 'simple-vector))
         (last (1- (length alternatives))))
    (when (minusp last)
      (error "gen:one-of needs at least one generator."))
    (generator (source size)
      ;; The choice among the alternatives and what the chosen one draws
      ;; form one span, which the shrinker knows how to simplify.
      (with-span (source :alternative)
        (gen:draw (svref alternatives (draw-choice source last))
                  source size)))))

(defun gen:weighted (alternatives)
  "A generator that draws from one of ALTERNATIVES, a list of
\(weight . generator) pairs, with probability proportional to the weight.
An alternative of weight 0 is never drawn.  Values shrink toward the
first alternative.  This is the function behind `gen:frequency`."
  (let* ((live (remove 0 alternatives :key #'car))
         (weights (map 'simple-vector #'car live))
         (generators (map 'simple-vector #'cdr live))
         (total (reduce #'+ weights))
         (last (1- (length generators))))
    (unless (every (lambda (weight) (typep weight '(integer 1))) weights)
      (error "The weights of gen:weighted must be non-negative integers."))
    (when (minusp last)
      (error "gen:weighted needs an alternative with a positive weight."))
    (generator (source size)
      (with-span (source :alternative)
        (let ((index (with-choice (source last)
                       ;; Record the index of the alternative, not a
                       ;; position in the weights, so that 0 is the first
                       ;; alternative.
                       (let ((point (rng-below (source-rng source)
                                               (1- total)))
                             (index 0))
                         (loop
                           (let ((weight (svref weights index)))
                             (when (< point weight)
                               (return index))
                             (decf point weight)
                             (incf index)))))))
          (gen:draw (svref generators index) source size))))))

(defmacro gen:frequency (&rest clauses)
  "A generator that draws from one of several generators with given
odds.  Each clause is (WEIGHT GENERATOR); both are evaluated.

  (gen:frequency (9 (gen:return :ok))
                 (1 (gen:return :error)))

Values shrink toward the first clause."
  `(gen:weighted
    (list ,@(loop for clause in clauses
                  collect (destructuring-bind (weight generator) clause
                            `(cons ,weight ,generator))))))

(defun gen:sized (function)
  "A generator that calls FUNCTION with the current size to get the
generator to draw from."
  (let ((function (coerce function 'function)))
    (generator (source size)
      (gen:draw (funcall function size) source size))))

(defun gen:resize (size generator)
  "A generator that draws from GENERATOR at the fixed SIZE."
  (check-type size size)
  (generator (source ignored-size)
    (gen:draw generator source size)))

(defun gen:scale (function generator)
  "A generator that draws from GENERATOR at the size FUNCTION returns
for the current size."
  (let ((function (coerce function 'function)))
    (generator (source size)
      (gen:draw generator source
                (max 0 (floor (funcall function size)))))))

(defun gen:no-shrink (generator)
  "A generator of the values of GENERATOR whose choices the shrinker
leaves as they are.  An enclosing collection can still drop the value as
a whole."
  (generator (source size)
    (with-span (source :no-shrink)
      (gen:draw generator source size))))

(defun gen:recursive (leaf wrap &key (max-depth 4))
  "A generator of recursive data.

LEAF generates the atoms.  WRAP is a function that takes a generator of
smaller structures and returns a generator of a structure containing
them:

  (gen:recursive (gen:integer) (lambda (inner) (gen:list inner)))

Nesting goes at most MAX-DEPTH deep and grows with the size; each level
halves the size of the level below.  Values shrink toward a leaf."
  (let ((levels (make-array (1+ max-depth))))
    ;; The lowest level draws its choice between a leaf and a deeper
    ;; structure as well, although only the leaf is left to choose.  A
    ;; subtree then reads the same choices at every depth, and the shrinker
    ;; can move it up by copying them.
    (setf (svref levels 0) (gen:one-of leaf))
    (loop for depth from 1 to max-depth
          for smaller = (gen:scale (lambda (size) (floor size 2))
                                   (svref levels (1- depth)))
          do (setf (svref levels depth)
                   (gen:one-of leaf (funcall wrap smaller))))
    (generator (source size)
      (gen:draw (svref levels (min max-depth (integer-length size)))
                source size))))

;;; Syntax

(defun mentions-any-p (form names)
  "True when one of the symbols NAMES occurs anywhere in FORM."
  (cond ((null names) nil)
        ((symbolp form) (and (member form names) t))
        ((consp form) (or (mentions-any-p (car form) names)
                          (mentions-any-p (cdr form) names)))
        (t nil)))

(defun hoist-generator-bindings (bindings &optional environment)
  "Split BINDINGS, a list of (name generator-form), for sequential
drawing.  Return two lists: outer LET bindings that evaluate once the
generator forms that mention no earlier name, and for each binding the
form to draw from, in order.

A form mentions a name when the name occurs in it as written, or in its
macroexpansion in ENVIRONMENT where the implementation can expand all of
a form: a macro may expand into an earlier name.  The search is by name
alone, so a form that only quotes or rebinds an earlier name is taken to
use it and is evaluated at every draw, which is always correct."
  (let ((outer '()) (draw-forms '()) (names '()))
    (dolist (binding bindings)
      (destructuring-bind (name form) binding
        (check-type name symbol)
        (cond ((and names
                    (or (mentions-any-p form names)
                        (mentions-any-p (expand-all-macros form environment)
                                        names)))
               (push form draw-forms))
              (t
               (let ((variable (gensym (symbol-name name))))
                 (push (list variable form) outer)
                 (push variable draw-forms))))
        (push name names)))
    (values (nreverse outer) (nreverse draw-forms))))

(defmacro gen:let (bindings &body body &environment environment)
  "A generator that draws BINDINGS in sequence and yields the value of
BODY.

  (gen:let ((lo (gen:integer 0 10))
            (hi (gen:integer lo 20)))
    (cons lo hi))

Each binding is (NAME GENERATOR-FORM).  A generator form may use the
names bound before it, and such a form is evaluated at every draw.  A form
that mentions none of them is evaluated once, when the generator is made.
The expansion is one closure that draws directly; it builds no
intermediate generators."
  (multiple-value-bind (outer draw-forms)
      (hoist-generator-bindings bindings environment)
    (alexandria:with-gensyms (source size)
      `(let ,outer
         (generator (,source ,size)
           (let* ,(loop for (name) in bindings
                        for form in draw-forms
                        collect `(,name (gen:draw ,form ,source ,size)))
             ,@body))))))
