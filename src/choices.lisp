;;;; choices.lisp --- choice buffers, spans, pinned values, replay (plan 4.2)

(in-package #:test.check)

;;; Documenting accessors
;;;
;;; DEFSTRUCT and DEFCLASS give the accessors they define no documentation
;;; string.  The exported ones get theirs here, through
;;; `impl:set-function-documentation`.

(defmacro document-functions (&body names-and-strings)
  "Set the documentation strings of functions.  NAMES-AND-STRINGS
alternates between the name of a function and its documentation."
  `(progn ,@(loop for (name string) on names-and-strings by #'cddr
                  collect `(impl:set-function-documentation ',name ,string))))

;;; Choice vectors

(deftype choices ()
  "A vector of recorded choices.  Each choice is the distance of a draw
from its simplest value, so 0 means simplest and shortlex order on choice
vectors means simpler test case."
  '(simple-array u64 (*)))

(defun make-choices (length)
  "A fresh choice vector of LENGTH zeros."
  (make-array length :element-type 'u64 :initial-element 0))

(defun choices (&rest values)
  "A choice vector holding VALUES."
  (make-array (length values) :element-type 'u64 :initial-contents values))

(defvar *no-choices* (make-choices 0)
  "The empty choice vector.")

(defun choices< (a b &key (end-a (length a)) (end-b (length b)))
  "True when the choice vector A sorts strictly before B in shortlex
order: shorter first, then lexicographically.  END-A and END-B bound the
part of each vector that counts."
  (declare (type choices a b) (type index end-a end-b))
  (cond ((< end-a end-b) t)
        ((> end-a end-b) nil)
        (t (dotimes (i end-a nil)
             (let ((x (aref a i)) (y (aref b i)))
               (cond ((< x y) (return t))
                     ((> x y) (return nil))))))))

;;; Hashing
;;;
;;; FNV-1a over 64-bit words.  The library uses its own function so that a
;;; hash stored in the failure database is the same in every implementation.

(alexandria:define-constant +fnv-offset+ #xCBF29CE484222325 :test #'=
  :documentation "The offset basis of 64-bit FNV-1a.")

(alexandria:define-constant +fnv-prime+ #x100000001B3 :test #'=
  :documentation "The prime of 64-bit FNV-1a.")

(declaim (inline combine-hashes))
(defun combine-hashes (hash word)
  "Mix the 64-bit WORD into the 64-bit HASH and return the new hash."
  (declare (type u64 hash word))
  (u64* (logxor hash word) +fnv-prime+))

(defun hash-choices (choices &key (end (length choices)))
  "A 64-bit hash of the first END elements of the choice vector CHOICES."
  (declare (type choices choices) (type index end))
  (let ((hash +fnv-offset+))
    (declare (type u64 hash))
    (dotimes (i end)
      (setf hash (combine-hashes hash (aref choices i))))
    ;; Fold the length in, so that trailing zeros count.
    (combine-hashes hash end)))

(defun hash-string (string)
  "A 64-bit hash of STRING that is the same in every implementation."
  (let ((hash +fnv-offset+))
    (declare (type u64 hash))
    (loop for character across string
          do (setf hash (combine-hashes hash (char-code character))))
    hash))

;;; Sources

(defvar *max-choices* 100000
  "The largest number of choices one case may draw.  A case that needs
more is aborted as an overrun, which is what stops a runaway recursive
generator from filling the heap.")

(defstruct (source (:constructor %make-source) (:copier nil))
  "Where generators take their choices from.

A source in record mode draws from its PRNG; a source in replay mode reads
a given choice vector, clamps each value to the range of its draw and
yields 0 past the end.  In both modes the source records the choices that
were actually used, so the buffer of a replay is the canonical form of the
vector that was replayed."
  (rng (make-rng) :type rng)
  (buffer (make-choices 64) :type choices)
  (fill 0 :type index)
  ;; Replay mode when non-NIL.
  (replay nil :type (or null choices))
  (replay-length 0 :type index)
  (limit *max-choices* :type index)
  ;; Spans, in preallocated parallel vectors, recorded only on request.
  (record-spans nil :type boolean)
  (span-count 0 :type index)
  (span-open -1 :type fixnum)
  (span-starts (make-array 0 :element-type 'fixnum)
   :type (simple-array fixnum (*)))
  (span-ends (make-array 0 :element-type 'fixnum)
   :type (simple-array fixnum (*)))
  (span-parents (make-array 0 :element-type 'fixnum)
   :type (simple-array fixnum (*)))
  (span-labels (vector) :type simple-vector)
  ;; Pinned values: those recorded by this run, and those to replay.
  (pins (make-array 0 :adjustable t :fill-pointer 0) :type vector)
  (replay-pins nil :type (or null simple-vector))
  (pinnable t :type boolean)
  ;; The label of the pin whose value is being generated from the PRNG,
  ;; in a list; NIL otherwise.
  (unfinished-pin nil :type list)
  ;; A stack of the elements of the collections that are being generated,
  ;; innermost on top.  A vector or a string is collected here and then
  ;; made in one piece, without a list in between.
  (scratch (vector) :type simple-vector)
  (scratch-fill 0 :type index))

(defmethod print-object ((source source) stream)
  (print-unreadable-object (source stream :type t :identity t)
    (format stream "~:[recording~;replaying~], ~D choice~:P"
            (source-replay source) (source-fill source))))

(defun make-source (&key (limit *max-choices*))
  "A fresh top-level source in record mode."
  (%make-source :limit limit :buffer (make-choices (min 64 limit))))

(declaim (inline source-replaying-p))
(defun source-replaying-p (source)
  "True when SOURCE replays a choice vector rather than drawing from its
PRNG.  A generator may consult this to draw from the PRNG in a way that
is not itself a choice, as collections do for their length."
  (and (source-replay source) t))

(defun reset-source (source &key replay (replay-length (length replay))
                              replay-pins record-spans)
  "Prepare SOURCE for a new case.  With REPLAY, a choice vector, the case
is replayed from its first REPLAY-LENGTH choices and from the pin entries
REPLAY-PINS; otherwise it is drawn from the PRNG."
  (setf (source-fill source) 0
        (source-replay source) replay
        (source-replay-length source) (if replay replay-length 0)
        (source-replay-pins source) replay-pins
        (source-record-spans source) record-spans
        (source-span-count source) 0
        (source-span-open source) -1
        (source-scratch-fill source) 0
        (source-unfinished-pin source) nil
        (fill-pointer (source-pins source)) 0)
  source)

(defun source-choices (source)
  "A fresh choice vector holding the choices SOURCE has recorded so far."
  (subseq (source-buffer source) 0 (source-fill source)))

;;; Leaving a case early

(defun reject ()
  "Reject the case that is being generated or run.  It counts neither as
passed nor as failed.  Must be called while a case runs, or inside
`catch-rejection`."
  (throw '%reject :reject))

(defmacro catch-rejection (&body body)
  "Evaluate BODY.  Return its primary value and false, or NIL and true
when BODY rejected the case with `reject` (as `assume`, `gen:such-that`
and the like do)."
  (alexandria:with-gensyms (value completed)
    `(let ((,value nil) (,completed nil))
       (catch '%reject
         (setf ,value (progn ,@body)
               ,completed t))
       (if ,completed
           (values ,value nil)
           (values nil t)))))

(defun grow-source (source)
  "Double the buffer of SOURCE, or abort the case as an overrun when the
buffer has reached the source's limit."
  (let* ((buffer (source-buffer source))
         (length (length buffer))
         (limit (source-limit source)))
    (when (>= length limit)
      (throw '%overrun :overrun))
    (let ((new (make-choices (max 1 (min limit (* 2 length))))))
      (replace new buffer)
      (setf (source-buffer source) new))))

(defun grow-scratch (source index)
  "Make room on the scratch stack of SOURCE for an element at INDEX."
  (declare (type source source) (type index index))
  (let ((new (make-array (max 64 (* 2 (1+ index))) :initial-element nil)))
    (replace new (source-scratch source))
    (setf (source-scratch source) new)))

;;; Drawing

(defmacro with-choice ((source max) &body record)
  "Take the next choice from SOURCE, an integer in [0, MAX], and record
it.  In record mode the forms RECORD compute it (they must return a value
in range); in replay mode it is read and clamped to MAX.  This is the one
place where choices are made."
  (alexandria:with-gensyms (src top index replay value)
    `(let* ((,src ,source)
            (,top ,max)
            (,index (source-fill ,src))
            (,replay (source-replay ,src))
            (,value (if ,replay
                        (if (< ,index (source-replay-length ,src))
                            (min (aref ,replay ,index) ,top)
                            0)
                        (progn ,@record))))
       (declare (type source ,src) (type u64 ,top ,value)
                (type index ,index))
       (when (>= ,index (length (source-buffer ,src)))
         (grow-source ,src))
       (setf (aref (source-buffer ,src) ,index) ,value
             (source-fill ,src) (1+ ,index))
       ,value)))

(declaim (inline draw-choice))
(defun draw-choice (source max)
  "Draw an integer in [0, MAX] from SOURCE, uniformly in record mode.
0 is the simplest choice; a generator must map it to its simplest value,
and must map a lower choice to a value that is no more complex."
  (declare (type source source) (type u64 max))
  (with-choice (source max)
    (rng-below (source-rng source) max)))

(declaim (inline draw-boolean))
(defun draw-boolean (source &optional (numerator 1) (denominator 2))
  "Draw a boolean from SOURCE that is true with probability
NUMERATOR/DENOMINATOR in record mode.  False is the simpler choice."
  (declare (type source source)
           (type (integer 0 #.most-positive-fixnum) numerator)
           (type (integer 1 #.most-positive-fixnum) denominator))
  (= 1 (with-choice (source 1)
         (if (< (rng-below (source-rng source) (1- denominator)) numerator)
             1
             0))))

(declaim (inline draw-forced))
(defun draw-forced (source value)
  "Record VALUE as the next choice of SOURCE whatever a replayed vector
holds at that position, and return it.  Record mode uses this to write a
value it has decided on by other means."
  (declare (type source source) (type u64 value))
  (let ((index (source-fill source)))
    (when (>= index (length (source-buffer source)))
      (grow-source source))
    (setf (aref (source-buffer source) index) value
          (source-fill source) (1+ index))
    value))

;;; Spans

(defun grow-spans (source)
  "Make room for more spans in SOURCE."
  (let ((size (max 64 (* 2 (length (source-span-starts source))))))
    (flet ((grown (vector)
             (replace (make-array size :element-type 'fixnum
                                       :initial-element 0)
                      vector)))
      (setf (source-span-starts source) (grown (source-span-starts source))
            (source-span-ends source) (grown (source-span-ends source))
            (source-span-parents source) (grown (source-span-parents source))
            (source-span-labels source)
            (replace (make-array size :initial-element nil)
                     (source-span-labels source))))))

(defun open-span (source label back)
  "Record the start of a span labelled LABEL, BACK choices before the
current position of SOURCE.  Return the span's number."
  (declare (type source source) (type index back))
  (let ((span (source-span-count source)))
    (declare (type index span))
    (when (>= span (length (source-span-starts source)))
      (grow-spans source))
    (setf (aref (source-span-starts source) span) (- (source-fill source) back)
          (aref (source-span-ends source) span) -1
          (aref (source-span-parents source) span) (source-span-open source)
          (svref (source-span-labels source) span) label
          (source-span-open source) span
          (source-span-count source) (1+ span))
    span))

(defun close-span (source span)
  "Record the current position of SOURCE as the end of SPAN."
  (declare (type source source) (type index span))
  (let ((fill (source-fill source))
        (ends (source-span-ends source))
        (parents (source-span-parents source)))
    ;; A span opened inside SPAN and still open belongs to something that
    ;; was given up, by a rejection caught further out (`catch-rejection`).
    ;; It ends here at the latest; left open, it would be closed at the end
    ;; of the case and reach beyond the span it lies in.
    (loop for open of-type fixnum = (source-span-open source)
            then (aref parents open)
          until (or (= open span) (minusp open))
          do (setf (aref ends open) fill))
    (setf (aref ends span) fill
          (source-span-open source) (aref parents span)))
  nil)

(defun cancel-span (source span)
  "Forget SPAN and every span opened after it, as if they had never been
recorded.  SPAN must still be open."
  (setf (source-span-count source) span
        (source-span-open source) (aref (source-span-parents source) span))
  nil)

(declaim (inline span-start span-end span-cancel))
(defun span-start (source label &optional (back 0))
  "Mark the start of a span labelled LABEL in SOURCE, BACK choices before
the current position.  Return a token for `span-end`.  Does nothing unless
SOURCE records spans, which it does only while a failure is shrunk."
  (declare (type source source) (type index back))
  (if (source-record-spans source)
      (open-span source label back)
      -1))

(defun span-end (source span)
  "Mark the end of the span that `span-start` returned the token SPAN for."
  (declare (type source source) (type fixnum span))
  (unless (minusp span)
    (close-span source span)))

(declaim (inline draw-constrained))
(defun draw-constrained (source value)
  "Record VALUE as the next choice of SOURCE because a constraint
dictates it, and return it.  The choice is drawn all the same, so that the
positions of the choices around it do not depend on the constraint, and
it is marked with a span labelled :FORCED, so that the shrinker does not
try to change it."
  (declare (type source source) (type u64 value))
  (draw-forced source value)
  (span-end source (span-start source :forced 1))
  value)

(defun span-cancel (source span)
  "Discard the open span that `span-start` returned the token SPAN for,
together with the spans inside it."
  (declare (type source source) (type fixnum span))
  (unless (minusp span)
    (cancel-span source span)))

(defmacro with-span ((source label) &body body)
  "Evaluate BODY and mark the choices it draws from SOURCE as one span
labelled LABEL.  Spans tell the shrinker which regions of a choice vector
are meaningful units: it deletes, zeroes and reorders whole spans.  Spans
nest.  Some labels mean something to the shrinker.  :SIGNED marks one choice
whose low bit is a sign.  The choices of a span labelled :NO-SHRINK or
:FORCED are left as they are.  :ELEMENT marks an element of a collection
whose first choice says \"one more\": that choice is left alone, and the
element goes by deleting its span.  :ALTERNATIVE marks a choice among
alternatives, which is its first choice, together with what the chosen
alternative drew."
  (alexandria:with-gensyms (src span)
    `(let* ((,src ,source)
            (,span (span-start ,src ,label)))
       (multiple-value-prog1 (progn ,@body)
         (span-end ,src ,span)))))

(defstruct (spans (:constructor %make-spans) (:copier nil))
  "A snapshot of the spans a source recorded, in the order in which they
were opened (a preorder walk of the span tree).  It holds COUNT spans.
Its vectors are exactly that long, unless the snapshot was taken into the
storage of an earlier one (see `source-snapshot-spans`); read them up to
COUNT."
  (count 0 :type index)
  (starts nil :type (simple-array fixnum (*)))
  (ends nil :type (simple-array fixnum (*)))
  (parents nil :type (simple-array fixnum (*)))
  (labels nil :type simple-vector))

(defun make-empty-spans ()
  "A snapshot holding no span."
  (let ((none (make-array 0 :element-type 'fixnum)))
    (%make-spans :count 0 :starts none :ends none :parents none
                 :labels (vector))))

(defun source-snapshot-spans (source &optional into)
  "A snapshot of the spans SOURCE has recorded, for `shrink-choices`.
A span still open is closed at the current position.

INTO, if given, is a snapshot the caller owns and no longer needs.  When
its vectors are long enough, the new snapshot is written into them and
INTO is returned; nothing is allocated then.  The shrinker of a failing
case alternates between two snapshots in this way."
  (let* ((count (source-span-count source))
         (snapshot
           (if (and into (>= (length (spans-starts into)) count))
               (progn
                 (replace (spans-starts into) (source-span-starts source)
                          :end2 count)
                 (replace (spans-ends into) (source-span-ends source)
                          :end2 count)
                 (replace (spans-parents into) (source-span-parents source)
                          :end2 count)
                 (replace (spans-labels into) (source-span-labels source)
                          :end2 count)
                 (setf (spans-count into) count)
                 into)
               (%make-spans
                :count count
                :starts (subseq (source-span-starts source) 0 count)
                :ends (subseq (source-span-ends source) 0 count)
                :parents (subseq (source-span-parents source) 0 count)
                :labels (subseq (source-span-labels source) 0 count))))
         (ends (spans-ends snapshot)))
    (dotimes (i count)
      (when (minusp (aref ends i))
        (setf (aref ends i) (source-fill source))))
    snapshot))

;;; Pinned values
;;;
;;; A generator may pin the value it produced.  The case then stores the
;;; value beside its choice vector, and a replay returns the stored value
;;; instead of generating again.  The choices made for a pinned value are
;;; recorded inside the value, never in the case's buffer.
;;;
;;; The protocol a pinned value implements is the set of generic functions
;;; below.  They dispatch on the value, except `load-pinned-value`, which
;;; dispatches on the pin's label because no value exists yet.

(defstruct (pin-entry (:constructor make-pin-entry (label value))
                      (:constructor make-unloaded-pin-entry
                          (label form &aux (loaded nil)))
                      (:copier nil))
  "One pinned value of a test case: the LABEL of the pin and its VALUE.
An entry read from the failure database is unloaded: it holds the data
FORM of the value until a replay reaches its pin."
  (label nil :read-only t)
  (value nil)
  (form nil)
  (loaded t :type boolean))

(document-functions
  pin-entry-label "The label of the pin that PIN-ENTRY belongs to."
  pin-entry-value "The pinned value that PIN-ENTRY holds.")

(define-condition stale-entry (error)
  ((reason :initarg :reason :reader stale-entry-reason
           :documentation "A string saying what no longer fits."))
  (:report (lambda (condition stream)
             (format stream "Saved case no longer matches ~A."
                     (stale-entry-reason condition))))
  (:documentation
   "Signalled by `load-pinned-value` when a saved data form can no longer
be rebuilt, for example because a class it names is gone.  REASON
completes the sentence \"saved case no longer matches ...\", as in \"the
model\"."))

(document-functions
  stale-entry-reason
  "What the saved case no longer matches, a string such as \"the model\".")

(defgeneric validate-pinned-value (value context)
  (:documentation
   "Return VALUE, repaired if need be, when a replay reaches its pin.

Choices drawn before the pin may have changed since VALUE was stored, so
VALUE may no longer be valid.  CONTEXT is whatever the pinning generator
passed to `pin` in this run.  A repair may only make the value smaller in
the sense of `pinned-value-less-p`, or leave it unchanged; it must not
mutate VALUE.  The default method returns VALUE.")
  (:method (value context)
    (declare (ignore context))
    value))

(defgeneric shrink-pinned-value (value try)
  (:documentation
   "Run the shrink passes of the pinned value VALUE.

TRY is a function (candidate &key (smaller t)).  It runs the property with
CANDIDATE in the place of VALUE and returns the value the case then holds
(CANDIDATE after validation) when the case still fails with the signature
being shrunk, and NIL otherwise.  A candidate that is accepted becomes the
current value, and later candidates must be derived from the value TRY
returned.

By default TRY refuses, without running it, a case that is not strictly
smaller than the current one.  With :SMALLER NIL it runs any candidate, and
accepts it when it fails; this is for steps that bring a value back in
sync without shrinking it, and the method is then responsible for
termination.

The method returns when it has no candidate left; its value is ignored.
The shrinker calls it again, in a loop with its other passes, for as long
as anything makes progress.  When a budget ends, TRY exits non-locally, so
a method must not rely on running to its end.  The default method does
nothing.")
  (:method (value try)
    (declare (ignore value try))
    nil))

(defgeneric pinned-value-less-p (a b)
  (:documentation
   "True when the pinned value A is strictly simpler than B.  A strict
partial order.  Two test cases compare by their choice vectors first and
by their pinned values, in pin order, second.  The default method returns
false.")
  (:method (a b)
    (declare (ignore a b))
    nil))

(defun plain-data-p (form)
  "True when FORM consists of numbers, characters, strings, symbols with
a home package, lists and vectors only.  This is the data the failure
database can write: every number, with the complex ones and the floats
that are infinite or not a number, and every vector, with the bit
vectors.  A method of `pinned-value-data-form` can use it to decide
whether a part of its value can be saved as it is."
  (typecase form
    ((or number character string) t)
    (symbol (and (symbol-package form) t))
    (cons (loop for tail = form then (cdr tail)
                while (consp tail)
                always (plain-data-p (car tail))
                finally (return (plain-data-p tail))))
    (vector (every #'plain-data-p form))
    (t nil)))

(defun data-equal (a b)
  "True when A and B are the same plain data: numbers and characters
under EQL, symbols under EQ, strings character by character with case,
lists and vectors element by element.  A bit vector is the same as a
bit vector only."
  (typecase a
    (string (and (stringp b) (string= a b)))
    (bit-vector (and (bit-vector-p b) (equal a b)))
    (cons (and (consp b)
               (loop
                 (unless (data-equal (car a) (car b))
                   (return nil))
                 (setf a (cdr a)
                       b (cdr b))
                 (unless (and (consp a) (consp b))
                   (return (data-equal a b))))))
    (vector (and (vectorp b)
                 (not (stringp b))
                 (not (bit-vector-p b))
                 (= (length a) (length b))
                 (every #'data-equal a b)))
    (t (eql a b))))

(defun data-hash (form)
  "A 64-bit hash of FORM that covers all of it when it is plain data.
`sxhash` does not: it looks at the first few elements of a list and at
the length of a vector only."
  (let ((hash +fnv-offset+))
    (declare (type u64 hash))
    (labels ((mix (word)
               (setf hash (combine-hashes hash (ldb (byte 64 0) word))))
             (walk (form)
               (typecase form
                 (integer (mix 1) (mix form) (mix (ash form -64)))
                 (string (mix 2) (mix (hash-string form)))
                 (character (mix 3) (mix (char-code form)))
                 (symbol (mix 4)
                  (mix (hash-string (symbol-name form)))
                  (when (symbol-package form)
                    (mix (hash-string (package-name (symbol-package form))))))
                 (cons (mix 5)
                  (loop while (consp form)
                        do (walk (car form))
                           (setf form (cdr form)))
                  (mix 6)
                  (walk form))
                 (vector (mix 7) (mix (length form))
                  (loop for element across form
                        do (walk element)))
                 (t (mix 8) (mix (sxhash form))))))
      (walk form))
    hash))

(defgeneric pinned-value-hash (value)
  (:documentation
   "A hash of the pinned value VALUE, an integer.  The shrinker uses it
to find, among the cases it remembers having tried, those that may be the
same as a candidate; it then compares them with `pinned-value-equal`
before it skips the candidate.  A weak hash therefore costs runs of the
property, never a wrong result.  Values that are `pinned-value-equal`
must have the same hash.  The default method hashes all of a value that
is plain data (numbers, characters, strings, symbols, lists, vectors),
and uses `sxhash` for anything else.")
  (:method (value)
    (data-hash value)))

(defgeneric pinned-value-equal (a b)
  (:documentation
   "True when the pinned values A and B make the same test case.  The
shrinker skips a candidate only when it has tried a case before whose
choices are the same and whose pinned values are equal under this
function, so a method must never return true for values that could make
the property behave differently.  The default method holds values equal
when they are EQ, or the same plain data: numbers, characters, symbols,
strings compared with case, lists and vectors element by element.  A
class whose instances are made afresh for every candidate needs a method
of its own for the shrinker to recognise a repeated candidate.")
  (:method (a b)
    (or (eq a b)
        (and (plain-data-p a) (plain-data-p b) (data-equal a b)))))

(defgeneric print-pinned-value (value stream)
  (:documentation
   "Print the pinned value VALUE to STREAM for a failure report.  The
default method uses `prin1`.")
  (:method (value stream)
    (prin1 value stream)))

(defgeneric pinned-value-data-form (value)
  (:documentation
   "Return the data form of the pinned value VALUE and true, or NIL and
false when VALUE cannot be saved.

The form is what the failure database stores.  It must satisfy
`plain-data-p`, and `load-pinned-value` must be able to rebuild the value
from it.  The
default method returns a value that already is such data as its own form,
and refuses anything else.")
  (:method (value)
    (if (plain-data-p value)
        (values value t)
        (values nil nil))))

(defgeneric load-pinned-value (label form context)
  (:documentation
   "Rebuild a pinned value from FORM, which `pinned-value-data-form`
wrote, when a replay reaches a pin labelled LABEL.  CONTEXT is whatever
the pinning generator passed to `pin` in this run.  Methods specialise on
LABEL with an EQL specialiser.  Signal `stale-entry` when the form no
longer fits.  The value is validated afterwards like any other.  The
default method returns FORM.")
  (:method (label form context)
    (declare (ignore label context))
    form))

(defun make-child-source (source &key replay record-spans)
  "A fresh source for choices that are kept apart from those of SOURCE,
as the choices made for a pinned value are.

With REPLAY, a choice vector, the child replays it.  Otherwise the child
follows its parent: it draws from the parent's PRNG when the parent
records, and replays the empty vector, which yields the simplest value of
every generator, when the parent replays.  RECORD-SPANS turns span
recording on.  Read the result with `source-choices` and
`source-snapshot-spans`."
  (%make-source :rng (source-rng source)
                ;; The buffer never grows beyond the limit, which is how
                ;; the limit is enforced.
                :buffer (make-choices (min 16 (source-limit source)))
                :replay (or replay
                            (and (source-replaying-p source) *no-choices*))
                :replay-length (length replay)
                :limit (source-limit source)
                :record-spans record-spans
                :pinnable nil))

(defun make-replay-source (choices &key record-spans)
  "A fresh source that replays the choice vector CHOICES."
  (%make-source :buffer (make-choices (min *max-choices*
                                           (max 16 (length choices))))
                :replay choices
                :replay-length (length choices)
                :record-spans record-spans
                :pinnable nil))

(defun generate-pinned-value (source label generate)
  "Call GENERATE with a child source of SOURCE for the pin LABEL.

While a fresh value is generated from the PRNG, SOURCE says so.  The
choices made for a pinned value are kept in the value and nowhere else,
so a case that ends before the value exists, because GENERATE signalled,
has no record it could be replayed from; the runner must know that."
  (cond ((source-replaying-p source)
         (funcall generate (make-child-source source)))
        (t
         (setf (source-unfinished-pin source) (list label))
         (prog1 (funcall generate (make-child-source source))
           (setf (source-unfinished-pin source) nil)))))

(defun pin (source label generate &key context)
  "Return a pinned value for the pin labelled LABEL, to be called from
inside a generator.

Pins are numbered in the order in which a case reaches them.  When SOURCE
replays a case that stores a value for this pin under LABEL (compared with
EQUAL), that value is returned after `validate-pinned-value` has seen it
with CONTEXT; a value still in its data form is first rebuilt with
`load-pinned-value`.  Otherwise GENERATE is called with a child source
(see `make-child-source`) and its value is pinned: in a fresh case the
child draws from the PRNG, and in a replay whose stored value is missing
or carries another label it replays the empty vector, so GENERATE yields
its simplest value.

GENERATE must take its choices from the child source, never from SOURCE.
A pin cannot occur inside another pin."
  (declare (type source source) (type function generate))
  (unless (source-pinnable source)
    (error "A pinned value cannot be generated inside another pinned ~
            value or from a replayed generator (pin ~S)." label))
  (let* ((pins (source-pins source))
         (number (fill-pointer pins))
         (stored-pins (source-replay-pins source))
         (stored (and stored-pins
                      (< number (length stored-pins))
                      (svref stored-pins number)))
         (value (if (and stored (equal label (pin-entry-label stored)))
                    (validate-pinned-value
                     (if (pin-entry-loaded stored)
                         (pin-entry-value stored)
                         (load-pinned-value label (pin-entry-form stored)
                                            context))
                     context)
                    (generate-pinned-value source label generate))))
    (vector-push-extend (make-pin-entry label value) pins)
    value))

;;; Test cases

(defstruct (test-case (:constructor make-test-case (choices pins))
                      (:copier nil))
  "A test case: the choices its generators made, and its pinned values
as a vector of `pin-entry` objects in pin order."
  (choices *no-choices* :type choices :read-only t)
  (pins (vector) :type simple-vector :read-only t))

(document-functions
  test-case-choices "The choice vector of TEST-CASE."
  test-case-pins
  "The pinned values of TEST-CASE: a simple vector of `pin-entry`
objects in pin order.")

(defun source-test-case (source)
  "The case SOURCE has recorded, as a fresh `test-case`."
  (make-test-case (source-choices source)
                  (coerce (source-pins source) 'simple-vector)))

(defun pins< (a b)
  "True when the pin vector A sorts strictly before B: by the first pair
of values that `pinned-value-less-p` orders, then by length."
  (loop for x across a
        for y across b
        do (let ((u (pin-entry-value x)) (v (pin-entry-value y)))
             (cond ((eq u v))
                   ((pinned-value-less-p u v) (return t))
                   ((pinned-value-less-p v u) (return nil))))
        finally (return (< (length a) (length b)))))

(defun test-case< (a b)
  "True when the test case A is strictly simpler than B: by their choice
vectors in shortlex order first, then by their pinned values in pin
order."
  (let ((x (test-case-choices a)) (y (test-case-choices b)))
    (cond ((choices< x y) t)
          ((choices< y x) nil)
          (t (pins< (test-case-pins a) (test-case-pins b))))))

(defun hash-pins (hash pins)
  "Mix the hash of every value in the pin vector PINS into HASH."
  (declare (type u64 hash))
  (loop for entry across pins
        do (setf hash (combine-hashes
                       hash
                       (ldb (byte 64 0)
                            (if (pin-entry-loaded entry)
                                (pinned-value-hash (pin-entry-value entry))
                                (data-hash (pin-entry-form entry)))))))
  hash)

(defun pins-equal (a b)
  "True when the pin vectors A and B hold the same pinned values under
the same labels."
  (or (eq a b)
      (and (= (length a) (length b))
           (every (lambda (x y)
                    (or (eq x y)
                        (and (equal (pin-entry-label x) (pin-entry-label y))
                             (pin-entry-loaded x)
                             (pin-entry-loaded y)
                             (pinned-value-equal (pin-entry-value x)
                                                 (pin-entry-value y)))))
                  a b))))
