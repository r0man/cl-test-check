;;;; shrink.lisp --- shrink passes and the shrink loop (plan 4.5)
;;;;
;;;; Shrinking edits the recorded choice vector of a failing case and runs
;;;; generation again.  A candidate is accepted when it is smaller in the
;;;; case order and the property still fails with the same signature.
;;;;
;;;; The passes over a choice vector work on a TARGET: the current vector,
;;;; its spans, and a function that tests a candidate.  The shrinker of a
;;;; failing case is one user of them; `shrink-choices` offers the same
;;;; passes for a choice vector kept inside a pinned value.

(in-package #:test.check)

;;; Targets

(defstruct (span-info (:copier nil))
  "What the passes derive from one snapshot of spans.

A target computes this anew after every accepted candidate, into the
vectors it used the time before when they are long enough.  The vectors
may therefore be longer than the spans or the choices they describe; they
are read up to the number of spans, the length of the choice vector and
ORDER-COUNT."
  ;; The spans a pass may delete or zero, largest first: the first
  ;; ORDER-COUNT elements.
  (order (vector) :type simple-vector)
  (order-count 0 :type index)
  ;; For each span the next span with the same parent, or -1.
  (next-sibling nil :type (simple-array fixnum (*)))
  ;; Bit I is 1 when span I begins a run of adjacent siblings that carry
  ;; one label.
  (run-head nil :type simple-bit-vector)
  ;; Bit I is 1 when choice I must be left as it is: it lies in a
  ;; :NO-SHRINK or :FORCED span, or it is the first choice of an :ELEMENT.
  (frozen nil :type simple-bit-vector)
  ;; Bit I is 1 when choice I carries a sign in its low bit.
  (signed nil :type simple-bit-vector)
  ;; Working storage of `compute-span-info`, kept for the next time.
  (latest nil :type (simple-array fixnum (*)))
  (eligible nil :type simple-bit-vector)
  (slots nil :type (simple-array fixnum (*))))

(defstruct (target (:constructor make-target (choices spans test))
                   (:copier nil))
  "A choice vector that is being shrunk.  TEST is a function of a scratch
vector and a length; it returns NIL, or the new current vector and its
spans when it accepted the candidate held in the first LENGTH elements."
  (choices nil :type choices)
  (spans nil :type spans)
  (test nil :type function :read-only t)
  (scratch (make-choices 64) :type choices)
  ;; The `span-info` of the current spans when INFO-VALID; otherwise that
  ;; of earlier spans, whose storage the next one takes over.
  (info nil :type (or null span-info))
  (info-valid nil :type boolean)
  (accepted 0 :type fixnum)
  ;; A coarse round samples the positions of a long vector; a thorough
  ;; round visits every one.
  (thorough nil :type boolean)
  (failures 0 :type fixnum)
  (stride 1 :type fixnum))

(defun reset-pace (target)
  "Start a pass over TARGET at full density."
  (setf (target-failures target) 0
        (target-stride target) 1))

(defun pace (target success)
  "How far a pass over TARGET moves on after an attempt that ended in
SUCCESS or not.  A thorough round always moves by one.  A coarse round
widens its stride after every 16 failures in a row, so that a long vector
on which nothing works costs a logarithmic number of attempts; the
strides are odd, so that they do not keep to one kind of choice in a
vector where two kinds alternate."
  (cond ((target-thorough target) 1)
        (success (reset-pace target) 1)
        ((< (incf (target-failures target)) 16) (target-stride target))
        (t (setf (target-failures target) 0
                 (target-stride target) (1+ (* 2 (target-stride target)))))))

(defun spans-largest-first (starts ends eligible spans count largest length
                            order slots)
  "Write the numbers of the COUNT spans, among the first SPANS, whose bit
in ELIGIBLE is 1 into the simple vector ORDER, largest first and otherwise
in their own order.  LARGEST is the size of the largest of them, and
LENGTH that of the choice vector, beyond which no span counts.  SLOTS is
working storage of LARGEST + 1 fixnums at least.  A counting sort: linear
in the number of spans, where a comparison sort of ten thousand list
elements after every accepted candidate dominated the shrinking of a long
list."
  (declare (type (simple-array fixnum (*)) starts ends slots)
           (type simple-bit-vector eligible)
           (type simple-vector order)
           (type fixnum spans count largest length)
           (ignorable count))
  ;; Slot S: how many spans have the size S; then where the next span of
  ;; the size S goes.
  (fill slots 0 :end (1+ largest))
  (flet ((size (span)
           (- (min length (aref ends span)) (aref starts span))))
    (declare (inline size))
    (dotimes (span spans)
      (when (= 1 (sbit eligible span))
        (incf (aref slots (size span)))))
    (let ((position 0))
      (declare (type fixnum position))
      (loop for size from largest downto 0
            do (let ((spans (aref slots size)))
                 (setf (aref slots size) position)
                 (incf position spans))))
    (dotimes (span spans)
      (when (= 1 (sbit eligible span))
        (let ((size (size span)))
          (setf (svref order (aref slots size)) span)
          (incf (aref slots size))))))
  order)

(defun compute-span-info (spans length &optional into)
  "Derive the `span-info` of SPANS over a choice vector of LENGTH.  INTO,
if given, is a `span-info` that is no longer needed: its vectors are used
again where they are long enough, and INTO is returned."
  (let* ((count (spans-count spans))
         (starts (spans-starts spans))
         (ends (spans-ends spans))
         (parents (spans-parents spans))
         (labels (spans-labels spans))
         (info (or into
                   (let ((no-bits (make-array 0 :element-type 'bit))
                         (no-fixnums (make-array 0 :element-type 'fixnum)))
                     (make-span-info :next-sibling no-fixnums
                                     :run-head no-bits :frozen no-bits
                                     :signed no-bits :latest no-fixnums
                                     :eligible no-bits :slots no-fixnums)))))
    (flet ((bits (old size value)
             (declare (type simple-bit-vector old) (type index size)
                      (type bit value))
             (if (>= (length old) size)
                 (fill old value :end size)
                 (make-array size :element-type 'bit :initial-element value)))
           (fixnums (old size)
             (declare (type (simple-array fixnum (*)) old) (type index size))
             (if (>= (length old) size)
                 (fill old -1 :end size)
                 (make-array size :element-type 'fixnum
                                  :initial-element -1))))
      (let ((frozen (bits (span-info-frozen info) length 0))
            (signed (bits (span-info-signed info) length 0))
            (next-sibling (fixnums (span-info-next-sibling info) count))
            (run-head (bits (span-info-run-head info) count 1))
            ;; The latest child seen of each parent; slot 0 is for the
            ;; roots.
            (latest (fixnums (span-info-latest info) (1+ count)))
            ;; Bit I is 1 when a pass may delete or zero span I.
            (eligible (bits (span-info-eligible info) count 0))
            (eligible-count 0)
            (largest 0))
        (declare (type fixnum eligible-count largest))
        (dotimes (span count)
          (let ((start (aref starts span))
                (end (min length (aref ends span)))
                (label (svref labels span))
                (previous (aref latest (1+ (aref parents span)))))
            (unless (minusp previous)
              (setf (aref next-sibling previous) span)
              (when (and (eq label (svref labels previous))
                         (= start (aref ends previous)))
                (setf (sbit run-head span) 0)))
            (setf (aref latest (1+ (aref parents span))) span)
            (case label
              ((:no-shrink :forced) (fill frozen 1 :start start :end end))
              ;; The first choice of a collection element says "one more".
              ;; Lowering it would cut the collection off; elements go by
              ;; deletion instead.
              (:element (when (< start end)
                          (setf (sbit frozen start) 1)))
              (:signed (when (= end (1+ start))
                         (setf (sbit signed start) 1))))))
        (dotimes (span count)
          (let ((start (aref starts span))
                (end (min length (aref ends span))))
            (when (and (< start end)
                       (not (member (svref labels span) '(:signed :forced)))
                       (or (zerop (sbit frozen start))
                           ;; A span may begin with a forced choice, as a
                           ;; list element below the minimum length does.
                           (loop for index from (1+ start) below end
                                   thereis (zerop (sbit frozen index)))))
              (setf (sbit eligible span) 1
                    largest (max largest (- end start)))
              (incf eligible-count))))
        (let ((order (if (>= (length (span-info-order info)) eligible-count)
                         (span-info-order info)
                         (make-array eligible-count)))
              (slots (if (> (length (span-info-slots info)) largest)
                         (span-info-slots info)
                         (make-array (1+ largest) :element-type 'fixnum
                                                  :initial-element 0))))
          (spans-largest-first starts ends eligible count eligible-count
                               largest length order slots)
          (setf (span-info-order info) order
                (span-info-order-count info) eligible-count
                (span-info-next-sibling info) next-sibling
                (span-info-run-head info) run-head
                (span-info-frozen info) frozen
                (span-info-signed info) signed
                (span-info-latest info) latest
                (span-info-eligible info) eligible
                (span-info-slots info) slots)
          info)))))

(defun target-span-info (target)
  "The `span-info` of TARGET's current spans, computed on first use."
  (if (target-info-valid target)
      (target-info target)
      (setf (target-info-valid target) t
            (target-info target)
            (compute-span-info (target-spans target)
                               (length (target-choices target))
                               (target-info target)))))

(declaim (inline choices-prefix=))
(defun choices-prefix= (a b length)
  "True when the choice vectors A and B agree in their first LENGTH
elements.  A loop over declared vectors: MISMATCH goes through the generic
sequence functions and boxes every word."
  (declare (type choices a b) (type index length))
  (dotimes (index length t)
    (unless (= (aref a index) (aref b index))
      (return nil))))

(defun start-candidate (target)
  "Copy TARGET's current vector into its scratch vector, which is
returned for the caller to edit."
  (let* ((choices (target-choices target))
         (length (length choices)))
    (when (< (length (target-scratch target)) length)
      (setf (target-scratch target) (make-choices (* 2 length))))
    (replace (target-scratch target) choices)))

(defun try-candidate (target length)
  "Test the candidate in the first LENGTH elements of TARGET's scratch
vector.  When it is accepted, make it current and return true."
  (let ((choices (target-choices target))
        (scratch (target-scratch target)))
    (declare (type choices choices scratch) (type index length))
    (unless (and (= length (length choices))
                 (choices-prefix= scratch choices length))
      (multiple-value-bind (new-choices new-spans)
          (funcall (target-test target) scratch length)
        (when new-choices
          (setf (target-choices target) new-choices
                (target-spans target) (or new-spans (make-empty-spans))
                (target-info-valid target) nil)
          (incf (target-accepted target))
          t)))))

(defun try-deleting (target start end)
  "Try TARGET's vector without the choices from START below END."
  (let* ((choices (target-choices target))
         (scratch (start-candidate target)))
    (replace scratch choices :start1 start :start2 end)
    (try-candidate target (- (length choices) (- end start)))))

(defun try-replacing (target index value)
  "Try TARGET's vector with VALUE as choice INDEX."
  (let ((length (length (target-choices target))))
    (when (< index length)
      (setf (aref (start-candidate target) index) value)
      (try-candidate target length))))

(defun choice-at (target index)
  "Choice INDEX of TARGET's current vector, or NIL past its end."
  (let ((choices (target-choices target)))
    (and (< index (length choices))
         (aref choices index))))

;;; Looking spans up

(defun first-span-at (spans offset)
  "The number of the first span of SPANS that starts at the choice
OFFSET, or NIL.  Spans are stored in the order of their starts."
  (let ((starts (spans-starts spans))
        (low 0)
        (high (spans-count spans)))
    (loop while (< low high)
          do (let ((middle (ash (+ low high) -1)))
               (if (< (aref starts middle) offset)
                   (setf low (1+ middle))
                   (setf high middle))))
    (and (< low (spans-count spans))
         (= offset (aref starts low))
         low)))

(defun find-span-at (spans offset label)
  "The outermost non-empty span of SPANS that starts at OFFSET and is
labelled LABEL, or NIL."
  (let ((first (first-span-at spans offset)))
    (when first
      (loop for span from first below (spans-count spans)
            while (= offset (aref (spans-starts spans) span))
            when (and (eq label (svref (spans-labels spans) span))
                      (< offset (aref (spans-ends spans) span)))
              return span))))

(defun sibling-run-end (spans info span count)
  "The end of the run of up to COUNT adjacent siblings with one label
that starts with SPAN, and the number of spans in that run."
  (let ((next-sibling (span-info-next-sibling info))
        (run-head (span-info-run-head info))
        (taken 1))
    (loop while (< taken count)
          do (let ((next (aref next-sibling span)))
               (when (or (minusp next) (= 1 (sbit run-head next)))
                 (return))
               (setf span next)
               (incf taken)))
    (values (aref (spans-ends spans) span) taken)))

;;; Pass 1: delete spans, largest first, then runs of their siblings

(defun adaptive-sibling-runs (target offset label attempt &key advance)
  "Apply ATTEMPT, a function of a start, an end and the number of spans
between them that returns true on success, to runs of adjacent sibling
spans labelled LABEL, beginning with the span at the choice OFFSET.  A
run doubles while ATTEMPT succeeds and halves once it has failed, so that
a long row of siblings is dealt with in a logarithmic number of
attempts.  With ADVANCE a successful run is
followed by the run after it; without, the next run starts at OFFSET
again, as it does when ATTEMPT deletes."
  (let ((count 2) (growing t))
    (loop
      (let ((span (find-span-at (target-spans target) offset label)))
        (unless span
          (return))
        (multiple-value-bind (end available)
            (sibling-run-end (target-spans target) (target-span-info target)
                             span count)
          (when (< available count)
            (setf count available
                  growing nil))
          (cond ((funcall attempt offset end count)
                 (when advance
                   (setf offset end))
                 (when growing
                   (setf count (* 2 count))))
                ((= count 1) (return))
                (t (setf count (ash count -1)
                         growing nil))))))))

(defun same-region-p (choices start-a start-b length)
  "True when the LENGTH choices from START-A equal those from START-B."
  (declare (type choices choices) (type index start-a start-b length))
  (dotimes (offset length t)
    (unless (= (aref choices (+ start-a offset))
               (aref choices (+ start-b offset)))
      (return nil))))

(defun delete-spans-pass (target)
  "Delete spans, largest first.  When a span goes, try its following
siblings in adaptive runs, so that a long list loses most of its elements
in a logarithmic number of attempts."
  (let ((position 0)
        ;; The region whose deletion was refused last, and the number of
        ;; candidates accepted by then.
        (refused-start -1)
        (refused-end -1)
        (refused-at -1))
    (declare (type fixnum position refused-start refused-end refused-at))
    (reset-pace target)
    (loop
      (let ((order (span-info-order (target-span-info target)))
            (spans (target-spans target)))
        (when (>= position
                  (span-info-order-count (target-span-info target)))
          (return))
        (let* ((span (svref order position))
               (start (aref (spans-starts spans) span))
               (end (aref (spans-ends spans) span))
               (length (length (target-choices target))))
          (cond ((or
                  ;; Deleting a region that repeats the one before it gives
                  ;; the vector that deleting that one gave.  Without this
                  ;; check a long row of equal elements that must stay costs
                  ;; a copy and a hash of the whole vector for each of them.
                  (and (= start refused-end)
                       (= refused-at (target-accepted target))
                       (<= end length)
                       (same-region-p (target-choices target)
                                      refused-start start (- end start)))
                  (not (try-deleting target start end)))
                 (setf refused-start start
                       refused-end end
                       refused-at (target-accepted target))
                 (incf position (pace target nil)))
                ((< (length (target-choices target)) length)
                 (pace target t)
                 ;; The spans were recorded anew: the next sibling now
                 ;; starts where the deleted span did, and the next
                 ;; largest span is at this position of the order.
                 (adaptive-sibling-runs
                  target start (svref (spans-labels spans) span)
                  (lambda (start end count)
                    (declare (ignore count))
                    (try-deleting target start end))))
                ;; The generator filled the gap again, as a collection
                ;; at its minimum length does: smaller, but no deletion.
                (t (incf position (pace target nil)))))))))

;;; Pass 2: zero spans

(defun try-zeroing (target start end)
  "Try TARGET's vector with zeros for the choices from START below END
that may change.  False when there is nothing to zero."
  (let* ((choices (target-choices target))
         (frozen (span-info-frozen (target-span-info target)))
         (end (min end (length choices))))
    (when (loop for index from start below end
                  thereis (and (plusp (aref choices index))
                               (zerop (sbit frozen index))))
      (let ((scratch (start-candidate target)))
        (loop for index from start below end
              do (when (zerop (sbit frozen index))
                   (setf (aref scratch index) 0))))
      (try-candidate target (length choices)))))

(defun zero-spans-pass (target)
  "Replace the choices of each span by zeros, largest span first, and
the siblings after a span that took it in adaptive runs."
  (let ((position 0))
    (reset-pace target)
    (loop
      (let ((order (span-info-order (target-span-info target)))
            (spans (target-spans target)))
        (when (>= position
                  (span-info-order-count (target-span-info target)))
          (return))
        (let* ((span (svref order position))
               (end (aref (spans-ends spans) span))
               (zeroed (try-zeroing target (aref (spans-starts spans) span)
                                    end)))
          (when zeroed
            (adaptive-sibling-runs
             target end (svref (spans-labels spans) span)
             (lambda (start end count)
               (declare (ignore count))
               (try-zeroing target start end))
             :advance t))
          (incf position (pace target zeroed)))))))

;;; Pass 3: minimise single choices

(defun minimize-magnitude (target index shift)
  "Lower choice INDEX of TARGET toward zero by binary search on the part
above its low SHIFT bits, which are held.  Return true when it was
lowered."
  (let* ((value (or (choice-at target index)
                    ;; An accepted candidate may be shorter than the one
                    ;; that was tried, when generation is not a function
                    ;; of the choices alone.
                    (return-from minimize-magnitude nil)))
         (low (ldb (byte shift 0) value))
         (magnitude (ash value (- shift))))
    (flet ((attempt (candidate)
             (try-replacing target index (logior (ash candidate shift) low))))
      (cond ((zerop magnitude) nil)
            ((attempt 0) t)
            (t
             ;; FAILS is a magnitude known to be refused, WORKS one known
             ;; to be accepted.
             (let ((fails 0) (works magnitude) (lowered nil))
               (loop while (< (1+ fails) works)
                     do (let ((middle (ash (+ fails works) -1)))
                          (if (attempt middle)
                              (setf works middle
                                    lowered t)
                              (setf fails middle))))
               lowered))))))

(defun minimize-signed-choice (target index)
  "Lower the signed choice INDEX of TARGET: search the magnitude with
the sign held, then try the value without its sign.  A plain search on
the whole choice would alternate between positive and negative values and
stop at a local minimum."
  (minimize-magnitude target index 1)
  (let ((value (choice-at target index)))
    (when (and value (oddp value)
               (try-replacing target index (logandc2 value 1)))
      (minimize-magnitude target index 1)))
  ;; A range that is not symmetric about zero keeps the sign in the low
  ;; bit only for the values both sides have; step down through the rest.
  (loop
    (let ((value (choice-at target index)))
      (unless (and value (plusp value)
                   (try-replacing target index (1- value)))
        (return))
      (minimize-magnitude target index 1))))

(defun borrow-from-choice (target index)
  "Lower choice INDEX of TARGET by one, raise the choice after it to the
largest value and minimise that one; repeat while it works.  Two choices
that are the digits of one number, as the limbs of a wide integer are,
reach a value this way that neither reaches alone: from (3 0) to
\(2 <large>)."
  (loop
    (let ((value (choice-at target index))
          (next (choice-at target (1+ index)))
          (info (target-span-info target)))
      (unless (and value (plusp value) next
                   (zerop (sbit (span-info-frozen info) (1+ index)))
                   (zerop (sbit (span-info-signed info) (1+ index)))
                   (let ((scratch (start-candidate target)))
                     (decf (aref scratch index))
                     (setf (aref scratch (1+ index)) #xFFFFFFFFFFFFFFFF)
                     (try-candidate target (length (target-choices target)))))
        (return))
      (minimize-magnitude target (1+ index) 0))))

(defun minimize-choices-pass (target)
  "Minimise each choice by binary search toward zero."
  (let ((index 0))
    (reset-pace target)
    (loop
      (let ((value (choice-at target index))
            (info (target-span-info target)))
        (unless value
          (return))
        (if (and (plusp value)
                 (zerop (sbit (span-info-frozen info) index)))
            (let ((before (target-accepted target)))
              (cond ((= 1 (sbit (span-info-signed info) index))
                     (minimize-signed-choice target index))
                    (t
                     (minimize-magnitude target index 0)
                     (borrow-from-choice target index)))
              (incf index (pace target (/= before (target-accepted target)))))
            (incf index))))))

(defun duplicated-choices (target)
  "The values that occur more than once among the choices of TARGET
that may change, each with the sign flag of its choices, as a list of
\(value . shift), largest first, at most 16."
  (let* ((choices (target-choices target))
         (info (target-span-info target))
         (counts (make-hash-table :test 'equal)))
    (dotimes (index (length choices))
      (when (and (plusp (aref choices index))
                 (zerop (sbit (span-info-frozen info) index)))
        (incf (gethash (cons (aref choices index)
                             (sbit (span-info-signed info) index))
                       counts 0))))
    (let ((repeated (loop for key being the hash-keys of counts
                            using (hash-value count)
                          when (> count 1)
                            collect key)))
      (subseq (sort repeated #'> :key #'car) 0 (min 16 (length repeated))))))

(defun try-replacing-all (target old shift new)
  "Try TARGET's vector with NEW for every choice that holds OLD and has
the sign flag SHIFT.  False when fewer than two choices hold OLD."
  (let* ((choices (target-choices target))
         (info (target-span-info target))
         (scratch (start-candidate target))
         (count 0))
    (dotimes (index (length choices))
      (when (and (= old (aref choices index))
                 (= shift (sbit (span-info-signed info) index))
                 (zerop (sbit (span-info-frozen info) index)))
        (setf (aref scratch index) new)
        (incf count)))
    (and (> count 1)
         (try-candidate target (length choices)))))

(defun minimize-duplicates-pass (target)
  "Lower all the choices that hold one value together.  Two choices
that must stay equal for the property to fail, as two equal elements of a
list must, cannot be lowered one at a time."
  (loop for (value . shift) in (duplicated-choices target)
        do (let ((low (ldb (byte shift 0) value))
                 (magnitude (ash value (- shift)))
                 (current value))
             (flet ((attempt (candidate)
                      (let ((new (logior (ash candidate shift) low)))
                        (when (try-replacing-all target current shift new)
                          (setf current new)
                          t))))
               (unless (or (zerop magnitude) (attempt 0))
                 (let ((fails 0) (works magnitude))
                   (loop while (< (1+ fails) works)
                         do (let ((middle (ash (+ fails works) -1)))
                              (if (attempt middle)
                                  (setf works middle)
                                  (setf fails middle))))))
               (when (and (= shift 1) (oddp current))
                 (try-replacing-all target current shift
                                    (logandc2 current 1)))))))

;;; Pass 4: lower a choice and delete the span after it

(defun try-lowering-and-deleting (target index amount start end)
  "Try TARGET's vector with choice INDEX lowered by AMOUNT and without
the choices from START below END."
  (let* ((choices (target-choices target))
         (length (length choices)))
    (when (and (< index start) (<= end length)
               (<= amount (aref choices index)))
      (let ((scratch (start-candidate target)))
        (decf (aref scratch index) amount)
        (replace scratch choices :start1 start :start2 end)
        (try-candidate target (- length (- end start)))))))

(defun lower-and-delete-at (target index)
  "Lower choice INDEX of TARGET by one and delete a span that starts
right after it; when that works, go on with runs of the span's siblings.
Return true when anything was accepted."
  (let ((spans (target-spans target))
        (start (1+ index)))
    (loop for span = (first-span-at spans start) then (1+ span)
          while (and span
                     (< span (spans-count spans))
                     (= start (aref (spans-starts spans) span)))
          do (let ((label (svref (spans-labels spans) span))
                   (end (aref (spans-ends spans) span)))
               (when (and (< start end)
                          (not (member label '(:signed :forced :no-shrink)))
                          ;; A span whose choices are all frozen lies in a
                          ;; :NO-SHRINK span and stays.
                          (find 0 (span-info-frozen (target-span-info target))
                                :start start
                                :end (min end (length (target-choices
                                                       target))))
                          (try-lowering-and-deleting target index 1
                                                     start end))
                 (adaptive-sibling-runs
                  target start label
                  (lambda (start end count)
                    (try-lowering-and-deleting target index count
                                               start end)))
                 (return t))))))

(defun lower-and-delete-pass (target)
  "Lower a choice and delete as many spans right after it.  This shrinks
a collection whose length is a choice of its own."
  (let ((index 0))
    (reset-pace target)
    (loop
      (let* ((choices (target-choices target))
             (info (target-span-info target)))
        (when (>= (1+ index) (length choices))
          (return))
        (if (and (plusp (aref choices index))
                 (zerop (sbit (span-info-frozen info) index))
                 (first-span-at (target-spans target) (1+ index)))
            (incf index (pace target (lower-and-delete-at target index)))
            (incf index))))))

;;; Pass 5: reorder adjacent sibling spans

(defun region< (choices start-a end-a start-b end-b)
  "True when the choices from START-A below END-A sort before those from
START-B below END-B in shortlex order."
  (let ((length-a (- end-a start-a))
        (length-b (- end-b start-b)))
    (cond ((< length-a length-b) t)
          ((> length-a length-b) nil)
          (t (loop for i from start-a below end-a
                   for j from start-b
                   do (let ((x (aref choices i)) (y (aref choices j)))
                        (cond ((< x y) (return t))
                              ((> x y) (return nil))))
                   finally (return nil))))))

(defun sibling-run-regions (target head)
  "The regions (start . end) of the run of adjacent siblings that
starts with the span HEAD, in order."
  (let* ((spans (target-spans target))
         (info (target-span-info target))
         (next-sibling (span-info-next-sibling info))
         (run-head (span-info-run-head info))
         (length (length (target-choices target))))
    (loop for span = head then (aref next-sibling span)
          for first = t then nil
          while (and (not (minusp span))
                     (or first (zerop (sbit run-head span)))
                     (<= (aref (spans-ends spans) span) length))
          collect (cons (aref (spans-starts spans) span)
                        (aref (spans-ends spans) span)))))

(defun try-arrangement (target regions arrangement)
  "Try TARGET's vector with the adjacent REGIONS rewritten in the order
of ARRANGEMENT, a permutation of them."
  (let* ((choices (target-choices target))
         (scratch (start-candidate target))
         (position (car (first regions))))
    (loop for (start . end) in arrangement
          do (replace scratch choices :start1 position :start2 start :end2 end)
             (incf position (- end start)))
    ;; Regions of different lengths can sort into a vector that is
    ;; larger as a whole; that one would only be refused.
    (and (choices< scratch choices :end-a (length choices))
         (try-candidate target (length choices)))))

(defun sort-sibling-run (target head)
  "Sort the run of adjacent siblings that starts with the span HEAD:
all at once if the property still fails then, else by swapping
neighbours that are out of order."
  (let ((regions (sibling-run-regions target head)))
    (when (rest regions)
      (flet ((before-p (a b)
               (region< (target-choices target)
                        (car a) (cdr a) (car b) (cdr b))))
        (let ((sorted (stable-sort (copy-list regions) #'before-p)))
          (unless (or (equal sorted regions)
                      (try-arrangement target regions sorted))
            ;; One sweep of neighbour swaps.  After a swap the two regions
            ;; have traded places, so the list is rebuilt from the lengths.
            ;; A coarse round gives up after 16 refused swaps in a row.
            (let ((length (length (target-choices target)))
                  (refused 0))
              (loop for tail on regions
                    for (a b) = tail
                    while (and b (= length (length (target-choices target)))
                               (or (target-thorough target) (< refused 16)))
                    do (when (before-p b a)
                         (cond ((try-arrangement target (list a b) (list b a))
                                (let* ((start (car a))
                                       (middle (+ start (- (cdr b) (car b)))))
                                  (setf (first tail) (cons start middle)
                                        (second tail) (cons middle (cdr b))
                                        refused 0)))
                               (t (incf refused))))))))))))

(defun reorder-spans-pass (target)
  "Sort each run of adjacent sibling spans, so that for instance the
elements of a list come out in order when their order does not matter."
  (let ((span 0))
    (loop
      (let ((spans (target-spans target))
            (info (target-span-info target)))
        (when (>= span (spans-count spans))
          (return))
        ;; The elements of a collection are sorted as well: each begins
        ;; with its frozen "one more" choice, so whole elements trade
        ;; places and those choices stay where they are.
        (when (and (= 1 (sbit (span-info-run-head info) span))
                   (not (member (svref (spans-labels spans) span)
                                '(:signed :forced :no-shrink)))
                   (< (aref (spans-starts spans) span)
                      (length (target-choices target)))
                   ;; A span whose choices are all frozen lies in a
                   ;; :NO-SHRINK span, and its run keeps its order.
                   (find 0 (span-info-frozen info)
                         :start (aref (spans-starts spans) span)
                         :end (min (aref (spans-ends spans) span)
                                   (length (target-choices target)))))
          (sort-sibling-run target span))
        (incf span)))))

;;; Pass 6: redistribute between pairs of choices

(defun redistribute-pair (target i j)
  "Move as much as possible from choice I of TARGET to choice J, which
keeps their sum.  Signed choices trade magnitudes when their signs
agree."
  (let* ((info (target-span-info target))
         (shift (sbit (span-info-signed info) i))
         (first (choice-at target i))
         (second (choice-at target j)))
    (when (and (zerop (sbit (span-info-frozen info) i))
               (zerop (sbit (span-info-frozen info) j))
               (= shift (sbit (span-info-signed info) j))
               (= (ldb (byte shift 0) first) (ldb (byte shift 0) second)))
      (let* ((low (ldb (byte shift 0) first))
             (from (ash first (- shift)))
             (to (ash second (- shift)))
             (most (min from (- (ash #xFFFFFFFFFFFFFFFF (- shift)) to))))
        (flet ((attempt (amount)
                 (let ((length (length (target-choices target)))
                       (scratch (start-candidate target)))
                   (when (< j length)
                     (setf (aref scratch i)
                           (logior (ash (- from amount) shift) low)
                           (aref scratch j)
                           (logior (ash (+ to amount) shift) low))
                     (try-candidate target length)))))
          ;; Nothing is moved into a zero: that would only push a value
          ;; along the vector, one place for each attempt.
          (when (and (plusp most) (plusp to)
                     (not (attempt most))
                     (attempt 1))
            ;; WORKS is an amount known to be accepted, FAILS one known to
            ;; be refused.
            (let ((works 1) (fails most))
              (loop while (< (1+ works) fails)
                    do (let ((middle (ash (+ works fails) -1)))
                         (if (attempt middle)
                             (setf works middle)
                             (setf fails middle)))))))))))

(defun lower-pair (target i j)
  "Lower the choices I and J of TARGET by the same amount, as far as
that goes, which keeps their difference.  Signed choices go down together
when their signs agree.  Two numbers that must stay close to each other
for the property to fail cannot be lowered one at a time."
  (let* ((info (target-span-info target))
         (shift (sbit (span-info-signed info) i))
         (first (choice-at target i))
         (second (choice-at target j)))
    (when (and first second
               (zerop (sbit (span-info-frozen info) i))
               (zerop (sbit (span-info-frozen info) j))
               (= shift (sbit (span-info-signed info) j))
               (= (ldb (byte shift 0) first) (ldb (byte shift 0) second)))
      (let* ((low (ldb (byte shift 0) first))
             (a (ash first (- shift)))
             (b (ash second (- shift)))
             (most (min a b)))
        (flet ((attempt (amount)
                 (let ((length (length (target-choices target)))
                       (scratch (start-candidate target)))
                   (when (< j length)
                     (setf (aref scratch i)
                           (logior (ash (- a amount) shift) low)
                           (aref scratch j)
                           (logior (ash (- b amount) shift) low))
                     (try-candidate target length)))))
          (when (and (plusp most)
                     (not (attempt most))
                     (attempt 1))
            (let ((works 1) (fails most))
              (loop while (< (1+ works) fails)
                    do (let ((middle (ash (+ works fails) -1)))
                         (if (attempt middle)
                             (setf works middle)
                             (setf fails middle)))))))))))

(defun movable-choice-p (target index)
  "True when choice INDEX of TARGET is positive and may change."
  (let ((value (choice-at target index)))
    (and value
         (plusp value)
         (zerop (sbit (span-info-frozen (target-span-info target)) index)))))

(defun redistribute-pass (target)
  "Redistribute between each choice and the next few choices after it
that are positive and may change, and lower it together with the nearest
two of them.  The partners are counted among such choices, not among
positions, so that two elements of different collections with nothing but
zeros and frozen choices between them still meet."
  (let ((index 0))
    (reset-pace target)
    (loop
      (let ((length (length (target-choices target)))
            (before (target-accepted target))
            (partners 0))
        (when (>= index length)
          (return))
        (when (movable-choice-p target index)
          (loop for other from (1+ index) to (min (1- length) (+ index 32))
                while (< partners 4)
                do (when (and (movable-choice-p target other)
                              (movable-choice-p target index))
                     (incf partners)
                     (redistribute-pair target index other)
                     (when (<= partners 2)
                       (lower-pair target index other)))))
        (incf index (if (plusp partners)
                        (pace target (/= before (target-accepted target)))
                        1))))))

;;; Pass 7: replace a span by one of its descendants

(defun try-replacing-region (target start end from-start from-end)
  "Try TARGET's vector with the choices from START below END replaced by
its choices from FROM-START below FROM-END."
  (let* ((choices (target-choices target))
         (length (length choices))
         (scratch (start-candidate target))
         (size (- from-end from-start)))
    (replace scratch choices :start1 start :start2 from-start :end2 from-end)
    (replace scratch choices :start1 (+ start size) :start2 end)
    (try-candidate target (- length (- (- end start) size)))))

(defun hoist-descendant-at (target span)
  "Try TARGET's vector with the region of SPAN replaced by that of a
smaller span inside it that carries the same label, for up to eight such
spans.  Return true when one was accepted."
  (let* ((spans (target-spans target))
         (starts (spans-starts spans))
         (ends (spans-ends spans))
         (labels (spans-labels spans))
         (label (svref labels span))
         (start (aref starts span))
         (end (aref ends span))
         (tried 0))
    (unless (or (member label '(:signed :forced :no-shrink :element))
                (> end (length (target-choices target))))
      (loop for inner from (1+ span)
              below (min (spans-count spans) (+ span 257))
            while (and (< tried 8) (< (aref starts inner) end))
            do (let ((inner-start (aref starts inner))
                     (inner-end (aref ends inner)))
                 (when (and (eq label (svref labels inner))
                            (< inner-start inner-end)
                            (< (- inner-end inner-start) (- end start)))
                   (incf tried)
                   (when (try-replacing-region target start end
                                               inner-start inner-end)
                     (return t))))))))

(defun hoist-descendants-pass (target)
  "Replace a span by a span of the same label inside it, as a node of a
recursive structure is replaced by one of its subtrees.  Collection
elements are left out: they go by deletion."
  (let ((span 0))
    (reset-pace target)
    (loop
      (when (>= span (spans-count (target-spans target)))
        (return))
      ;; After a success the span at this place is the descendant, which
      ;; may have descendants of its own.
      (if (hoist-descendant-at target span)
          (pace target t)
          (incf span)))))

;;; Pass 8: join adjacent collections

(defun contains-element-p (spans span)
  "True when one of the first spans inside SPAN is labelled :ELEMENT."
  (let ((end (aref (spans-ends spans) span)))
    (loop for inner from (1+ span) below (min (spans-count spans) (+ span 5))
          while (< (aref (spans-starts spans) inner) end)
            thereis (eq :element (svref (spans-labels spans) inner)))))

(defun merge-collections-at (target span)
  "When the element SPAN and its next sibling each end and begin with a
collection, try TARGET's vector without the choice that ends the first
collection and the \"one more\" choice of the sibling, so that the two
collections become one.  Return two values: true when that was accepted,
and true when it was tried."
  (let* ((spans (target-spans target))
         (info (target-span-info target))
         (labels (spans-labels spans))
         (choices (target-choices target))
         (next (aref (span-info-next-sibling info) span)))
    (if (and (not (minusp next))
             (eq :element (svref labels span))
             (eq :element (svref labels next)))
        (let ((end (aref (spans-ends spans) span))
              (next-end (aref (spans-ends spans) next)))
          (if (and (= end (aref (spans-starts spans) next))
                   (> (- next-end end) 2)
                   (<= next-end (length choices))
                   (zerop (aref choices (1- end)))
                   (zerop (sbit (span-info-frozen info) (1- end)))
                   (contains-element-p spans span))
              (values (try-deleting target (1- end) (1+ end)) t)
              (values nil nil)))
        (values nil nil))))

(defun merge-collections-pass (target)
  "Join the collections held by adjacent elements of a collection, as
two inner lists of a list of lists.  No deletion of a span does this: the
choices that separate the two belong to different spans."
  (let ((span 0))
    (reset-pace target)
    (loop
      (when (>= span (spans-count (target-spans target)))
        (return))
      (multiple-value-bind (accepted tried) (merge-collections-at target span)
        (cond (accepted (pace target t)) ; the joined element may join again
              (tried (incf span (pace target nil)))
              (t (incf span)))))))

;;; Pass 9: simpler alternatives

(defun try-shortening (target start end first zeros)
  "Try TARGET's vector with the choices from START below END replaced by
FIRST and ZEROS zeros."
  (let* ((choices (target-choices target))
         (length (length choices))
         (scratch (start-candidate target))
         (size (1+ zeros)))
    (setf (aref scratch start) first)
    (fill scratch 0 :start (1+ start) :end (+ start size))
    (replace scratch choices :start1 (+ start size) :start2 end)
    (try-candidate target (- length (- (- end start) size)))))

(defun simplify-alternative-at (target span)
  "When SPAN is labelled :ALTERNATIVE, try its region with a lower first
choice, which selects the alternative, followed by zero to four zeros in
place of what the alternative drew.  Return two values: true when a
candidate was accepted, and true when one was tried.

Lowering the selector alone leaves the choices of the old alternative in
place, where the new one reads as many of them as it needs and the rest
shifts everything after it.  The new alternative draws an unknown number
of choices, so a few lengths are tried."
  (let* ((spans (target-spans target))
         (choices (target-choices target))
         (start (aref (spans-starts spans) span))
         (end (aref (spans-ends spans) span)))
    (if (and (eq :alternative (svref (spans-labels spans) span))
             (<= end (length choices))
             (>= (- end start) 2)
             (plusp (aref choices start))
             (zerop (sbit (span-info-frozen (target-span-info target)) start)))
        (let ((value (aref choices start)))
          (loop for first in (if (> value 1) (list 0 (1- value)) (list 0))
                do (loop for zeros from 0 to (min 4 (- end start 2))
                         do (when (try-shortening target start end first zeros)
                              (return-from simplify-alternative-at
                                (values t t)))))
          (values nil t))
        (values nil nil))))

(defun simplify-alternatives-pass (target)
  "Move each choice among alternatives toward the first alternative
together with the choices that follow it (see `simplify-alternative-at`)."
  (let ((span 0))
    (reset-pace target)
    (loop
      (when (>= span (spans-count (target-spans target)))
        (return))
      (multiple-value-bind (accepted tried)
          (simplify-alternative-at target span)
        (incf span (if tried (pace target accepted) 1))))))

;;; Pass 10: delete an element and renumber the others
;;;
;;; Some collections hold positions in themselves: a list of indices into
;;; the list, the successor of each node of a graph, a permutation written
;;; as the image of each place.  Deleting element K of such a collection
;;; leaves every element that pointed beyond K pointing one place too far,
;;; so the plain deletion is invalid or means something else.  This pass
;;; deletes the element and lowers by one every choice in the other
;;; elements that is greater than K.
;;;
;;; It applies to a run of sibling elements only when every choice in it
;;; that may change is unsigned and smaller than the number of elements,
;;; which is what positions look like; a list of arbitrary numbers is
;;; left alone and costs one scan.

(defun position-run-limit (target regions)
  "The greatest choice in REGIONS, the regions of a run of sibling
elements of TARGET, that may change, when all such choices are unsigned
and smaller than the number of regions; else NIL."
  (let* ((choices (target-choices target))
         (info (target-span-info target))
         (frozen (span-info-frozen info))
         (signed (span-info-signed info))
         (count (length regions))
         (greatest 0))
    (declare (type choices choices))
    (loop for (start . end) in regions
          do (loop for index from start below end
                   do (when (zerop (sbit frozen index))
                        (let ((value (aref choices index)))
                          (when (or (= 1 (sbit signed index)) (>= value count))
                            (return-from position-run-limit nil))
                          (setf greatest (max greatest value))))))
    greatest))

(defun try-deleting-and-renumbering (target regions ordinal)
  "Try TARGET's vector without region number ORDINAL of REGIONS, the
regions of a run of sibling elements, and with every choice of the other
regions that may change and is greater than ORDINAL lowered by one.
Return two values: true when that was accepted, and true when it was
tried; it is not tried when no choice is lowered, because the plain
deletion is the business of another pass."
  (let* ((choices (target-choices target))
         (length (length choices))
         (frozen (span-info-frozen (target-span-info target)))
         (region (nth ordinal regions))
         (start (car region))
         (gap (- (cdr region) start))
         (scratch (start-candidate target))
         (lowered nil))
    (declare (type choices choices scratch))
    (replace scratch choices :start1 start :start2 (cdr region))
    (loop for (from . to) in regions
          for number from 0
          do (unless (= number ordinal)
               (loop for index from from below to
                     do (when (and (zerop (sbit frozen index))
                                   (> (aref choices index) ordinal))
                          (decf (aref scratch (if (< index start)
                                                  index
                                                  (- index gap))))
                          (setf lowered t)))))
    (if lowered
        (values (try-candidate target (- length gap)) t)
        (values nil nil))))

(defun renumber-run (target head)
  "Delete elements of the run of sibling elements that starts with the
span HEAD of TARGET, each together with renumbering the others."
  (let ((ordinal 0))
    (loop
      (let ((spans (target-spans target))
            (info (target-span-info target)))
        (unless (and (< head (spans-count spans))
                     (eq :element (svref (spans-labels spans) head))
                     (= 1 (sbit (span-info-run-head info) head)))
          (return))
        (let* ((regions (sibling-run-regions target head))
               (limit (and (rest regions)
                           (position-run-limit target regions))))
          ;; Past the greatest choice no choice is left to lower.
          (unless (and limit (< ordinal limit) (< ordinal (length regions)))
            (return))
          (let ((length (length (target-choices target))))
            (multiple-value-bind (accepted tried)
                (try-deleting-and-renumbering target regions ordinal)
              (cond ((not accepted)
                     (incf ordinal (if tried (pace target nil) 1)))
                    ;; The next element is at this place now.
                    ((< (length (target-choices target)) length)
                     (pace target t))
                    ;; The generator filled the gap again, as a collection
                    ;; at its minimum length does.  Going on would lower
                    ;; the choices by one for each run of the property.
                    (t (return))))))))))

(defun renumber-elements-pass (target)
  "Delete an element of a collection of positions and renumber the
other elements (see above)."
  (let ((span 0))
    (reset-pace target)
    (loop
      (let ((spans (target-spans target))
            (info (target-span-info target)))
        (when (>= span (spans-count spans))
          (return))
        (when (and (= 1 (sbit (span-info-run-head info) span))
                   (eq :element (svref (spans-labels spans) span)))
          (renumber-run target span))
        (incf span)))))

;;; The loop over the passes

(defparameter *choice-passes*
  '(delete-spans-pass hoist-descendants-pass merge-collections-pass
    renumber-elements-pass zero-spans-pass simplify-alternatives-pass minimize-choices-pass
    minimize-duplicates-pass lower-and-delete-pass reorder-spans-pass
    redistribute-pass)
  "The passes over a choice vector, cheapest and most effective first.")

(defun run-choice-passes (target)
  "Run each pass over TARGET once.  Return true when one of them made
progress."
  (let ((before (target-accepted target)))
    (dolist (pass *choice-passes*)
      (funcall pass target))
    (/= before (target-accepted target))))

(defun shrink-choices (choices spans try)
  "Shrink the choice vector CHOICES with the passes of the core
shrinker, and return the smallest vector that was accepted.

This is for a pinned value that keeps choice vectors of its own, as a
command sequence keeps one per step.  SPANS is the snapshot of the spans
recorded when CHOICES was last replayed (see `replay-generator`), or NIL.

TRY is a function of one candidate, a fresh choice vector.  It decides
whether the candidate is acceptable, usually by replaying it and running
the property.  It returns NIL to refuse, or two values to accept: the
canonical form of the candidate as `replay-generator` returned it, and
the snapshot of its spans or NIL.  TRY must accept only a candidate whose
canonical form is `choices<` the vector it last accepted (CHOICES at
first); `shrink-choices` signals an error otherwise, because the loop
would not end."
  (let ((target nil))
    (setf target
          (make-target
           choices
           (or spans (make-empty-spans))
           (lambda (scratch length)
             (multiple-value-bind (new-choices new-spans)
                 (funcall try (subseq scratch 0 length))
               (when new-choices
                 (unless (choices< new-choices (target-choices target))
                   (error "shrink-choices: the candidate ~S was accepted, ~
                           but it is not smaller than ~S."
                          new-choices (target-choices target)))
                 (values new-choices new-spans))))))
    ;; Coarse rounds first, then thorough ones.
    (loop
      (unless (run-choice-passes target)
        (when (target-thorough target)
          (return))
        (setf (target-thorough target) t)))
    (target-choices target)))

;;; The shrinker of a failing case

(defvar *default-shrink-attempts* 5000
  "How many times shrinking runs the property before it stops.")

(defvar *default-shrink-seconds* 30
  "How many seconds shrinking takes before it stops.")

(defconstant +tried-cache-size+ 1024
  "How many cases already tried the shrinker remembers at most.")

(defconstant +tried-cache-words+ (ash 1 19)
  "How many choices the remembered cases hold together at most (4 MB).")

(defconstant +max-secondary-failures+ 8
  "How many failures with other signatures the shrinker keeps.")

(defstruct (shrinker (:copier nil))
  "The state of shrinking one failing case.  Live data is bounded: the
best case with its spans and observation, one candidate in the run's
source, the secondary failures, and a cache of cases already tried that
is bounded in entries and in choices."
  (run nil :type run :read-only t)
  (size 0 :type size :read-only t)
  (signature nil :type list :read-only t)
  ;; The smallest failing case so far.
  (best nil :type test-case)
  (spans (make-empty-spans) :type spans)
  ;; The snapshot before the current one, whose storage the next takes.
  (spare-spans nil :type (or null spans))
  (observation nil :type observation)
  (pins-hash 0 :type u64)
  ;; False when the first failing case did not fail again on replay.
  (reproduced t :type boolean)
  (secondary '() :type list)
  (tried (make-array +tried-cache-size+ :initial-element nil)
   :type simple-vector :read-only t)
  (tried-words 0 :type fixnum)
  (attempts 0 :type fixnum)
  (accepted 0 :type fixnum)
  (max-attempts 0 :type fixnum :read-only t)
  (start (monotonic-time) :type fixnum :read-only t)
  (deadline 0 :type fixnum :read-only t)
  (stopped-by nil :type (member nil :attempts :time :no-shrink)))

(defun shrinker-seconds (shrinker)
  "How long SHRINKER has been at work, in seconds."
  (seconds-since (shrinker-start shrinker)))

(defstruct (tried-case (:constructor make-tried-case (hash choices pins))
                       (:copier nil))
  "A case the shrinker has run: its hash, a copy of its choices, and its
pin vector."
  (hash 0 :type u64 :read-only t)
  (choices nil :type choices :read-only t)
  (pins nil :type simple-vector :read-only t))

(defun tried-p (shrinker choices length pins hash)
  "True when the case made of the first LENGTH elements of CHOICES and
the pin vector PINS, which hashes to HASH, was tried before; remember it
either way.

The hash only selects the slot.  A case counts as tried when the
remembered case in that slot has the same choices and equal pinned values
\(`pinned-value-equal`), so a collision of hashes costs a run of the
property and never suppresses a candidate.  The cache is direct-mapped
and bounded both in entries and in the choices they hold together: it
forgets, and a case too long for it is not remembered at all."
  (declare (type choices choices) (type index length))
  (let* ((tried (shrinker-tried shrinker))
         (slot (mod hash +tried-cache-size+))
         (held (svref tried slot)))
    (cond ((and held
                (= hash (tried-case-hash held))
                (= length (length (tried-case-choices held)))
                (choices-prefix= choices (tried-case-choices held) length)
                (pins-equal pins (tried-case-pins held)))
           t)
          (t
           (when held
             (decf (shrinker-tried-words shrinker)
                   (length (tried-case-choices held)))
             (setf (svref tried slot) nil))
           (when (<= length +tried-cache-words+)
             (when (> (+ length (shrinker-tried-words shrinker))
                      +tried-cache-words+)
               (fill tried nil)
               (setf (shrinker-tried-words shrinker) 0))
             (setf (svref tried slot)
                   (make-tried-case hash (subseq choices 0 length) pins))
             (incf (shrinker-tried-words shrinker) length))
           nil))))

(defun note-secondary-failure (shrinker)
  "Keep the case the run has just failed with another signature, when no
case with that signature is held yet or this one is smaller."
  (let* ((run (shrinker-run shrinker))
         (signature (observation-signature (run-observation run)))
         (held (find signature (shrinker-secondary shrinker)
                     :key #'secondary-failure-signature :test #'equal)))
    (flet ((this-failure ()
             (make-secondary-failure
              :signature signature
              :case (source-test-case (run-source run))
              :observation (failing-observation run))))
      (cond ((eq :overrun (signature-class signature)))
            ((null held)
             (when (< (length (shrinker-secondary shrinker))
                      +max-secondary-failures+)
               (setf (shrinker-secondary shrinker)
                     (append (shrinker-secondary shrinker)
                             (list (this-failure))))))
            ((test-case< (source-test-case (run-source run))
                         (secondary-failure-case held))
             (setf (shrinker-secondary shrinker)
                   (substitute (this-failure) held
                               (shrinker-secondary shrinker))))))))

(defun shrink-attempt (shrinker choices length pins &key (smaller t))
  "Run the property on the case made of the first LENGTH elements of
CHOICES and the pin vector PINS.  Accept it, and return true, when it
fails with the signature being shrunk and, if SMALLER, is smaller than
the best case.  Exits to the shrink loop when a budget has ended, or when
the attempt failed with a record that says NO-SHRINK."
  (cond ((>= (shrinker-attempts shrinker) (shrinker-max-attempts shrinker))
         (setf (shrinker-stopped-by shrinker) :attempts)
         (throw '%shrink-done nil))
        ((>= (monotonic-time) (shrinker-deadline shrinker))
         (setf (shrinker-stopped-by shrinker) :time)
         (throw '%shrink-done nil)))
  (incf (shrinker-attempts shrinker))
  (let* ((run (shrinker-run shrinker))
         (source (run-source run)))
    (reset-source source :replay choices :replay-length length
                         :replay-pins pins :record-spans t)
    (when (eq :fail (run-case run (shrinker-size shrinker)))
      (when (observation-no-shrink (run-observation run))
        ;; The attempt failed in a way that forbids running anything
        ;; more, as a thread that could not be stopped does.  It is kept
        ;; for the report, and shrinking ends here.
        (unless (equal (shrinker-signature shrinker)
                       (observation-signature (run-observation run)))
          (note-secondary-failure shrinker))
        (setf (shrinker-stopped-by shrinker) :no-shrink)
        (throw '%shrink-done nil))
      (if (equal (shrinker-signature shrinker)
                 (observation-signature (run-observation run)))
          (let ((candidate (source-test-case source)))
            (when (or (not smaller)
                      (test-case< candidate (shrinker-best shrinker)))
              ;; Two snapshots of spans alternate: the new one goes into
              ;; the storage of the one before the current.  A pass may
              ;; still read the current one right after this attempt, but
              ;; none looks at spans from two accepted candidates ago.
              (let ((current (shrinker-spans shrinker)))
                (setf (shrinker-spans shrinker)
                      (source-snapshot-spans source
                                             (shrinker-spare-spans shrinker))
                      (shrinker-spare-spans shrinker) current))
              (setf (shrinker-best shrinker) candidate
                    (shrinker-observation shrinker) (failing-observation run)
                    (shrinker-pins-hash shrinker)
                    (hash-pins 0 (test-case-pins candidate)))
              (incf (shrinker-accepted shrinker))
              t))
          (progn (note-secondary-failure shrinker)
                 nil)))))

(defun case-hash (choices length pins-hash)
  "The hash of the case made of the first LENGTH elements of CHOICES and
pinned values that hash to PINS-HASH."
  (combine-hashes (hash-choices choices :end length) pins-hash))

(defun shrink-pins (shrinker)
  "Run the shrink passes of every pinned value of the best case."
  (let ((number 0))
    (loop
      (let ((pins (test-case-pins (shrinker-best shrinker))))
        (when (>= number (length pins))
          (return))
        (let ((this number))
          (shrink-pinned-value
           (pin-entry-value (svref pins this))
           (lambda (candidate &key (smaller t))
             (try-pinned-value shrinker this candidate smaller))))
        (incf number)))))

(defun try-pinned-value (shrinker number candidate smaller)
  "Try the best case with CANDIDATE as pinned value NUMBER.  Return the
value the accepted case holds in that place, or NIL."
  (let* ((best (shrinker-best shrinker))
         (pins (copy-seq (test-case-pins best)))
         (choices (test-case-choices best)))
    (when (< number (length pins))
      (setf (svref pins number)
            (make-pin-entry (pin-entry-label (svref pins number)) candidate))
      (let ((seen (tried-p shrinker choices (length choices) pins
                           (case-hash choices (length choices)
                                      (hash-pins 0 pins)))))
        (when (and (if smaller
                       (and (not seen)
                            (test-case< (make-test-case choices pins) best))
                       t)
                   (shrink-attempt shrinker choices (length choices) pins
                                   :smaller smaller))
          (let ((accepted (test-case-pins (shrinker-best shrinker))))
            (and (< number (length accepted))
                 (pin-entry-value (svref accepted number)))))))))

(defun shrinker-target (shrinker thorough)
  "A target for the choice passes over SHRINKER's best case, for a
THOROUGH round or a coarse one."
  (let ((target (shrinker-choice-target shrinker)))
    (setf (target-thorough target) thorough)
    target))

(defun shrinker-choice-target (shrinker)
  "A target whose test runs SHRINKER's property on a candidate vector
with the pinned values of the best case."
  (make-target
   (test-case-choices (shrinker-best shrinker))
   (shrinker-spans shrinker)
   (lambda (scratch length)
     (unless (tried-p shrinker scratch length
                      (test-case-pins (shrinker-best shrinker))
                      (case-hash scratch length
                                 (shrinker-pins-hash shrinker)))
       (when (shrink-attempt shrinker scratch length
                             (test-case-pins (shrinker-best shrinker)))
         (values (test-case-choices (shrinker-best shrinker))
                 (shrinker-spans shrinker)))))))

(defun shrink (run size case observation
               &key (max-attempts *default-shrink-attempts*)
                    (max-seconds *default-shrink-seconds*))
  "Shrink CASE, which failed RUN's property at SIZE with OBSERVATION.
Return the shrinker, which holds the smallest failing case found, its
observation, the secondary failures and the statistics.

The case is first replayed once with span recording on.  If that replay
does not fail in the same way, the shrinker's REPRODUCED flag is false;
a deterministic property is then not shrunk at all, and any other is
shrunk without spans."
  (let ((shrinker (make-shrinker
                   :run run :size size
                   :signature (observation-signature observation)
                   :best case
                   :observation observation
                   :pins-hash (hash-pins 0 (test-case-pins case))
                   ;; NIL for a budget means no limit.
                   :max-attempts (or max-attempts most-positive-fixnum)
                   :deadline (if max-seconds
                                 (+ (monotonic-time)
                                    (round (* max-seconds
                                              internal-time-units-per-second)))
                                 most-positive-fixnum))))
    (setf (run-shrinking run) t
          (run-expected-signature run) (shrinker-signature shrinker))
    (unwind-protect
         (catch '%shrink-done
           (let ((choices (test-case-choices case)))
             (setf (shrinker-reproduced shrinker)
                   (and (shrink-attempt shrinker choices (length choices)
                                        (test-case-pins case) :smaller nil)
                        t)
                   ;; The replay is not a shrink step.
                   (shrinker-accepted shrinker) 0))
           (when (or (shrinker-reproduced shrinker)
                     (not (run-deterministic run))
                     (eq :timeout (signature-class
                                   (shrinker-signature shrinker))))
             ;; Pinned values first, then the choice vector, for as long
             ;; as either makes progress: in coarse rounds until they
             ;; achieve nothing, then in thorough ones.
             (let ((thorough nil))
               (loop
                 (let ((before (shrinker-accepted shrinker)))
                   (shrink-pins shrinker)
                   (run-choice-passes (shrinker-target shrinker thorough))
                   (when (= before (shrinker-accepted shrinker))
                     (when thorough
                       (return))
                     (setf thorough t)))))))
      (setf (run-shrinking run) nil
            (run-expected-signature run) nil))
    shrinker))
