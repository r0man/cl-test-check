;;;; engine.lisp --- benchmarks of generation, the runner and the shrinker
;;;;
;;;; Every figure is the best of several rounds: on a loaded machine the
;;;; minimum is the stable statistic.  Bytes are what the whole draw
;;;; allocates, the generated value included; a generator whose value is
;;;; an immediate object must show 0.

(in-package #:test.check.bench)

(defvar *rounds* 5
  "How many times each measurement is repeated; the best round counts.")

(defstruct (measurement (:constructor make-measurement (name value unit
                                                        &optional bytes note)))
  "One line of the benchmark table."
  (name "" :type string)
  (value 0 :type real)
  (unit "" :type string)
  ;; Bytes allocated per unit of work, or NIL when not measured.
  (bytes nil :type (or null real))
  (note nil :type (or null string)))

(defun now ()
  "The time in seconds as a double float, from the finest monotonic clock
the implementation offers."
  #+sbcl
  (multiple-value-bind (seconds nanoseconds)
      (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (+ seconds (* 1d-9 nanoseconds)))
  #-sbcl
  (/ (get-internal-real-time) (float internal-time-units-per-second 1d0)))

(defun seconds-and-bytes (thunk)
  "Call THUNK.  Return the seconds it took and the bytes it allocated."
  (let ((bytes (tc::bytes-consed))
        (start (now)))
    (funcall thunk)
    (let ((end (now)))
      (values (- end start)
              (- (or (tc::bytes-consed) 0) (or bytes 0))))))

(defun best-of (thunk &optional (rounds *rounds*))
  "Call THUNK ROUNDS times.  Return the least seconds and the least bytes
any round took."
  (let ((best-seconds nil) (best-bytes nil))
    (dotimes (round rounds)
      (multiple-value-bind (seconds bytes) (seconds-and-bytes thunk)
        (when (or (null best-seconds) (< seconds best-seconds))
          (setf best-seconds seconds))
        (when (or (null best-bytes) (< bytes best-bytes))
          (setf best-bytes bytes))))
    (values best-seconds best-bytes)))

;;; Draws

(defun draw-many (generator source size batches batch)
  "Draw BATCHES times BATCH values from GENERATOR at SIZE.  The source
is reset before each batch, as the runner resets it before each case, so
its buffer stays within the choice limit.  Return the number of choices
drawn."
  (declare (type gen:generator generator) (type fixnum batches batch size)
           (optimize speed))
  (let ((choices 0))
    (declare (type fixnum choices))
    (dotimes (i batches)
      (tc::reset-source source)
      (dotimes (j batch)
        (gen:draw generator source size))
      (incf choices (tc::source-fill source)))
    choices))

(defun measure-draw (name generator &key (size 30) (draws 1000000) (batch 100))
  "Nanoseconds and bytes per draw of GENERATOR at SIZE in record mode."
  (let* ((source (tc::make-source))
         (batches (ceiling draws batch))
         (draws (* batches batch))
         (choices 0))
    (tc::seed-rng (tc::source-rng source) 20261118)
    ;; Warm up: the buffer grows to its final length.
    (draw-many generator source size (max 1 (floor batches 10)) batch)
    (multiple-value-bind (seconds bytes)
        (best-of (lambda ()
                   (setf choices
                         (draw-many generator source size batches batch))))
      (make-measurement name (* 1d9 (/ seconds draws)) "ns/draw"
                        (/ bytes (float draws 1d0))
                        (format nil "~,2F choices/draw"
                                (/ choices (float draws 1d0)))))))

(defun measure-replay (name generator
                       &key (size 30) (draws 1000000) (batch 100))
  "Nanoseconds and bytes per draw of GENERATOR at SIZE in replay mode
with span recording, which is what a shrink attempt does."
  (let* ((source (tc::make-source))
         (batches (ceiling draws batch))
         (draws (* batches batch)))
    (tc::seed-rng (tc::source-rng source) 20261118)
    (tc::reset-source source)
    (dotimes (j batch)
      (gen:draw generator source size))
    (let ((recorded (tc:source-choices source)))
      (flet ((replay ()
               (dotimes (i batches)
                 (tc::reset-source source :replay recorded :record-spans t)
                 (dotimes (j batch)
                   (gen:draw generator source size)))))
        (replay)
        (multiple-value-bind (seconds bytes) (best-of #'replay)
          (make-measurement name (* 1d9 (/ seconds draws)) "ns/draw"
                            (/ bytes (float draws 1d0))
                            "replay with spans"))))))

(defun draw-measurements ()
  "The measurements of single draws."
  (list
   (measure-draw "draw integer" (gen:integer))
   (measure-draw "draw integer 0..100" (gen:integer 0 100))
   (measure-draw "draw boolean" (gen:boolean))
   (measure-draw "draw element (of 8)" (gen:element #(a b c d e f g h)))
   (measure-draw "draw let of three"
                 (gen:let ((a (gen:integer 0 100))
                           (b (gen:boolean))
                           (c (gen:element #(1 2 3))))
                   (if b a c)))
   (measure-draw "draw list of integer" (gen:list (gen:integer))
                 :draws 50000 :batch 20)
   (measure-draw "draw string" (gen:string) :draws 50000 :batch 20)
   (measure-draw "draw ascii-string" (gen:ascii-string) :draws 50000 :batch 20)
   (measure-replay "replay integer" (gen:integer))
   (measure-replay "replay list of integer" (gen:list (gen:integer))
                   :draws 50000 :batch 20)))

;;; The runner

(defun quiet-check (property &rest arguments)
  "Run PROPERTY without a report and without the failure database."
  (apply #'tc:check property
         (append arguments (list :reporter nil :database :off))))

(defun measure-trivial-property (&key (cases 500000))
  "Cases per second, and bytes per case, of a property over one integer."
  (let ((property (tc:for-all ((x (gen:integer))) (integerp x))))
    (quiet-check property :cases 1000 :seed 1)
    (multiple-value-bind (seconds bytes)
        (best-of (lambda ()
                   (unless (tc:result-passed-p
                            (quiet-check property :cases cases :seed 1))
                     (error "The trivial property failed."))))
      (make-measurement "trivial property" (/ cases seconds) "cases/s"
                        (/ bytes (float cases 1d0)) "bytes per case"))))

(defun composite-generator ()
  "A mid-sized composite generator: a list of records, each a property
list with a keyword, a string, a number of either kind, a list of tagged
integers and an optional nested alist."
  (gen:list
   (gen:let ((id (gen:integer 1 100000))
             (kind (gen:element #(:user :group :token :session)))
             (name (gen:ascii-string :max-length 12))
             (score (gen:one-of (gen:integer) (gen:double :min 0 :max 1)))
             (tags (gen:list (gen:tuple (gen:keyword) (gen:integer 0 9))
                             :max-length 4))
             (extra (gen:frequency
                     (3 (gen:return nil))
                     (1 (gen:alist (gen:integer 0 20) (gen:boolean)
                                   :max-length 5)))))
     (list :id id :kind kind :name name :score score :tags tags
           :extra extra))
   :max-length 10))

(defun measure-composite-property (&key (cases 1000))
  "Seconds, and bytes per case, of CASES cases of a property over the
composite generator."
  (let ((property (tc:for-all ((records (composite-generator)))
                    (every #'consp records))))
    (quiet-check property :cases 100 :seed 1)
    (multiple-value-bind (seconds bytes)
        (best-of (lambda ()
                   (unless (tc:result-passed-p
                            (quiet-check property :cases cases :seed 1))
                     (error "The composite property failed."))))
      (make-measurement (format nil "composite, ~D cases" cases)
                        (* 1000 seconds) "ms"
                        (/ bytes (float cases 1d0)) "bytes per case"))))

;;; The shrinker

(defun live-bytes ()
  "The dynamic space in use after a full garbage collection, or 0 where
it cannot be measured."
  #+sbcl (progn (sb-ext:gc :full t) (sb-kernel:dynamic-usage))
  #-sbcl 0)

(defun long-list-property (sample)
  "A property that fails on a list of 10 000 or more integers when two
of them are 10 or more.  The minimal case is 9 998 zeros and two tens.
SAMPLE, if true, is called on every tenth shrink attempt."
  (let ((calls 0))
    (tc:for-all ((xs (gen:resize 20000 (gen:list (gen:integer 0 1000)
                                                 :min-length 10000))))
      (when (and sample (tc:shrinking-p) (zerop (mod (incf calls) 10)))
        (funcall sample))
      (< (count-if (lambda (x) (>= x 10)) xs) 2))))

(defun shrink-measurements ()
  "Time, attempts, allocation and peak live heap of shrinking a failing
list of more than 10 000 elements."
  (let* ((baseline (live-bytes))
         (bytes (tc::bytes-consed))
         (result (quiet-check (long-list-property nil) :seed 1 :cases 1))
         (consed (- (or (tc::bytes-consed) 0) (or bytes 0)))
         (failure (tc:result-failure result))
         (peak baseline))
    (unless failure
      (error "The long-list property passed."))
    ;; A second run samples the live heap; the full collections it makes
    ;; would distort the time of the first.
    (quiet-check (long-list-property
                  (lambda () (setf peak (max peak (live-bytes)))))
                 :seed 1 :cases 1)
    (let* ((minimal (svref (tc:observation-values
                            (tc:failure-minimal-observation failure))
                           0))
           (attempts (tc:failure-shrink-attempts failure)))
      (list
       (make-measurement "shrink 10k list: time"
                         (* 1000 (tc:failure-shrink-seconds failure)) "ms"
                         (/ consed (float (max 1 attempts) 1d0))
                         "bytes per attempt")
       (make-measurement "shrink 10k list: attempts" attempts "attempts" nil
                         (format nil "~D accepted~:[, NOT MINIMAL~;~]~@[, ~
                                      stopped by ~(~A~)~]"
                                 (tc:failure-shrink-accepted failure)
                                 (and (= 10000 (length minimal))
                                      (= 2 (count 10 minimal))
                                      (= 9998 (count 0 minimal)))
                                 (tc:failure-shrink-stopped-by failure)))
       (make-measurement "shrink 10k list: peak heap"
                         (/ (- peak baseline) 1024d0) "kB" nil
                         "live heap above the baseline")))))

;;; The table

(defun measurements ()
  "Run every benchmark and return the list of measurements."
  (append (list (measure-trivial-property))
          (draw-measurements)
          (list (measure-composite-property))
          (shrink-measurements)))

(defun print-table (measurements &optional (stream *standard-output*))
  "Print MEASUREMENTS as a table to STREAM."
  (format stream "~&~28A ~14@A ~9A ~12@A  ~A~%"
          "benchmark" "value" "unit" "bytes" "note")
  (format stream "~28,,,'-A ~14,,,'-A ~9,,,'-A ~12,,,'-A  ~20,,,'-A~%"
          "" "" "" "" "")
  (dolist (m measurements)
    (format stream "~28A ~14@A ~9A ~12@A  ~@[~A~]~%"
            (measurement-name m)
            (if (integerp (measurement-value m))
                (format nil "~:D" (measurement-value m))
                (let ((value (measurement-value m)))
                  (if (>= value 10000)
                      (format nil "~:D" (round value))
                      (format nil "~,1F" value))))
            (measurement-unit m)
            (if (measurement-bytes m)
                (format nil "~,1F" (measurement-bytes m))
                "")
            (measurement-note m))))

(defun run (&optional (stream *standard-output*))
  "Run the benchmarks and print the table to STREAM."
  (format stream "~&test-check benchmarks: ~A ~A, ~A~%~%"
          (lisp-implementation-type) (lisp-implementation-version)
          (machine-type))
  (print-table (measurements) stream)
  (values))
