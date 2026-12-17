;;;; impl.lisp --- everything that depends on the Lisp implementation
;;;;
;;;; Every definition here has a portable fallback.  The rest of the system
;;;; is plain Common Lisp.

(in-package #:test.check)

;;; 64-bit modular arithmetic
;;;
;;; The forms below are portable.  SBCL (and CCL on 64-bit hardware, for
;;; most of them) compiles `(ldb (byte 64 0) ...)` around an arithmetic
;;; operation on declared (unsigned-byte 64) operands to one machine
;;; instruction, without consing a bignum.

(deftype u64 ()
  "An unsigned 64-bit word: one choice, or one word of generator state."
  '(unsigned-byte 64))

(deftype index ()
  "An index into a choice buffer."
  '(integer 0 #.(min most-positive-fixnum (1- array-dimension-limit))))

(defmacro u64+ (a b)
  "A + B modulo 2^64."
  `(ldb (byte 64 0) (+ (the u64 ,a) (the u64 ,b))))

(defmacro u64* (a b)
  "A * B modulo 2^64."
  `(ldb (byte 64 0) (* (the u64 ,a) (the u64 ,b))))

(defmacro u64<< (a count)
  "A shifted left by the constant COUNT, modulo 2^64."
  (check-type count (integer 0 63))
  `(ldb (byte 64 0) (ash (the u64 ,a) ,count)))

(defmacro u64>> (a count)
  "A shifted right by the constant COUNT."
  (check-type count (integer 0 63))
  `(ash (the u64 ,a) ,(- count)))

(defmacro u64-rotate-left (a count)
  "A rotated left by the constant COUNT bits."
  (check-type count (integer 1 63))
  (let ((value (gensym "A")))
    `(let ((,value ,a))
       (declare (type u64 ,value))
       (logior (u64<< ,value ,count) (u64>> ,value ,(- 64 count))))))

;;; Clocks

(declaim (inline monotonic-time))
(defun monotonic-time ()
  "The current time in internal time units, from a clock that suits
measuring durations."
  (get-internal-real-time))

(defun seconds-since (start)
  "Seconds elapsed since START, a value of `monotonic-time`."
  (/ (- (monotonic-time) start)
     (float internal-time-units-per-second 1d0)))

;;; A clock of high resolution, for the parallel runner
;;;
;;; `get-internal-real-time` may tick only once in a millisecond, which is
;;; longer than a whole branch of a parallel case takes.

(declaim (inline impl:monotonic-nanoseconds))
(defun impl:monotonic-nanoseconds ()
  "The time in nanoseconds from a monotonic clock, where the
implementation has one; otherwise the internal real time in nanoseconds,
at whatever resolution that has."
  #+sbcl (multiple-value-bind (seconds nanoseconds)
             (sb-unix:clock-gettime sb-unix:clock-monotonic)
           (+ (* seconds 1000000000) nanoseconds))
  #-sbcl (* (get-internal-real-time)
            (floor 1000000000 internal-time-units-per-second)))

;;; Functions

(defun impl:function-declaimed-inline-p (name)
  "Whether the function NAME is declaimed INLINE, in which case compiled
callers do not see a replaced global definition.  Return two values: the
answer, and true when the implementation can tell.  Where it cannot, both
are false."
  #+sbcl (values (and (member (sb-int:info :function :inlinep name)
                              '(inline sb-ext:maybe-inline))
                      t)
                 t)
  #-sbcl (progn
           (check-type name (or symbol cons))
           (values nil nil)))

(defun impl:package-locked-p (package)
  "True when the definitions of the symbols of PACKAGE, a package
designator, may not be replaced.  Where the implementation has no package
locks, or none that can be asked about, this is true of the COMMON-LISP
package and false of every other."
  #+sbcl (and (sb-ext:package-locked-p package) t)
  #+ecl (and (ext:package-locked-p package) t)
  #-(or sbcl ecl) (eq (find-package package) (find-package "COMMON-LISP")))

;;; Documentation

(defun impl:set-function-documentation (name string)
  "Make STRING the documentation of the function named NAME, as
\(setf (documentation NAME 'function) STRING) does."
  ;; ECL 24.5.10 hands the string to the function object that NAME names,
  ;; which keeps none unless it is a generic function, so the standard
  ;; form is lost on an ordinary function and on the accessors of a
  ;; structure.  Its table of documentation by name holds what
  ;; `documentation` then finds.
  #+ecl (si::set-documentation name 'function string)
  #-ecl (setf (documentation name 'function) string)
  string)

;;; Stepping

(defun impl:stepper-support ()
  "What CL:STEP does in this implementation.  Return two values: a
keyword, :COMPILED when it steps through compiled code that asks for it,
:EVALUATED when it steps through evaluated code only, or :UNKNOWN; and a
sentence that says so, for the stepper's output."
  #+sbcl
  (values :compiled
          "SBCL steps through code compiled with a high DEBUG quality, for
  example under (declaim (optimize (debug 3))); other code simply runs.")
  #+ccl
  (values :evaluated
          "CCL's CL:STEP steps evaluated code; compiled code simply runs.")
  #+ecl
  (values :evaluated
          "ECL's CL:STEP steps bytecode-compiled and evaluated code; natively
  compiled code simply runs.")
  #-(or sbcl ccl ecl)
  (values :unknown "What CL:STEP shows depends on the implementation."))

(defun impl:debugger-disabled-p ()
  "True when `invoke-debugger` would end the image instead of entering a
debugger, as it does in a batch run.  A hook that the user or a
development environment has installed does not count as disabled.  False
where the implementation cannot tell."
  #+sbcl (let ((hook sb-ext:*invoke-debugger-hook*))
           (and (member hook (list 'sb-debug::debugger-disabled-hook
                                   (fdefinition
                                    'sb-debug::debugger-disabled-hook)))
                t))
  #-sbcl nil)

;;; Conditions

(deftype stack-exhausted ()
  "The condition signalled on control stack exhaustion, where the
implementation can recover from it; otherwise the empty type."
  #+sbcl 'sb-kernel::control-stack-exhausted
  #+ccl 'ccl::stack-overflow-condition
  #+ecl 'ext:stack-overflow
  #-(or sbcl ccl ecl) 'nil)

(defun impl:backtrace-string ()
  "The backtrace of the current thread as a string with one frame per
line, innermost first, or NIL where the implementation offers none."
  #+sbcl
  (with-output-to-string (stream)
    (let ((*print-length* 6) (*print-level* 3) (*print-pretty* nil))
      (sb-debug:print-backtrace :stream stream :count 60)))
  #+ccl
  (with-output-to-string (stream)
    (let ((*print-length* 6) (*print-level* 3) (*print-pretty* nil))
      (ccl:print-call-history :stream stream :count 60 :detailed-p nil)))
  #-(or sbcl ccl)
  nil)

;;; Interrupting a running call (4.6, `:interrupt t`)

(defun call-with-interrupt (seconds thunk interrupt)
  "Call THUNK.  Where the implementation can do it, call INTERRUPT in the
current thread once SECONDS have passed and THUNK is still running;
INTERRUPT is expected to transfer control out of THUNK.

This unwinds through whatever THUNK was doing.  It is unsafe for code that
holds locks or connections.  The portable fallback never interrupts, so the
timeout stays cooperative there."
  #+(and sbcl sb-thread)
  (let ((timer (sb-ext:make-timer interrupt
                                  :thread sb-thread:*current-thread*)))
    (sb-ext:schedule-timer timer seconds)
    (unwind-protect (funcall thunk)
      (sb-ext:unschedule-timer timer)))
  #+(and ecl threads)
  ;; ECL has no timers.  A thread of its own waits for SECONDS and then
  ;; interrupts this one.  When THUNK returns first the thread is told so
  ;; and ends by itself: ECL does not survive the killing of threads at
  ;; the rate of a run of short cases.
  (let* ((thread mp:*current-process*)
         (lock (mp:make-lock :name "test-check timeout"))
         (ended (mp:make-condition-variable))
         (done nil)
         (deadline (+ (get-internal-real-time)
                      (ceiling (* seconds internal-time-units-per-second)))))
    (mp:process-run-function
     "test-check timeout"
     (lambda ()
       (mp:with-lock (lock)
         (loop for remaining = (- deadline (get-internal-real-time))
               until (or done (not (plusp remaining)))
               do (mp:condition-variable-timedwait
                   ended lock (/ remaining internal-time-units-per-second))))
       (unless done
         (mp:interrupt-process thread interrupt))))
    (unwind-protect (funcall thunk)
      (setf done t)
      (mp:with-lock (lock)
        (mp:condition-variable-signal ended))))
  #-(or (and sbcl sb-thread) (and ecl threads))
  (progn
    (check-type seconds real)
    (check-type interrupt function)
    (funcall thunk)))

;;; Files

(defun replace-file (source target)
  "Rename the file SOURCE to TARGET, replacing TARGET if it exists, in
one step where the file system allows it."
  ;; SBCL renames with rename(2), which replaces the target.  CCL and ECL
  ;; signal an error for a target that exists unless they are told what
  ;; to do with it; these are the arguments UIOP gives them.
  #+sbcl (rename-file source target)
  #+ccl (rename-file source target :if-exists :rename-and-delete)
  #+ecl (rename-file source target :if-exists t)
  #-(or sbcl ccl ecl)
  (progn
    (when (probe-file target)
      (delete-file target))
    (rename-file source target)))

;;; Floats that are not finite
;;;
;;; The standard has no syntax and no predicates for the infinities and
;;; the NaNs, so the data syntax of the failure database names them, and
;;; these functions tell them apart and make them.

(defun float-format-name (float)
  "The name of the float format of FLOAT: SINGLE-FLOAT, DOUBLE-FLOAT,
SHORT-FLOAT or LONG-FLOAT.  Where two formats are the same, the first of
these that fits is the name."
  (cond ((typep float 'single-float) 'single-float)
        ((typep float 'double-float) 'double-float)
        ((typep float 'short-float) 'short-float)
        (t 'long-float)))

(defun float-kind (float)
  "What FLOAT is: :FINITE, :POSITIVE-INFINITY, :NEGATIVE-INFINITY or
:NAN."
  #+sbcl
  (cond ((sb-ext:float-nan-p float) :nan)
        ((sb-ext:float-infinity-p float)
         (if (plusp float) :positive-infinity :negative-infinity))
        (t :finite))
  #-sbcl
  ;; A NaN is the one float that differs from itself, and an infinity the
  ;; one beyond the largest finite float.  Where a comparison with a NaN
  ;; traps instead of being false, the trap says the same.
  (handler-case
      (let ((largest (ecase (float-format-name float)
                       (single-float most-positive-single-float)
                       (double-float most-positive-double-float)
                       (short-float most-positive-short-float)
                       (long-float most-positive-long-float))))
        (cond ((/= float float) :nan)
              ((> float largest) :positive-infinity)
              ((< float (- largest)) :negative-infinity)
              (t :finite)))
    (arithmetic-error () :nan)))

(defun special-float (format kind)
  "The float of the format named FORMAT (see `float-format-name`) that
is KIND: :POSITIVE-INFINITY, :NEGATIVE-INFINITY or :NAN.  NIL where the
implementation has no such float or will not make it.  Which NaN it is,
of the many there are, is not specified."
  #+sbcl
  (ecase format
    ((single-float short-float)
     (ecase kind
       (:positive-infinity sb-ext:single-float-positive-infinity)
       (:negative-infinity sb-ext:single-float-negative-infinity)
       (:nan (sb-kernel:make-single-float #x7FC00000))))
    ((double-float long-float)
     (ecase kind
       (:positive-infinity sb-ext:double-float-positive-infinity)
       (:negative-infinity sb-ext:double-float-negative-infinity)
       (:nan (sb-kernel:make-double-float #x7FF80000 0)))))
  #+ecl
  ;; ECL traps overflow, so arithmetic makes none of them; it names the
  ;; infinities and has a function for a NaN.  Its LONG-FLOAT is a format
  ;; of its own.
  (ecase kind
    (:positive-infinity
     (ecase format
       (single-float ext:single-float-positive-infinity)
       (double-float ext:double-float-positive-infinity)
       (short-float ext:short-float-positive-infinity)
       (long-float ext:long-float-positive-infinity)))
    (:negative-infinity
     (ecase format
       (single-float ext:single-float-negative-infinity)
       (double-float ext:double-float-negative-infinity)
       (short-float ext:short-float-negative-infinity)
       (long-float ext:long-float-negative-infinity)))
    (:nan
     (check-type format (member single-float double-float short-float
                                long-float))
     (coerce (ext:nan) format)))
  #-(or sbcl ecl)
  ;; Arithmetic that overflows yields the float where traps are off, and
  ;; an error, hence NIL, where they are on.
  (let* ((largest (ecase format
                    (single-float most-positive-single-float)
                    (double-float most-positive-double-float)
                    (short-float most-positive-short-float)
                    (long-float most-positive-long-float)))
         (infinity (ignore-errors (* largest 2)))
         (float (and infinity
                     (ignore-errors
                      (ecase kind
                        (:positive-infinity infinity)
                        (:negative-infinity (- infinity))
                        (:nan (- infinity infinity)))))))
    (and (floatp float)
         (eq kind (float-kind float))
         float)))

;;; Macros

(defun expand-macros-by-name (form environment)
  "FORM with the macro calls and symbol macros in it expanded in
ENVIRONMENT, by a search that knows no special form: every symbol that is
a symbol macro counts as one, and every list that starts with the name of
a macro as a call of it, wherever it stands.  The result therefore holds
every name that the code can expand to, and expansions of lists that are
no forms besides.  Return it and true, or FORM and false when FORM is too
large to search."
  (let ((budget 20000))
    (labels ((expand (form)
               (when (minusp (decf budget))
                 (return-from expand-macros-by-name (values form nil)))
               (cond ((and (symbolp form) form (not (keywordp form)))
                      (multiple-value-bind (expansion expanded)
                          (ignore-errors (macroexpand-1 form environment))
                        (if (and expanded (not (eq expansion form)))
                            (expand expansion)
                            form)))
                     ((atom form) form)
                     (t
                      (multiple-value-bind (expansion expanded)
                          (and (symbolp (car form))
                               (ignore-errors
                                (macro-function (car form) environment))
                               (ignore-errors
                                (macroexpand-1 form environment)))
                        (if (and expanded (not (eq expansion form)))
                            (expand expansion)
                            (expand-list form))))))
             (expand-list (list)
               ;; A dotted list keeps its end.
               (loop with result = '()
                     for tail = list then (cdr tail)
                     while (consp tail)
                     do (push (expand (car tail)) result)
                        (when (minusp (decf budget))
                          (return-from expand-macros-by-name
                            (values form nil)))
                     finally (return (nreconc result (expand tail))))))
      (values (expand form) t))))

(defun expand-all-macros (form &optional environment)
  "FORM with every macro and symbol macro in it expanded in ENVIRONMENT,
and true; or FORM as it is and false, where the expansion fails.  The
expansion is for looking at, not for compiling: warnings on the way are
muffled.

SBCL walks the code.  Elsewhere there is no walker that takes the
environment of the compiler, and the expansion is that of
`expand-macros-by-name`: it holds all that the walked code would, and may
hold more."
  (handler-case
      (handler-bind ((warning #'muffle-warning))
        #+sbcl (values (sb-walker:macroexpand-all form environment) t)
        #-sbcl (expand-macros-by-name form environment))
    (error () (values form nil))))

;;; Heap measurements, for the library's own performance tests

(defmacro compiler-policy-restricted-p ()
  "Expand to true when, at the time of the expansion, the compiler is
kept from optimising as the code asks, as it is on SBCL after
SB-EXT:RESTRICT-COMPILER-POLICY.  Code compiled then may allocate where it
would not otherwise.  False where the implementation cannot tell."
  #+sbcl (and (sb-ext:restrict-compiler-policy) t)
  #-sbcl nil)

(defun compiled-under-restricted-policy-p ()
  "True when this system was compiled while the compiler policy was
restricted; see `compiler-policy-restricted-p`."
  (compiler-policy-restricted-p))

(defun bytes-consed ()
  "The number of bytes allocated so far, or NIL when it is unknown."
  #+sbcl (sb-ext:get-bytes-consed)
  #+ccl (ccl::total-bytes-allocated)
  #-(or sbcl ccl) nil)

;;; Types

(defun expand-type (specifier)
  "Expand SPECIFIER once if it names a type defined with DEFTYPE.
Return the expansion and true, or SPECIFIER and false."
  #+sbcl (sb-ext:typexpand-1 specifier)
  #+ccl (ccl::type-expand-1 specifier)
  #+ecl
  ;; ECL keeps the expander of a DEFTYPE, a function of the arguments of
  ;; the specifier, under the name of the type.  Several standard types
  ;; are defined in this way there, FIXNUM and STRING among them.
  (let* ((name (if (consp specifier) (car specifier) specifier))
         (expander (and (symbolp name)
                        (si:get-sysprop name 'si::deftype-definition))))
    (if expander
        (values (funcall expander (if (consp specifier) (cdr specifier) '()))
                t)
        (values specifier nil)))
  #-(or sbcl ccl ecl) (values specifier nil))
