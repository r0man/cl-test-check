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
  #-sbcl (eq (find-package package) (find-package "COMMON-LISP")))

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

(defun backtrace-string ()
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
  #-(and sbcl sb-thread)
  (progn
    (check-type seconds real)
    (check-type interrupt function)
    (funcall thunk)))

;;; Files

(defun replace-file (source target)
  "Rename the file SOURCE to TARGET, replacing TARGET if it exists, in
one step where the file system allows it."
  #+(or sbcl ccl ecl) (rename-file source target)
  #-(or sbcl ccl ecl)
  (progn
    (when (probe-file target)
      (delete-file target))
    (rename-file source target)))

;;; Heap measurements, for the library's own performance tests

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
  #-(or sbcl ccl) (values specifier nil))
