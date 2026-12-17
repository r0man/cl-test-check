;;;; util.lisp --- helpers shared by the tests of the stateful layer

(in-package #:test.check.stateful.tests)

(defun quiet-check (property &rest arguments)
  "Run PROPERTY with `tc:check`, without a report and without the failure
database, unless ARGUMENTS say otherwise."
  (apply #'tc:check property
         (append arguments (list :reporter nil :database :off))))

(defun report-text (object)
  "The report of OBJECT, a result or a failure, as a string."
  (with-output-to-string (stream)
    (tc:report object (make-instance 'tc:terminal-reporter :stream stream))))

(defun contains-p (needle text)
  "True when the string NEEDLE occurs in TEXT."
  (and (search needle text) t))

(defun as-printed (text)
  "TEXT, an excerpt of a report that names symbols through the
package-local nicknames of this suite, as this Lisp prints it.  A report
shows forms in the package they were written in.  SBCL prints a symbol
with the local nickname of its package there and ECL with the name of the
package, so that `(tc:is ...)` reads `(test.check:is ...)`; either reads
back as the same form."
  (flet ((prefix (symbol)
           ;; What stands before the name of SYMBOL, colon included.
           (let* ((*package* (find-package '#:test.check.stateful.tests))
                  (*print-case* :downcase)
                  (printed (prin1-to-string symbol)))
             (subseq printed 0 (1+ (position #\: printed :from-end t)))))
         (replace-prefix (old new text)
           ;; OLD where a symbol may start: not in the middle of a name.
           (with-output-to-string (stream)
             (loop with start = 0
                   for position = (search old text :start2 start)
                   while position
                   do (write-string text stream :start start :end position)
                      (write-string
                       (if (or (zerop position)
                               (find (char text (1- position)) " ('`,"))
                           new
                           old)
                       stream)
                      (setf start (+ position (length old)))
                   finally (write-string text stream :start start)))))
    (loop for (nickname symbol) in '(("tc:" tc:check) ("st:" st:commands)
                                       ("gen:" gen:generate))
          do (setf text (replace-prefix nickname (prefix symbol) text)))
    text))

;;; What the suite asks of the Lisp implementation
;;;
;;; The suite, unlike the library, may say what it asks where it asks it;
;;; these are the questions that more than one test has.

(defun process-id ()
  "The id of this process, or 0 where the implementation does not tell."
  #+sbcl (sb-unix:unix-getpid)
  #+ecl (ext:getpid)
  #-(or sbcl ecl) 0)

(defun call-at-exit (function)
  "Call FUNCTION, a function of no arguments, when this image exits,
where the implementation has a hook for that."
  #+sbcl (push function sb-ext:*exit-hooks*)
  #+ecl (push function si:*exit-hooks*)
  #-(or sbcl ecl) function)

(defun fresh-image-command (forms)
  "The command, a list of a program and its arguments, that starts this
Lisp implementation anew without the user's initialisation files,
evaluates FORMS, each the text of one form, in order and exits; or NIL
where the suite does not know how to start the implementation."
  #+sbcl
  (append (list (first sb-ext:*posix-argv*)
                "--noinform" "--non-interactive" "--no-userinit" "--no-sysinit")
          (loop for form in forms
                collect "--eval"
                collect form))
  #+ecl
  ;; ECL reads on after the last form, so the image is told to end.
  (append (list (ext:argv 0) "--norc")
          (loop for form in (append forms '("(ext:quit 0)"))
                collect "--eval"
                collect form))
  #-(or sbcl ecl)
  (progn forms nil))

(defvar *temporary-name-state* (make-random-state t)
  "A random state seeded from the system, for temporary names.  The
default random state is the same in every fresh image, so two suites that
run at the same time would otherwise choose the same names.")

(defvar *temporary-name-counter* 0
  "Counts the temporary directories this image has made.")

(defun fresh-temporary-directory (prefix)
  "Create and return a new, empty directory under the system's temporary
directory whose name starts with PREFIX.  The name holds the process id, a
counter and random digits, so neither another process nor an earlier call
in this one has it; a name that exists all the same is passed over."
  (loop
    (let ((directory
            (uiop:ensure-directory-pathname
             (merge-pathnames
              (format nil "~A-~D-~D-~36R/"
                      prefix
                      (process-id)
                      (incf *temporary-name-counter*)
                      (random (expt 36 12) *temporary-name-state*))
              (uiop:temporary-directory)))))
      (unless (probe-file directory)
        (ensure-directories-exist directory)
        (return directory)))))

(defmacro with-temporary-database ((&optional (mode :read-write)) &body body)
  "Evaluate BODY with the failure database in a fresh directory, which is
removed afterwards, so that no test leaves a .test-check/ behind."
  (let ((directory (gensym "DIRECTORY")))
    `(let* ((,directory (fresh-temporary-directory "test-check-stateful"))
            (tc:*database-directory* ,directory)
            (tc:*database-mode* ,mode))
       (unwind-protect (progn ,@body)
         (uiop:delete-directory-tree ,directory :validate t
                                                :if-does-not-exist :ignore)))))

(defun case-sequence (case)
  "The command sequence pinned in the test case CASE."
  (loop for pin across (tc:test-case-pins case)
        for value = (tc:pin-entry-value pin)
        when (typep value 'st:command-sequence)
          return value))

(defun minimal-sequence (result)
  "The command sequence of the minimal case of RESULT's failure."
  (case-sequence (tc:failure-minimal-case (tc:result-failure result))))

(defun original-sequence (result)
  "The command sequence of the first failing case of RESULT's failure."
  (case-sequence (tc:failure-original-case (tc:result-failure result))))

(defun command-names (sequence)
  "The names of the commands of SEQUENCE, in order."
  (map 'list (lambda (step) (st:command-name (st:step-command step)))
       (st:sequence-steps sequence)))

(defun calls (sequence)
  "SEQUENCE as a list of (name argument ...), with every variable shown
as (:var n)."
  (map 'list
       (lambda (step)
         (let ((command (st:step-command step)))
           (cons (st:command-name command)
                 (loop for (nil value) on (st:command-arguments command)
                         by #'cddr
                       collect (if (st:var-p value)
                                   (list :var (st:var-id value))
                                   value)))))
       (st:sequence-steps sequence)))

(defun failure-detail (result)
  "The detail of the signature of RESULT's failure."
  (second (tc:failure-signature (tc:result-failure result))))

(defun faulty-sequence (generator &key (count 20) (size 30))
  "The first of COUNT command sequences drawn from GENERATOR that ends in
a fault of the model, or NIL."
  (find-if #'st:sequence-fault
           (sample-sequences generator :count count :size size)))

(defun sample-sequences (generator &key (count 40) (size 30))
  "COUNT command sequences drawn from GENERATOR at SIZE."
  (loop for seed from 1 to count
        collect (gen:generate generator :size size :seed seed)))
