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
                      #+sbcl (sb-unix:unix-getpid) #-sbcl 0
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
