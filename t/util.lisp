;;;; util.lisp --- helpers shared by the tests

(in-package #:test.check.tests)

(defun quiet-check (property &rest arguments)
  "Run PROPERTY with `tc:check`, without a report and without the
failure database."
  (apply #'tc:check property
         (append arguments (list :reporter nil :database :off))))

(defun minimal-values (result)
  "The generated values of the minimal case of RESULT's failure, as a
list in binding order."
  (coerce (tc:observation-values
           (tc:failure-minimal-observation (tc:result-failure result)))
          'list))

(defun failure-class-of (result)
  "The failure class of RESULT's failure, or NIL when the run passed."
  (let ((failure (tc:result-failure result)))
    (and failure (tc:failure-class failure))))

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
           (let* ((*package* (find-package '#:test.check.tests))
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
    (loop for (nickname symbol) in '(("tc:" tc:check) ("gen:" gen:generate))
          do (setf text (replace-prefix nickname (prefix symbol) text)))
    text))

(defmacro with-temporary-database ((&optional (mode :read-write)) &body body)
  "Evaluate BODY with the failure database in a fresh directory, which
is removed afterwards."
  (let ((directory (gensym "DIRECTORY")))
    `(let* ((,directory
              (uiop:ensure-directory-pathname
               (merge-pathnames
                (format nil "test-check-~36R/" (random (expt 36 10)))
                (uiop:temporary-directory))))
            (tc:*database-directory* ,directory)
            (tc:*database-mode* ,mode))
       (unwind-protect (progn ,@body)
         (uiop:delete-directory-tree ,directory :validate t
                                                :if-does-not-exist :ignore)))))

(defun database-files ()
  "The files of the failure database as an alist from file name to
contents, sorted by name."
  (sort (loop for file in (uiop:directory-files tc:*database-directory*)
              collect (cons (file-namestring file)
                            (uiop:read-file-string file)))
        #'string< :key #'car))

(defmacro with-debugger-hook ((function) &body body)
  "Evaluate BODY with FUNCTION, a function of a condition, called in
place of the debugger.  SBCL consults a hook of its own first when it runs
without a debugger, so that one is bound as well."
  (let ((hook (gensym "HOOK")))
    `(let* ((,hook (let ((function ,function))
                     (lambda (condition hook)
                       (declare (ignore hook))
                       (funcall function condition))))
            (*debugger-hook* ,hook)
            #+sbcl (sb-ext:*invoke-debugger-hook* ,hook))
       ,@body)))

(defun run-suite (&rest arguments)
  "Run the core suite with the failure database off, so that no test
writes into the directory it is run from.  ARGUMENTS go to
`parachute:test`."
  (let ((tc:*database-mode* :off))
    (apply #'parachute:test '#:test.check.tests arguments)))
