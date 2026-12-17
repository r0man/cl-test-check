;;;; database.lisp --- tests of the failure database (plan 4.6, D22)

(in-package #:test.check.tests)

(define-test database)

(defvar *bug* t
  "Whether the system under test of the properties below has its bug.")

(defvar *seen* '()
  "The values the properties below were run with, latest first.")

(defun define-saved-property (generator)
  "Define the property SAVED over GENERATOR.  It fails for a value of at
least 10 while `*bug*` is true."
  (tc::register-property
   (tc::make-property
    :name 'saved
    :binding-names '(x)
    :generators-function (lambda () (vector generator))
    :function (lambda (source size generators values)
                (let ((x (setf (svref values 0)
                               (gen:draw (svref generators 0) source size))))
                  (push x *seen*)
                  (tc:is (or (not *bug*) (< x 10)))))
    :result-mode :never)))

(defmacro with-saved-property ((&optional (mode :read-write)) &body body)
  "Evaluate BODY with the property SAVED defined over the integers, the
bug present, and a fresh database."
  `(with-temporary-database (,mode)
     (let ((*bug* t) (*seen* '()))
       (define-saved-property (gen:integer))
       ,@body)))

(defun check-saved (&rest arguments)
  "Run the property SAVED against the database, without a report."
  (apply #'tc:check 'saved :reporter nil arguments))

(define-test a-failure-is-saved-as-stable-data
  :parent database
  (with-saved-property ()
    (false (tc:result-passed-p (check-saved :seed 1)))
    (let* ((files (database-files))
           (entry (cdr (assoc "test.check.tests__saved.sexp" files
                              :test #'equal))))
      (p:is equal '(".gitignore" "test.check.tests__saved.report"
                    "test.check.tests__saved.sexp")
            (mapcar #'car files))
      (p:is equal (format nil "*.report~%")
            (cdr (assoc ".gitignore" files :test #'equal)))
      (true (contains-p ":signature (:falsified" entry))
      (true (contains-p ":choices (20)" entry))
      (true (contains-p ":values (\"10\")" entry))
      (true (contains-p ":case-seed" entry))
      ;; The report is beside the entry, and only there.
      (true (contains-p "x = 10"
                        (cdr (assoc "test.check.tests__saved.report" files
                                    :test #'equal))))
      (false (contains-p " ms" entry)))))

(define-test an-entry-stays-and-is-replayed-after-the-fix
  :parent database
  (with-saved-property ()
    (check-saved :seed 1)
    (let ((before (database-files)))
      ;; Still broken: the saved case fails, and no new case is generated.
      (setf *seen* '())
      (let ((result (check-saved :seed 2)))
        (p:is equal '(:fails) (tc:result-entry-statuses result))
        (p:is eq :falsified (failure-class-of result))
        (p:is = 0 (tc:result-cases result))
        (true (contains-p "saved regression case"
                          (report-text result))))
      ;; Fixed: the entry is replayed, passes, and stays where it is.
      (setf *bug* nil *seen* '())
      (let ((result (check-saved :seed 3 :cases 20)))
        (true (tc:result-passed-p result))
        (p:is equal '(:passes) (tc:result-entry-statuses result))
        (p:is = 10 (first (last *seen*)))
        (p:is = 21 (length *seen*)))
      (p:is equal (remove "test.check.tests__saved.report" before
                          :key #'car :test #'equal)
            (remove "test.check.tests__saved.report" (database-files)
                    :key #'car :test #'equal)))))

(define-test a-run-in-which-nothing-fails-writes-nothing
  :parent database
  (with-saved-property ()
    (check-saved :seed 1)
    (setf *bug* nil)
    (let ((before (database-files)))
      (dotimes (i 3)
        (true (tc:result-passed-p (check-saved))))
      (p:is equal before (database-files))))
  ;; Nor does a passing run create the directory.
  (with-saved-property ()
    (setf *bug* nil)
    (true (tc:result-passed-p (check-saved)))
    (false (probe-file tc:*database-directory*))))

(define-test a-failure-that-cannot-be-saved-is-still-reported
  :parent database
  ;; The database directory lies below a regular file and cannot be made.
  (with-saved-property ()
    (ensure-directories-exist tc:*database-directory*)
    (let ((blocker (merge-pathnames "blocker" tc:*database-directory*)))
      (alexandria:write-string-into-file "not a directory" blocker)
      (let* ((tc:*database-directory*
               (uiop:ensure-directory-pathname
                (format nil "~Ablocker/database/"
                        (namestring tc:*database-directory*))))
             (result nil)
             (text (with-output-to-string (stream)
                     (setf result
                           (tc:check 'saved
                                     :seed 1
                                     :reporter (make-instance
                                                'tc:terminal-reporter
                                                :stream stream))))))
        (false (tc:result-passed-p result))
        (p:is = 1 (count-if (lambda (warning)
                              (contains-p "The failure could not be saved: "
                                          warning))
                            (tc:result-warnings result)))
        ;; The report is whole: the failure, then the warning.
        (true (contains-p "x = 10" text))
        (true (contains-p "The failure could not be saved: " text))
        (p:is equal "not a directory"
              (uiop:read-file-string blocker))))))

(define-test read-only-replays-and-writes-nothing
  :parent database
  (with-saved-property ()
    (check-saved :seed 1)
    (let ((before (database-files)))
      (define-saved-property (gen:integer 0 1000))
      (setf tc:*database-mode* :read-only)
      ;; A failing run under :READ-ONLY: the entry is stale now, the case
      ;; from its seed fails, and still nothing is written.
      (let ((result (check-saved :seed 5)))
        (false (tc:result-passed-p result))
        (p:is equal '(:stale-fails) (tc:result-entry-statuses result)))
      (p:is equal before (database-files))))
  (with-saved-property (:read-only)
    (false (tc:result-passed-p (check-saved :seed 1)))
    (false (probe-file tc:*database-directory*)))
  (with-saved-property (:off)
    (false (tc:result-passed-p (check-saved :seed 1)))
    (false (probe-file tc:*database-directory*))))

(define-test an-entry-is-stale-after-its-generator-changed
  :parent database
  (with-saved-property ()
    (check-saved :seed 1)
    ;; The generator is edited, and the bug is fixed: the saved buffer now
    ;; generates another value than the stored one.  The entry is stale,
    ;; never "passing", and no run fails because of it.
    (define-saved-property (gen:fmap (lambda (x) (* 3 x)) (gen:integer)))
    (setf *bug* nil)
    (let* ((before (database-files))
           (result (check-saved :cases 5))
           (text (report-text result)))
      (true (tc:result-passed-p result))
      (p:is equal '(:stale) (tc:result-entry-statuses result))
      (true (contains-p "no longer matches the generators" text))
      (true (contains-p "\"10\"" text))
      (p:is equal before (database-files))
      ;; Every run warns again.
      (p:is = 1 (length (tc:result-warnings (check-saved :cases 5)))))
    ;; With the bug back, the case from the entry's seed fails and
    ;; replaces the stale entry.
    (setf *bug* t)
    (let ((result (check-saved)))
      (p:is equal '(:stale-fails) (tc:result-entry-statuses result))
      (p:is equal '(12) (minimal-values result)))
    (let ((result (check-saved)))
      (p:is equal '(:fails) (tc:result-entry-statuses result)))))

(define-test recheck-reports-every-entry
  :parent database
  (with-saved-property ()
    (check-saved :seed 1)
    (let ((result (tc:recheck 'saved :reporter nil)))
      (p:is equal '(:fails) (tc:result-entry-statuses result))
      (p:is equal '(10) (minimal-values result))
      (true (contains-p "1: still fails" (report-text result))))
    (setf *bug* nil)
    (let ((result (tc:recheck 'saved :reporter nil)))
      (true (tc:result-passed-p result))
      (p:is equal '(:passes) (tc:result-entry-statuses result))
      (true (contains-p "passes; kept" (report-text result))))
    ;; A passing entry is kept until it is pruned.
    (p:is = 1 (length (tc::read-entries (tc:find-property 'saved))))
    (tc:recheck 'saved :reporter nil :prune t)
    (p:is = 0 (length (tc::read-entries (tc:find-property 'saved))))
    (true (contains-p "no saved cases"
                      (report-text (tc:recheck 'saved :reporter nil))))))

(define-test recheck-prunes-stale-entries
  :parent database
  (with-saved-property ()
    (check-saved :seed 1)
    (define-saved-property (gen:fmap #'1+ (gen:integer)))
    (setf *bug* nil)
    (p:is equal '(:stale)
          (tc:result-entry-statuses (tc:recheck 'saved :reporter nil)))
    (p:is = 1 (length (tc::read-entries (tc:find-property 'saved))))
    (tc:recheck 'saved :reporter nil :prune t)
    (p:is = 0 (length (tc::read-entries (tc:find-property 'saved))))))

(define-test forget-removes-the-entries
  :parent database
  (with-saved-property ()
    (false (tc:forget 'saved))
    (check-saved :seed 1)
    (true (tc:forget 'saved))
    (p:is equal '(".gitignore") (mapcar #'car (database-files)))
    (false (tc:forget 'saved))))

(define-test a-changed-signature-updates-the-entry-in-place
  :parent database
  (with-saved-property ()
    (check-saved :seed 1)
    ;; The same case now fails in another way.
    (tc::register-property
     (tc::make-property
      :name 'saved
      :binding-names '(x)
      :generators-function (lambda () (vector (gen:integer)))
      :function (lambda (source size generators values)
                  (let ((x (setf (svref values 0)
                                 (gen:draw (svref generators 0) source size))))
                    (when (>= x 10)
                      (error 'test-condition))))
      :result-mode :never))
    (let ((result (tc:recheck 'saved :reporter nil)))
      (p:is equal '(:changed) (tc:result-entry-statuses result))
      (true (contains-p "used to fail with the signature"
                        (report-text result))))
    (let ((entries (tc::read-entries (tc:find-property 'saved))))
      (p:is = 1 (length entries))
      (p:is equal '(:signalled test-condition)
            (tc::entry-signature (first entries))))))

(tc:defproperty two-bugs ((xs (gen:list (gen:integer 0 100))))
  "Fails in two ways: a long list, and a large element."
  (tc:is (< (length xs) 4))
  (when (find-if (lambda (x) (>= x 90)) xs)
    (error 'test-condition)))

(define-test secondary-failures-are-saved-too
  :parent database
  (with-temporary-database ()
    ;; Find a run that met the other failure while it shrank the first.
    (let ((result (loop for seed from 1 to 200
                        do (tc:forget 'two-bugs)
                           (let ((result (tc:check 'two-bugs :reporter nil
                                                             :seed seed
                                                             :cases 300)))
                             (when (tc:failure-secondary-failures
                                    (tc:result-failure result))
                               (return result))))))
      (true result)
      (p:is equal '(:falsified :signalled)
            (mapcar (lambda (entry) (first (tc::entry-signature entry)))
                    (tc::read-entries (tc:find-property 'two-bugs))))
      ;; Both are regression cases now, and both are replayed.
      (let ((again (tc:check 'two-bugs :reporter nil)))
        (p:is equal '(:fails :fails) (tc:result-entry-statuses again))
        (p:is equal '(:falsified :signalled)
              (mapcar #'tc:failure-class (tc:result-failures again)))
        (p:is = 2 (length (tc::read-entries (tc:find-property 'two-bugs))))))))

(define-test new-failures-are-appended-up-to-the-limit
  :parent database
  (with-saved-property ()
    (let ((tc:*database-max-entries* 3)
          (property (tc:find-property 'saved)))
      (flet ((save-entry (seed)
               (tc::save-entries
                property
                (append (tc::read-entries property)
                        (list (tc::make-entry :signature '(:falsified "x")
                                              :case-seed seed :size 1
                                              :choices '(0) :values '("0")
                                              :pins '()))))))
        (dotimes (seed 5)
          (save-entry seed))
        ;; The oldest were dropped to make room.
        (p:is equal '(2 3 4)
              (mapcar #'tc::entry-case-seed (tc::read-entries property)))))))

(define-test a-nondeterministic-entry-is-repeated
  :parent database
  (with-temporary-database ()
    (let ((calls 0) (fail-on 1))
      (let ((property (tc::make-property
                       :name 'racy :binding-names '(x)
                       :generators-function (lambda () (vector (gen:integer)))
                       :function (lambda (source size generators values)
                                   (setf (svref values 0)
                                         (gen:draw (svref generators 0)
                                                   source size))
                                   (tc:is (/= fail-on (incf calls))))
                       :result-mode :never :deterministic nil)))
        (tc::register-property property)
        (false (tc:result-passed-p (tc:check 'racy :reporter nil)))
        ;; It fails on the 40th replay: found with enough repetitions.
        (setf calls 0 fail-on 40)
        (p:is equal '(:did-not-reproduce)
              (tc:result-entry-statuses
               (tc:recheck 'racy :reporter nil :repeat 10)))
        (setf calls 0)
        (p:is equal '(:fails)
              (tc:result-entry-statuses
               (tc:recheck 'racy :reporter nil :repeat 100)))
        ;; "Did not reproduce" shows the report saved with the failure
        ;; and keeps the entry.
        (setf calls 0 fail-on -1)
        (let ((result (tc:recheck 'racy :reporter nil :repeat 5)))
          (true (tc:result-passed-p result))
          (true (contains-p "did not reproduce" (report-text result)))
          (true (contains-p "The report that was saved"
                            (report-text result))))
        (p:is = 1 (length (tc::read-entries property)))))))

(define-test pinned-values-are-saved-as-data-forms
  :parent database
  (with-temporary-database ()
    (let ((*bug* t))
      (tc::register-property
       (tc::make-property
        :name 'bagged :binding-names '(bag)
        :generators-function (lambda () (vector (bag-generator)))
        :function (lambda (source size generators values)
                    (let ((bag (setf (svref values 0)
                                     (gen:draw (svref generators 0)
                                               source size))))
                      (tc:is (or (not *bug*)
                                 (not (member 7 (bag-items bag)))))))
        :result-mode :never))
      (false (tc:result-passed-p
              (tc:check 'bagged :reporter nil :seed 2 :cases 500)))
      (let ((entry (first (tc::read-entries (tc:find-property 'bagged)))))
        (p:is equal '((bag (:bag (7)))) (tc::entry-pins entry))
        ;; A pinned binding stores no printed value.
        (p:is equal '(nil) (tc::entry-values entry)))
      ;; The entry is loaded through the loader of its label and fails
      ;; again, in a run that generates nothing new.
      (setf *bag-generations* 0)
      (let ((result (tc:recheck 'bagged :reporter nil)))
        (p:is equal '(:fails) (tc:result-entry-statuses result))
        (p:is equal '(7) (minimal-bag result))
        (p:is = 0 *bag-generations*))
      ;; A form its loader refuses makes the entry stale.
      (let ((property (tc:find-property 'bagged)))
        (tc::save-entries
         property
         (list (let ((entry (first (tc::read-entries property))))
                 (setf (tc::entry-pins entry) '((bag (:sack (7)))))
                 entry)))
        (setf *bug* nil)
        (let ((result (tc:recheck 'bagged :reporter nil)))
          (p:is equal '(:stale) (tc:result-entry-statuses result))
          (true (contains-p "no longer matches the bag"
                            (report-text result))))))))

(defstruct opaque
  "A pinned value that cannot be written as data."
  (number 0))

(defmethod tc:pinned-value-less-p ((a opaque) (b opaque))
  (< (opaque-number a) (opaque-number b)))

(defmethod tc:shrink-pinned-value ((value opaque) try)
  (loop while (and (plusp (opaque-number value))
                   (setf value (funcall try (make-opaque
                                             :number (1- (opaque-number
                                                          value))))))))

(define-test an-unsavable-pin-leaves-seed-and-size
  :parent database
  (with-temporary-database ()
    (let ((generator (gen:make-generator
                      (lambda (source size)
                        (tc:pin source 'opaque
                                (lambda (child)
                                  (make-opaque
                                   :number (gen:draw (gen:integer 0 100)
                                                     child size))))))))
      (tc::register-property
       (tc::make-property
        :name 'opaque-property :binding-names '(value)
        :generators-function (lambda () (vector generator))
        :function (lambda (source size generators values)
                    (let ((value (setf (svref values 0)
                                       (gen:draw (svref generators 0)
                                                 source size))))
                      (tc:is (< (opaque-number value) 5))))
        :result-mode :never))
      (let ((first-run (tc:check 'opaque-property :reporter nil :seed 1)))
        (p:is = 5 (opaque-number (first (minimal-values first-run)))))
      (let ((entry (first (tc::read-entries
                           (tc:find-property 'opaque-property)))))
        (p:is eq :unsaved (tc::entry-pins entry))
        (p:is eq :unsaved (tc::entry-choices entry))
        (true (integerp (tc::entry-case-seed entry))))
      ;; recheck generates the case again from its seed and shrinks again,
      ;; and the report says so.
      (let ((result (tc:recheck 'opaque-property :reporter nil)))
        (p:is equal '(:fails) (tc:result-entry-statuses result))
        (p:is = 5 (opaque-number (first (minimal-values result))))
        (true (contains-p "held no case" (report-text result)))))))

(define-test an-unreadable-entry-is-stale
  :parent database
  (with-saved-property ()
    (check-saved :seed 1)
    ;; An entry that names a package which does not exist cannot be read;
    ;; its first line still gives the seed and the size.
    (let* ((property (tc:find-property 'saved))
           (file (tc::database-file property "sexp"))
           (text (uiop:read-file-string file)))
      (with-open-file (out file :direction :output :if-exists :supersede)
        (write-string
         (cl-ppcre-free-replace ":values (\"10\")"
                                ":values (no-such-package::gone)" text)
         out))
      (setf *bug* nil)
      (let ((result (check-saved :cases 3)))
        (true (tc:result-passed-p result))
        (p:is equal '(:stale) (tc:result-entry-statuses result)))
      (setf *bug* t)
      (let ((result (check-saved :cases 3)))
        (p:is equal '(:stale-fails) (tc:result-entry-statuses result))
        (p:is equal '(10) (minimal-values result))))))

(defun cl-ppcre-free-replace (old new text)
  "TEXT with the first occurrence of OLD replaced by NEW."
  (let ((position (search old text)))
    (assert position)
    (concatenate 'string (subseq text 0 position) new
                 (subseq text (+ position (length old))))))

;;; The entry file format

(define-test the-entry-file-is-specified-text
  :parent database
  (with-saved-property ()
    (check-saved :seed 1)
    (let ((text (cdr (assoc "test.check.tests__saved.sexp" (database-files)
                            :test #'equal)))
          (entry (first (tc::read-entries (tc:find-property 'saved)))))
      ;; A header with a format version and the property, as plain text
      ;; that is the same in every implementation.
      (true (contains-p (format nil "~%(:format 2 :property ~S)~%"
                                "TEST.CHECK.TESTS::SAVED")
                        text))
      ;; Every symbol is package-qualified, whatever CL-USER can see.
      (true (contains-p (format nil ":signature (:falsified ~S)"
                                "(TEST.CHECK:IS (COMMON-LISP:OR (COMMON-LISP:NOT TEST.CHECK.TESTS::*BUG*) (COMMON-LISP:< TEST.CHECK.TESTS::X 10)))")
                        text))
      (p:is equal '(20) (tc::entry-choices entry))
      ;; Writing leaves no temporary file behind.
      (p:is = 3 (length (database-files))))))

(define-test the-data-syntax-round-trips
  :parent database
  (flet ((round-trip (form)
           (let ((text (with-output-to-string (out) (tc::write-data form out))))
             (multiple-value-bind (tree end) (tc::read-data text 0)
               (and (= end (length text))
                    (tc::data-equal form (tc::resolve-data tree)))))))
    (dolist (form (list 0 -17 (expt 10 30) 2/3 1.5 -1.5d0 1d300 #\a #\Space
                        #\Newline (code-char 0) "" "a\"b\\c"
                        (format nil "~%(;~%")
                        nil t :key 'car 'tc:is '|odd Name| :|x y|
                        '(1 (2 . 3) #(4 "5") nil) (vector) '(quote (a b))
                        '(1 . 2)
                        #c(1 2) #c(-1/2 3) #c(1.5 -2.5) #c(0d0 1d0)
                        #*0110 #* (list #*1 #(1) "1")
                        -0.0 -0d0 most-positive-double-float
                        least-positive-single-float
                        ;; A format of its own in some Lisps.
                        1.5l0 -0l0 most-positive-long-float))
      (true (round-trip form) "~S" form))
    (let ((result (quiet-check
                   (tc:for-all ((form (gen:recursive
                                       (gen:one-of (gen:integer)
                                                   (gen:string)
                                                   (gen:character)
                                                   (gen:keyword)
                                                   (gen:double)
                                                   (gen:ratio))
                                       (lambda (inner)
                                         (gen:one-of (gen:list inner)
                                                     (gen:vector inner))))))
                     (round-trip form))
                   :cases 500 :max-size 30)))
      (true (tc:result-passed-p result) "~A" (report-text result)))))

(defun data-text (form)
  "FORM in the data syntax of entry files."
  (with-output-to-string (out) (tc::write-data form out)))

(defun read-data-text (text)
  "The form that TEXT holds in the data syntax of entry files."
  (tc::resolve-data (tc::read-data text 0)))

(define-test every-number-and-bit-vector-is-written-as-it-is
  :parent database
  ;; Complex numbers and bit vectors have a syntax of their own and come
  ;; back as what they were.
  (p:is equal "#c(1 2)" (data-text #c(1 2)))
  (p:is equal "#c(1.5d0 -2.5d0)" (data-text #c(1.5d0 -2.5d0)))
  (p:is equal "(#*0110 #*)" (data-text (list #*0110 #*)))
  (p:is eql #c(1 2) (read-data-text "#c(1 2)"))
  (p:is eql #c(1.5d0 -2.5d0) (read-data-text "#C(1.5d0 -2.5d0)"))
  (let ((bits (read-data-text "#*0110")))
    (true (typep bits 'simple-bit-vector))
    (p:is equal #*0110 bits))
  ;; A bit vector is not the vector of its bits.
  (false (tc::data-equal #*01 (vector 0 1)))
  (false (tc::data-equal (vector 0 1) #*01))
  (true (tc::data-equal #*01 (copy-seq #*01)))
  ;; The infinities and the NaNs have names, because the standard has no
  ;; syntax for them and no `#.` is ever read.
  ;; LONG-FLOAT is a format of its own in some Lisps, and else another
  ;; name for DOUBLE-FLOAT.
  (dolist (format (remove-duplicates
                   (list 'single-float 'double-float
                         (tc::float-format-name 1l0))))
    (dolist (kind '(:positive-infinity :negative-infinity :nan))
      (let ((float (tc::special-float format kind)))
        ;; A Lisp without the float cannot meet it either.
        (when float
          (let* ((text (data-text (list float (complex float float))))
                 (name (format nil "~(~A-~A~)" format kind))
                 (read (read-data-text text)))
            (p:is equal (format nil "(~A #c(~:*~A ~:*~A))" name) text)
            (false (contains-p "#." text) "~A" text)
            (true (typep (first read) format))
            (p:is eq kind (tc::float-kind (first read)))
            (p:is eq kind (tc::float-kind (realpart (second read))))
            (p:is eq kind (tc::float-kind (imagpart (second read)))))))))
  (p:is eq :finite (tc::float-kind 1.5))
  (p:is eq :finite (tc::float-kind most-negative-double-float))
  ;; Whatever is plain data can be written and read.
  (let ((result
          (quiet-check
           (tc:for-all ((form (gen:recursive
                               (gen:one-of
                                (gen:integer) (gen:ratio) (gen:double)
                                (gen:float) (gen:string) (gen:keyword)
                                (gen:of-type 'bit-vector)
                                (gen:fmap (lambda (parts)
                                            (complex (first parts)
                                                     (second parts)))
                                          (gen:one-of
                                           (gen:tuple (gen:ratio) (gen:ratio))
                                           (gen:tuple (gen:double)
                                                      (gen:double))))
                                (gen:element
                                 (remove nil
                                         (list (tc::special-float
                                                'double-float
                                                :positive-infinity)
                                               (tc::special-float
                                                'single-float
                                                :negative-infinity)
                                               1d0))))
                               (lambda (inner)
                                 (gen:one-of (gen:list inner)
                                             (gen:vector inner))))))
             (tc:is (tc::plain-data-p form))
             (let ((read (read-data-text (data-text form))))
               (tc:is (tc::data-equal form read))
               (tc:is (equal (data-text form) (data-text read)))))
           :cases 500 :max-size 30)))
    (true (tc:result-passed-p result) "~A" (report-text result))))

(tc:defproperty saved-with-unusual-data ((x (gen:integer)))
  "Fails with a signature that holds a complex number, a bit vector and,
where the Lisp has them, an infinity and a NaN."
  (tc:record-assertion
   (< x 0)
   :form '(unusual x)
   :detail (list #c(1 2) #*101
                 (tc::special-float 'double-float :positive-infinity)
                 (tc::special-float 'single-float :nan))))

(define-test an-entry-with-unusual-data-stays-readable
  :parent database
  ;; Such a signature used to be written as text no run could read again,
  ;; or not written at all: the save signalled an error out of `check`.
  (with-temporary-database ()
    (false (tc:result-passed-p
            (tc:check 'saved-with-unusual-data :seed 1 :reporter nil)))
    (let ((result (tc:check 'saved-with-unusual-data :seed 2 :reporter nil)))
      (p:is equal '(:fails) (tc:result-entry-statuses result))
      (false (tc::result-warnings result)))
    (p:is equal '(:fails)
          (tc:result-entry-statuses
           (tc:recheck 'saved-with-unusual-data :reporter nil)))))

(define-test recheck-reads-nothing-when-the-database-is-off
  :parent database
  (with-saved-property ()
    (false (tc:result-passed-p (check-saved :seed 1)))
    (let ((files (database-files))
          (result (tc:recheck 'saved :reporter nil :database :off)))
      (true (tc:result-passed-p result))
      (false (tc:result-entry-statuses result))
      (p:is equal files (database-files)))
    (let ((tc:*database-mode* :off))
      (false (tc:result-entry-statuses (tc:recheck 'saved :reporter nil))))
    (p:is equal '(:fails)
          (tc:result-entry-statuses
           (tc:recheck 'saved :reporter nil :database :read-only)))))

(define-test reading-builds-plain-data-and-interns-nothing
  :parent database
  ;; No object is made by the reader, and no symbol is interned.
  (dolist (text '("#S(test.check::entry :size 1)" "#P\"/tmp\"" "#.(+ 1 2)"
                  "#c(1)" "#c(1 2 3)" "#c(1 \"2\")" "#c 1" "#c(1 . 2)"
                  "#c(#c(1 2) 3)" "#*102" "#*1a" "#0*" "#2a((1))"
                  "double-float-infinity" "nan" "|single-float-nan|"
                  "'a" "`a" "foo" "(1 . 2 3)" "(1" "\"abc"
                  "#\\nosuchchar" "a:b:c" ")"))
    (p:fail (tc::read-data text 0) 'tc::data-syntax-error "~S" text))
  (let ((name "INTERNED-BY-DATABASE-READ"))
    (p:fail (tc::resolve-data
             (tc::read-data (format nil "(cl-user::~A :~A)" name name) 0))
        'tc::data-syntax-error)
    (false (find-symbol name "CL-USER"))
    (false (find-symbol name "KEYWORD")))
  (p:is equal '(1 "two" #\3 (4.0d0))
        (tc::resolve-data (tc::read-data "; a comment
 (1 \"two\" #\\3 ; another
   (4.0d0))" 0))))

(defun entry-file ()
  "The entry file of the property SAVED."
  (tc::database-file (tc:find-property 'saved) "sexp"))

(defun edit-entry-file (old new)
  "Replace the first occurrence of OLD in the entry file of SAVED by NEW."
  (let ((text (uiop:read-file-string (entry-file))))
    (with-open-file (out (entry-file) :direction :output :if-exists :supersede)
      (write-string (cl-ppcre-free-replace old new text) out))))

(define-test a-failing-run-of-one-case-keeps-the-entries
  :parent database
  ;; H1: (tc:check 'p :case-seed ... :size ...) is what a report tells
  ;; the user to run next.
  (with-saved-property ()
    (let* ((failure (tc:result-failure (check-saved :seed 1)))
           (before (tc::read-entries (tc:find-property 'saved))))
      (p:is = 1 (length before))
      (false (tc:result-passed-p
              (check-saved :case-seed (tc:failure-case-seed failure)
                           :size (tc:failure-size failure))))
      (let ((after (tc::read-entries (tc:find-property 'saved))))
        (p:is = 1 (length after))
        (true (tc::entry-equal (first before) (first after))))
      ;; A run of one case replays no entry.
      (p:is equal '()
            (tc:result-entry-statuses
             (check-saved :case-seed 5 :size 0))))))

(defvar *threshold* 10
  "The property THRESHOLD-PROPERTY fails for values of at least this.")

(tc:defproperty threshold-property ((x (gen:integer)))
  (when (>= x *threshold*)
    (error 'test-condition))
  t)

(define-test an-unreadable-entry-is-kept-as-it-is
  :parent database
  ;; H2: an entry that names a symbol of a package which is not loaded
  ;; cannot be rebuilt.  It must survive a rewrite of its file untouched,
  ;; and it must never be reported as passing.
  (with-temporary-database ()
    (let* ((*threshold* 10)
           (property (tc:find-property 'threshold-property))
           (file (tc::database-file property "sexp")))
      (tc:check 'threshold-property :reporter nil :seed 1)
      (let ((text (uiop:read-file-string file)))
        (with-open-file (out file :direction :output :if-exists :supersede)
          (write-string (cl-ppcre-free-replace
                         "test.check.tests::test-condition"
                         "package-that-is-not-loaded::some-error" text)
                        out)))
      (let ((unreadable (first (tc::read-entries property))))
        (true (tc::entry-problem unreadable))
        (true (integerp (tc::entry-case-seed unreadable)))
        ;; Its seed case passes now; a new failure is appended, which
        ;; rewrites the file.
        (setf *threshold* 1000)
        (let ((result (tc:check 'threshold-property :reporter nil :seed 3
                                                    :max-size 100000)))
          (p:is equal '(:stale) (tc:result-entry-statuses result))
          (p:is eq :signalled (failure-class-of result)))
        (let ((entries (tc::read-entries property)))
          (p:is = 2 (length entries))
          (p:is equal (tc::entry-text unreadable)
                (tc::entry-text (first entries)))
          (true (contains-p "package-that-is-not-loaded::some-error"
                            (uiop:read-file-string file))))
        ;; Still stale on every later run, never passing.
        (setf *threshold* 2000000)
        (let ((result (tc:check 'threshold-property :reporter nil :cases 5)))
          (p:is equal '(:stale :passes) (tc:result-entry-statuses result))
          (true (contains-p "PACKAGE-THAT-IS-NOT-LOADED::SOME-ERROR"
                            (first (tc:result-warnings result)))))))))

(define-test entries-hold-any-text
  :parent database
  ;; H3: values and signatures are strings that may hold newlines,
  ;; parentheses and semicolons.
  (dolist (alphabet (list (format nil "~%(;a") (format nil "~%\"\\|#")))
    (with-temporary-database ()
      (let ((minimal nil))
        (tc::register-property
         (tc::make-property
          :name 'text-property :binding-names '(text)
          :generators-function
          (lambda ()
            (vector (gen:string :element (gen:character alphabet))))
          :function (lambda (source size generators values)
                      (let ((text (setf (svref values 0)
                                        (gen:draw (svref generators 0)
                                                  source size))))
                        (tc:is (< (length (remove #\a text)) 2)
                               (format nil "odd ~A text" alphabet))))
          :result-mode :never))
        (dotimes (seed 6)
          (tc:forget 'text-property)
          (let ((result (tc:check 'text-property :reporter nil :seed seed)))
            (setf minimal (first (minimal-values result)))
            (p:is = 2 (length minimal)))
          (let ((result (tc:recheck 'text-property :reporter nil)))
            (p:is equal '(:fails) (tc:result-entry-statuses result))
            (p:is equal minimal (first (minimal-values result)))))))))

(define-test an-unknown-format-is-left-alone
  :parent database
  ;; M3, R3: a file this version cannot read is reported and neither
  ;; replayed nor written, whatever the run finds.
  (dolist (damage (list (cons "(:format 2" "(:format 99")
                        (cons "(:format 2 " "(:format 2 #P\"x\" ")
                        (cons "TEST.CHECK.TESTS::SAVED" "OTHER::PROPERTY")
                        (cons ":choices (" ":choices ((")))
    (with-saved-property ()
      (check-saved :seed 1)
      (edit-entry-file (car damage) (cdr damage))
      (let ((before (database-files))
            (result (check-saved :seed 2)))
        (false (tc:result-passed-p result))
        (p:is equal '() (tc:result-entry-statuses result))
        (true (contains-p "cannot be read and is left as it is"
                          (first (tc:result-warnings result))))
        (p:is equal (remove "test.check.tests__saved.report" before
                            :key #'car :test #'equal)
              (remove "test.check.tests__saved.report" (database-files)
                      :key #'car :test #'equal))))))

(define-test file-names-are-injective
  :parent database
  ;; L2
  (true (string/= (tc::escape-file-name (string (code-char #x100)))
                  (tc::escape-file-name (format nil "~C0" (code-char #x10)))))
  (p:is equal "a-b.c_5F__61_" (tc::escape-file-name "A-B.C_a")))

(define-test a-property-named-by-an-uninterned-symbol-has-no-entries
  :parent database
  ;; L3
  (with-temporary-database ()
    (let ((name (make-symbol "HOMELESS")))
      (tc::register-property
       (tc::make-property
        :name name :binding-names '(x)
        :generators-function (lambda () (vector (gen:integer)))
        :function (lambda (source size generators values)
                    (tc:is (< (setf (svref values 0)
                                    (gen:draw (svref generators 0)
                                              source size))
                              10)))
        :result-mode :never))
      (unwind-protect
           (progn
             (false (tc:result-passed-p (tc:check name :reporter nil)))
             (true (tc:result-passed-p (tc:recheck name :reporter nil)))
             (false (tc:forget name))
             (false (probe-file tc:*database-directory*)))
        (remhash name tc::*properties*)))))

(define-test a-stale-secondary-entry-is-not-replaced-by-another-failure
  :parent database
  ;; L8: the seed of a secondary failure's entry regenerates the main
  ;; failure's case, which is no substitute for it.
  (with-saved-property ()
    (check-saved :seed 1)
    (let* ((property (tc:find-property 'saved))
           (entry (first (tc::read-entries property))))
      (setf (tc::entry-secondary entry) t
            (tc::entry-values entry) '("11"))
      (tc::save-entries property (list entry))
      (true (contains-p ":secondary t" (uiop:read-file-string (entry-file))))
      (let ((result (check-saved :cases 0)))
        (p:is equal '(:stale) (tc:result-entry-statuses result))
        (true (tc:result-passed-p result)))
      (p:is equal '("11")
            (tc::entry-values (first (tc::read-entries property)))))))

;;; What the documentation writer met

(define-test prune-says-what-it-removes-and-removes-the-report
  :parent database
  (with-saved-property ()
    (check-saved :seed 1)
    (setf *bug* nil)
    (let ((text (report-text (tc:recheck 'saved :reporter nil :prune t))))
      (true (contains-p "1: passes; removed" text))
      (false (contains-p "kept" text)))
    ;; No entry is left, so no report is left either.
    (p:is equal '(".gitignore") (mapcar #'car (database-files))))
  (with-saved-property ()
    (check-saved :seed 1)
    (define-saved-property (gen:fmap #'1+ (gen:integer)))
    (setf *bug* nil)
    (true (contains-p "removed"
                      (report-text (tc:recheck 'saved :reporter nil
                                                      :prune t))))
    (false (contains-p "removed"
                       (report-text (tc:recheck 'saved :reporter nil))))))

(define-test a-replayed-entry-reports-no-run-seed
  :parent database
  (with-saved-property ()
    (check-saved :seed 1)
    (let ((text (report-text (tc:recheck 'saved :reporter nil))))
      (false (contains-p "seed NIL" text))
      (false (contains-p "seed nil" text))
      (true (contains-p "  case seed " text)))
    (true (contains-p "  seed 1, case seed "
                      (report-text (quiet-check 'saved :seed 1))))))

(define-test the-report-file-holds-the-failure-reports-only
  :parent database
  (with-saved-property ()
    (check-saved :seed 1)
    (tc:recheck 'saved :reporter nil)
    (let ((report (cdr (assoc "test.check.tests__saved.report"
                              (database-files) :test #'equal))))
      (false (contains-p "saved case" (subseq report 0 (search "✗" report))))
      (false (contains-p "still fails" report))
      (p:is = 0 (search "✗ SAVED falsified" report))
      (true (contains-p "x = 10" report)))))

(define-test the-replay-form-reads-from-any-package
  :parent database
  ;; Fully qualified, so that it works wherever it is pasted, and in
  ;; lower case like the rest of the report.
  (let ((text (report-text (quiet-check 'option-defaults :max-size 50))))
    (true (contains-p "replay: (tc:check 'test.check.tests::option-defaults :case-seed "
                      text)))
  (p:is equal "test.check:is" (tc:qualified-name 'tc:is))
  (p:is equal "common-lisp:car" (tc:qualified-name 'car))
  (p:is equal ":key" (tc:qualified-name :key))
  (p:is equal "test.check.tests::|odd Name|" (tc:qualified-name '|odd Name|)))
