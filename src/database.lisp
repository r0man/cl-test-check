;;;; database.lisp --- the failure database (plan 4.6, D22)
;;;;
;;;; One entry file per property under `*database-directory*`.  An entry is
;;;; a regression case: it stays until the user removes it, and every run
;;;; replays it.  Entries hold stable data only, so the files do not churn
;;;; under version control; the rendered report goes to a second file that
;;;; is not meant to be committed.

(in-package #:test.check)

(defvar *database-directory* #p".test-check/"
  "The directory of the failure database, merged with
*DEFAULT-PATHNAME-DEFAULTS* when it is relative.")

(defvar *database-mode* :read-write
  "How runs use the failure database: :READ-WRITE replays the saved
entries and saves new failures, :READ-ONLY replays and writes nothing (for
CI), and :OFF ignores the database.")

(defvar *database-max-entries* 32
  "How many entries the file of one property holds.  The oldest entry is
dropped to make room.")

(defconstant +database-format+ 2
  "The version of the entry file format.")

(defconstant +max-value-text+ 4096
  "A printed value longer than this is stored as its hash.")

;;; Entries

(defstruct (entry (:copier nil))
  "One saved regression case.

SIGNATURE is the failure signature.  CASE-SEED and SIZE regenerate the
case it was shrunk from.  CHOICES is the minimal choice vector as a list,
VALUES holds for each binding its printed text, a (:HASH n) form or NIL,
and PINS holds a (label form) list for each pinned value.  CHOICES, VALUES
and PINS are :UNSAVED together when a pinned value could not be written
as data.  SECONDARY is true for the entry of a secondary failure, whose
seed and size are those of another failure's case.  PROBLEM is a string
when the entry could not be rebuilt from its text, and TEXT is that text
as it stands in the file."
  (signature nil)
  (case-seed nil)
  (size nil)
  (choices :unsaved)
  (values :unsaved)
  (pins :unsaved)
  (secondary nil)
  (problem nil)
  (text nil))

(defun entry-plist (entry)
  "ENTRY as the property list its file holds after the case seed and
the size."
  (append (list :signature (entry-signature entry)
                :choices (entry-choices entry)
                :values (entry-values entry)
                :pins (entry-pins entry))
          (when (entry-secondary entry)
            (list :secondary t))))

(defun entry-equal (a b)
  "True when the entries A and B would be written as the same text."
  (if (or (entry-problem a) (entry-problem b))
      (equal (entry-text a) (entry-text b))
      (and (eql (entry-case-seed a) (entry-case-seed b))
           (eql (entry-size a) (entry-size b))
           (data-equal (entry-plist a) (entry-plist b)))))

(defun value-text (value)
  "The text of a generated VALUE for an entry: printed readably under
standard syntax with every symbol package-qualified, a (:HASH n) form when
that is longer than 4 kB, or NIL when the value cannot be printed
readably."
  (let ((text (handler-case
                  (with-standard-io-syntax
                    (let ((*read-eval* nil)
                          (*package* (find-package "KEYWORD")))
                      (prin1-to-string value)))
                (error () nil))))
    (cond ((null text) nil)
          ((> (length text) +max-value-text+) (list :hash (hash-string text)))
          (t text))))

(defun case-entry (signature case-seed size case observation &key secondary)
  "The entry for CASE, which failed with SIGNATURE and OBSERVATION and
came from the case with CASE-SEED and SIZE."
  (let* ((pin-entries (coerce (test-case-pins case) 'list))
         (pin-values (mapcar #'pin-entry-value pin-entries))
         (pin-forms
           (loop for pin in pin-entries
                 for label = (pin-entry-label pin)
                 collect (multiple-value-bind (form savable)
                             (pinned-value-data-form (pin-entry-value pin))
                           (if (and savable
                                    (plain-data-p form)
                                    (plain-data-p label))
                               (list label form)
                               :unsaved)))))
    (if (member :unsaved pin-forms)
        (make-entry :signature signature :case-seed case-seed :size size
                    :secondary secondary)
        (make-entry
         :signature signature :case-seed case-seed :size size
         :secondary secondary
         :choices (coerce (test-case-choices case) 'list)
         :values (loop for value across (observation-values observation)
                       collect (if (member value pin-values :test #'eq)
                                   nil
                                   (value-text value)))
         :pins pin-forms))))

(defun savable-signature-p (signature)
  "True when a failure with SIGNATURE is worth an entry: it has a case
that can fail again."
  (and (member (signature-class signature) '(:falsified :signalled :timeout))
       (plain-data-p signature)))

(defun failure-main-entry (failure)
  "The entry for the minimal case of FAILURE, or NIL when FAILURE has no
case that can fail again."
  (when (and (failure-minimal-case failure)
             (member (failure-class failure) '(:falsified :signalled :timeout))
             (savable-signature-p (failure-signature failure)))
    (if (observation-unfinished-pin (failure-minimal-observation failure))
        ;; The case has no record to replay; its seed regenerates it.
        (make-entry :signature (failure-signature failure)
                    :case-seed (failure-case-seed failure)
                    :size (failure-size failure))
        (case-entry (failure-signature failure)
                    (failure-case-seed failure) (failure-size failure)
                    (failure-minimal-case failure)
                    (failure-minimal-observation failure)))))

(defun failure-secondary-entries (failure)
  "The entries for the secondary failures of FAILURE."
  (loop for secondary in (failure-secondary-failures failure)
        for entry = (and (savable-signature-p
                          (secondary-failure-signature secondary))
                         (case-entry (secondary-failure-signature secondary)
                                     (failure-case-seed failure)
                                     (failure-size failure)
                                     (secondary-failure-case secondary)
                                     (secondary-failure-observation secondary)
                                     :secondary t))
        ;; Without its case an entry is its seed, and this seed belongs
        ;; to the main failure.
        when (and entry (listp (entry-choices entry)))
          collect entry))

;;; The data syntax of entry files
;;;
;;; An entry file is UTF-8 text.  It holds forms in a small subset of the
;;; standard syntax, written and read by the functions below and not by
;;; the Lisp printer and reader, so that the bytes are the same in every
;;; implementation and reading has no side effect:
;;;
;;;   integer, ratio    decimal digits, optional sign
;;;   float             as the standard syntax prints it (1.5, 1.5d0); an
;;;                     infinity or a NaN by its name, which is the float
;;;                     format, then positive-infinity, negative-infinity
;;;                     or nan: double-float-positive-infinity,
;;;                     single-float-nan
;;;   complex           #c(real imaginary)
;;;   string            "...", with \" and \\ escaped, newlines as they are
;;;   character         #\c for a graphic character, else #\uHEX
;;;   symbol            package::name or :keyword, each part in lower case
;;;                     when it consists of upper-case letters, digits and
;;;                     -+*/<>=!?$%&_.^~@ only, and between |...| otherwise
;;;   NIL and T         () and t
;;;   list              (a b c), (a . b)
;;;   vector            #(a b c)
;;;   bit vector        #*0110
;;;   comment           from ; to the end of the line, outside a string
;;;
;;; Reading builds lists, vectors, bit vectors, strings, characters and
;;; numbers and nothing else.  Every number, a bit vector and a string
;;; come back as they were written; a vector of another element type comes
;;; back as a simple vector, and a NaN as some NaN of its format.  It never interns: a symbol or a package that does not
;;; exist makes the entry that names it unreadable, and nothing more.

(define-condition data-syntax-error (error)
  ((message :initarg :message :reader data-syntax-error-message))
  (:report (lambda (condition stream)
             (write-string (data-syntax-error-message condition) stream)))
  (:documentation "Signalled when text is not in the data syntax of entry
files, or names a symbol that does not exist."))

(defun data-syntax-error (control &rest arguments)
  "Signal a `data-syntax-error` with a formatted message."
  (error 'data-syntax-error :message (apply #'format nil control arguments)))

(defun plain-symbol-part-p (string)
  "True when STRING, a symbol or package name, can be written without
bars."
  (and (plusp (length string))
       (every (lambda (character)
                (or (char<= #\A character #\Z)
                    (char<= #\0 character #\9)
                    (find character "-+*/<>=!?$%&_.^~@")))
              string)))

(defun write-symbol-part (string stream)
  "Write STRING, a symbol or package name, in the data syntax."
  (cond ((plain-symbol-part-p string)
         (write-string (string-downcase string) stream))
        (t
         (write-char #\| stream)
         (loop for character across string
               do (when (find character "|\\")
                    (write-char #\\ stream))
                  (write-char character stream))
         (write-char #\| stream))))

(defun special-float-name (format kind)
  "The name in the data syntax of the float of the format named FORMAT
that is KIND, an infinity or a NaN (see `special-float`), in upper case."
  (concatenate 'string (symbol-name format) "-" (symbol-name kind)))

(defun parse-special-float (name)
  "The infinity or NaN that the string NAME, in upper case, names in the
data syntax, or NIL when it names none."
  (dolist (format '(single-float double-float short-float long-float))
    (dolist (kind '(:positive-infinity :negative-infinity :nan))
      (when (string= name (special-float-name format kind))
        (return-from parse-special-float
          (or (special-float format kind)
              (data-syntax-error "This Lisp has no float ~A." name)))))))

(defun write-data (form stream)
  "Write FORM, which satisfies `plain-data-p`, to STREAM in the data
syntax of entry files."
  (etypecase form
    (null (write-string "()" stream))
    ((eql t) (write-string "t" stream))
    (integer (format stream "~D" form))
    (ratio (format stream "~D/~D" (numerator form) (denominator form)))
    (float
     (let ((kind (float-kind form)))
       (if (eq kind :finite)
           (with-standard-io-syntax (prin1 form stream))
           (write-string (string-downcase
                          (special-float-name (float-format-name form) kind))
                         stream))))
    (complex
     (write-string "#c(" stream)
     (write-data (realpart form) stream)
     (write-char #\Space stream)
     (write-data (imagpart form) stream)
     (write-char #\) stream))
    (character
     (if (and (graphic-char-p form) (char/= form #\Space))
         (format stream "#\\~C" form)
         (format stream "#\\u~X" (char-code form))))
    (string
     (write-char #\" stream)
     (loop for character across form
           do (when (find character "\"\\")
                (write-char #\\ stream))
              (write-char character stream))
     (write-char #\" stream))
    (symbol
     (unless (keywordp form)
       (write-symbol-part (package-name (symbol-package form)) stream)
       (write-char #\: stream))
     (write-char #\: stream)
     (write-symbol-part (symbol-name form) stream))
    (cons
     (write-char #\( stream)
     (loop for tail = form then (cdr tail)
           for first = t then nil
           while (consp tail)
           do (unless first
                (write-char #\Space stream))
              (write-data (car tail) stream)
           finally (when tail
                     (write-string " . " stream)
                     (write-data tail stream)))
     (write-char #\) stream))
    (bit-vector
     (write-string "#*" stream)
     (loop for bit across form
           do (write-char (if (zerop bit) #\0 #\1) stream)))
    (vector
     (write-string "#(" stream)
     (loop for element across form
           for first = t then nil
           do (unless first
                (write-char #\Space stream))
              (write-data element stream))
     (write-char #\) stream))))

(defstruct (symbol-token (:constructor make-symbol-token (package name))
                         (:copier nil))
  "A symbol as read from an entry file, before it is looked up: the
names of its package and of the symbol."
  (package "" :type string :read-only t)
  (name "" :type string :read-only t))

(defun delimiter-p (character)
  "True when CHARACTER ends a token of the data syntax."
  (or (member character '(#\Space #\Newline #\Tab #\Return #\Page))
      (find character "()\";")))

(defun parse-number (token)
  "The number the string TOKEN denotes in the data syntax, or NIL."
  (flet ((digits-p (start end)
           (and (< start end)
                (loop for index from start below end
                      always (digit-char-p (char token index))))))
    (let* ((length (length token))
           (start (if (and (plusp length) (find (char token 0) "+-")) 1 0))
           (slash (position #\/ token))
           (marker (position-if (lambda (c) (find c "esfdlESFDL")) token))
           (mantissa-end (or marker length))
           (dot (position #\. token :end mantissa-end)))
      (cond ((digits-p start length)
             (parse-integer token))
            ((and slash (digits-p start slash) (digits-p (1+ slash) length))
             (let ((denominator (parse-integer token :start (1+ slash))))
               (and (plusp denominator)
                    (/ (parse-integer token :end slash) denominator))))
            ((and (or dot marker)
                  (if dot
                      (and (or (= dot start) (digits-p start dot))
                           (digits-p (1+ dot) mantissa-end))
                      (digits-p start mantissa-end))
                  (or (null marker)
                      (digits-p (if (and (< (1+ marker) length)
                                         (find (char token (1+ marker)) "+-"))
                                    (+ 2 marker)
                                    (1+ marker))
                                length)))
             ;; The token is a float in the standard syntax and nothing
             ;; else, so the standard reader can be trusted with it.
             (with-standard-io-syntax
               (let ((*read-eval* nil))
                 (handler-case (values (read-from-string token))
                   (error () nil)))))
            (t nil)))))

(defun parse-symbol (name colons escaped)
  "The object for a symbol token.  NAME holds its characters with the
unescaped ones in upper case, COLONS the positions of its unescaped
colons, and ESCAPED is true when part of it was escaped."
  (cond ((null colons)
         (cond ((and (not escaped) (string= name "NIL")) nil)
               ((and (not escaped) (string= name "T")) t)
               ((and (not escaped) (parse-special-float name)))
               (t (data-syntax-error "The symbol ~A has no package." name))))
        ((eql 0 (first colons))
         (if (rest colons)
             (data-syntax-error "~A is not a symbol." name)
             (make-symbol-token "KEYWORD" (subseq name 1))))
        ((or (null (rest colons))
             (and (null (cddr colons))
                  (= (second colons) (1+ (first colons)))))
         (make-symbol-token (subseq name 0 (first colons))
                            (subseq name (1+ (car (last colons))))))
        (t (data-syntax-error "~A is not a symbol." name))))

(defun read-data (text start)
  "Read one form in the data syntax from the string TEXT at START.
Return three values: the form, with a `symbol-token` in the place of
every symbol but NIL and T; the position after it; and the position at
which it starts.  The form is :EOF when only blanks and comments are
left."
  (let ((position start)
        (end (length text)))
    (labels ((peek ()
               (and (< position end) (char text position)))
             (next ()
               (if (< position end)
                   (prog1 (char text position) (incf position))
                   (data-syntax-error "The text ends inside a form.")))
             (skip-blanks ()
               (loop
                 (let ((character (peek)))
                   (cond ((null character) (return))
                         ((char= character #\;)
                          (setf position (or (position #\Newline text
                                                       :start position)
                                             end)))
                         ((delimiter-p character)
                          (if (find character "()\"")
                              (return)
                              (incf position)))
                         (t (return))))))
             (read-string ()
               (with-output-to-string (out)
                 (loop
                   (let ((character (next)))
                     (case character
                       (#\" (return))
                       (#\\ (write-char (next) out))
                       (t (write-char character out)))))))
             (read-character ()
               (let ((token (with-output-to-string (out)
                              (write-char (next) out)
                              (loop while (and (peek)
                                               (not (delimiter-p (peek))))
                                    do (write-char (next) out)))))
                 (cond ((= 1 (length token)) (char token 0))
                       ((and (char-equal #\u (char token 0))
                             (every (lambda (c) (digit-char-p c 16))
                                    (subseq token 1))
                             (< (parse-integer token :start 1 :radix 16)
                                char-code-limit))
                        (code-char (parse-integer token :start 1 :radix 16)))
                       (t (data-syntax-error "#\\~A is not a character."
                                             token)))))
             (read-token ()
               (let ((name (make-array 16 :element-type 'character
                                          :adjustable t :fill-pointer 0))
                     (colons '())
                     (escaped nil)
                     (bars nil))
                 (loop
                   (let ((character (peek)))
                     (cond ((null character)
                            (when bars
                              (data-syntax-error
                               "The text ends inside a symbol."))
                            (return))
                           (bars
                            (incf position)
                            (case character
                              (#\| (setf bars nil))
                              (#\\ (vector-push-extend (next) name))
                              (t (vector-push-extend character name))))
                           ((delimiter-p character) (return))
                           ((char= character #\|)
                            (incf position)
                            (setf bars t escaped t))
                           ((char= character #\\)
                            (incf position)
                            (setf escaped t)
                            (vector-push-extend (next) name))
                           (t
                            (incf position)
                            (when (char= character #\:)
                              (push (length name) colons))
                            (vector-push-extend (char-upcase character)
                                                name)))))
                 (let ((name (coerce name 'simple-string)))
                   (cond ((and (not escaped) (string= name "."))
                          '%dot)
                         ((and (not escaped) (null colons)
                               (parse-number name)))
                         (t (parse-symbol name (reverse colons) escaped))))))
             (read-complex ()
               (unless (eql (peek) #\()
                 (data-syntax-error "A list of two numbers follows #c."))
               (incf position)
               (let ((parts (read-list nil)))
                 (unless (and (alexandria:proper-list-p parts)
                              (= 2 (length parts))
                              (every #'realp parts))
                   (data-syntax-error "A list of two real numbers follows ~
                                       #c."))
                 (complex (first parts) (second parts))))
             (read-bit-vector ()
               (let ((bits (loop while (and (peek) (not (delimiter-p (peek))))
                                 collect (case (next)
                                           (#\0 0)
                                           (#\1 1)
                                           (t (data-syntax-error
                                               "Only 0 and 1 are the bits ~
                                                of a bit vector."))))))
                 (make-array (length bits) :element-type 'bit
                                           :initial-contents bits)))
             (read-list (vector)
               (let ((items '()) (tail nil))
                 (loop
                   (skip-blanks)
                   (when (eql (peek) #\))
                     (incf position)
                     (return))
                   (let ((item (read-form)))
                     (cond ((not (eq item '%dot))
                            (push item items))
                           ((or vector (null items))
                            (data-syntax-error "A dot is out of place."))
                           (t
                            (setf tail (read-form))
                            (skip-blanks)
                            (unless (eql (next) #\))
                              (data-syntax-error
                               "More than one form follows a dot."))
                            (return)))))
                 (if vector
                     (coerce (nreverse items) 'simple-vector)
                     (nreconc items tail))))
             (read-form ()
               (skip-blanks)
               (let ((character (peek)))
                 (case character
                   ((nil) (data-syntax-error "The text ends inside a form."))
                   (#\( (incf position) (read-list nil))
                   (#\) (data-syntax-error "A closing parenthesis is out ~
                                            of place."))
                   (#\" (incf position) (read-string))
                   (#\# (incf position)
                    (case (next)
                      (#\( (read-list t))
                      (#\\ (read-character))
                      (#\* (read-bit-vector))
                      ((#\c #\C) (read-complex))
                      (t (data-syntax-error
                          "Only #(, #\\, #* and #c are understood after ~
                           a #."))))
                   (t (read-token))))))
      (skip-blanks)
      (if (null (peek))
          (values :eof end end)
          (let* ((form-start position)
                 (form (read-form)))
            (when (eq form '%dot)
              (data-syntax-error "A dot is out of place."))
            (values form position form-start))))))

(defun resolve-data (form)
  "FORM as `read-data` returned it, with every `symbol-token` replaced
by the symbol it names.  Signals a `data-syntax-error` for a symbol or a
package that does not exist; nothing is interned."
  (typecase form
    (symbol-token
     (let ((package (find-package (symbol-token-package form))))
       (multiple-value-bind (symbol found)
           (if package
               (find-symbol (symbol-token-name form) package)
               (values nil nil))
         (unless found
           (data-syntax-error "the loaded code (the symbol ~A::~A does ~
                               not exist)"
                              (symbol-token-package form)
                              (symbol-token-name form)))
         symbol)))
    (cons (cons (resolve-data (car form)) (resolve-data (cdr form))))
    ((or string bit-vector) form)
    (vector (map 'simple-vector #'resolve-data form))
    (t form)))

;;; Files

(defun database-active-p (property mode)
  "True when runs of PROPERTY use the database under MODE.  A property
without a name, or with a name that has no home package, has no
entries."
  (let ((name (property-name property)))
    (and name
         (symbol-package name)
         (member mode '(:read-write :read-only))
         t)))

(defun escape-file-name (string)
  "STRING with every character that is unsafe in a file name escaped.
Upper-case letters and digits become lower-case letters and digits;
everything else becomes its code in hexadecimal between underscores."
  (with-output-to-string (out)
    (loop for character across string
          do (cond ((or (char<= #\A character #\Z)
                        (char<= #\0 character #\9))
                    (write-char (char-downcase character) out))
                   ((member character '(#\- #\.))
                    (write-char character out))
                   (t (format out "_~X_" (char-code character)))))))

(defun database-file (property type)
  "The file of PROPERTY in the database with the extension TYPE."
  (let ((name (property-name property)))
    (merge-pathnames
     (make-pathname
      :name (format nil "~A__~A"
                    (escape-file-name (package-name (symbol-package name)))
                    (escape-file-name (symbol-name name)))
      :type type)
     (merge-pathnames *database-directory*))))

(defun property-identifier (property)
  "The package and name of PROPERTY as one string."
  (let ((name (property-name property)))
    (format nil "~A::~A" (package-name (symbol-package name))
            (symbol-name name))))

(defun write-entry (entry stream)
  "Write ENTRY to STREAM.  An entry that could not be rebuilt is written
back as the text it was read from, so that nothing of it is lost."
  (cond ((entry-problem entry)
         (write-string (entry-text entry) stream)
         (terpri stream))
        (t
         (format stream "(:entry :case-seed ~D :size ~D"
                 (entry-case-seed entry) (entry-size entry))
         (loop for (key value) on (entry-plist entry) by #'cddr
               do (format stream "~% ")
                  (write-data key stream)
                  (write-char #\Space stream)
                  (write-data value stream))
         (format stream ")~%"))))

(defun entries-text (property entries)
  "The text of the entry file of PROPERTY that holds ENTRIES."
  (with-output-to-string (out)
    (format out ";;; test-check regression cases.  Each entry is replayed ~
                 by every run of the~%;;; property; remove one with ~
                 tc:forget or tc:recheck :prune t.~%")
    (write-data (list :format +database-format+
                      :property (property-identifier property))
                out)
    (terpri out)
    (dolist (entry entries)
      (write-entry entry out))))

(defun tree-getf (tree key)
  "The value after the keyword named KEY in the unresolved property
list TREE, or NIL."
  (loop for (name value) on tree by #'cddr
        when (and (symbol-token-p name)
                  (string= "KEYWORD" (symbol-token-package name))
                  (string= key (symbol-token-name name)))
          return value))

(defun parse-entry (tree text)
  "The entry that the form TREE holds, which `read-data` read from
TEXT.  An entry that names a symbol which does not exist keeps its case
seed, its size and its text, and says what the problem is."
  (handler-case
      (destructuring-bind (marker &key case-seed size signature choices
                                    values pins secondary)
          (resolve-data tree)
        (let ((entry (make-entry
                      :signature signature :case-seed case-seed :size size
                      :choices choices :values values :pins pins
                      :secondary (and secondary t))))
          (unless (and (eq marker :entry) (entry-well-formed-p entry))
            (data-syntax-error "the entry format"))
          entry))
    (error (condition)
      (make-entry :case-seed (tree-getf (rest tree) "CASE-SEED")
                  :size (tree-getf (rest tree) "SIZE")
                  :problem (if (typep condition 'data-syntax-error)
                               (princ-to-string condition)
                               "the entry format")
                  :text text))))

(defun parse-entries (text property)
  "The entries in TEXT, the contents of the entry file of PROPERTY.
Signals a `data-syntax-error` when TEXT is not an entry file this version
can read."
  (multiple-value-bind (header position) (read-data text 0)
    (let ((plist (and (consp header)
                      (handler-case (resolve-data header)
                        (data-syntax-error () nil)))))
      (unless (and (alexandria:proper-list-p plist)
                   (evenp (length plist))
                   (integerp (getf plist :format)))
        (data-syntax-error "The file does not start with a format header."))
      (unless (= +database-format+ (getf plist :format))
        (data-syntax-error "The file has the format version ~D; this ~
                            version of test-check reads version ~D."
                           (getf plist :format) +database-format+))
      (unless (equal (property-identifier property) (getf plist :property))
        (data-syntax-error "The file holds the cases of ~A."
                           (getf plist :property))))
    (let ((entries '()))
      (loop
        (multiple-value-bind (tree end start) (read-data text position)
          (when (eq tree :eof)
            (return (nreverse entries)))
          (unless (alexandria:proper-list-p tree)
            (data-syntax-error "The file holds something that is no entry."))
          (push (parse-entry tree (subseq text start end)) entries)
          (setf position end))))))

(defun read-entries (property)
  "Return the saved entries of PROPERTY, oldest first, and NIL; or NIL
and a string that says why the entry file cannot be used.  In that case
the file must be left as it is."
  (let ((pathname (database-file property "sexp")))
    (if (not (probe-file pathname))
        (values '() nil)
        (handler-case
            (values (parse-entries
                     (alexandria:read-file-into-string
                      pathname :external-format :utf-8)
                     property)
                    nil)
          (error (condition)
            (values '()
                    (format nil "The file ~A of saved cases cannot be ~
                                 read and is left as it is: ~A"
                            (file-namestring pathname)
                            (remove #\Newline
                                    (princ-to-string condition)))))))))

(defun write-text-file (pathname text)
  "Replace the contents of the file PATHNAME by TEXT.  The text goes to
a temporary file beside it that is then renamed, so that a reader never
sees half a file and an interrupted write loses nothing."
  (let ((temporary (make-pathname :type (format nil "~A-tmp"
                                                (pathname-type pathname))
                                  :defaults pathname)))
    (with-open-file (out temporary :direction :output :if-exists :supersede
                                   :external-format :utf-8)
      (write-string text out))
    (replace-file temporary pathname)))

(defun ensure-database-directory ()
  "Create the database directory, and in it a .gitignore that keeps the
report files out of version control."
  (let* ((directory (merge-pathnames *database-directory*))
         (ignore (merge-pathnames ".gitignore" directory)))
    (ensure-directories-exist directory)
    (unless (probe-file ignore)
      ;; Another process may create the file meanwhile; that is as good.
      (with-open-file (out ignore :direction :output :if-exists nil
                                  :external-format :utf-8)
        (when out
          (format out "*.report~%"))))))

(defun save-entries (property entries)
  "Write ENTRIES as the entry file of PROPERTY, dropping the oldest
beyond `*database-max-entries*`.  The file is deleted when no entry is
left."
  (let ((pathname (database-file property "sexp"))
        (entries (last entries *database-max-entries*)))
    (cond (entries
           (ensure-database-directory)
           (write-text-file pathname (entries-text property entries)))
          ((probe-file pathname)
           (delete-file pathname)))))

(defun save-report (property text)
  "Replace the report file of PROPERTY by TEXT.  The file is there to be
read; nothing is replayed from it."
  (ensure-database-directory)
  (write-text-file (database-file property "report") text))

(defun delete-report (property)
  "Remove the report file of PROPERTY, if there is one."
  (let ((pathname (database-file property "report")))
    (when (probe-file pathname)
      (delete-file pathname))))

(defun saved-report (property)
  "The text of the report file of PROPERTY, or NIL."
  (let ((pathname (database-file property "report")))
    (when (probe-file pathname)
      (alexandria:read-file-into-string pathname :external-format :utf-8))))

(defun forget (property)
  "Remove every saved entry of PROPERTY, a property or its name, from
the failure database, with its report file.  Return true when there was
something to remove."
  (let* ((property (if (property-p property)
                       property
                       (find-property property)))
         (removed nil))
    (when (database-active-p property :read-write)
      (dolist (type '("sexp" "report"))
        (let ((pathname (database-file property type)))
          (when (probe-file pathname)
            (delete-file pathname)
            (setf removed t)))))
    removed))

;;; Replaying entries

(defstruct (outcome (:copier nil))
  "What replaying one entry showed.

STATUS is :FAILS (the entry fails as saved), :CHANGED (it fails with
another signature), :PASSES, :DID-NOT-REPRODUCE (a nondeterministic or
timeout entry passed every repetition), :STALE (the entry can no longer
be rebuilt, and the case from its seed passes) or :STALE-FAILS (it can no
longer be rebuilt, and the case from its seed fails).  FAILURE is the
failure of a failing replay.  REASON completes \"saved case no longer
matches ...\" for a stale entry.  REGENERATED is true when the entry held
no case and was run from its seed."
  (entry nil :type entry :read-only t)
  (status nil :type keyword :read-only t)
  (failure nil :read-only t)
  (reason nil :read-only t)
  (regenerated nil :read-only t))

(defun entry-test-case (entry)
  "The test case ENTRY saved, with its pinned values still unloaded."
  (make-test-case
   (coerce (entry-choices entry) 'choices)
   (map 'simple-vector
        (lambda (pin) (make-unloaded-pin-entry (first pin) (second pin)))
        (entry-pins entry))))

(defun entry-values-match-p (entry run size)
  "True when the values of the case RUN has just replayed at SIZE print
as ENTRY saved them.  The values are generated once more for this, as
they are for an entry, because the body may have changed the ones it was
given."
  (let ((saved (entry-values entry))
        (values (or (generated-values (run-property run) size
                                      (source-test-case (run-source run)))
                    (run-values run))))
    (and (= (length saved) (length values))
         (loop for text in saved
               for value across values
               always (or (null text)
                          (equal text (value-text value)))))))

(defun entry-well-formed-p (entry)
  "True when ENTRY has the shape `case-entry` writes."
  (flet ((list-of (predicate object)
           (and (alexandria:proper-list-p object) (every predicate object))))
    (and (typep (entry-case-seed entry) 'u64)
         (typep (entry-size entry) 'size)
         (consp (entry-signature entry))
         (keywordp (first (entry-signature entry)))
         (plain-data-p (entry-signature entry))
         (or (and (eq :unsaved (entry-choices entry))
                  (eq :unsaved (entry-values entry))
                  (eq :unsaved (entry-pins entry)))
             (and (list-of (lambda (choice) (typep choice 'u64))
                           (entry-choices entry))
                  (list-of (lambda (value)
                             (typep value '(or null string
                                            (cons (eql :hash)
                                             (cons integer null)))))
                           (entry-values entry))
                  (list-of (lambda (pin)
                             (and (alexandria:proper-list-p pin)
                                  (= 2 (length pin))
                                  (plain-data-p pin)))
                           (entry-pins entry)))))))

(defun replay-entry (run entry investigate &key (repeat 1))
  "Replay ENTRY in RUN and return an `outcome`.  INVESTIGATE is a
function of the size that turns the case RUN has just failed into a
failure object, shrinking it.  A nondeterministic or timeout entry that
passes is replayed until it fails, at most REPEAT times in all."
  (let ((size (entry-size entry)))
    (labels ((outcome (status &rest arguments)
               (apply #'make-outcome :entry entry :status status arguments))
             (from-seed ()
               (start-case-from-seed run (entry-case-seed entry))
               (run-case run size))
             (stale (reason)
               ;; The seed of a secondary failure's entry is that of
               ;; another failure's case, so it is no substitute.
               (if (and (not (entry-secondary entry))
                        (eq :fail (from-seed)))
                   (outcome :stale-fails :reason reason
                                         :failure (funcall investigate size))
                   (outcome :stale :reason reason)))
             (replay ()
               (setf (run-case-seed run) (entry-case-seed entry))
               (replay-case run size (entry-test-case entry)))
             (verdict (status)
               ;; STATUS is the status of a replay that is not stale.
               (cond ((eq status :pass) nil)
                     ((equal (entry-signature entry)
                             (observation-signature (run-observation run)))
                      (outcome :fails :failure (funcall investigate size)))
                     (t (outcome :changed
                                 :failure (funcall investigate size))))))
      (cond ((entry-problem entry)
             (if (and (typep (entry-case-seed entry) 'u64)
                      (typep (entry-size entry) 'size))
                 (stale (entry-problem entry))
                 (outcome :stale :reason (entry-problem entry))))
            ((eq :unsaved (entry-choices entry))
             (if (eq :fail (from-seed))
                 (outcome (if (equal (entry-signature entry)
                                     (observation-signature
                                      (run-observation run)))
                              :fails
                              :changed)
                          :regenerated t
                          :failure (funcall investigate size))
                 (outcome :passes :regenerated t)))
            (t
             (let* ((status (replay))
                    (condition (observation-condition (run-observation run))))
               (cond ((typep condition 'stale-entry)
                      (stale (stale-entry-reason condition)))
                     ((or (eq status :reject)
                          (not (entry-values-match-p entry run size)))
                      (stale "the generators"))
                     ((verdict status))
                     ((and (run-deterministic run)
                           (not (eq :timeout (signature-class
                                              (entry-signature entry)))))
                      (outcome :passes))
                     (t
                      (or (loop repeat (1- repeat)
                                thereis (verdict (replay)))
                          (outcome :did-not-reproduce))))))))))

(defun merge-entries (entries outcomes new-failures)
  "The entries to save after a run: ENTRIES with each one that failed
on replay updated in place from its outcome in OUTCOMES, then the entries
of NEW-FAILURES, the failures of newly generated cases.  A secondary
failure is added only when no entry has its signature."
  (let ((result
          (loop for entry in entries
                for outcome = (find entry outcomes :key #'outcome-entry)
                collect (or (and outcome
                                 (outcome-failure outcome)
                                 (failure-main-entry (outcome-failure outcome)))
                            entry))))
    (flet ((add (entry test)
             (unless (find-if (lambda (held) (funcall test held entry)) result)
               (setf result (append result (list entry)))))
           (same-signature-p (a b)
             (equal (entry-signature a) (entry-signature b))))
      (dolist (failure (append (remove nil (mapcar #'outcome-failure outcomes))
                               new-failures))
        (when (member failure new-failures)
          (alexandria:when-let ((entry (failure-main-entry failure)))
            (add entry #'entry-equal)))
        (dolist (entry (failure-secondary-entries failure))
          (add entry #'same-signature-p))))
    result))

(defun entries-changed-p (old new)
  "True when the entry lists OLD and NEW would be written differently."
  (not (and (= (length old) (length new))
            (every #'entry-equal old new))))
