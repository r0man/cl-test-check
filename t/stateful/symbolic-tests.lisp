;;;; symbolic-tests.lisp --- PLAN 5.2, the data forms of 5.4, the hash of 5.6

(in-package #:test.check.stateful.tests)

(defun v (id) (st:make-var id))

(defun env (&rest ids-and-values)
  (let ((environment (st:make-environment)))
    (loop for (id value) on ids-and-values by #'cddr
          do (st:environment-bind environment id value))
    environment))

;;; Variables and symbolic calls

(define-test variables
  (true (st:var-p (v 3)))
  (is eql 3 (st:var-id (v 3)))
  (is string= "#<var 3>" (string-downcase (princ-to-string (v 3))))
  (true (st:state-equal (v 3) (v 3)))
  (false (st:state-equal (v 3) (v 4)))
  (false (st:state-equal (v 3) 3))
  (true (st:state-equal (list 1 (v 3)) (list 1 (v 3)))))

(define-test symbolic-calls
  (let ((call (st:call 'car (v 1))))
    (true (st:symbolic-call-p call))
    (is eq 'car (st:symbolic-call-function call))
    (is equalp (list (v 1)) (st:symbolic-call-arguments call))
    (true (st:state-equal call (st:call 'car (v 1))))
    (false (st:state-equal call (st:call 'cdr (v 1))))
    (false (st:state-equal call (st:call 'car (v 2)))))
  (true (st:symbolic-p (v 1)))
  (true (st:symbolic-p (st:call 'car 1)))
  (false (st:symbolic-p (list (v 1))))
  (false (st:symbolic-p 1))
  ;; Functions are named by symbol, never by function object.
  (true (signals-specification-error
         :invalid-call (lambda () (st:call #'car (v 1)))))
  (true (signals-specification-error
         :invalid-call (lambda () (st:call nil)))))

;;; Identity

(define-test variables-are-interned
  ;; A model may look a variable up with MEMBER or in an EQL table.
  (is eq (v 3) (v 3))
  (isnt eq (v 3) (v 4))
  (is eq (v 3) (st:load-data-form (st:data-form (v 3))))
  (true (member (v 3) (list (v 1) (v 3))))
  (is equal (list (v 1)) (remove (v 3) (list (v 1) (v 3))))
  (is eq (v 123456789) (v 123456789))
  (fail (st:make-var -1) type-error)
  ;; From several threads, too.
  (let* ((id 987654)
         (threads (loop repeat 4
                        collect (bt:make-thread
                                 (lambda ()
                                   (loop repeat 200
                                         collect (st:make-var id))))))
         (vars (mapcan #'bt:join-thread threads)))
    (true (every (lambda (var) (eq var (first vars))) vars))))

(define-test symbolic-calls-are-interned
  (let ((call (st:call 'car (v 1))))
    (is eq call (st:call 'car (v 1)))
    (isnt eq call (st:call 'cdr (v 1)))
    (isnt eq call (st:call 'car (v 2)))
    (isnt eq call (st:call 'car (v 1) (v 1)))
    ;; Nested calls, and literal arguments that are EQUAL.
    (is eq (st:call 'f call 1 "text" '(a (b)) #\c)
        (st:call 'f (st:call 'car (v 1)) 1 (copy-seq "text")
                 (list 'a (list 'b)) #\c))
    (isnt eq (st:call 'f (v 1) "text") (st:call 'f (v 1) "TEXT"))
    (isnt eq (st:call 'f (v 1) 1) (st:call 'f (v 1) 1.0))
    ;; A call that was saved and loaded is the call it was.
    (is eq call (st:load-data-form (st:data-form call)))
    (let ((nested (st:call 'f call (list 1 (v 2)))))
      (is eq nested (st:load-data-form (st:data-form nested))))
    ;; So a model can keep calls in a list and find them again.
    (let ((ids (list (st:call 'car (v 1)) (st:call 'car (v 2)))))
      (true (member (st:call 'car (v 2)) ids))
      (is equal (list call) (remove (st:call 'car (v 2)) ids)))
    ;; The argument list a call was made from is not the one it keeps.
    (let* ((arguments (list (v 1) 2))
           (made (apply #'st:call 'g arguments)))
      (setf (second arguments) 3)
      (is equal (list (v 1) 2) (st:symbolic-call-arguments made))
      (is eq made (st:call 'g (v 1) 2)))
    ;; A call with a vector or another object among its arguments is a
    ;; new object every time; such calls are equal as states all the same.
    (let ((table (make-hash-table)))
      (isnt eq (st:call 'f (v 1) (vector 1)) (st:call 'f (v 1) (vector 1)))
      (isnt eq (st:call 'f (v 1) table) (st:call 'f (v 1) table))
      (true (st:state-equal (st:call 'f (v 1) (vector 1))
                            (st:call 'f (v 1) (vector 1)))))))

(define-test calls-on-real-values-are-not-kept
  ;; At execution ST:NEXT-STATE makes its calls on real results.  Those
  ;; need no identity, and the table of calls must not keep them, or it
  ;; would keep every result of the system under test alive.
  (let ((before (hash-table-count st::*interned-calls*))
        (result (make-instance 'counter)))
    (dotimes (i 100)
      (st:call 'f result)
      (st:call 'f i)
      (st:call 'f (list i "a real result"))
      (st:call 'f))
    (is eql before (hash-table-count st::*interned-calls*))
    (isnt eq (st:call 'f 1) (st:call 'f 1))
    (true (st:state-equal (st:call 'f 1) (st:call 'f 1)))
    ;; A call on a variable is kept once.
    (dotimes (i 100)
      (st:call 'calls-on-real-values-are-not-kept (v 1)))
    (is eql (1+ before) (hash-table-count st::*interned-calls*))))

;;; Environments

(define-test environments
  (let ((environment (st:make-environment)))
    (is equal '(nil nil)
        (multiple-value-list (st:environment-lookup environment (v 1))))
    (false (st:environment-bound-p environment 1))
    (is eq :a (st:environment-bind environment (v 1) :a))
    (st:environment-bind environment 2 nil)
    (is equal '(:a t)
        (multiple-value-list (st:environment-lookup environment 1)))
    (is equal '(nil t)
        (multiple-value-list (st:environment-lookup environment (v 2))))
    (is equal '((1 . :a) (2 . nil)) (st:environment-bindings environment))))

(define-test child-environments
  (let* ((parent (env 1 :a))
         (child (st:make-environment :parent parent)))
    (is eq parent (st:environment-parent child))
    (st:environment-bind child 2 :b)
    (is eq :a (st:environment-lookup child 1))
    (is eq :b (st:environment-lookup child 2))
    ;; The parent is never written to.
    (false (st:environment-bound-p parent 2))
    (is equal '((1 . :a) (2 . :b)) (st:environment-bindings child))
    (is equal '((1 . :a)) (st:environment-bindings parent))))

;;; RESOLVE

(define-test resolve-leaves
  (let ((environment (env 1 :one 2 "two")))
    (is eq :one (st:resolve (v 1) environment))
    (is eql 5 (st:resolve 5 environment))
    (let ((string "text"))
      (is eq string (st:resolve string environment)))
    (true (signals-specification-error
           :unbound-variable (lambda () (st:resolve (v 9) environment))))))

(define-test resolve-descends-and-copies
  (let* ((environment (env 1 :one 2 :two))
         (var (v 1))
         (inner (list var 0))
         (list (list 1 inner (vector 2 (v 2)) "s"))
         (resolved (st:resolve list environment)))
    (is equalp '(1 (:one 0) #(2 :two) "s") resolved)
    ;; Nothing was mutated.
    (is eq var (first inner))
    (is eq inner (second list))
    (true (st:var-p (aref (third list) 1)))
    ;; What holds nothing symbolic is returned as it is.
    (let ((plain (list 1 (list 2 3) (vector 4) "s")))
      (is eq plain (st:resolve plain environment))
      (is eq (third plain) (third (st:resolve plain environment))))
    ;; Dotted lists.
    (is equal '(1 . :one) (st:resolve (cons 1 (v 1)) environment))
    (is equal '(:one 2 . 3) (st:resolve (list* (v 1) 2 3) environment))
    (let ((dotted (list* 1 2 3)))
      (is eq dotted (st:resolve dotted environment)))))

(define-test resolve-hash-tables
  (let* ((environment (env 1 :one))
         (table (table 'equal "k" (v 1) :plain 2))
         (resolved (st:resolve table environment)))
    (isnt eq table resolved)
    (is eq 'equal (hash-table-test resolved))
    (is eq :one (gethash "k" resolved))
    (is eql 2 (gethash :plain resolved))
    (true (st:var-p (gethash "k" table)))
    (let ((plain (table 'eql 1 2)))
      (is eq plain (st:resolve plain environment)))))

(define-test resolve-commands-and-states
  (let* ((environment (env 1 :queue))
         (command (st:make-command 'q-put (list :q (v 1) :x 5)))
         (resolved (st:resolve command environment)))
    (isnt eq command resolved)
    (of-type q-put resolved)
    (is equal '(:q :queue :x 5) (st:command-arguments resolved))
    (true (st:var-p (arg-q command)))
    (let ((plain (st:make-command 'q-put '(:q 1 :x 5))))
      (is eq plain (st:resolve plain environment))))
  (let* ((environment (env 1 :queue))
         (state (st:update (make-instance 'queue)
                           :ptr (v 1) :items (list 1 2)))
         (resolved (st:resolve state environment)))
    (isnt eq state resolved)
    (is eq :queue (queue-ptr resolved))
    (is eq (queue-items state) (queue-items resolved))
    (true (st:var-p (queue-ptr state)))
    (let ((plain (make-instance 'queue)))
      (is eq plain (st:resolve plain environment)))))

(defvar *calls* 0)

(defclass token () ((of :initarg :of :reader token-of)))

(defun make-token (of)
  (incf *calls*)
  (make-instance 'token :of of))

(define-test resolve-symbolic-calls
  (let ((environment (env 1 '(10 20))))
    (is eql 10 (st:resolve (st:call 'first (v 1)) environment))
    (is eql 30 (st:resolve (st:call '+ (st:call 'first (v 1))
                                    (st:call 'second (v 1)))
                           environment))
    (true (signals-specification-error
           :undefined-function
           (lambda () (st:resolve (st:call 'no-such-function-anywhere 1)
                                  environment))))))

(define-test resolve-memoises-symbolic-calls
  ;; A call that returns a fresh instance resolves to the same object every
  ;; time, so the symbolic and the dynamic state hold the same object.
  (let* ((*calls* 0)
         (environment (env 1 "user"))
         (first (st:resolve (st:call 'make-token (v 1)) environment))
         (second (st:resolve (list (st:call 'make-token (v 1))) environment)))
    (of-type token first)
    (is eq first (car second))
    (is eql 1 *calls*)
    ;; Keyed on the resolved arguments under EQUAL: another variable with
    ;; an EQUAL value is the same call.
    (st:environment-bind environment 2 (copy-seq "user"))
    (is eq first (st:resolve (st:call 'make-token (v 2)) environment))
    (st:environment-bind environment 3 "other")
    (isnt eq first (st:resolve (st:call 'make-token (v 3)) environment))
    (is eql 2 *calls*)
    ;; Memoised for one execution only.
    (isnt eq first (st:resolve (st:call 'make-token (v 1)) (env 1 "user")))
    (is eql 3 *calls*)))

(define-test memoised-calls-and-child-environments
  ;; One execution, one table of calls: a child shares its parent's.
  (let* ((*calls* 0)
         (parent (env 1 "user"))
         (in-parent (st:resolve (st:call 'make-token (v 1)) parent))
         (child (st:make-environment :parent parent))
         (sibling (st:make-environment :parent parent)))
    (is eq in-parent (st:resolve (st:call 'make-token (v 1)) child))
    ;; Two workers that make the same call get the same object.
    (let ((in-child (st:resolve (st:call 'make-token "shared") child)))
      (is eq in-child (st:resolve (st:call 'make-token "shared") sibling))
      (is eq in-child (st:resolve (st:call 'make-token "shared") parent)))
    (is eql 2 *calls*)
    ;; Bindings stay a child's own until they are absorbed.
    (st:environment-bind child 2 "worker")
    (false (st:environment-bound-p sibling 2))
    (let ((joined (st:make-environment :parent parent)))
      (is eq joined (st:environment-absorb joined child))
      (is equal "worker" (st:environment-lookup joined 2)))
    ;; Absorbing an unrelated environment brings its calls along.
    (let* ((other (env 5 "other"))
           (in-other (st:resolve (st:call 'make-token (v 5)) other))
           (joined (st:make-environment :parent parent)))
      (st:environment-absorb joined other)
      (is eq in-other (st:resolve (st:call 'make-token "other") joined))
      ;; A call both had already keeps the object of the absorbing side.
      (st:resolve (st:call 'make-token "user") other)
      (st:environment-absorb joined other)
      (is eq in-parent (st:resolve (st:call 'make-token "user") joined)))))

(defun make-fresh-token (of)
  (sleep 0.001)
  (make-instance 'token :of of))

(define-test symbolic-calls-are-made-once-across-threads
  (let* ((parent (env 1 "user"))
         (start nil)
         (workers
           (loop repeat 4
                 collect (bt:make-thread
                          (lambda ()
                            (let ((child (st:make-environment
                                          :parent parent)))
                              ;; The call in the loop makes the thread
                              ;; read START again: a compiler may read a
                              ;; variable that an empty loop does not
                              ;; change once only, as ECL's does.
                              (loop until start do (bt:thread-yield))
                              (st:resolve (st:call 'make-fresh-token (v 1))
                                          child))))))
         (tokens (progn (setf start t)
                        (mapcar #'bt:join-thread workers))))
    (of-type token (first tokens))
    (true (every (lambda (token) (eq token (first tokens))) tokens))))

(defstruct pair left right)

(defmethod st:resolve ((value pair) environment)
  (let ((left (st:resolve (pair-left value) environment))
        (right (st:resolve (pair-right value) environment)))
    (if (and (eq left (pair-left value)) (eq right (pair-right value)))
        value
        (make-pair :left left :right right))))

(define-test resolve-is-extensible
  (let ((resolved (st:resolve (list (make-pair :left (v 1) :right 2))
                              (env 1 :one))))
    (is eq :one (pair-left (first resolved))))
  ;; The variable queries follow the extension.
  (is equal '(1 4) (st:variables-of (make-pair :left (v 4) :right (v 1)))))

;;; Variable queries

(define-test variables-of
  (is equal '() (st:variables-of 5))
  (is equal '(2) (st:variables-of (v 2)))
  (is equal '(1 2 3 7)
      (st:variables-of (list (v 3) (vector (v 1) (list (v 3)))
                             (table 'eql :k (v 2))
                             (st:call 'f (st:call 'g (v 7))))))
  (is equal '(1 2)
      (st:variables-of (st:make-command 'q-put (list :q (v 2) :x (v 1)))))
  (is equal '(4) (st:variables-of (make-test-step 9 'q-get :q (v 4))))
  (is equal '(5)
      (st:variables-of (st:update (make-instance 'queue) :ptr (v 5))))
  ;; Collecting makes no call and needs no environment.
  (let ((*calls* 0))
    (is equal '(1) (st:variables-of (st:call 'make-token (v 1))))
    (is eql 0 *calls*)))

(define-test unbound-variables
  (let ((command (st:make-command 'q-put (list :q (v 2) :x (v 5)))))
    (is equal '(5) (st:unbound-variables command '(1 2)))
    (is equal '(2 5) (st:unbound-variables command '()))
    (is equal '(5) (st:unbound-variables command (env 2 :q)))
    (is equal '(2) (st:unbound-variables command #'oddp))
    (is equal '(2) (st:unbound-variables command (table 'eql 5 nil)))
    (true (st:uses-unbound-variable-p command '(2)))
    (false (st:uses-unbound-variable-p command '(2 5)))
    (false (st:uses-unbound-variable-p (st:make-command 'take '()) '()))))

;;; Signalled results

(define-test signalled
  (let* ((condition (make-condition 'simple-error :format-control "no"))
         (signalled (st:make-signalled :condition condition)))
    (true (st:signalled-p signalled))
    (false (st:signalled-p 42))
    (false (st:signalled-p nil))
    (is eq condition (st:signalled-condition signalled))
    (is eq 'simple-error (st:signalled-type signalled))
    (is eq signalled (st:resolve signalled (env)))
    (true (st:state-equal signalled (st:make-signalled :condition condition))))
  (let ((answer (st:make-signalled :type 'file-error)))
    (is eq 'file-error (st:signalled-type answer))
    (is eql nil (st:signalled-condition answer))
    (true (st:state-equal answer (st:make-signalled :type 'file-error)))
    (false (st:state-equal answer (st:make-signalled :type 'type-error)))))

(define-test signalled-refuses-symbolic-values
  ;; They do not return false on a result that is not known yet (D16).
  (dolist (reader (list #'st:signalled-p #'st:signalled-condition
                        #'st:signalled-type))
    (true (signals-specification-error
           :symbolic-value (lambda () (funcall reader (v 1)))))
    (true (signals-specification-error
           :symbolic-value (lambda () (funcall reader (st:call 'car (v 1)))))))
  (let ((condition (handler-case (st:signalled-p (v 1))
                     (st:specification-error (condition) condition))))
    (true (st:var-p (st:specification-error-datum condition)))
    (true (stringp (st:specification-error-hint condition)))
    (true (search "hint" (princ-to-string condition)))))

;;; Errors of the model become specification errors

(define-test specification-errors-from-model-functions
  (let* ((command (st:make-command 'take '()))
         (state (make-instance 'counter))
         (condition
           (handler-case
               (st:with-specification-errors
                   (:phase :symbolic :operation 'st:next-state
                    :command command :state state)
                 (1+ (opaque (v 1))))
             (st:specification-error (condition) condition))))
    (is eq :symbolic-value (st:specification-error-kind condition))
    (is eq :symbolic (st:specification-error-phase condition))
    (is eq 'st:next-state (st:specification-error-operation condition))
    (is eq command (st:specification-error-command condition))
    (is eq state (st:specification-error-state condition))
    (true (st:var-p (st:specification-error-datum condition)))
    (of-type type-error (st:specification-error-cause condition))
    (true (stringp (st:specification-error-hint condition))))
  ;; Any other error: no hint.
  (let ((condition (handler-case
                       (st:with-specification-errors () (error "plain"))
                     (st:specification-error (condition) condition))))
    (is eq :condition (st:specification-error-kind condition))
    (is eql nil (st:specification-error-hint condition))
    (of-type simple-error (st:specification-error-cause condition)))
  ;; Reading the unbound context.
  (true (signals-specification-error
         :unbound-context
         (lambda ()
           (st:with-specification-errors (:phase :symbolic)
             (symbol-value 'st:*context*)))))
  ;; A specification error passes through unchanged; values are returned.
  (true (signals-specification-error
         :unbound-variable
         (lambda ()
           (st:with-specification-errors ()
             (st:resolve (v 1) (env))))))
  (is equal '(1 2)
      (multiple-value-list (st:with-specification-errors () (values 1 2)))))

;;; Data forms

(defun round-trip (value)
  "VALUE after writing it as a data form, printing that under standard
syntax, reading it back and loading it."
  (let ((text (with-standard-io-syntax
                (let ((*package* (find-package '#:keyword)))
                  (prin1-to-string (st:data-form value))))))
    (st:load-data-form (with-standard-io-syntax
                         (let ((*read-eval* nil))
                           (read-from-string text))))))

(define-test data-forms
  (is equal '(:var 3) (st:data-form (v 3)))
  (is equal '(:call car (:var 3)) (st:data-form (st:call 'car (v 3))))
  (is equal '(:signals file-error)
      (st:data-form (st:make-signalled :type 'file-error)))
  (is eql 5 (st:data-form 5))
  (is equal "s" (st:data-form "s"))
  (is eq 'foo (st:data-form 'foo))
  (is eq nil (st:data-form nil))
  ;; A literal list is quoted, so it cannot be mistaken for a tagged form.
  (is equal ''(1 2) (st:data-form '(1 2)))
  (is equal ''(:var 3) (st:data-form '(:var 3)))
  (is equal '(:list 1 (:var 3) '(:var 3))
      (st:data-form (list 1 (v 3) '(:var 3))))
  (is equal '(:list* 1 (:var 3)) (st:data-form (cons 1 (v 3))))
  (is equalp #(1 (2)) (st:data-form (vector 1 (list 2))))
  (is equal '(:vector 1 (:var 3)) (st:data-form (vector 1 (v 3)))))

(define-test data-form-round-trips
  (dolist (value (list 0 -17 3/4 1.5d0 #\a "text" 'car :key nil t
                       '(1 "two" #\3 (four :five) . 6)
                       '(:var 3) '(:call car 1) '(quote x) '(:list 1)
                       (vector 1 '(:var 2) "s" (vector))
                       #*1011
                       (list)))
    (is equalp value (round-trip value)))
  (dolist (value (list (v 3)
                       (st:call 'car (v 1) '(:var 2) "s")
                       (list 1 (v 2) '(:var 2) (list (st:call 'f)))
                       (cons (v 1) (v 2))
                       (vector (v 1) '(a b) (vector (v 2)))
                       (list :q (v 1) :x '(1 2))
                       (st:make-signalled :type 'file-error)
                       (list (st:make-signalled :type 'file-error) (v 1))))
    (true (st:state-equal value (round-trip value))))
  ;; Strings keep their case.
  (is string= "MiXed" (round-trip "MiXed")))

(define-test data-forms-refuse-other-values
  (dolist (value (list (make-instance 'counter)
                       (make-hash-table)
                       #'car
                       (make-symbol "UNINTERNED")
                       (list 1 (list (make-instance 'counter)))
                       (vector (v 1) #'car)
                       (make-array 2 :element-type '(unsigned-byte 8)
                                     :initial-element 0)
                       (make-array '(1 1) :initial-element 0)
                       (st:call 'f (make-hash-table))))
    (fail (st:data-form value) 'st:unwritable-value)))

(define-test data-forms-refuse-what-cannot-be-read-back
  ;; Symbols without a home package, wherever they stand.
  (fail (st:data-form (st:call (make-symbol "F") 1)) 'st:unwritable-value)
  (fail (st:data-form (st:make-signalled :type (make-symbol "E")))
      'st:unwritable-value)
  (let ((name (make-symbol "NAMELESS")))
    (eval `(defclass ,name (st:command) ()))
    (fail (st:command-data-form (make-instance name)) 'st:unwritable-value))
  (is eql 1.5 (st:data-form 1.5))
  (is eql most-positive-double-float
      (st:data-form most-positive-double-float)))

(define-test data-forms-accept-the-atoms-the-core-can-save
  ;; Which atoms can be saved is for the core to say: the data form of an
  ;; atom is the atom itself exactly when the core's predicate accepts it,
  ;; alone and inside a list, a vector and a symbolic call.
  (let ((values (list 1 -7/3 1.5 2d0 #c(1 2) #c(0.5d0 -1d0) #\a "text" #*1011
                      'car :key nil
                      (make-symbol "UNINTERNED")
                      (make-hash-table) #'car (make-instance 'counter))))
    ;; The floats that are not finite, where the Lisp has them.
    (let ((infinity (tc::special-float 'double-float :positive-infinity))
          (negative (tc::special-float 'single-float :negative-infinity))
          (nan (tc::special-float 'double-float :nan)))
      (when (and infinity negative nan)
        (setf values (list* infinity negative nan (complex 0d0 infinity)
                            values))))
    (dolist (value values)
      (flet ((accepted (value)
               (handler-case (progn (st:data-form value) t)
                 (st:unwritable-value () nil))))
        (let ((plain (and (test.check::plain-data-p value) t)))
          (is eq plain (accepted value))
          (is eq plain (accepted (list 1 value)))
          (is eq plain (accepted (vector value)))
          (is eq plain (accepted (st:call 'f value)))
          (when plain
            (is eq value (st:data-form value))))))))

(define-test malformed-data-forms
  (dolist (form '((:var) (:var -1) (:var a) (:var 1 2) (:call) (:call 1)
                  (:call :key) (:signals) (:signals 1) (quote) (quote 1 2)
                  (1 2) (:unknown 1) (:list . 1) (:list*) (:var . 1)))
    (fail (st:load-data-form form) 'st:malformed-data-form)))

(define-test command-data-forms
  (let* ((command (st:make-command 'q-put (list :q (v 1) :x '(1 2))))
         (form (st:command-data-form command)))
    (is equal '(:command q-put (:q (:var 1) :x '(1 2))) form)
    (true (st:state-equal command (st:load-command-data-form form))))
  (let* ((command (st:make-command
                   'take '()
                   :answers (list (list 'charge :ok)
                                  (list 'mail (st:make-signalled
                                               :type 'file-error)))))
         (form (st:command-data-form command)))
    (is equal '(:command take ()
                (:list '(charge :ok) (:list mail (:signals file-error))))
        form)
    (true (st:state-equal command (st:load-command-data-form form))))
  (fail (st:command-data-form (st:make-command 'q-put (list :q #'car :x 1)))
      'st:unwritable-value)
  ;; A stale entry: the class is gone, or the arguments no longer fit.
  (fail (st:load-command-data-form '(:command no-such-command ()))
      'st:invalid-command)
  (fail (st:load-command-data-form '(:command q-put (:q 1)))
      'st:invalid-command)
  (fail (st:load-command-data-form '(:command q-put (:q 1 :x 2 :z 3)))
      'st:invalid-command)
  (dolist (form '(42 (:command) (:command q-put) (:command q-put (:q))
                  (:command q-put (:q 1 :x 2) nil nil) (:command "q" ())
                  (:command q-put . 1) (:cmd q-put ())))
    (fail (st:load-command-data-form form) 'st:malformed-data-form)))

(define-test step-data-forms
  (let* ((buffer (make-array 3 :element-type '(unsigned-byte 64)
                               :initial-contents '(0 7 18446744073709551615)))
         (step (st:make-step (v 4)
                             (st:make-command 'q-put (list :q (v 1) :x 5))
                             :callouts '((charge (1 2) :ok))
                             :buffer buffer))
         (form (st:step-data-form step))
         (loaded (st:load-step-data-form form)))
    (is equalp '(:step 4 (:command q-put (:q (:var 1) :x 5))
                 '((charge (1 2) :ok)) #(0 7 18446744073709551615))
        form)
    (is eql 4 (st:var-id (st:step-var loaded)))
    (true (st:state-equal (st:step-command step) (st:step-command loaded)))
    (is equal '((charge (1 2) :ok)) (st:step-callouts loaded))
    (of-type (simple-array (unsigned-byte 64) (*)) (st:step-buffer loaded))
    (is equalp buffer (st:step-buffer loaded)))
  (let ((loaded (st:load-step-data-form
                 (st:step-data-form (make-test-step 1 'take)))))
    (is eql nil (st:step-buffer loaded))
    (is equal '() (st:step-callouts loaded)))
  (dolist (form '((:step 1) (:step a (:command take ()) nil nil)
                  (:step 1 (:command take ()) nil #(-1))
                  (:step 1 (:command take ()) nil (1 2))
                  (:step 1 (:bogus) nil nil)))
    (fail (st:load-step-data-form form) 'st:malformed-data-form)))

;;; Structural hash

(define-test symbolic-hash
  (flet ((same (a b) (= (st:symbolic-hash a) (st:symbolic-hash b))))
    (of-type (unsigned-byte 62) (st:symbolic-hash (list (v 1) "s")))
    (true (same (v 3) (v 3)))
    (false (same (v 3) (v 4)))
    (false (same (v 3) 3))
    (true (same (st:call 'car (v 1)) (st:call 'car (v 1))))
    (false (same (st:call 'car (v 1)) (st:call 'cdr (v 1))))
    (false (same (st:call 'car (v 1)) (list 'car (v 1))))
    (true (same (list 1 "a" (vector (v 2))) (list 1 "a" (vector (v 2)))))
    (false (same (list 1 2) (list 2 1)))
    (false (same (list 1 2) (vector 1 2)))
    (false (same (list 1 2) (list* 1 2)))
    (false (same "a" "A"))
    (true (same (table 'equal "k" (v 1) :b 2) (table 'equal :b 2 "k" (v 1))))
    (false (same (table 'equal "k" (v 1)) (table 'equal "k" (v 2))))
    (true (same (st:make-signalled :type 'file-error)
                (st:make-signalled :type 'file-error)))
    ;; Commands: class, arguments and answers all count.
    (let ((put (st:make-command 'q-put (list :q (v 1) :x 5))))
      (true (same put (st:make-command 'q-put (list :q (v 1) :x 5))))
      (false (same put (st:make-command 'q-put (list :q (v 1) :x 6))))
      (false (same put (st:make-command 'q-put (list :q (v 2) :x 5))))
      (false (same put (st:command-with-answers put '((charge :ok)))))
      (false (same (st:make-command 'q-get (list :q (v 1)))
                   (st:make-command 'q-size (list :q (v 1))))))
    ;; Steps: the buffer does not count, the rest does.
    (true (same (make-test-step 2 'q-get :q (v 1))
                (st:make-step (v 2) (st:make-command 'q-get (list :q (v 1)))
                              :buffer (vector 1 2 3))))
    (false (same (make-test-step 2 'q-get :q (v 1))
                 (make-test-step 3 'q-get :q (v 1))))
    (false (same (make-test-step 2 'q-get :q (v 1))
                 (st:make-step (v 2) (st:make-command 'q-get (list :q (v 1)))
                               :callouts '((charge :ok)))))
    ;; A case is a vector of steps.
    (true (same (vector (make-test-step 1 'q-new :n 1)
                        (make-test-step 2 'q-put :q (v 1) :x 0))
                (vector (make-test-step 1 'q-new :n 1)
                        (make-test-step 2 'q-put :q (v 1) :x 0))))
    (false (same (vector (make-test-step 1 'q-new :n 1)
                         (make-test-step 2 'q-put :q (v 1) :x 0))
                 (vector (make-test-step 1 'q-new :n 1)
                         (make-test-step 2 'q-put :q (v 1) :x 1))))
    ;; States.
    (true (same (st:update (make-instance 'queue) :ptr (v 1))
                (st:update (make-instance 'queue) :ptr (v 1))))
    (false (same (st:update (make-instance 'queue) :ptr (v 1))
                 (st:update (make-instance 'queue) :ptr (v 2))))))
