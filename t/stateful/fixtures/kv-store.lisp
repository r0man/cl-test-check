;;;; kv-store.lisp --- a key-value store with a lost-update race
;;;;
;;;; A system under test for the library's own suite (PLAN 8, phase 6).
;;;; It does not depend on the library.

(defpackage #:test.check.fixtures.kv-store
  (:use #:common-lisp)
  (:export #:kv-store
           #:make-kv-store
           #:kv-get
           #:kv-put
           #:kv-delete
           #:kv-increment
           #:kv-keys
           #:*between-read-and-write*))

(in-package #:test.check.fixtures.kv-store)

(defvar *between-read-and-write* 'bordeaux-threads:thread-yield
  "A function of no arguments that a non-atomic KV-INCREMENT calls between
its read and its write.  The default yields the processor to widen the
race; a test can put a deterministic interleaving here.  Worker threads see
the global value only: a LET binding made by the thread that starts them
does not reach them, so set it with SETF for a threaded test.")

(defclass kv-store ()
  ((table :initform (make-hash-table :test 'equal) :reader table)
   (lock :initform (bordeaux-threads:make-lock "kv-store") :reader lock)
   (atomic :initarg :atomic :initform nil :reader atomic-p))
  (:documentation
   "A key-value store whose keys are compared with EQUAL.

Every single read and write is protected by a lock, so the table is never
corrupted.  KV-INCREMENT, however, reads and then writes in two separate
critical sections unless the store is atomic: of two concurrent increments
of one key, one can be lost."))

(defun make-kv-store (&key atomic)
  "Return an empty store.  With ATOMIC true, KV-INCREMENT holds the lock
across its read and its write, and no update is lost."
  (make-instance 'kv-store :atomic atomic))

(defmacro with-store-lock ((store) &body body)
  `(bordeaux-threads:with-lock-held ((lock ,store))
     ,@body))

(defun kv-get (store key &optional default)
  "The value of KEY in STORE, or DEFAULT when the key is absent."
  (with-store-lock (store)
    (values (gethash key (table store) default))))

(defun kv-put (store key value)
  "Set the value of KEY in STORE to VALUE.  Returns VALUE."
  (with-store-lock (store)
    (setf (gethash key (table store)) value)))

(defun kv-delete (store key)
  "Remove KEY from STORE.  Returns true when the key was present."
  (with-store-lock (store)
    (remhash key (table store))))

(defun kv-keys (store)
  "The keys of STORE as a fresh list, in no particular order."
  (with-store-lock (store)
    (loop for key being the hash-keys of (table store)
          collect key)))

(defun kv-increment (store key &optional (delta 1))
  "Add DELTA to the number stored under KEY, an absent key counting as 0.
Returns the new value.  This is where updates are lost."
  (if (atomic-p store)
      (with-store-lock (store)
        (incf (gethash key (table store) 0) delta))
      (let ((value (kv-get store key 0)))
        (funcall *between-read-and-write*)
        (kv-put store key (+ value delta)))))
