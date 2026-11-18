;;;; fixture-tests.lisp --- the systems under test behave as specified

(in-package #:test.check.stateful.tests)

;;; Circular buffer

(defun run-queue (capacity operations)
  "Run OPERATIONS on a new queue of CAPACITY and return the results.  An
operation is (:put x), :get or :size."
  (let ((queue (buffer:q-new capacity)))
    (loop for operation in operations
          collect (cond ((eq operation :get) (buffer:q-get queue))
                        ((eq operation :size) (buffer:q-size queue))
                        (t (buffer:q-put queue (second operation)))))))

(defun model-queue (capacity operations)
  "What a correct queue answers to OPERATIONS."
  (declare (ignore capacity))
  (let ((items '()))
    (loop for operation in operations
          collect (cond ((eq operation :get) (pop items))
                        ((eq operation :size) (length items))
                        (t (setf items (append items (list (second operation))))
                           (second operation))))))

(defparameter *size-modulo-capacity-case*
  '(1 ((:put 0) :size)))

(defparameter *negative-remainder-case*
  '(1 ((:put 0) :get (:put 0) :size)))

(defparameter *absolute-value-case*
  '(2 ((:put 0) :get (:put 0) (:put 0) :size)))

(define-test circular-buffer-correct
  (is eq nil buffer:*bug*)
  (is equal '(1 2 1 1 1 3 4 2 2 3 4 0)
      (run-queue 3 '((:put 1) (:put 2) :get :size :size (:put 3) (:put 4)
                     :get :size :get :get :size)))
  ;; Every short legal sequence agrees with the model.
  (dolist (capacity '(1 2 3))
    (dolist (operations
             (list '(:size)
                   '((:put 5) :size :get :size)
                   '((:put 5) :get (:put 6) :size :get :size)
                   '((:put 5) :get (:put 6) :get (:put 7) :size :get :size)))
      (is equal (model-queue capacity operations)
          (run-queue capacity operations))))
  (dolist (case (list *size-modulo-capacity-case* *negative-remainder-case*
                      *absolute-value-case*))
    (is equal (apply #'model-queue case) (apply #'run-queue case))))

(define-test circular-buffer-bugs-are-distinct
  (is equal '(:size-modulo-capacity :negative-remainder :absolute-value)
      buffer:*bugs*)
  (flet ((failsp (bug case)
           (let ((buffer:*bug* bug))
             (not (equal (apply #'model-queue case)
                         (apply #'run-queue case))))))
    ;; Bug 1: a full queue reports size 0.
    (true (failsp :size-modulo-capacity *size-modulo-capacity-case*))
    (is equal '(0 0) (let ((buffer:*bug* :size-modulo-capacity))
                       (apply #'run-queue *size-modulo-capacity-case*)))
    ;; Bug 2: the size goes negative once the input index wrapped.
    (false (failsp :negative-remainder *size-modulo-capacity-case*))
    (true (failsp :negative-remainder *negative-remainder-case*))
    (is eql -1 (let ((buffer:*bug* :negative-remainder))
                 (first (last (apply #'run-queue
                                     *negative-remainder-case*)))))
    ;; Bug 3: ABS repairs the two cases above and breaks a longer one.
    (false (failsp :absolute-value *size-modulo-capacity-case*))
    (false (failsp :absolute-value *negative-remainder-case*))
    (true (failsp :absolute-value *absolute-value-case*))
    (is eql 1 (let ((buffer:*bug* :absolute-value))
                (first (last (apply #'run-queue *absolute-value-case*)))))))

;;; Ticket dispenser

(defun take-in-threads (dispenser threads takes)
  "All tickets handed out when THREADS threads take TAKES tickets each."
  (let* ((lock (bt:make-lock))
         (tickets '())
         (workers
           (loop repeat threads
                 collect (bt:make-thread
                          (lambda ()
                            (let ((mine (loop repeat takes
                                              collect (dispenser:take-ticket
                                                       dispenser))))
                              (bt:with-lock-held (lock)
                                (setf tickets (append mine tickets)))))))))
    (mapc #'bt:join-thread workers)
    tickets))

(define-test dispenser-sequential
  (dolist (dispenser (list (dispenser:make-dispenser)
                           (dispenser:make-dispenser :locked t)))
    (is equal '(1 2 3) (loop repeat 3
                             collect (dispenser:take-ticket dispenser)))
    (is eql nil (dispenser:reset-dispenser dispenser))
    (is eql 1 (dispenser:take-ticket dispenser)))
  (of-type dispenser:locked-dispenser (dispenser:make-dispenser :locked t))
  (false (typep (dispenser:make-dispenser) 'dispenser:locked-dispenser)))

(define-test dispenser-race
  ;; The interleaving that a yield between read and write makes likely,
  ;; played deterministically: a second take runs inside the first.
  (let* ((dispenser (dispenser:make-dispenser))
         (inner nil)
         (outer (let ((dispenser:*between-read-and-write*
                        (lambda ()
                          (unless inner
                            (setf inner
                                  (let ((dispenser:*between-read-and-write*
                                          (constantly nil)))
                                    (dispenser:take-ticket dispenser)))))))
                  (dispenser:take-ticket dispenser))))
    (is eql 1 inner)
    (is eql 1 outer)
    (is eql 2 (dispenser:take-ticket dispenser))))

(define-test dispenser-locked-under-threads
  (let ((tickets (take-in-threads (dispenser:make-dispenser :locked t) 4 250)))
    (is equal (loop for ticket from 1 to 1000 collect ticket)
        (sort tickets #'<))))

;;; Key-value store

(define-test kv-store-sequential
  (dolist (store (list (kv:make-kv-store) (kv:make-kv-store :atomic t)))
    (is eql nil (kv:kv-get store "a"))
    (is eql :none (kv:kv-get store "a" :none))
    (is eql 1 (kv:kv-put store "a" 1))
    (is eql 1 (kv:kv-get store (copy-seq "a")))
    (is eql 2 (kv:kv-increment store "a"))
    (is eql 7 (kv:kv-increment store "a" 5))
    (is eql 1 (kv:kv-increment store "b"))
    (is equal '("a" "b") (sort (kv:kv-keys store) #'string<))
    (true (kv:kv-delete store "a"))
    (false (kv:kv-delete store "a"))
    (is eql nil (kv:kv-get store "a"))
    (is equal '("b") (kv:kv-keys store))))

(define-test kv-store-lost-update
  ;; A second increment between the read and the write of the first is
  ;; lost.
  (let* ((store (kv:make-kv-store))
         (nestedp nil)
         (outer (let ((kv:*between-read-and-write*
                        (lambda ()
                          (unless nestedp
                            (setf nestedp t)
                            (kv:kv-increment store "n")))))
                  (kv:kv-increment store "n"))))
    (is eql 1 outer)
    (is eql 1 (kv:kv-get store "n"))))

(define-test kv-store-atomic-under-threads
  (let* ((store (kv:make-kv-store :atomic t))
         (workers (loop repeat 4
                        collect (bt:make-thread
                                 (lambda ()
                                   (loop repeat 250
                                         do (kv:kv-increment store "n")))))))
    (mapc #'bt:join-thread workers)
    (is eql 1000 (kv:kv-get store "n"))))
