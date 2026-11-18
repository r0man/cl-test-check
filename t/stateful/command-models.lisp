;;;; command-models.lisp --- small models written with ST:DEFCOMMAND
;;;;
;;;; Each comes with the system it tests, a few lines of plain Lisp whose
;;;; bugs a special variable turns on.

(in-package #:test.check.stateful.tests)

;;; A tally: a counter held in the context, a cons cell.  SETUP builds it
;;; from the initial state of the case (D23).

(defvar *tally-ceiling* nil
  "When a number, the real tally never goes above it: the bug.")

(st:defmodel tally ()
  ((total :initarg :total :initform 0 :reader tally-total)))

(defmethod st:setup ((model tally) state)
  (list (tally-total state)))

(st:defcommand bump (tally) ((by (gen:integer 1 3)))
  (:run  (let ((new (+ (car st:*context*) by)))
           (setf (car st:*context*)
                 (if *tally-ceiling* (min new *tally-ceiling*) new))))
  (:next :total (+ total by))
  (:post (tc:is= (+ total by) result)))

(st:defcommand peek (tally) ()
  (:run  (car st:*context*))
  (:post (tc:is= total result)))

(st:defcommand clear (tally) ()
  (:weight (if (plusp total) 2 0))
  (:pre  (plusp total))
  (:run  (setf (car st:*context*) 0))
  (:next :total 0))

(tc:defproperty tally-sequential ((cmds (st:commands 'tally)))
  (st:run-commands cmds))

;;; A registry: CREATE returns a fresh id, USE takes one of the known ids.

(st:defmodel registry ()
  ((ids :initform '() :reader registry-ids)))

(defmethod st:setup ((model registry) state)
  (declare (ignore state))
  (list 0))

(st:defcommand create (registry) ()
  (:run  (incf (car st:*context*)))
  (:next :ids (append ids (list result))))

(st:defcommand use (registry) ((id (st:one-of-known ids)))
  (:run  (* 10 id))
  (:post (tc:is (integerp result))))

;;; Spans: the second argument's generator uses the first (D20).

(defvar *span-limit* nil
  "When a number, WIDTH is wrong for spans at least that wide: the bug.")

(st:defmodel spans ()
  ((widest :initform 0)))

(st:defcommand width (spans) ((lo (gen:integer 0 10))
                              (hi (gen:integer lo 20)))
  (:run  (if (and *span-limit* (>= (- hi lo) *span-limit*))
             -1
             (- hi lo)))
  (:next :widest (max widest (- hi lo)))
  (:post (tc:is= (- hi lo) result)))

(tc:defproperty spans-sequential ((cmds (st:commands 'spans)))
  (st:run-commands cmds))

;;; A pusher: the range of an argument depends on the state, so deleting
;;; a step makes the buffers of the later ones stale (5.6).

(defvar *pusher-bug* nil
  "A predicate on the pushed number; where it is true PUSH-ABOVE answers
wrongly.")

(st:defmodel pusher ()
  ((top :initform -1)))

(st:defcommand push-above (pusher) ((x (gen:integer (1+ top) 100)))
  (:pre  (and (> x top) (< top 100)))
  (:weight (if (< top 100) 1 0))
  (:run  (if (and *pusher-bug* (funcall *pusher-bug* x))
             :wrong
             x))
  (:next :top x)
  (:post (tc:is= x result)))

(st:defcommand look (pusher) ()
  (:run  :seen))

(tc:defproperty pusher-sequential ((cmds (st:commands 'pusher)))
  (st:run-commands cmds))

;;; A model written with plain DEFCLASS, for a DEFCOMMAND in a later file.

(defclass plain-model (st:model)
  ((level :initform 0)))

;;; A bag: PICK is guarded by its weight alone, and its argument form
;;; signals when the bag is empty.

(st:defmodel bag ()
  ((items :initform '())))

(st:defcommand add-item (bag) ((x (gen:integer 0 9)))
  (:run  x)
  (:next :items (cons x items)))

(st:defcommand pick-item (bag) ((i (gen:integer 0 (1- (length items)))))
  (:weight (if items 3 0))
  (:run  :wrong)
  (:post (tc:is (eq result :ok))))

(tc:defproperty bag-sequential ((cmds (st:commands 'bag)))
  (st:run-commands cmds))
