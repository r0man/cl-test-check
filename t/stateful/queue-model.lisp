;;;; queue-model.lisp --- Hughes's queue, modelled with ST:DEFCOMMAND
;;;;
;;;; The model of PLAN 5.3 for the circular buffer of the fixtures.  It
;;;; lives in a package of its own because its commands are called NEW,
;;;; PUT, GET and SIZE, and GET is shadowed.

(defpackage #:test.check.stateful.tests.queue
  (:use #:common-lisp)
  (:shadow #:get)
  (:local-nicknames (#:st #:test.check.stateful)
                    (#:tc #:test.check)
                    (#:gen #:test.check.generators)
                    (#:buffer #:test.check.fixtures.circular-buffer))
  (:export #:queue #:new #:put #:get #:size
           #:ptr #:capacity #:items
           #:queue-sequential))

(in-package #:test.check.stateful.tests.queue)

(st:defmodel queue ()
  ((ptr :initform nil)
   (capacity :initform 0)
   (items :initform '())))

(st:defcommand new (queue) ((n (gen:integer 1 4)))
  (:pre  (null ptr))
  (:run  (buffer:q-new n))
  (:next :ptr result :capacity n :items '()))

(st:defcommand put (queue) ((q ptr) (x (gen:integer 0 9)))
  (:pre  (and ptr (< (length items) capacity)))
  (:run  (buffer:q-put q x))
  (:next :items (append items (list x)))
  (:post (tc:is= x result)))

(st:defcommand get (queue) ((q ptr))
  (:pre  (and ptr items t))
  (:run  (buffer:q-get q))
  (:next :items (rest items))
  (:post (tc:is= (first items) result)))

(st:defcommand size (queue) ((q ptr))
  (:pre  (and ptr t))
  (:run  (buffer:q-size q))
  (:post (tc:is= (length items) result)))

(tc:defproperty queue-sequential ((cmds (st:commands 'queue)))
  (st:run-commands cmds))
