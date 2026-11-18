;;;; binheap.lisp --- a binary heap with a wrong sorting function

(in-package #:test.check.bench)

;;; A heap is NIL or a list (value left right) in which no value is
;;; below that of its parent.

(defun heap-generator (&key (uniform t))
  "A generator of valid heaps of naturals, at most five levels deep.

With UNIFORM, a subtree at the depth limit still draws its choice between
the empty heap and a node, although only the empty heap is left to choose.
Every node then reads the same number of choices wherever it stands, and a
subtree can be moved up by copying its choices.  Without, the subtrees at
the limit draw nothing, and a node hoisted from the lowest level is read
differently in its new place."
  (labels ((heap (minimum depth)
             (cond ((plusp depth)
                    (gen:one-of
                     (gen:return nil)
                     (gen:let ((value (gen:integer minimum (+ minimum 20)))
                               (left (heap value (1- depth)))
                               (right (heap value (1- depth))))
                       (list value left right))))
                   (uniform (gen:one-of (gen:return nil)))
                   (t (gen:return nil)))))
    (heap 0 5)))

(defun heap-list (heap)
  "The values of HEAP in breadth-first order."
  (let ((queue (list heap)) (values '()))
    (loop while queue
          do (let ((node (pop queue)))
               (when node
                 (push (first node) values)
                 (setf queue (append queue (list (second node)
                                                 (third node)))))))
    (nreverse values)))

(defun merge-heaps (a b)
  "The heap that holds the values of the heaps A and B."
  (cond ((null a) b)
        ((null b) a)
        ((<= (first a) (first b))
         (list (first a) (merge-heaps (third a) b) (second a)))
        (t
         (list (first b) (merge-heaps (third b) a) (second b)))))

(defun wrong-heap-sorted-list (heap)
  "The values of HEAP in ascending order, or so it claims: after the
root it lists the merged heap breadth-first instead of sorting it."
  (and heap
       (cons (first heap)
             (heap-list (merge-heaps (second heap) (third heap))))))

(defun heap-node-count (heap)
  "The number of nodes of HEAP."
  (if heap
      (+ 1 (heap-node-count (second heap)) (heap-node-count (third heap)))
      0))

(defun heap-minimal-p (heap)
  "True when HEAP is a smallest counterexample: four nodes holding 0, 0,
0 and 1."
  (and (= 4 (heap-node-count heap))
       (equal '(0 0 0 1) (sort (heap-list heap) #'<))))

(define-challenge binheap
    (:description
     "A valid binary min-heap of naturals.  The property says that a
function listing the heap in ascending order returns the sorted values.
The function is wrong: after the root it lists the merged subtrees
breadth-first.  The smallest counterexamples have four nodes."
     :minimal "(0 NIL (0 (0 NIL NIL) (1 NIL NIL))), or another heap of four
nodes holding 0, 0, 0 and 1"
     :caveat "the details of the wrong function and of the generator.
That no heap of three nodes fails, and that 0, 0, 0, 1 are the smallest
values of a failing heap of four, was checked by enumeration against the
functions in this file."
     :weakness "The remaining results have five nodes.  No pass found a
failing heap of four nodes from them: hoisting or deleting one subtree
gives a heap that passes, and the four-node counterexamples have another
shape.")
    (tc:for-all ((heap (heap-generator)))
      (equal (wrong-heap-sorted-list heap)
             (sort (heap-list heap) #'<)))
    (heap)
  (heap-minimal-p heap))

(define-challenge binheap-cut-off
    (:description
     "The same problem with a generator whose subtrees at the depth limit
draw no choice, which is how a depth limit is most easily written.  A
node from the lowest level then reads differently once it is moved up,
and the shrinker cannot hoist it."
     :minimal "the same as for binheap"
     :caveat "the same points as for binheap."
     :weakness "This is the cost of a depth limit that draws nothing: a
generator should draw the same choices for a structure wherever it stands.
`gen:recursive` does so; a hand-written recursion has to take care of it,
as `heap-generator` does with `:uniform t`.")
    (tc:for-all ((heap (heap-generator :uniform nil)))
      (equal (wrong-heap-sorted-list heap)
             (sort (heap-list heap) #'<)))
    (heap)
  (heap-minimal-p heap))
