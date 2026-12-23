;;;; Where a new id's octets come from, and what a new node does when its
;;;; id is stored already (GH #10028).  Starting a saved image twice is
;;;; tests/saved-image-ids.sh.
(in-package #:graph-db/test)

(def-suite node-id-suite :in graph-db-suite
  :description "Node, operation and name ids.")
(in-suite node-id-suite)

(defun %call-drawing-octets (source thunk)
  "Call THUNK while SOURCE, a function of a count, stands in for the
system's random octets."
  (let ((orig (fdefinition 'graph-db::%system-random-bytes)))
    (unwind-protect
         (progn
           (setf (fdefinition 'graph-db::%system-random-bytes) source)
           (funcall thunk))
      (setf (fdefinition 'graph-db::%system-random-bytes) orig))))

(defun %filled-octets (value)
  (lambda (count)
    (make-array count :element-type '(unsigned-byte 8)
                      :initial-element value)))

(defun %draws-then-real (values)
  "A source of octets filled with each of VALUES in turn, and after them
the system's."
  (let ((orig (fdefinition 'graph-db::%system-random-bytes)))
    (lambda (count)
      (if values
          (funcall (%filled-octets (pop values)) count)
          (funcall orig count)))))

(test random-octets-of-any-length
  "getentropy(3) refuses more than 256 at once; the wrapper does not."
  (dolist (count '(0 1 16 256 257 1000))
    (is (= count (length (graph-db::get-random-bytes count)))))
  (let ((octets (graph-db::get-random-bytes 1000)))
    (is (< 100 (length (remove-duplicates octets))))
    (is (find-if #'plusp octets :start 900)
        "the last part is filled too")))

(test every-id-is-drawn-from-the-system
  "With the system's octets fixed, a v8 node id, an operation id and a
plain id are fixed too, but for the version, the variant and the tag."
  (flet ((octets (generator)
           (coerce (%call-drawing-octets (%filled-octets #xff) generator)
                   'list)))
    (is (equal '(255 255 255 255 255 255 #x8f 255 #xbf
                 255 255 255 255 255 #xfa #xbd)
               (octets (lambda () (graph-db::gen-v8-uuid #xabd)))))
    (dolist (generator '(graph-db::gen-op-id graph-db::gen-id))
      (is (equal '(255 255 255 255 255 255 #x4f 255 #xbf
                   255 255 255 255 255 255 255)
                 (octets generator))
          "~A" generator))
    ;; a v5 id is a hash of its name, whose octets these are
    (let ((name (octets #'graph-db::generate-uuid-name)))
      (is (= 40 (length name)))
      (is (every (lambda (octet) (= 255 octet)) (subseq name 16))))))

(test threads-draw-different-ids
  "Four threads drawing at once never draw the same id."
  (let* ((threads
           (loop repeat 4
                 collect (bt:make-thread
                          (lambda ()
                            (loop repeat 2000
                                  collect (graph-db::gen-v8-uuid 1))))))
         (ids (loop for thread in threads append (bt:join-thread thread)))
         (seen (make-hash-table :test 'equalp)))
    (dolist (id ids) (setf (gethash id seen) t))
    (is (= 8000 (length ids) (hash-table-count seen)))))

(defun %check-a-stored-id-is-refused (graph make-vertex make-edge
                                      vertex-name)
  "Draw a stored vertex's id, a stored edge's, and a deleted vertex's for
a new node each, and check that the create is refused and nothing stored
has changed."
  ;; An edge's octets are not a vertex's: the two share one node cache.
  (flet ((same (thunk &optional (octet 7))
           (%call-drawing-octets (%filled-octets octet) thunk)))
    (let (a b e)
      (same (lambda ()
              (with-transaction () (setq a (id (funcall make-vertex "a"))))))
      (with-transaction () (setq b (id (funcall make-vertex "b"))))
      (same (lambda ()
              (with-transaction ()
                (setq e (id (funcall make-edge (lookup-vertex a)
                                     (lookup-vertex b))))))
            8)
      (signals graph-db::duplicate-key-error
        (same (lambda ()
                (with-transaction () (funcall make-vertex "late")))))
      (signals graph-db::duplicate-key-error
        (same (lambda ()
                (with-transaction ()
                  (funcall make-edge (lookup-vertex b)
                           (lookup-vertex a))))
              8))
      (is (equal "a" (funcall vertex-name (lookup-vertex a))))
      (is (equalp a (from (lookup-edge e))))
      (is (equalp b (to (lookup-edge e))))
      ;; a deleted node keeps its head, and its history
      (with-transaction () (mark-deleted (lookup-edge e)))
      (with-transaction () (mark-deleted (lookup-vertex a)))
      (signals graph-db::duplicate-key-error
        (same (lambda ()
                (with-transaction () (funcall make-vertex "late")))))
      (is-true (graph-db::id-stored-p (graph-db::vertex-table graph) a))
      ;; the refusal leaves the store in working order
      (let (c)
        (with-transaction () (setq c (id (funcall make-vertex "c"))))
        (is (equal "c" (funcall vertex-name (lookup-vertex c))))))))

(test a-new-node-never-takes-a-stored-id
  (with-test-graph (g)
    (%check-a-stored-id-is-refused
     g (lambda (name) (make-g-person :name name))
     (lambda (from to) (make-g-knows :from from :to to))
     (lambda (v) (slot-value v 'name)))))

(test a-new-memory-node-never-takes-a-stored-id
  (with-test-memory-graph (g)
    (%check-a-stored-id-is-refused
     g (lambda (name)
         (graph-db:make-vertex :generic (list (cons :name name))))
     (lambda (from to) (graph-db:make-edge :generic (id from) (id to) 1.0 nil))
     (lambda (v) (cdr (assoc :name (graph-db::data v)))))))

(test retry-p-draws-again
  "MAKE-VERTEX and MAKE-EDGE with :RETRY-P draw once more when the first
id is stored, and signal when the second is too."
  (with-test-graph (g)
    (flet ((node (graph-db-maker values)
             (%call-drawing-octets
              (%draws-then-real values)
              (lambda ()
                (with-transaction () (id (funcall graph-db-maker)))))))
      (let* ((vertex (lambda () (graph-db:make-vertex :generic nil :retry-p t)))
             (a (node vertex '(7)))
             (b (node vertex '(7)))
             (edge (lambda ()
                     (graph-db:make-edge :generic a b 1.0 nil :retry-p t)))
             (e (node edge '(8))))
        (is (not (equalp a b)))
        (is (not (equalp e (node edge '(8)))))
        (signals graph-db::duplicate-key-error (node vertex '(7 7)))
        (signals graph-db::duplicate-key-error (node edge '(8 8)))))))

(test reading-and-pooling-draw-no-id
  "A node read from the store takes the id it is stored under, and one in
the buffer pool has none yet: neither draws an id to throw away."
  (with-test-graph (g)
    (let (a e (draws 0) (graph-db::*cache-enabled* nil))
      (with-transaction ()
        (let ((v (make-g-person :name "a")))
          (setq a (id v)
                e (id (make-g-knows :from v :to v)))))
      (%call-drawing-octets
       (lambda (count)
         (incf draws)
         (funcall (%filled-octets 9) count))
       (lambda ()
         (graph-db::make-vertex-buffer)
         (graph-db::make-edge-buffer)
         (is (equalp a (id (lookup-vertex a))))
         (is (equalp e (id (lookup-edge e))))
         (is (equalp (list a) (map-vertices #'id g :collect-p t)))
         (is (equalp (list e) (map-edges #'id g :collect-p t)))))
      (is (zerop draws)))))
