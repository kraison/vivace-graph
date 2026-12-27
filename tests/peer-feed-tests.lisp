;;;; tests/peer-feed-tests.lisp -- a peer on the commit log: its op is one
;;;; record, its feed is read from the log, and a hub and a device send
;;;; nothing that is not flushed (GH #10078).  docs/superpowers/specs/
;;;; 2026-12-24-durable-commit-log-design.md, sections 4 and 7.  The
;;;; schema is peer-unique-tests', the roles peer-recovery-tests'; a
;;;; master and a slave are tests/commit-feed-tests.lisp's.

(in-package #:graph-db/test)

(def-suite peer-feed-suite
  :description "A hub and a device on the commit log."
  :in graph-db-suite)

(in-suite peer-feed-suite)

(defun %pf-make (path role &rest keys)
  (apply #'make-graph *pu-graph-name* path :buffer-pool-size 1000
         (append keys (%pk-role role))))

(defun %pf-open (path role &rest keys)
  (apply #'open-graph *pu-graph-name* path :buffer-pool-size 1000
         :if-not-closed :recover (append keys (%pk-role role))))

(defun %pf-ops (g)
  "Each record of the open store G's log, as (ID KIND OP-ID ORIGIN LAMPORT
STAMPS); the last four are NIL for a record that is no peer's op."
  (loop for (id kind body) in (%lg-kinds (graph-db::commit-log g))
        collect (if (= kind graph-db::+log-peer-op+)
                    (multiple-value-bind (op stamps)
                        (graph-db::load-peer-tail body)
                      (append (list id kind) op (list stamps)))
                    (list id kind nil nil nil nil))))

(defun %pf-user (code)
  (find code (map-vertices #'identity *graph* :collect-p t
                                              :vertex-type 'pu-user)
        :key #'pu-code :test #'string=))

(defun %pf-note (code note)
  "Set the note of the user CODE, in a commit of its own."
  (with-transaction ()
    (let ((user (copy (%pf-user code))))
      (setf (pu-note user) note)
      (save user))))

(defun %pf-call-failing-once (name function)
  "Call FUNCTION while the first call of the engine's NAME signals."
  (let ((failed nil))
    (%af-call-swapping
     name
     (lambda (old)
       (lambda (&rest arguments)
         (unless failed
           (setf failed t)
           (error "~A failed, for a test" name))
         (apply old arguments)))
     function)))

;;; --- A peer's commit is one record ----------------------------------------

(test a-peer-on-disk-has-one-log
  (dolist (role '(:hub :device))
    (%rl-with-store (path)
      (%rl-with-graph (g (%pf-make path role))
        (%pk-commit "one")
        (%pk-commit "two")
        (let ((names (%fd-tx-names g)) (ops (%pf-ops g)))
          (is (every (lambda (name)
                       (cl-ppcre:scan "^log-[0-9A-F]{16}\\.vgl$" name))
                     names)
              "~A: ~S" role names)
          (is (= 2 (length ops)) "~A" role)
          (is (every (lambda (op)
                       (and (= graph-db::+log-peer-op+ (second op))
                            (equalp *pu-dev-origin* (fourth op))
                            (graph-db::op-applied-p g (third op))))
                     ops)
              "~A" role)
          (is (apply #'< (mapcar #'fifth ops)) "~A: its clock rises" role)))
      (is (= graph-db::+log-storage-version+ (%du-version path))))))

(test a-memory-peer-keeps-its-files
  "Until GH #10079: its journal is its .txn files, and its feed a
replication log."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-make path :device t))
      (%pk-commit "one")
      (%pk-commit "two")
      (is (null (graph-db::commit-log g)))
      (is (= 2 (length (%rl-files g "txn"))))
      (is (equal '(1 2) (mapcar #'first (%pk-feed g)))))))

(test a-peer-that-cannot-record-its-op-stops
  "GH #10045, its third comment.  The op's record is in the log, and the
store has neither its stamps nor the transaction: the caller gets the
error, no later commit goes ahead, and the next open finishes it from
the record, with its stamps, and as an op the store has applied."
  (%rl-with-store (path)
    (let ((id nil) (op nil))
      (%rl-with-graph (g (%pf-make path :device))
        (%pk-commit "one")
        (%pk-commit "two")
        (setf id (id (%pf-user "two")))
        (%pf-call-failing-once
         'graph-db::record-committed-op
         (lambda ()
           (signals error (%pf-note "two" "changed"))))
        (is (not (null (graph-db::store-stopped g))))
        (signals graph-db:store-not-accepting-error (%pk-commit "three"))
        (is (null (pu-note (%pf-user "two"))))
        (is (null (assoc :note (graph-db::node-field-stamps g id))))
        (let ((ops (%pf-ops g)))
          (is (= 3 (length ops)) "its record is in the log, once")
          (setf op (third ops))
          (is (not (graph-db::op-applied-p g (third op))))))
      (%rl-with-graph (g (%pf-open path :device))
        (is (null (graph-db::store-stopped g)))
        (is (equal "changed" (pu-note (%pf-user "two"))))
        (is (equalp (cons (fifth op) *pu-dev-origin*)
                    (cdr (assoc :note (graph-db::node-field-stamps g id)))))
        (is (graph-db::op-applied-p g (third op)))
        (is (equalp op (third (%pf-ops g))) "the op keeps its identity")
        (is (= 3 (length (%pf-ops g))))
        ;; And a later commit to the same node stands.
        (%pf-note "two" "later")
        (is (= 4 (length (%pf-ops g)))))
      (%rl-with-graph (g (%pf-open path :device))
        (is (equal "later" (pu-note (%pf-user "two"))))
        (is (equal '("one" "two") (%pk-codes g)))))))

(test a-re-homed-op-keeps-its-author-at-a-replay
  "A hub stopped as above while it re-homed an op: its open applies the
op as its author's, and knows it when the device pushes it again."
  (%rl-with-store (path)
    (let ((op nil))
      (%rl-with-graph (g (%pf-make path :hub))
        (%pk-commit "one")
        (setf op (%pk-rehomed g "two"))
        (%pf-call-failing-once
         'graph-db::record-committed-op
         (lambda ()
           (signals error (graph-db::rehome-authored-op g op))))
        (is (not (null (graph-db::store-stopped g))))
        (is (equal '("one") (%pk-codes g))))
      (%rl-with-graph (g (%pf-open path :hub))
        (is (equal '("one" "two") (%pk-codes g)))
        (let ((record (second (%pf-ops g))))
          (is (equalp (list (graph-db::peer-op-op-id op) *pk-author* 40)
                      (subseq record 2 5))))
        (is (equalp *pk-author*
                    (graph-db::get-node-origin g (id (%pf-user "two")))))
        (is (null (graph-db::rehome-authored-op g op))
            "the second push is known")
        (is (= 2 (length (%pf-ops g))))
        (%pk-commit "three")
        (is (< 40 (fifth (third (%pf-ops g))))
            "the hub's clock is past the op it took in")))))

(test a-peer-s-last-op-is-applied-again-at-an-open
  "Killed after its apply and before its mark, as far as a test can
leave it: the open applies the record over what is there."
  (%rl-with-store (path)
    (let ((ops nil) (stamps nil) (id nil))
      (let ((g (%pf-make path :device)))
        (let ((*graph* g))
          (%pk-commit "one")
          (%pf-note "one" "noted")
          (setf ops (%pf-ops g)
                id (id (%pf-user "one"))
                stamps (graph-db::node-field-stamps g id))
          (close-graph g :snapshot-p nil))
        (leave-last-commit-to-replay g))
      (%rl-with-graph (g (%pf-open path :device))
        (is (equal "noted" (pu-note (%pf-user "one"))))
        (is (equalp ops (%pf-ops g)))
        (is (equalp stamps (graph-db::node-field-stamps g id)))
        (is (= (first (second ops))
               (graph-db::load-highest-transaction-id g)))))))

(test a-refused-peer-commit-leaves-no-record
  (%rl-with-store (path)
    (%rl-with-graph (g (%pf-make path :device))
      (%pk-commit "one")
      (let ((ops (%pf-ops g)))
        (%du-call-with-failing-log-writes
         g (lambda ()
             (signals graph-db:log-append-error (%pk-commit "two"))))
        (is (equalp ops (%pf-ops g)))
        (is (equal '("one") (%pk-codes g)))
        (is (null (graph-db::store-stopped g)))
        ;; And on.
        (%pk-commit "two")
        (is (= 2 (length (%pf-ops g))))
        (is (< (fifth (first ops)) (fifth (second (%pf-ops g)))))))))

(test an-older-peer-s-leftover-file-is-applied-whole
  "A device of the files' engine, killed in its second commit: this
engine's open applies the file with its op, stamps the store, and goes
on in a commit log, with the older feed before it."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-make path :device nil))
      (%pk-commit "one")
      (%rl-kill-at g 0 (lambda () (%pk-commit "two"))))
    (%oh-leave-marker path)
    (is (= 3 (%du-version path)))
    (%rl-with-graph (g (%pf-open path :device))
      (is (equal '("one" "two") (%pk-codes g)))
      (let ((older (%pk-feed g)))
        (is (equal '(1 2) (mapcar #'first older)))
        (is (every (lambda (op) (graph-db::op-applied-p g (second op)))
                   older))
        (is (null (%rl-files g "txn")))
        (let ((logs (mapcar #'%rl-octets (%rl-files g "log"))))
          (%pk-commit "three")
          (is (equalp logs (mapcar #'%rl-octets (%rl-files g "log")))
              "nothing more is written to a replication log"))
        (let ((ops (%pf-ops g)))
          (is (= 1 (length ops)))
          (is (= graph-db::+log-peer-op+ (second (first ops))))
          (is (< (fourth (second older)) (fifth (first ops)))))
        ;; The whole feed, the older engine's first.
        (let ((ids '()))
          (graph-db::map-peer-ops
           (lambda (meta header writes)
             (declare (ignore meta writes))
             (push (graph-db::transaction-id (%sv-header header)) ids))
           g :upto :appended)
          (is (equal '(1 2 3) (reverse ids))))))
    (is (= graph-db::+log-storage-version+ (%du-version path)))))

;;; --- The feed is read from the log ----------------------------------------

(test a-peer-s-feed-is-the-ops-of-its-log
  (%rl-with-store (path)
    (%rl-with-graph (g (%pf-make path :device :durability :relaxed))
      (dolist (code '("one" "two" "three"))
        (%pk-commit code))
      (flet ((feed (&rest keys)
               (let ((ops '()))
                 (apply #'graph-db::map-peer-ops
                        (lambda (meta header writes)
                          (push (list (graph-db::transaction-id
                                       (%sv-header header))
                                      (nth-value
                                       1 (graph-db::deserialize-peer-meta
                                          meta))
                                      (length writes))
                                ops))
                        g keys)
                 (reverse ops))))
        (let ((ops (%pf-ops g)))
          (is (equalp (mapcar (lambda (op) (list (first op) (third op) 1))
                              ops)
                      (feed :upto :appended))
              "the ids are in the headers, the identities the records'")
          (is (equal (list (first (third ops)))
                     (mapcar #'first (feed :above (first (second ops))
                                           :upto :appended))))
          (is (equal (list (first (first ops)))
                     (mapcar #'first (feed :upto (first (first ops))))))
          ;; By itself: what is flushed.
          (graph-db::commit-log-flush (graph-db::commit-log g))
          (%fd-call-with-held-flushes
           g (lambda (let-through)
               (declare (ignore let-through))
               (%pk-commit "four")
               (is (= 3 (length (feed))))
               (is (= 4 (length (feed :upto :appended)))))))))))
