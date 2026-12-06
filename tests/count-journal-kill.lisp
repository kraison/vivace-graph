;;;; tests/count-journal-kill.lisp -- the writer and the checker of
;;;; tests/count-journal-kill.sh (GH #521, #527): a process committing
;;;; to a store with count, unique and ordered indexes is killed, and
;;;; what the next open's indexes answer is compared with a scan of
;;;; its nodes.  The writer also notes each claim it committed in
;;;; acked.log, and the checker looks for every one: a node lost from
;;;; the vertex table is missing from a scan too (GH #543).  Not a
;;;; FiveAM test: a kill needs a process of its own.
;;;;
;;;; Environment: KJ_ROOT, a scratch directory; KJ_MODE, write or
;;;; check; KJ_BACKEND, bplus-tree for a store on that backend (GH
;;;; #528), else the skip list.

(require :asdf)
(unless (find-package :ql)
  (let ((setup (merge-pathnames "quicklisp/setup.lisp"
                                (user-homedir-pathname))))
    (when (probe-file setup) (load setup))))
(asdf:load-system :graph-db/core)

(in-package :graph-db)

(log:config :error)

(def-vertex kj-claim ()
  ((ns :initarg :ns) (key :initarg :key :unique t) (rel :initarg :rel))
  :kj-graph)

(def-index kj-claim (ns rel) :kj-graph)

(defun kj-live-p (node)
  (not (equal (slot-value node 'rel) "dead")))

(def-count-index kj-claim (ns key) :kj-graph
  :name kj-ns-key :current-p kj-live-p)
(def-count-index kj-claim (rel) :kj-graph :name kj-rel)

(defvar *kj-builds* 0)
(defvar *kj-marked* 0)

(defun kj-backend ()
  (if (equal (uiop:getenv "KJ_BACKEND") "bplus-tree")
      :bplus-tree
      :skip-list))

(defun kj-open (root)
  "Open the store under ROOT, making it the first time, on KJ-BACKEND
both times: an index the open rebuilds is made on the backend the open
names.  Count the maps the open builds by scan in *KJ-BUILDS*, and the
B+ trees it finds marked by a killed writer in *KJ-MARKED*."
  (let ((path (format nil "~Astore/" root))
        (build (fdefinition '%begin-count-build))
        (reopen (fdefinition 'open-bplus-tree)))
    (setf *kj-builds* 0
          *kj-marked* 0)
    (unwind-protect
         (progn
           (setf (fdefinition '%begin-count-build)
                 (lambda (graph spec)
                   (incf *kj-builds*)
                   (funcall build graph spec))
                 (fdefinition 'open-bplus-tree)
                 (lambda (&rest args)
                   (handler-bind ((bplus-tree-interrupted-write
                                    (lambda (c)
                                      (declare (ignore c))
                                      (incf *kj-marked*))))
                     (apply reopen args))))
           (if (probe-file (format nil "~Aheap.dat" path))
               (open-graph :kj-graph path :if-not-closed :recover
                                          :index-backend (kj-backend))
               (progn (ensure-directories-exist path)
                      (make-graph :kj-graph path
                                  :index-backend (kj-backend)))))
      (setf (fdefinition '%begin-count-build) build
            (fdefinition 'open-bplus-tree) reopen))))

(defun kj-dump (graph)
  "Every entry of GRAPH's two count maps, at every depth."
  (loop for (slots . depths) in '(((ns key) 1 2) ((rel) 1))
        append (loop for depth in depths
                     collect (let ((out '()))
                               (map-count-index
                                (lambda (c a n) (push (list c a n) out))
                                graph 'kj-claim slots :depth depth)
                               (list slots depth (nreverse out))))))

(defun kj-note (mark keys)
  "Append a line, MARK, a key and a full stop, to acked.log for each
of KEYS.  Each begins with a newline, so a line a kill cut short is
not joined to the next writer's first."
  (when keys
    (with-open-file (out (format nil "~Aacked.log"
                                 (uiop:getenv "KJ_ROOT"))
                         :direction :output :if-exists :append
                         :if-does-not-exist :create)
      (dolist (key keys)
        (format out "~%~A ~A ." mark key)))))

(defun kj-lost (graph)
  "How many claims acked.log says were committed, and never set out
to delete, GRAPH cannot find; a LOST line for each."
  (let ((made '())
        (doomed (make-hash-table :test 'equal))
        (path (format nil "~Aacked.log" (uiop:getenv "KJ_ROOT"))))
    (when (probe-file path)
      (dolist (line (uiop:read-file-lines path))
        ;; A line the kill cut short has no full stop: no key.
        (let ((key (and (> (length line) 4)
                        (string= " ." line :start2 (- (length line) 2))
                        (subseq line 2 (- (length line) 2)))))
          (cond ((null key))
                ((char= (char line 0) #\+) (push key made))
                (t (setf (gethash key doomed) t))))))
    (loop for key in made
          count (and (not (gethash key doomed))
                     (null (unique-lookup graph 'kj-claim 'key key))
                     (progn (format t "LOST ~A~%" key) t)))))

(defun kj-write (graph)
  "Commit small random transactions for ever: creates, updates that
move a claim between (rel) keys and flip CURRENT-P, and deletes.  A
transaction touches a committed claim at most once.  Each key
created is noted once its commit returns; a key about to be deleted
is noted before, whether or not the delete commits."
  (let* ((*graph* graph)
         (*random-state* (make-random-state t))
         (ids (coerce (map-vertices #'id graph :collect-p t
                                               :vertex-type 'kj-claim)
                      'list))
         (serial 0)
         (stamp (get-universal-time)))
    (format t "WRITING ~D~%" (length ids))
    (finish-output)
    (loop
      (let ((created '()) (touched '()) (deleted '()) (keys '()))
        (with-transaction ()
          ;; A retried transaction starts again from nothing.
          (setf created '() touched '() deleted '() keys '())
          (dotimes (i (1+ (random 5)))
            (let* ((choice (random 10))
                   (id (and ids (nth (random (length ids)) ids)))
                   (free (and id (not (member id touched
                                              :test #'equalp)))))
              (cond ((or (< choice 6) (not free))
                     (push (format nil "k~D-~D" stamp (incf serial))
                           keys)
                     (push (id (make-kj-claim
                                :ns (format nil "ns~D" (random 5))
                                :key (first keys)
                                :rel (nth (random 3)
                                          '("at" "near" "dead"))))
                           created))
                    ((< choice 9)
                     (push id touched)
                     (let ((copy (copy (lookup-vertex id))))
                       (setf (slot-value copy 'rel)
                             (nth (random 3) '("at" "near" "dead")))
                       (save copy)))
                    (t
                     (push id touched)
                     (push id deleted)
                     (let ((doomed (lookup-vertex id)))
                       (kj-note "-" (list (slot-value doomed 'key)))
                       (mark-deleted doomed)))))))
        (kj-note "+" keys)
        (setf ids (append created
                          (set-difference ids deleted
                                          :test #'equalp)))))))

(defun kj-indexes-agree-p (graph)
  "True when GRAPH's unique index on KEY and its ordered index on
(NS REL) answer exactly its claims: each claim found under its key,
and each (ns rel) holding the claims a scan puts there and no other."
  (let ((groups (make-hash-table :test 'equal))
        (ok t))
    (map-vertices
     (lambda (claim)
       (let ((found (unique-lookup graph 'kj-claim 'key
                                   (slot-value claim 'key))))
         (unless (and found (equalp (id found) (id claim)))
           (setf ok nil)
           (format t "UNIQUE ~S finds ~S~%" (slot-value claim 'key)
                   found)))
       (push (id claim)
             (gethash (list (slot-value claim 'ns)
                            (slot-value claim 'rel))
                      groups)))
     graph :vertex-type 'kj-claim)
    (dotimes (n 5)
      (dolist (rel '("at" "near" "dead"))
        (let* ((ns (format nil "ns~D" n))
               (scanned (gethash (list ns rel) groups))
               (held (mapcar #'id (index-lookup graph 'kj-claim
                                                '(ns rel)
                                                (list ns rel)))))
          (unless (and (= (length held) (length scanned))
                       (null (set-difference held scanned
                                             :test #'equalp)))
            (setf ok nil)
            (format t "ORDERED ~S ~S holds ~D, a scan ~D~%" ns rel
                    (length held) (length scanned))))))
    ok))

(defun kj-check (root)
  "Open the killed store and print one line: how many log files the
open replayed, how many maps it built by scan, whether its count maps
equal a scan's, whether its unique and ordered indexes agree with its
nodes, how many claims it holds, and how many the writer committed
that it cannot find."
  (let* ((files (length (directory (format nil "~Astore/tx/*.txn"
                                           root))))
         (graph (kj-open root))
         (builds *kj-builds*)
         (marked *kj-marked*))
    (unwind-protect
         (let* ((*graph* graph)
                (stale (count-indexes-stale-p graph))
                (dump (kj-dump graph))
                (truth (progn (rebuild-count-indexes graph)
                              (kj-dump graph))))
           (format t "CHECK files=~D builds=~D marked=~D stale=~A ~
equal=~A indexes=~A claims=~D lost=~D~%"
                   files builds marked (and stale t)
                   (and (equal dump truth) t)
                   (kj-indexes-agree-p graph)
                   (length (map-vertices #'id graph :collect-p t
                                         :vertex-type 'kj-claim))
                   (kj-lost graph))
           (unless (equal dump truth)
             (loop for (slots depth held) in dump
                   for (nil nil scanned) in truth
                   do (dolist (entry (set-difference held scanned
                                                     :test #'equal))
                        (format t "MAPS ~S ~D ~S~%" slots depth entry))
                      (dolist (entry (set-difference scanned held
                                                     :test #'equal))
                        (format t "SCAN ~S ~D ~S~%" slots depth
                                entry)))))
      (close-graph graph :snapshot-p nil))))

(let* ((root (uiop:getenv "KJ_ROOT"))
       (*system-directory* (format nil "~Asystem/" root))
       (*type-registry* nil))
  (ensure-directories-exist *system-directory*)
  (if (equal (uiop:getenv "KJ_MODE") "check")
      (kj-check root)
      (kj-write (kj-open root))))
(uiop:quit 0)
