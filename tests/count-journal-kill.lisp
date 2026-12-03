;;;; tests/count-journal-kill.lisp -- the writer and the checker of
;;;; tests/count-journal-kill.sh (GH #521): a process committing to a
;;;; store with count indexes is killed, and the next open's counts
;;;; are compared with a scan's.  Not a FiveAM test: a kill needs a
;;;; process of its own.
;;;;
;;;; Environment: KJ_ROOT, a scratch directory; KJ_MODE, write or
;;;; check.

(require :asdf)
(unless (find-package :ql)
  (let ((setup (merge-pathnames "quicklisp/setup.lisp"
                                (user-homedir-pathname))))
    (when (probe-file setup) (load setup))))
(asdf:load-system :graph-db/core)

(in-package :graph-db)

(log:config :error)

(def-vertex kj-claim ()
  ((ns :initarg :ns) (key :initarg :key) (rel :initarg :rel))
  :kj-graph)

(defun kj-live-p (node)
  (not (equal (slot-value node 'rel) "dead")))

(def-count-index kj-claim (ns key) :kj-graph
  :name kj-ns-key :current-p kj-live-p)
(def-count-index kj-claim (rel) :kj-graph :name kj-rel)

(defvar *kj-builds* 0)

(defun kj-open (root)
  "Open the store under ROOT, making it the first time; count the maps
the open builds by scan in *KJ-BUILDS*."
  (let ((path (format nil "~Astore/" root))
        (orig (fdefinition '%build-count-index-for-spec)))
    (setf *kj-builds* 0)
    (unwind-protect
         (progn
           (setf (fdefinition '%build-count-index-for-spec)
                 (lambda (graph spec)
                   (incf *kj-builds*)
                   (funcall orig graph spec)))
           (if (probe-file (format nil "~Aheap.dat" path))
               (open-graph :kj-graph path :if-not-closed :recover)
               (progn (ensure-directories-exist path)
                      (make-graph :kj-graph path))))
      (setf (fdefinition '%build-count-index-for-spec) orig))))

(defun kj-dump (graph)
  "Every entry of GRAPH's two count maps, at every depth."
  (loop for (slots . depths) in '(((ns key) 1 2) ((rel) 1))
        append (loop for depth in depths
                     collect (let ((out '()))
                               (map-count-index
                                (lambda (c a n) (push (list c a n) out))
                                graph 'kj-claim slots :depth depth)
                               (list slots depth (nreverse out))))))

(defun kj-write (graph)
  "Commit small random transactions for ever: creates, updates that
move a claim between (rel) keys and flip CURRENT-P, and deletes.  A
transaction touches a committed claim at most once."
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
      (let ((created '()) (touched '()) (deleted '()))
        (with-transaction ()
          ;; A retried transaction starts again from nothing.
          (setf created '() touched '() deleted '())
          (dotimes (i (1+ (random 5)))
            (let* ((choice (random 10))
                   (id (and ids (nth (random (length ids)) ids)))
                   (free (and id (not (member id touched
                                              :test #'equalp)))))
              (cond ((or (< choice 6) (not free))
                     (push (id (make-kj-claim
                                :ns (format nil "ns~D" (random 5))
                                :key (format nil "k~D-~D" stamp
                                             (incf serial))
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
                     (mark-deleted (lookup-vertex id)))))))
        (setf ids (append created
                          (set-difference ids deleted
                                          :test #'equalp)))))))

(defun kj-check (root)
  "Open the killed store and print one line: how many log files the
open replayed, how many maps it built by scan, whether its count maps
equal a scan's, and how many claims it holds."
  (let* ((files (length (directory (format nil "~Astore/tx/*.txn"
                                           root))))
         (graph (kj-open root))
         (builds *kj-builds*))
    (unwind-protect
         (let* ((*graph* graph)
                (stale (count-indexes-stale-p graph))
                (dump (kj-dump graph))
                (truth (progn (rebuild-count-indexes graph)
                              (kj-dump graph))))
           (format t "CHECK files=~D builds=~D stale=~A equal=~A ~
claims=~D~%"
                   files builds (and stale t) (and (equal dump truth) t)
                   (length (map-vertices #'id graph :collect-p t
                                         :vertex-type 'kj-claim)))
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
