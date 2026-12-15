;;;; The paths of transactions.lisp no suite took (GH #604): each
;;;; condition's report and each printed form, COMMIT and ROLLBACK at
;;;; their edges, the history reader's edges, and the error paths a
;;;; damaged log file or a failing free reaches.

(in-package #:graph-db/test)

(def-suite transactions-paths-suite
  :description "The paths of transactions.lisp no other suite takes."
  :in graph-db-suite)

(in-suite transactions-paths-suite)

;; Its own graph name, cleared first so a reload registers the types
;; once (type-id-width-tests).
(eval-when (:load-toplevel :execute)
  (setf (gethash :txp-graph *schema-node-metadata*) nil))

(def-vertex txp-thing () ((name :type string)) :txp-graph)
(def-edge txp-link () () :txp-graph)

(defmacro with-txp-graph ((g &rest options) &body body)
  "A fresh on-disk graph of TXP-THING, bound to G and *GRAPH*."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let ((,g (make-graph :txp-graph (namestring ,dir)
                             :buffer-pool-size 1000 ,@options)))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

;;; --- Reports and printed forms -------------------------------------------

(defun %txp-report (type &rest initargs)
  (princ-to-string (apply #'make-condition type initargs)))

(test each-condition-reports-what-it-carries
  "Each condition transactions.lisp defines prints the data it carries.
The suites catch every one by type, so nothing printed them."
  (with-txp-graph (g)
    (let* ((v (with-transaction () (make-txp-thing :name "a")))
           (sid (graph-db::string-id v)))
      (flet ((says (text &rest parts)
               (dolist (part parts)
                 (is (search part text) "~S lacks ~S" text part))))
        (says (%txp-report 'graph-db::attach-with-active-transactions
                           :graph g)
              "Cannot attach TXP-GRAPH")
        (says (%txp-report 'graph-db::store-not-accepting-error
                           :name :txp-graph :reason :detaching)
              "Store :TXP-GRAPH" "(:DETACHING)")
        (says (%txp-report 'graph-db::detach-drain-timeout
                           :name :txp-graph :seconds 2)
              "Store :TXP-GRAPH" "within 2 seconds")
        (says (%txp-report 'graph-db::epoch-lease-exhausted
                           :name :txp-graph :end 9876)
              "Store :TXP-GRAPH" "(end 9876)")
        (says (%txp-report 'graph-db::modifying-non-copy :node v)
              "Modifying" sid)
        (says (%txp-report 'graph-db::mutating-unregistered-node
                           :node v :slot 'name)
              "slot NAME of" sid)
        (says (%txp-report 'graph-db::copying-uncommitted-node :node v)
              "Cannot COPY" sid)
        (says (%txp-report 'graph-db::version-reaped-error
                           :id (id v) :epoch 50505 :oldest-epoch 90909
                           :oldest-revision 27272)
              sid "at epoch 50505" "epoch 90909" "revision 27272")
        (says (%txp-report 'graph-db::node-head-size-mismatch-error
                           :expected 33 :actual 31 :kind :vertex)
              "for VERTEX" "expected 33 bytes" "got 31")
        (says (%txp-report 'graph-db::detach-unsupported-graph-error
                           :graph g :operation 'graph-db::detach-store)
              ":TXP-GRAPH does not support"
              (format nil "it is a ~S" (class-name (class-of g))))))))

(test as-of-refused-names-its-graph-each-way
  "AS-OF-REFUSED's report names the graph; NIL when there is none, and
the graph's type when it has no name yet."
  (with-txp-graph (g)
    (flet ((report (graph)
             (%txp-report 'graph-db::as-of-refused
                          :graph graph :epoch 4242 :reason :reaped)))
      (is (search "as-of 4242 refused on TXP-GRAPH: REAPED" (report g)))
      (is (search "refused on NIL: REAPED" (report nil)))
      (is (search (format nil "refused on ~A: REAPED" (type-of g))
                  (report (allocate-instance (class-of g))))))))

(test the-transaction-objects-print-what-they-hold
  "An object set, a transaction, a write and a transaction manager each
print a summary of what they hold."
  (with-txp-graph (g)
    (let* ((v (with-transaction () (make-txp-thing :name "p")))
           (sid (graph-db::string-id v)))
      (is (search "empty"
                  (princ-to-string (graph-db::make-object-set nil))))
      (let ((set (graph-db::make-object-set (list v))))
        (is (= 1 (graph-db::object-set-count set)))
        (is (search sid (princ-to-string set))))
      (is (search (format nil "for TXP-THING ~A" sid)
                  (princ-to-string
                   (make-instance 'graph-db::tx-create :node v))))
      (is (search "sequence number"
                  (princ-to-string (graph-db::transaction-manager g))))
      (with-transaction ()
        (make-txp-thing :name "q")
        (let ((text (princ-to-string graph-db::*transaction*)))
          (is (search "1 create," text) "~S" text)
          (is (search ":ACTIVE" text) "~S" text))))))

(test get-bytes-reads-a-byte-vector
  "GET-BYTES reads a plain byte vector as it reads a mapped file, as
SET-BYTES writes one."
  (let ((v (make-array 6 :element-type '(unsigned-byte 8)
                         :initial-contents '(1 2 3 4 5 6))))
    (is (equalp #(3 4 5) (graph-db::get-bytes v 2 3)))))

;;; --- COMMIT and ROLLBACK -----------------------------------------------

(test commit-and-rollback-need-a-transaction
  "COMMIT and ROLLBACK outside a transaction signal
NO-TRANSACTION-IN-PROGRESS."
  (with-txp-graph (g)
    (signals graph-db::no-transaction-in-progress (graph-db:commit))
    (signals graph-db::no-transaction-in-progress (rollback))))

(test commit-inside-a-transaction-publishes-at-once
  "COMMIT in a WITH-TRANSACTION body commits there: a read outside the
transaction sees the node before the body ends, and the macro's own
commit at its exit has nothing left to do."
  (with-txp-graph (g)
    (let (id seen)
      (with-transaction ()
        (setf id (id (make-txp-thing :name "early")))
        (graph-db:commit)
        (setf seen (let ((graph-db::*transaction* nil))
                     (lookup-vertex id))))
      (is (not (null seen)) "seen before the body ended")
      (is (equal "early" (slot-value seen 'name)))
      (is (equal "early" (slot-value (lookup-vertex id) 'name))))))

(test a-second-rollback-signals
  "ROLLBACK of a transaction already rolled back signals that it is not
active; the body's exit then commits nothing."
  (with-txp-graph (g)
    (let (id)
      (with-transaction ()
        (setf id (id (make-txp-thing :name "dropped")))
        (rollback)
        (let ((message (handler-case (progn (rollback) nil)
                         (simple-error (c) (princ-to-string c)))))
          (is-true (and message (search "is not active" message)))))
      (is (null (lookup-vertex id))))))

;;; --- The history reader ------------------------------------------------

(test vertex-history-at-its-edges
  "VERTEX-HISTORY returns nothing for a limit below one, takes an id in
its string form, and returns NIL for an id the graph does not hold."
  (with-txp-graph (g)
    (let ((v (with-transaction () (make-txp-thing :name "h"))))
      (is (null (graph-db::vertex-history g (id v) :limit 0)))
      (let ((h (graph-db::vertex-history g (graph-db::string-id v))))
        (is (= 1 (length h)))
        (is (equalp (id v) (id (car (first h))))))
      (is (null (graph-db::vertex-history g (graph-db::gen-vertex-id)))))))

;;; --- Damaged log records and files -------------------------------------

(defun %txp-error-text (thunk)
  "The report of the error THUNK signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (error (c) (princ-to-string c))))

(test a-log-record-of-an-unknown-node-type-is-refused
  "A node record whose type byte is neither a vertex's nor an edge's is
refused by name, before its head is read."
  (let ((v (make-array 64 :element-type '(unsigned-byte 8)
                          :initial-element 0)))
    (graph-db::serialize-uint64 v 64 0)
    (setf (aref v 9) (char-code #\x))
    (let ((text (%txp-error-text
                 (lambda () (graph-db::deserialize-transaction-node-vector
                             v)))))
      (is-true (and text (search "Unknown transaction node type" text))))))

(defun %txp-write-file (path octets)
  (with-open-file (s path :direction :output :if-exists :supersede
                          :element-type '(unsigned-byte 8))
    (write-sequence octets s))
  path)

(test a-size-field-cut-short-is-refused
  "A record whose eight-byte size field is cut short is refused; an
empty stream is the end of the records."
  (with-temp-directory (dir)
    (flet ((read-from (octets)
             (with-open-file (s (%txp-write-file
                                 (merge-pathnames "size.bin" dir) octets)
                                :element-type '(unsigned-byte 8))
               (graph-db::read-uint64-sized-vector s))))
      (is (null (read-from #())))
      (let ((text (%txp-error-text (lambda () (read-from #(1 2 3))))))
        (is-true (and text
                      (search "Could not read size information" text)))))))

(defun %txp-txn-octets (g)
  "The .txn file octets of a transaction that makes one TXP-THING, with
header id 0 as a commit writes them before its id is known.  The
transaction is rolled back."
  (let (octets)
    (with-transaction (:graph g)
      (make-txp-thing :name "logged")
      (setf octets (copy-seq (graph-db::assemble-tx-bytes
                              graph-db::*transaction*)))
      (rollback))
    octets))

(test a-txn-file-missing-its-writes-is-refused
  "A .txn file that ends after its header, which counts one write, is
refused as too short."
  (with-txp-graph (g)
    (let* ((octets (%txp-txn-octets g))
           (header (graph-db::deserialize-uint64 octets 0))
           (file (%txp-write-file
                  (merge-pathnames "short.txn" (graph-db::location g))
                  (subseq octets 0 header))))
      (is (= 1 (length (graph-db::writes
                        (graph-db::load-tx-file
                         (%txp-write-file
                          (merge-pathnames "whole.txn"
                                           (graph-db::location g))
                          octets)))))
          "the whole file loads")
      (let ((text (%txp-error-text (lambda () (graph-db::load-tx-file
                                               file)))))
        (is-true (and text (search "Too few writes" text)))))))

(test detach-store-needs-a-system-clock
  "DETACH-STORE refuses a store that is not on a system clock: there is
no lease to hand over."
  (with-txp-graph (g :system-clock nil)
    (let ((text (%txp-error-text (lambda () (graph-db::detach-store g)))))
      (is-true (and text (search "requires GRAPH to be attached" text))))
    (is (eq t (graph-db::accepting-p (graph-db::transaction-manager g)))
        "the store still takes work")))

;;; --- A free or a write that fails --------------------------------------

(test the-reaper-goes-on-past-a-data-block-it-cannot-free
  "The twin of THE-REAPER-STOPS-AT-A-HEAD-IT-CANNOT-FREE: an archived
version whose data block is already free.  The free that fails is
logged, and the head is still freed."
  (with-txp-graph (g)
    (let* ((heap (graph-db::heap g))
           (node (with-transaction () (make-txp-thing :name "old")))
           (address (graph-db::archive-node-version node g))
           (freed (graph-db::allocate heap 16)))
      (graph-db::free heap freed)
      ;; The archived copy names a freed data block and no predecessor.
      ;; NODE is not read again.
      (setf (graph-db::data-pointer node) freed
            (graph-db::prev-pointer node) 0)
      (graph-db::serialize-vertex-head heap node address)
      (finishes (graph-db::%free-version-chain address g))
      (signals error (graph-db::free heap address)))))

;;; --- Geometry defaults and owners --------------------------------------

(test node-geometry-defaults-for-what-holds-none
  "NODE-GEOMETRY and NODE-GEOMETRIES answer NIL for a non-node, and a
node whose class declares no geometry slot has none.  Asking for such a
class's unnamed geometry slot is an error that names it."
  (with-txp-graph (g)
    (let ((v (with-transaction () (make-txp-thing :name "flat"))))
      (is (null (graph-db:node-geometry 42)))
      (is (null (graph-db::node-geometries 42)))
      (is (equal '(nil nil)
                 (multiple-value-list (graph-db:node-geometry v))))
      (is (null (graph-db::node-geometries v)))
      (let ((text (%txp-error-text
                   (lambda () (graph-db::%unnamed-spatial-slot
                               (class-of v))))))
        (is-true (and text
                      (search "TXP-THING declares no geometry slot"
                              text)))))))

(def-vertex txp-site () ((label :type string)) :txp-graph)
(def-vertex txp-sub-site (txp-site) () :txp-graph)

(defparameter *txp-geometry-methods*
  '((defmethod graph-db:node-geometry ((n txp-site)) (values nil nil))
    (defmethod graph-db:node-geometry ((n txp-sub-site)) (call-next-method)))
  "A NODE-GEOMETRY method on TXP-SITE and one on its subclass.")

(test a-geometry-method-is-owned-by-its-most-general-class
  "With NODE-GEOMETRY methods on a class and on its subclass, the
spatial owner of both is the more general class, as an insert and its
remove must agree on it.  Defined in each order, since the owner is
found by walking the methods.  A class with neither a method nor a slot
is its own owner."
  (dolist (forms (list *txp-geometry-methods*
                       (reverse *txp-geometry-methods*)))
    ;; The owner memo is keyed by the method count (its docstring).
    (graph-db::%forget-node-geometry-method-owners)
    (let ((methods (mapcar #'eval forms)))
      (unwind-protect
           (dolist (class '(txp-site txp-sub-site))
             (is (eq 'txp-site
                     (graph-db::%node-geometry-method-owner-name
                      (find-class class)))
                 "~S, ~S first" class (second (first (third (first forms)))))
             (is (eq 'txp-site
                     (graph-db::%node-spatial-owner-name (find-class class)
                                                         nil))
                 "~S" class))
        (dolist (m methods)
          (remove-method #'graph-db:node-geometry m))
        (graph-db::%forget-node-geometry-method-owners))))
  (is (eq 'txp-thing (graph-db::%node-spatial-owner-name
                      (find-class 'txp-thing) nil))))

;;; --- A plain graph through the peer helpers ----------------------------

(test the-peer-helpers-leave-a-plain-graph-alone
  "The counters, the pull-pending marker and the epoch a pull observes
belong to a peer graph.  On a plain graph each helper does nothing and
writes no file, and each counter reads 0."
  (with-txp-graph (g)
    (is (null (graph-db::persist-lamport-counter g)))
    (is (null (graph-db::persist-peer-pull-cursor 5 g)))
    (is (null (graph-db::persist-peer-push-ack 5 g)))
    (is (null (graph-db::note-peer-pull-pending g)))
    (is (null (graph-db::clear-peer-pull-pending g)))
    (dolist (file (list (graph-db::lamport-counter-file g)
                        (graph-db::peer-pull-cursor-file g)
                        (graph-db::peer-push-ack-file g)
                        (graph-db::peer-pull-pending-file g)))
      (is (null (probe-file file)) "~A" file))
    (let ((before (graph-db::tm-current-epoch
                   (graph-db::transaction-manager g))))
      (graph-db::peer-observe-epoch g (+ before 1000))
      (is (= before (graph-db::tm-current-epoch
                     (graph-db::transaction-manager g)))))))

(test a-counter-file-cut-short-reads-zero
  "A counter file shorter than its eight bytes reads 0: only its first
write, cut off, can leave one, and the counter was 0 before it."
  (with-txp-graph (g)
    (dolist (pair (list (cons #'graph-db::lamport-counter-file
                              #'graph-db::load-lamport-counter)
                        (cons #'graph-db::peer-pull-cursor-file
                              #'graph-db::load-peer-pull-cursor)
                        (cons #'graph-db::peer-push-ack-file
                              #'graph-db::load-peer-push-ack)))
      (let ((file (funcall (car pair) g)))
        (%txp-write-file file #(1 2 3))
        (is (eql 0 (funcall (cdr pair) g)) "~A" file)
        (%txp-write-file file #(7 0 0 0 0 0 0 0))
        (is (eql 7 (funcall (cdr pair) g)) "~A whole" file)))))

;;; --- Which transaction a read goes through -----------------------------

(test read-transaction-inside-a-transaction
  "Inside a read-write transaction on a graph, a read of that graph goes
through it.  A recovery transaction carries no graph, so it covers any."
  (with-txp-graph (g)
    (with-transaction ()
      (is (eq graph-db::*transaction* (graph-db::read-transaction g))))
    (let ((graph-db::*transaction*
            (make-instance 'graph-db::recovery-transaction
                           :transaction-id 1 :writes '())))
      (is (eq graph-db::*transaction* (graph-db::read-transaction g))))))

(test a-read-snapshot-of-a-graph-without-a-manager-reads-plainly
  "Before a graph has its transaction manager, as while an open replays
its log, a read snapshot of it runs its body as a plain read."
  (with-txp-graph (g)
    (is (eq :ran (graph-db::call-with-read-snapshot
                  (lambda () :ran)
                  (allocate-instance (class-of g)))))))
