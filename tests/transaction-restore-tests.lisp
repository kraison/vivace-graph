;;;; transaction-restore.lisp's paths the main suite never took (GH #604):
;;;; the #V reader's edge cases, ENSURE-ID-ARRAY's pass-through, a record
;;;; without an id, a slave made from a replay directory, and the refusals
;;;; of #610 and #611.  The snapshot round trips are in backup-tests.lisp.

(in-package #:graph-db/test)

(def-suite transaction-restore-suite
  :description "Restoring a snapshot: the reader, records, the slave path."
  :in graph-db-suite)

(in-suite transaction-restore-suite)

(defun %tr-read (text)
  "Read TEXT as RECREATE-GRAPH reads a snapshot."
  (let ((*readtable* graph-db::*restore-readtable*)
        (*package* (find-package :graph-db/test)))
    (read-from-string text)))

(defun %tr-error-text (thunk)
  "The report of the error THUNK signals, or NIL when it returns."
  (handler-case (progn (funcall thunk) nil)
    (error (e) (princ-to-string e))))

(defun %tr-write-snapshot (file &rest lines)
  "Write FILE as a snapshot: the header, LINES, then the trailer."
  (with-open-file (out file :direction :output :if-exists :supersede)
    (write-line graph-db::+snapshot-header-line+ out)
    (dolist (line lines)
      (write-line line out))
    (format out "(:SNAPSHOT-COMPLETE :COUNT ~D)~%" (length lines))))

(defmacro %tr-with-graph ((g dir) &body body)
  "A fresh integration graph in DIR, closed however BODY exits."
  `(let ((,g (make-graph *integration-graph-name* (namestring ,dir)
                         :buffer-pool-size 1000)))
     (unwind-protect (let ((*graph* ,g)) ,@body)
       (ignore-errors (close-graph ,g :snapshot-p nil))
       (collect-garbage))))

(defun %tr-vertices (g)
  (let ((vertices '()))
    (map-vertices (lambda (v) (push v vertices)) g)
    vertices))

(defun %tr-snapshot-source (dir)
  "Make a graph in DIR holding two people and an edge, snapshot it and
close it.  => (A-ID B-ID E-ID)."
  (let (ids)
    (%tr-with-graph (g dir)
      (with-transaction ()
        (let* ((a (make-g-person :name "Ada" :age 36))
               (b (make-g-person :name "Bo" :age 7))
               (e (make-g-knows :from a :to b :since 2020)))
          (setf ids (list (id a) (id b) (id e)))))
      (graph-db:snapshot g))
    ids))

(defun %tr-make-slave (dir port &rest args)
  "Make a slave graph in DIR of a master at PORT; ARGS go to MAKE-GRAPH.
No clock: #180 refuses a replay under one."
  (apply #'make-graph *integration-graph-name* (namestring dir)
         :slave-p t :master-host "127.0.0.1" :replication-port port
         :replication-key "k" :buffer-pool-size 1000 :system-clock nil
         args))

;;; --- The #V reader ---------------------------------------------------------

(test a-v-literal-under-read-suppress-reads-as-nothing
  "#+ and #- read the form they skip with *READ-SUPPRESS* bound, and a
reader macro then returns NIL (CLHS 2.4.8.3), a malformed one included."
  (is (equal '(7) (%tr-read "(#+(or) #V(single-float 1.0) 7)")))
  (is (equal '(7) (%tr-read "(#+(or) #V 5 7)"))))

(test a-malformed-v-literal-is-refused
  "A #V without a (TYPE ELEMENTS...) list is an error, not a vector."
  (dolist (text '("#V5" "#V single-float" "#V()"))
    (let ((msg (%tr-error-text (lambda () (%tr-read text)))))
      (is-true (and msg (search "Malformed #V" msg))
               "~A read without the refusal: ~S" text msg))))

(test a-v-literal-coerces-each-element-to-its-type
  "An element not already of the literal's type is coerced to it."
  (let ((v (%tr-read "#V(double-float 1 1/2)")))
    (is (typep v '(simple-array double-float (2))) "read ~S" v)
    (is (eql 1d0 (aref v 0)))
    (is (eql 0.5d0 (aref v 1)))))

;;; --- Records ---------------------------------------------------------------

(test ensure-id-array-passes-a-non-id-through
  "Only a non-empty vector of octets is an id: anything else comes back
as it went in."
  (dolist (value (list nil 42 :id "ab" (vector) (vector 1 256)
                       (vector -1) (vector 1.0)))
    (is (eq value (graph-db::ensure-id-array value))
        "~S was changed" value)))

(test a-record-without-an-id-restores-under-a-fresh-id
  "MAKE-VERTEX mints the id when a record carries no :ID."
  (with-temp-directory (snaps)
    (with-temp-directory (dir)
      (let ((file (namestring (merge-pathnames "snap-no-id" snaps))))
        (%tr-write-snapshot
         file
         "(:V G-PERSON ((:NAME . \"Anon\") (:AGE . 3)) :REVISION 0)")
        (%tr-with-graph (g dir)
          (graph-db::recreate-graph g file :package-name :graph-db/test)
          (let ((people (%tr-vertices g)))
            (is (= 1 (length people)))
            (when people
              (is (string= "Anon" (slot-value (first people) 'name)))
              (is (typep (id (first people)) 'graph-db::id-array)))))))))

(test an-unknown-snapshot-record-stops-the-restore-by-name
  "GH #610: the record and the file are named.  The ECASE's OTHERWISE
clause was a key, not a catch-all, so this was a bare CASE-FAILURE."
  (with-temp-directory (snaps)
    (with-temp-directory (dir)
      (let ((file (namestring (merge-pathnames "snap-610" snaps))))
        (%tr-write-snapshot
         file
         "(:V G-PERSON ((:NAME . \"Kept\")) :REVISION 0)"
         "(:MYSTERY 1 2)")
        (%tr-with-graph (g dir)
          (let ((msg (%tr-error-text
                      (lambda ()
                        (graph-db::recreate-graph
                         g file :package-name :graph-db/test)))))
            (is-true msg "the restore did not stop")
            (when msg
              (is (search "GH #610" msg) "not the #610 refusal: ~A" msg)
              (is (search "MYSTERY" msg))
              (is (search "snap-610" msg)))))))))

;;; --- The package the symbols are read in (GH #611) -------------------------

(test a-restore-into-a-missing-package-is-refused
  "GH #611: RECREATE-GRAPH's own check, which REPLAY and MIGRATE-GRAPH
reach.  It was a TYPE-ERROR binding *PACKAGE*."
  (with-temp-directory (src)
    (with-temp-directory (dir)
      (%tr-snapshot-source src)
      (%tr-with-graph (g dir)
        (let ((msg (%tr-error-text
                    (lambda ()
                      (graph-db:replay g (merge-pathnames "txn-log/" src)
                                       :no-such-package-611)))))
          (is-true (and msg (search "GH #611" msg))
                   "not the #611 refusal: ~A" msg)
          (is (null (%tr-vertices g))))))))

;;; --- A slave made from a replay directory ----------------------------------

(test a-slave-made-with-a-replay-dir-restores-the-snapshot
  "The twin of REPLAY into an open graph: MAKE-GRAPH :SLAVE-P
:REPLAY-TXN-DIR restores before the transaction manager exists, so each
batch takes its id from the store's own counter (GH #168).  The master
is a listener that never answers."
  (with-temp-directory (src)
    (with-temp-directory (dst)
      (destructuring-bind (a-id b-id e-id) (%tr-snapshot-source src)
        (let* ((listener (usocket:socket-listen "127.0.0.1" 0))
               (g (let ((graph-db::*restore-objects-per-transaction* 2))
                    (%tr-make-slave
                     dst (usocket:get-local-port listener)
                     :package :graph-db/test
                     :replay-txn-dir
                     (namestring (merge-pathnames "txn-log/" src))))))
          (unwind-protect
               (let ((*graph* g)
                     (graph-db::*cache-enabled* nil))
                 (is (typep g 'graph-db::slave-graph))
                 (let ((a (lookup-vertex a-id))
                       (b (lookup-vertex b-id))
                       (e (lookup-edge e-id)))
                   (is (string= "Ada" (and a (slot-value a 'name))))
                   (is (string= "Bo" (and b (slot-value b 'name))))
                   (is-true e "the edge was not restored")
                   (when e
                     (is (equalp a-id (from e)))
                     (is (equalp b-id (to e)))))
                 ;; Header, three nodes and trailer, two to a batch.
                 (is (= 3 (graph-db::load-highest-transaction-id g))))
            (close-graph g :snapshot-p nil)
            (usocket:socket-close listener)
            (collect-garbage)))))))

(test a-slave-replay-without-a-package-is-refused-before-it-writes
  "GH #611: the make failed after it wrote the store, so the corrected
retry met .dirty and was refused."
  (with-temp-directory (src)
    (with-temp-directory (root)
      (%tr-snapshot-source src)
      (let ((listener (usocket:socket-listen "127.0.0.1" 0))
            (loc (merge-pathnames "slave/" root))
            (txn-dir (namestring (merge-pathnames "txn-log/" src))))
        (unwind-protect
             (let ((port (usocket:get-local-port listener)))
               (dolist (package '(nil :no-such-package-611))
                 (let ((msg (%tr-error-text
                             (lambda ()
                               (%tr-make-slave loc port
                                               :package package
                                               :replay-txn-dir txn-dir)))))
                   (is-true (and msg (search "GH #611" msg))
                            ":PACKAGE ~S: not the #611 refusal: ~A"
                            package msg)
                   (is-false (probe-file loc)
                             ":PACKAGE ~S: the directory was made"
                             package)))
               (let ((g (%tr-make-slave loc port
                                        :package :graph-db/test
                                        :replay-txn-dir txn-dir)))
                 (unwind-protect
                      (is (= 2 (length (%tr-vertices g))))
                   (close-graph g :snapshot-p nil))))
          (usocket:socket-close listener)
          (collect-garbage))))))
