;;;; tests/store-exchange-tests.lisp -- a store made on Linux and one made
;;;; on Windows, opened here: closed, left open, and killed in the middle
;;;; of a commit (GH #10010).  tests/store-exchange.sh makes the fixtures;
;;;; tests/README.md says when to make them again.

(in-package #:graph-db/test)

(def-suite store-exchange-suite
  :description "Stores moved between operating systems."
  :in graph-db-suite)

(in-suite store-exchange-suite)

(defparameter *sx-systems* '("linux" "windows" "linux-v3" "windows-v3")
  "The fixtures.  The last two are of storage version 3, before the commit
log: their commits are .txn files, which the first open settles.")

;;; --- What is written -------------------------------------------------------

(defun %sx-turn (n)
  "What visit N writes to the store *GRAPH*, 0 to a new one.  No two rows of
the view get one key: those come in the order of their ids, which differ
from store to store."
  (if (zerop n)
      (progn (%cs-fill) (%cs-commit))
      (with-transaction ()
        (let ((a (copy (%cs-find "a"))) (d (%cs-find "d")))
          (setf (slot-value a 'size) (+ 4 n)
                (slot-value a 'label) (if (oddp n) "a" "b"))
          (save a)
          (when (= n 1) (%cs-new "c" 3))
          (when (= n 2) (mark-deleted (%cs-find "c")))
          (make-cs-link :from d :to a)))))

(defun %sx-open (root new-p)
  "Open, or make, the store of the directory ROOT."
  (let ((path (namestring (merge-pathnames "store/" root))))
    (if new-p
        (make-graph :cs-graph path :buffer-pool-size 1000)
        (open-graph :cs-graph path :buffer-pool-size 1000
                                   :if-not-closed :recover))))

(defmacro with-sx-system ((root) &body body)
  "Run BODY with the system directory of the directory ROOT."
  `(let ((graph-db::*system-directory*
           (namestring (ensure-directories-exist
                        (merge-pathnames "system/" ,root))))
         (graph-db::*type-registry* nil))
     ,@body))

(defun %sx-visit (root n)
  "Open the store of ROOT, do visit N and close it.  => how it read when it
was opened."
  (let* ((g (%sx-open root (zerop n))) (*graph* g))
    (unwind-protect (prog1 (unless (zerop n) (%cs-state g))
                      (%sx-turn n))
      (%cs-close g))))

(defun %sx-look (root)
  "How the store of ROOT reads after an open."
  (let ((g (%sx-open root nil)))
    (unwind-protect (%cs-state g)
      (%cs-close g))))

(defun %sx-home (last)
  "How a store that never moved reads after each of the visits up to LAST."
  (with-temp-directory (root)
    (with-sx-system (root)
      (loop for n from 0 to last
            do (%sx-visit root n)
            collect (%sx-look root)))))

;;; --- The fixtures ----------------------------------------------------------

(defun %sx-make (root which)
  "Write what tests/store-exchange.sh packs of WHICH into the directory
ROOT, and end the process at once: :CLOSED a store, with its snapshot; :OPEN one
that nobody closed; :KILLED, given a closed one, that store half way through
the writes of visit 1."
  (let ((root (uiop:ensure-directory-pathname root)))
    (with-sx-system (root)
      (let* ((g (%sx-open root (not (eq which :killed)))) (*graph* g))
        (ecase which
          (:closed
           (%sx-turn 0)
           (graph-db::snapshot g)
           (uiop:copy-file
            (first (directory (merge-pathnames "store/txn-log/snap-*.*"
                                               root)))
            (merge-pathnames "moved.snap" root))
           (%cs-close g))
          (:open (%sx-turn 0))
          (:killed
           (let ((calls 0))
             (%af-call-swapping
              'graph-db::store-planned-steps
              (lambda (old)
                (lambda (&rest arguments)
                  (when (= (incf calls) 2)
                    (uiop:quit 0 nil))
                  (apply old arguments)))
              (lambda () (%sx-turn 1))))
           ;; Not reached.
           (uiop:quit 1 nil)))
        (finish-output)
        (uiop:quit 0 nil)))))

(defmacro with-moved-stores ((directory system) &body body)
  "Bind DIRECTORY to a scratch directory with the stores made on SYSTEM."
  `(with-temp-directory (,directory)
     (unpack-fixture (format nil "store-from-~A.tar.gz" ,system) ,directory)
     ,@body))

(defun %sx-check (which visit)
  "The store WHICH of each system, last written by visit VISIT, reads as one
that never moved, and so it does after the next visit."
  (let ((home (%sx-home (1+ visit))))
    ;; An error in place of a read is a symbol.
    (is-true (loop for state in home
                   always (loop for (nil read) on state by #'cddr
                                always (consp read))))
    (dolist (system *sx-systems*)
      (with-moved-stores (directory system)
        (let ((root (merge-pathnames which directory)))
          (with-sx-system (root)
            (is (equal (nth visit home) (%sx-visit root (1+ visit)))
                "~A from ~A arrived otherwise" which system)
            (is (equal (nth (1+ visit) home) (%sx-look root))
                "~A from ~A took a visit otherwise" which system)))))))

;;; --- The tests -------------------------------------------------------------

(test a-moved-store-reads-as-one-made-here
  (%sx-check "closed/" 0))

(test a-moved-store-that-was-left-open-is-whole
  (%sx-check "open/" 0))

(test a-moved-store-killed-in-a-commit-recovers
  "The commit had its record or its .txn file, so all of it is there."
  (%sx-check "killed/" 1))

(test a-moved-snapshot-replays
  (let ((home (first (%sx-home 0))))
    (dolist (system *sx-systems*)
      (with-moved-stores (directory system)
        (with-temp-directory (root)
          (with-sx-system (root)
            (let* ((g (%sx-open root t)) (*graph* g))
              (unwind-protect
                   (progn
                     (%cs-view)
                     (graph-db::recreate-graph
                      g (namestring (merge-pathnames "closed/moved.snap"
                                                     directory))
                      :package-name :graph-db/test)
                     (is (equal home (%cs-state g))
                         "The snapshot from ~A replays otherwise" system))
                (%cs-close g)))))))))
