;;;; A commit on a disk that is almost full (GH #10008).
;;;;
;;;; Where a store's files have holes, a full disk shows up at a write to
;;;; mapped memory, half way through a commit.  So the room is asked for
;;;; first; docs/windows.md.  %DISK-ROOM is swapped here, so these run on
;;;; every platform.

(in-package #:graph-db/test)

(def-suite disk-room-suite
  :description "Commits and replays on a disk that is almost full."
  :in graph-db-suite)

(in-suite disk-room-suite)

(defmacro with-disk-room ((octets) &body body)
  "Run BODY while the engine is told that OCTETS, a form, are free."
  (let ((old (gensym "OLD")) (path (gensym "PATH")))
    `(call-with-engine-function
      'graph-db::%disk-room
      (lambda (,old)
        (declare (ignore ,old))
        (lambda (,path) (declare (ignore ,path)) ,octets))
      (lambda () ,@body))))

(defvar *dr-enough* (+ *minimum-disk-room* (expt 2 20))
  "The minimum, and room for a small transaction.")

(defun %dr-transaction-files (g)
  (append (%rl-files g "txn") (%rl-files g "txn-tmp")))

(test a-commit-on-a-low-disk-is-refused
  "Before it writes anything; with room again the graph goes on."
  (%rl-with-store (path)
    (%rl-with-graph (g (%af-make path))
      (let ((low (1- *minimum-disk-room*)))
        (handler-case
            (progn (with-disk-room (low) (%af-add "x"))
                   (fail "the commit was not refused"))
          (disk-room-low-error (c)
            (is (eql low (disk-room-low-room c)))
            (is (equal path (namestring (disk-room-low-location c))))
            (is (search "255 MB" (princ-to-string c)))))
        (is (null (%dr-transaction-files g)))
        (is (null (%af-find "x")))
        (is (null (%af-state g)))
        (with-disk-room (*dr-enough*) (%af-add "x"))
        (is-true (%af-find "x"))
        (with-disk-room (low)
          (let ((*minimum-disk-room* nil)) (%af-add "y")))
        (is-true (%af-find "y"))))))

(test a-commit-asks-for-room-by-its-size
  "Applied, one takes about its log file's size again, small nodes with
indexes more.  Refused once the file is written, which goes again."
  (%rl-with-store (path)
    (%rl-with-graph (g (%af-make path))
      (let ((label (make-string (expt 2 20) :initial-element #\a)))
        (handler-case
            (progn (with-disk-room (*dr-enough*) (%af-add "x" :label label))
                   (fail "the commit was not refused"))
          (disk-room-low-error (c)
            (is (eql *dr-enough* (disk-room-low-room c)))
            (is (< (* 2 (expt 2 20))
                   (- (disk-room-low-needed c) *minimum-disk-room*)
                   (* 2.1 (expt 2 20))))
            (is (search "257 MB free" (princ-to-string c)))
            (is (search "259 MB" (princ-to-string c)))))
        (is (null (%dr-transaction-files g)))
        (is (null (%af-find "x")))
        (with-disk-room (*dr-enough*) (%af-add "y"))
        (with-disk-room ((+ *dr-enough* (* 2 (expt 2 20))))
          (%af-add "x" :label label))
        (is (equal label (%af-label "x")))))))

(test a-bulk-load-on-a-low-disk-is-refused
  "It writes no log file that would fail."
  (%rl-with-store (path)
    (%rl-with-graph (g (%af-make path))
      (setf (graph-db:wal-suppressed-p g) t)
      (signals disk-room-low-error (with-disk-room (0) (%af-add "x")))
      (is (null (%af-find "x")))
      (%af-add "x")
      (is-true (%af-find "x")))))

(test a-disk-whose-room-is-not-known-refuses-nothing
  (%rl-with-store (path)
    (%rl-with-graph (g (%af-make path))
      (with-disk-room (nil) (%af-add "x"))
      (with-disk-room ((error "injected")) (%af-add "y"))
      (is (= 2 (length (%af-state g)))))))

(test reading-needs-no-room
  (%rl-with-store (path)
    (%rl-with-graph (g (%af-make path))
      (%af-add "x")
      (with-disk-room (0)
        (is (equal "new" (with-transaction () (%af-label "x"))))))))

(test a-replay-on-a-low-disk-waits
  "The open is refused with the transaction's file still there; one with
room replays it."
  (%rl-with-store (path)
    (%rl-with-graph (g (%af-make path))
      (catch 'killed
        (setf graph-db::*after-apply-tx-writes-hook*
              (lambda () (throw 'killed nil)))
        (%af-add "x")))
    (flet ((files () (directory (merge-pathnames "tx/*.txn" path))))
      (is (= 1 (length (files))))
      (dolist (room (list 0 *minimum-disk-room*))
        (signals disk-room-low-error
          (with-disk-room (room) (close-graph (%af-open path))))
        (is (= 1 (length (files)))))
      (%rl-with-graph (g (%af-open path))
        (is-true (%af-find "x"))
        (is (null (files))))
      ;; Nothing to replay: it opens.
      (with-disk-room (0)
        (%rl-with-graph (g (%af-open path))
          (is-true (%af-find "x")))))))

(test a-memory-graph-asks-for-no-room
  "It maps no files: its log write fails by itself."
  (with-temp-directory (dir)
    (let ((g (graph-db::make-memory-graph :oh-mem-graph (namestring dir))))
      (unwind-protect
           (let ((*graph* g))
             (with-disk-room (0)
               (with-transaction () (make-oh-mem-thing :label "x")))
             (is (= 1 (length (map-vertices #'identity g :collect-p t)))))
        (close-graph g :snapshot-p nil)))))
