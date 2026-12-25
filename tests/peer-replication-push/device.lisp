;;;; Peer-replication PUSH conflict test -- DEVICE process (B2d-2b).
;;;;
;;;; Opens an empty device graph, pulls the record, edits it LOCALLY --
;;;; releases the alert (DANGER -> SAFE) and rewrites the note in a second
;;;; commit -- then PEER-SYNCs again, which pulls
;;;; (a no-op here) and then PUSHES the two authored ops to the hub.  The device keeps
;;;; its own SAFE value (a loser doesn't converge via pull until B3); the hub verifies
;;;; that its re-home rejected the release.  Exits 0 iff its local checks pass.
;;;;
;;;; Last it edits a record of its own before three syncs that ship that record:
;;;; each must leave the edit (GH #564).  The hub withdraws a record before the
;;;; last of them (GH #569).

(require :asdf)

(flet ((bail (condition)
         (format *error-output* "~&=== UNHANDLED ~S ===~%~A~%"
                 (type-of condition) condition)
         (ignore-errors
           #+sbcl (sb-debug:print-backtrace :stream *error-output* :count 40)
           #+ecl  (si::tpl-backtrace))
         (ignore-errors (finish-output *error-output*))
         #+sbcl (sb-ext:exit :code 70 :abort t)
         #+ecl  (ext:quit 70)
         #+ccl  (ccl:quit 70)
         #-(or sbcl ecl ccl) (uiop:quit 70)))
  (setf *debugger-hook* (lambda (c hook) (declare (ignore hook)) (bail c)))
  #+ecl (setf ext:*invoke-debugger-hook*
              (lambda (c hook) (declare (ignore hook)) (bail c))))

(unless (find-package :ql)
  (load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
(with-open-file (s (merge-pathnames "build.log"
                                    (or (uiop:getenv "REPL_WORK") #p"/tmp/"))
                   :direction :output
                   :if-exists :append :if-does-not-exist :create)
  (let ((*standard-output* s) (*error-output* s))
    (ql:quickload :graph-db :silent t)))
(in-package :graph-db)
;; Provenance: prove WHICH tree this process loaded (GH #260).
(format t "~&SOURCE: ~A~%" (asdf:system-source-directory :graph-db))
(finish-output)

;;; Type-ids come from the image-level registry in *SYSTEM-DIRECTORY* (GH
;;; #186), so this process needs one before it opens anything.  Its OWN,
;;; under REPL_WORK: these harnesses exist because hub and device are
;;; separate IMAGES, and a shared registry would quietly undo that.  Both
;;; ends evaluate one schema.lisp in one order, so their registries agree
;;; and the handshake's registry check (D15) passes -- which is the point.
;;;
;;; SETF, not a LET around the body: replication runs on threads that do
;;; not inherit dynamic bindings.
(setf *system-directory*
      (namestring
       (ensure-directories-exist
        (merge-pathnames
         "system-device/"
         ;; Trailing slash: REPL_WORK has none, and MERGE-PATHNAMES
         ;; would otherwise treat its last component as a file name.
         (format nil "~A/" (or (uiop:getenv "REPL_WORK") "/tmp"))))))
(log:config :error)

(defun dflag (name) (format nil "~A/~A" (uiop:getenv "REPL_WORK") name))
(defun write-flag (name) (with-open-file (s (dflag name) :direction :output
                                            :if-exists :supersede
                                            :if-does-not-exist :create)
                           (format s "~A" name)))
(defun wait-flag (name &optional (timeout 60))
  (dotimes (i (* timeout 10) nil)
    (when (probe-file (dflag name)) (return t))
    (sleep 0.1)))
(defun dexit (code) #+sbcl (sb-ext:exit :code code)
                    #+ccl (ccl:quit code)
                    #+ecl (ext:quit code)
                    #-(or sbcl ccl ecl) (uiop:quit code))

(defvar *fails* 0)
(defun check (ok fmt &rest args)
  (if ok
      (format t "~&  ok   ~?~%" fmt args)
      (progn (incf *fails*) (format t "~&  FAIL ~?~%" fmt args)))
  (finish-output))

(load (merge-pathnames "schema.lisp" *load-pathname*))

(handler-case
    (progn
      (unless (wait-flag "ready")
        (format t "~&DEVICE: hub never became ready~%") (dexit 1))
      (let* ((dir  (uiop:getenv "REPL_DEVICE_DIR"))
             (host (or (uiop:getenv "REPL_MASTER_HOST") "localhost"))
             (port (parse-integer (uiop:getenv "REPL_PORT")))
             ;; REPL_DEVICE_MEMORY -> in-memory device (memory-peer-graph); the
             ;; authored-write / push path is identical (the ship mobile config).
             (g (if (uiop:getenv "REPL_DEVICE_MEMORY")
                    (make-memory-graph :push-test-app dir
                                       :peer-role :device
                                       :origin-id *device-origin*
                                       :peer-host host
                                       :replication-port port
                                       :replication-key "peer-secret"
                                       :merge-policy (push-merge-policy)
                                       :lazy (and (uiop:getenv "REPL_DEVICE_LAZY") t))
                    (make-graph :push-test-app dir
                                :peer-role :device
                                :origin-id *device-origin*
                                :peer-host host
                                :replication-port port
                                :replication-key "peer-secret"
                                :merge-policy (push-merge-policy)
                                :buffer-pool-size 1000))))
        (let ((*graph* g))
          (flet ((the-record ()
                   (first (map-vertices #'identity g :collect-p t :vertex-type
                            'pf-record))))
            ;; --- pull the seed ---
            (peer-sync g)
            (let ((f (the-record)))
              (check (and f (equal "DANGER" (slot-value f 'alert)))
                     "pull: seeded record, alert DANGER (got ~S)"
                     (and f (slot-value f 'alert)))
              (check (and f (equal "hub-note" (slot-value f 'note)))
                     "pull: seeded note hub-note (got ~S)" (and f (slot-value f 'note))))
            ;; --- edit locally: release the alert, then rewrite the note ---
            (with-transaction ()
              (let ((v (copy (the-record)))) (setf (slot-value v 'alert) "SAFE")
                (save v)))
            (with-transaction ()
              (let ((v (copy (the-record)))) (setf (slot-value v 'note)
                                               "device-note") (save v)))
            (let ((f (the-record)))
              (check (equal "SAFE" (slot-value f 'alert))
                     "local edit applied on the device (alert SAFE)")
              (check (equal "device-note" (slot-value f 'note))
                     "local note edit applied on the device"))
            ;; --- push: peer-sync pulls (no-op) then pushes the two authored ops ---
            (peer-sync g)
            (check (> (load-peer-push-ack g) 0)
                   "push-ack advanced past the pushed ops (got ~D)" (load-peer-push-ack g))
            ;; the loser's own copy stays SAFE (no convergence-via-pull until B3)
            (check (equal "SAFE" (slot-value (the-record) 'alert))
                   "device keeps its own SAFE value after the push"))
          (write-flag "pushed")
          ;; Let the hub verify its re-homed state before we tear down the socket.
          (wait-flag "hub-verified")
          ;; --- what a hook on the hub edits after our op comes back (#562) ---
          (let ((seeded (id (first (map-vertices #'identity g :collect-p t
                                                 :vertex-type 'pf-record)))))
            (with-transaction ()
              (let ((v (copy (lookup-vertex seeded))))
                (setf (slot-value v 'name) "by-device")
                (save v)))
            (peer-sync g)                 ; pushes the rename
            (peer-sync g)                 ; pulls what the hook made of it
            (let ((name (slot-value (lookup-vertex seeded) 'name)))
              (check (equal "by-hook" name)
                     "the hook's edit reached the author (got ~S)" name)))
          ;; --- a pull that ships a record leaves its unpushed edit (#564) ---
          (let ((made (id (with-transaction ()
                            (make-pf-record :name "made-by-device" :note "new"
                                            :alert "SAFE" :disclosable 1)))))
            (peer-sync g)
            (flet ((edit-and-sync (note what &rest options)
                     (with-transaction ()
                       (let ((v (copy (lookup-vertex made))))
                         (setf (slot-value v 'note) note)
                         (save v)))
                     (apply #'peer-sync g options)
                     (let ((now (slot-value (lookup-vertex made) 'note)))
                       (check (equal note now)
                              "the edit outlives ~A (got ~S)" what now))))
              (edit-and-sync "first" "the first pull of a record made here")
              (edit-and-sync "second" "a full resync" :full-resync t)
              (flet ((withdrawn ()
                       (find "withdrawn"
                             (map-vertices #'identity g :collect-p t
                                           :vertex-type 'pf-record)
                             :key (lambda (v) (slot-value v 'name))
                             :test #'equal)))
                (check (withdrawn) "a record of the hub's is here")
                (write-flag "forget-device")
                (unless (wait-flag "device-forgotten")
                  (check nil "the hub never registered the device again"))
                (edit-and-sync "third" "the pull after a hub restart")
                (check (null (withdrawn))
                       "the record withdrawn before the restart is gone"))))
          ;; An edit that takes its own record out of the device's scope: the
          ;; hub has not been told that the device holds it.
          (let ((closed (id (with-transaction ()
                              (make-pf-record :name "closed-by-device"
                                              :note "new" :alert "SAFE"
                                              :disclosable 1)))))
            (peer-sync g)
            (with-transaction ()
              (let ((v (copy (lookup-vertex closed))))
                (setf (slot-value v 'disclosable) 0)
                (save v)))
            (peer-sync g)
            (check (null (lookup-vertex closed))
                   "a record that left the scope by its own edit is purged"))
          ;; The full resync brought the alert the hub had kept.  Release it
          ;; again: the reopen below looks for an authored SAFE.
          (flet ((the-seeded ()
                   (find "by-hook" (map-vertices #'identity g :collect-p t
                                                 :vertex-type 'pf-record)
                         :key (lambda (v) (slot-value v 'name))
                         :test #'equal)))
            (check (equal "DANGER" (slot-value (the-seeded) 'alert))
                   "a full resync brings the hub's alert (got ~S)"
                   (slot-value (the-seeded) 'alert))
            (with-transaction ()
              (let ((v (copy (the-seeded))))
                (setf (slot-value v 'alert) "SAFE")
                (save v))))
          ;; --- LAZY: fault-on-access reopen of the authored subgraph ---
          (if (uiop:getenv "REPL_DEVICE_LAZY")
              (progn
                (checkpoint-memory-graph g)
                (close-graph g :snapshot-p nil)
                (let ((g2 (open-memory-graph :push-test-app dir :lazy t)))
                  (let ((*graph* g2))
                    (check (loop for v being the hash-values of
                                 (mem-table-data (vertex-table g2))
                                 always (lznode-p v))
                           "lazy: reopen built no live node (fault-on-access)")
                    (let ((f (find "by-hook"
                                   (map-vertices #'identity g2 :collect-p t
                                                 :vertex-type 'pf-record)
                                   :key (lambda (v) (slot-value v 'name))
                                   :test #'equal)))
                      (check (and f (equal "SAFE" (slot-value f 'alert)))
                     "lazy: authored alert SAFE survives reopen + materializes")
                      (check (and f (equal "device-note" (slot-value f 'note)))
                             "lazy: authored note survives reopen + materializes")))
                  (close-graph g2 :snapshot-p nil)))
              (close-graph g :snapshot-p nil))))
      (write-flag "device-done")
      (if (zerop *fails*)
          (progn (format t "~&DEVICE: PASS~%") (finish-output) (dexit 0))
          (progn (format t "~&DEVICE: FAIL (~D failed checks)~%" *fails*)
                 (finish-output) (dexit 1))))
  (error (c)
    (format t "~&DEVICE ERROR: ~A~%" c) (finish-output)
    (ignore-errors (write-flag "pushed"))
    (ignore-errors (write-flag "device-done"))
    (dexit 1)))
