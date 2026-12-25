;;;; Multi-device peer-replication test -- DEVICE process (role via REPL_DEVICE_ID).
;;;;
;;;; Two copies run (REPL_DEVICE_ID = "a" scope "alpha", "b" scope "bravo").  Each
;;;; opens an empty device graph and verifies, across seven hub-driven phases, that
;;;; it holds EXACTLY its authority-scoped closed subgraph:
;;;;
;;;; P1 seed -- scope isolation + overlap: A holds inspection-a/fa1/fa2 (+
;;;; shared depot/inspection-s/fs1) and NOT fb1; B holds inspection-b/fb1 (+
;;;; shared)
;;;;                  and NOT fa1/fa2.
;;;;   P2 update   -- the overlap item fs1's status propagates to BOTH devices.
;;;;   P3 re-task  -- fa1 alpha->bravo: A PURGES fa1; B still cannot see it.
;;;;   P4 re-enter -- fa1 bravo->alpha: A re-gains fa1 (PT-2); B unchanged.
;;;;   P5 enter    -- a new item, and a second edit of fs1.
;;;;   P6 merge    -- A and the hub edit fs1 and its edge at once (GH #566).
;;;;   P7 clear    -- A clears a field of fs1.
;;;;
;;;; Exits 0 only if every check passes.

(require :asdf)

(flet ((bail (condition)
         (format *error-output* "~&=== UNHANDLED ~S ===~%~A~%" (type-of condition) condition)
         (ignore-errors
           #+sbcl (sb-debug:print-backtrace :stream *error-output* :count 40)
           #+ecl  (si::tpl-backtrace))
         (ignore-errors (finish-output *error-output*))
         #+sbcl (sb-ext:exit :code 70 :abort t)
         #+ecl  (ext:quit 70)
         #+ccl  (ccl:quit 70)
         #-(or sbcl ecl ccl) (uiop:quit 70)))
  (setf *debugger-hook* (lambda (c hook) (declare (ignore hook)) (bail c)))
  #+ecl (setf ext:*invoke-debugger-hook* (lambda (c hook) (declare (ignore hook)) (bail c))))

(unless (find-package :ql)
  (load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
(with-open-file (s (merge-pathnames "build.log" (or (uiop:getenv "REPL_WORK") #p"/tmp/"))
                   :direction :output :if-exists :append :if-does-not-exist :create)
  (let ((*standard-output* s) (*error-output* s))
    (ql:quickload :graph-db :silent t)))
(in-package :graph-db)
(log:config :error)

(defparameter *id* (or (uiop:getenv "REPL_DEVICE_ID") "a"))   ; "a" or "b"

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
         (format nil "system-device-~A/" *id*)
         ;; Trailing slash: REPL_WORK has none, and MERGE-PATHNAMES
         ;; would otherwise treat its last component as a file name.
         (format nil "~A/" (or (uiop:getenv "REPL_WORK") "/tmp"))))))
(defun dflag (name) (format nil "~A/~A" (uiop:getenv "REPL_WORK") name))
(defun write-flag (name) (with-open-file (s (dflag name) :direction :output
                                            :if-exists :supersede :if-does-not-exist :create)
                           (format s "~A" name)))
(defun done-flag (phase) (write-flag (format nil "~A-~A" *id* phase)))
(defun wait-flag (name &optional (timeout 60))
  (dotimes (i (* timeout 10) nil)
    (when (probe-file (dflag name)) (return t))
    (sleep 0.1)))
(defun dexit (code) #+sbcl (sb-ext:exit :code code) #+ecl (ext:quit code)
                    #+ccl (ccl:quit code) #-(or sbcl ccl ecl) (uiop:quit code))

(defvar *fails* 0)
(defun check (ok fmt &rest args)
  (if ok
      (format t "~&  ok   [~A] ~?~%" *id* fmt args)
      (progn (incf *fails*) (format t "~&  FAIL [~A] ~?~%" *id* fmt args)))
  (finish-output))

(load (merge-pathnames "schema.lisp" *load-pathname*))

(handler-case
    (progn
      (unless (wait-flag "ready")
        (format t "~&DEVICE[~A]: hub never became ready~%" *id*) (dexit 1))
      (let* ((dir    (uiop:getenv "REPL_DEVICE_DIR"))
             (host (or (uiop:getenv "REPL_MASTER_HOST") "localhost"))
             (port   (parse-integer (uiop:getenv "REPL_PORT")))
             (a-p    (string= *id* "a"))
             (origin (if a-p *device-a-origin* *device-b-origin*))
             (g (make-graph :peer-multi-app dir
                            :peer-role :device
                            :origin-id origin
                            :peer-host host
                            :replication-port port
                            :replication-key "multi-secret"
                            :buffer-pool-size 1000)))
        (let ((*graph* g))
          (labels ((names (type) (sort (mapcar (lambda (v) (slot-value v 'name))
                                               (map-vertices #'identity g :collect-p t
                                                                        :vertex-type type))
                                       #'string<))
                   (item-names () (names 'm-item))
                   (vcount () (length (map-vertices #'identity g :collect-p t)))
                   (ecount () (length (map-edges #'identity g :collect-p t)))
                   (item-status (n)
                     (let ((f (first (remove-if-not
                                      (lambda (v) (string= n (slot-value v 'name)))
                                      (map-vertices #'identity g :collect-p t
                                        :vertex-type 'm-item)))))
                       (and f (slot-value f 'status))))
                   (set= (got want) (equal got (sort (copy-list want) #'string<)))
                   (expect-items (want phase)
                     (check (set= (item-names) want)
                            "~A: items = ~S (got ~S)" phase want (item-names))
                     ;; GH #567
                     (check (set= (found-items g) want)
                            "~A: vector search finds them (got ~S)"
                            phase (found-items g)))
                   (expect-vcount (n phase)
                     (check (= n (vcount)) "~A: ~D vertices (got ~D)" phase n (vcount))))

            ;; ---- P1: seed (scope isolation + overlap) ----
            (peer-sync g)
            (if a-p
                (progn
                  (expect-items '("Item-A1" "Item-A2" "Item-S1") "p1")
                  (expect-vcount 6 "p1")
                  (check (= 5 (ecount)) "p1: 5 edges (got ~D)" (ecount))
                  (check (not (member "Item-B1" (item-names) :test 'string=))
                         "p1: isolation -- B's item withheld"))
                (progn
                  (expect-items '("Item-B1" "Item-S1") "p1")
                  (expect-vcount 5 "p1")
                  (check (= 4 (ecount)) "p1: 4 edges (got ~D)" (ecount))
                  (check (not (member "Item-A1" (item-names) :test 'string=))
                         "p1: isolation -- A's item withheld")))
            (check (string= "open" (item-status "Item-S1"))
              "p1: overlap Item-S1 status open")
            (done-flag "p1")

            ;; ---- P2: overlap update propagates to BOTH ----
            (unless (wait-flag "p2-ready") (check nil "hub never readied p2"))
            (peer-sync g)
            (check (string= "done" (item-status "Item-S1"))
                   "p2: overlap Item-S1 status updated (got ~S)" (item-status
                                                                   "Item-S1"))
            (done-flag "p2")

            ;; ---- P3: re-task fa1 alpha->bravo (A purges; B unchanged) ----
            (unless (wait-flag "p3-ready") (check nil "hub never readied p3"))
            (peer-sync g)
            (if a-p
                (progn
                  (expect-items '("Item-A2" "Item-S1") "p3")
                  (expect-vcount 5 "p3")
                  (check (not (member "Item-A1" (item-names) :test 'string=))
                         "p3: Item-A1 PURGED after leaving A's scope"))
                (progn
                  (expect-items '("Item-B1" "Item-S1") "p3")
                  (check (not (member "Item-A1" (item-names) :test 'string=))
                         "p3: Item-A1 still not leaked to B (only path via ~
                          undisclosed inspection-a)")))
            (done-flag "p3")

            ;; ---- P4: re-task fa1 bravo->alpha (A re-enters; B unchanged) ----
            (unless (wait-flag "p4-ready") (check nil "hub never readied p4"))
            (peer-sync g)
            (if a-p
                (progn
                  (expect-items '("Item-A1" "Item-A2" "Item-S1") "p4")
                  (expect-vcount 6 "p4")
                  (check (member "Item-A1" (item-names) :test 'string=)
                         "p4: Item-A1 re-entered A after re-disclosure (PT-2)"))
                (progn
                  (expect-items '("Item-B1" "Item-S1") "p4")
                  (expect-vcount 5 "p4")))
            (done-flag "p4")

            ;; ---- P5: node entering mid-stream (Item-S2) + 2nd op-stream edit
            ;; ----
            (unless (wait-flag "p5-ready") (check nil "hub never readied p5"))
            (peer-sync g)
            (check (member "Item-S2" (item-names) :test 'string=)
                   "p5: new Item-S2 entered scope (shared inspection)")
            (check (string= "archived" (item-status "Item-S1"))
              "p5: Item-S1 2nd edit via op-stream past advanced cursor (got ~S)"
                   (item-status "Item-S1"))
            (if a-p
                (progn
                  (expect-items '("Item-A1" "Item-A2" "Item-S1" "Item-S2") "p5")
                  (expect-vcount 7 "p5"))
                (progn
                  (expect-items '("Item-B1" "Item-S1" "Item-S2") "p5")
                  (expect-vcount 6 "p5")))
            (done-flag "p5")

            ;; ---- P6: A and the hub edit at once, different fields (GH #566) --
            (flet ((expect-shared (want phase)
                     (let ((got (shared-item-state g)))
                       (check (equalp want got)
                              "~A: item and edge = ~S (got ~S)"
                              phase want got))))
              (unless (wait-flag (if a-p "p6-ready" "p6-merged"))
                (check nil "hub never readied p6"))
              (when a-p
                (edit-shared-item g 'note "dev-a"
                                  (lambda (e)
                                    (setf (slot-value e 'checked) "dev-a"
                                          (weight e) 2.5))))
              (peer-sync g)
              (expect-shared '("hub" "dev-a" "hub" "dev-a" 2.5) "p6")
              (check (null (get-peer-conflicts g)) "p6: no conflict")
              (done-flag "p6")

              ;; ---- P7: A clears a field ----
              (unless (wait-flag (if a-p "p7-ready" "p7-merged"))
                (check nil "hub never readied p7"))
              (when a-p
                (edit-shared-item g 'note :unbound #'identity))
              (peer-sync g)
              (expect-shared '("hub" nil "hub" "dev-a" 2.5) "p7")
              (done-flag "p7")))
          (close-graph g :snapshot-p nil)))
      (if (zerop *fails*)
          (progn (format t "~&DEVICE[~A]: PASS~%" *id*) (finish-output) (dexit 0))
          (progn (format t "~&DEVICE[~A]: FAIL (~D failed checks)~%" *id* *fails*)
                 (finish-output) (dexit 1))))
  (error (c)
    (format t "~&DEVICE[~A] ERROR: ~A~%" *id* c) (finish-output)
    (ignore-errors (done-flag "p1") (done-flag "p2") (done-flag "p3")
                   (done-flag "p4") (done-flag "p5")
                   (done-flag "p6") (done-flag "p7"))
    (dexit 1)))
