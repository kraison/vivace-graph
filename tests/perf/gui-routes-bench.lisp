;;;; Benchmark for the GUI's read routes (GH #553).

(defpackage #:graph-db.gui-bench
  (:use #:cl #:graph-db)
  (:export #:run-bench))

(in-package #:graph-db.gui-bench)

(defparameter *bench-graph-name* :gui-bench-graph)

(eval-when (:load-toplevel :execute)
  (setf (gethash *bench-graph-name* graph-db::*schema-node-metadata*) nil))

(def-vertex bench-item ()
  ((label :type string :index t)
   (kind :type string)
   (n :type integer)
   (a :type string)
   (b :type string)
   (c :type string))
  :gui-bench-graph)

(def-index bench-item kind :gui-bench-graph)

(def-vertex bench-hub ()
  ((name :type string))
  :gui-bench-graph)

(def-edge bench-link ()
  ()
  :gui-bench-graph)

(defun free-tcp-port ()
  (let ((s (usocket:socket-listen "127.0.0.1" 0 :reuse-address t)))
    (unwind-protect (usocket:get-local-port s)
      (usocket:socket-close s))))

(defun http-get (port path)
  "GET /api/graphs/gui-bench-graph/PATH; return (values decoded-json status)."
  (let ((url (format nil "http://127.0.0.1:~D/api/graphs/gui-bench-graph/~A"
                     port path)))
    (multiple-value-bind (body status)
        (drakma:http-request url :method :get)
      (let ((str (cond ((null body) "")
                       ((stringp body) body)
                       (t (flexi-streams:octets-to-string
                           body :external-format :utf-8)))))
        (values (when (plusp (length str))
                  (ignore-errors (json:decode-json-from-string str)))
                status)))))

(defun jref (alist key)
  (and (listp alist) (cdr (assoc key alist))))

(defun now-us ()
  "The wall clock in microseconds.  SBCL's internal real time steps
by a millisecond, too coarse for a request of five."
  #+sbcl (multiple-value-bind (s us) (sb-ext:get-time-of-day)
           (+ (* s 1000000) us))
  #-sbcl (round (* 1000000 (get-internal-real-time))
                internal-time-units-per-second))

(defun measure-ms (fn)
  "Run FN once unmeasured, then 5 times; return median ms or :absent."
  (when (eq (funcall fn) :absent)
    (return-from measure-ms :absent))
  (let ((times nil))
    (dotimes (i 5)
      (let ((t0 (now-us)))
        (when (eq (funcall fn) :absent)
          (return-from measure-ms :absent))
        (push (/ (- (now-us) t0) 1000.0d0) times)))
    (nth 2 (sort times #'<))))

(defparameter *search*
  "nodes?type=bench-item&slot=~A&op=~A&value=~A&limit=50~@[&after=~A~]")

(defun search-path (slot op value &optional after)
  (format nil *search* slot op value
          (and after (drakma:url-encode after :utf-8))))

(defun populate-bench-graph (graph items)
  "Populate GRAPH with ITEMS bench-item nodes, 20 hubs, and links."
  (let* ((*graph* graph)
         (hubs (make-array 20))
         (hub-id nil)
         (brief-ids nil)
         (batch 5000))
    (with-transaction ()
      (dotimes (h 20)
        (setf (aref hubs h)
              (make-bench-hub :name (format nil "hub-~D" h)))))
    (setq hub-id (string-id (aref hubs 0)))
    (loop for start from 0 below items by batch do
      (let ((end (min items (+ start batch))))
        (with-transaction ()
          (loop for i from start below end do
            (let ((item (make-bench-item
                         :label (format nil "item-~7,'0D" i)
                         :kind (format nil "kind-~D" (mod i 10))
                         :n i
                         :a "alpha"
                         :b "beta"
                         :c "gamma")))
              (when (< i 100)
                (push (string-id item) brief-ids))
              (make-bench-link :from (aref hubs (mod i 20))
                               :to item))))))
    (values hub-id (format nil "~{~A~^,~}" (nreverse brief-ids)))))

(defun deep-place (port items)
  "The NEXT of a read that has passed three quarters of ITEMS, or NIL
where the route does not read yet."
  (let ((after nil))
    (loop
      (let ((json (http-get port (search-path "a" "is" "no-such-value"
                                              after))))
        (unless (equal (jref json :how) "read")
          (return nil))
        (let ((next (jref json :next)))
          (when (or (null next)
                    (>= (* 4 (or (jref json :read) 0)) (* 3 items)))
            (return (or next after)))
          (setq after next))))))

(defun measure-steps (port after)
  "Median ms of five consecutive steps of the read from AFTER, each
over nodes no request has read; :ABSENT where the route does not read."
  (let ((times nil))
    (dotimes (i 5)
      (let* ((t0 (now-us))
             (json (http-get port (search-path "a" "is" "no-such-value"
                                               after))))
        (unless (equal (jref json :how) "read")
          (return-from measure-steps :absent))
        (push (/ (- (now-us) t0) 1000.0d0) times)
        (setq after (jref json :next))
        (unless after (return))))
    (nth (floor (length times) 2) (sort times #'<))))

(defun run-measures (port hub-id brief-ids items)
  "Run the 9 route benchmarks against PORT and print results."
  (flet ((req-200 (path)
           (multiple-value-bind (json status) (http-get port path)
             (declare (ignore json))
             (if (= status 404) :absent t)))
         (req-how (path expected-how)
           (multiple-value-bind (json status) (http-get port path)
             (if (or (= status 404)
                     (not (equal (jref json :how) expected-how)))
                 :absent
                 json)))
         (emit (name val)
           (format t "~A~C~A~%"
                   name #\Tab
                   (if (eq val :absent) "absent" (format nil "~,2F" val)))))
    ;; First what both the old routes and the new have, so the before
    ;; and the after meet the same caches; the big reads go last.
    (emit "nodes-50"
          (measure-ms (lambda () (req-200 "nodes?type=bench-item&limit=50"))))
    (emit "stats" (measure-ms (lambda () (req-200 "stats"))))
    (emit "node-hub"
          (measure-ms (lambda () (req-200 (format nil "node/~A" hub-id)))))
    (emit "neighborhood-100"
          (measure-ms
           (lambda ()
             (req-200 (format nil "neighborhood/~A?limit=100" hub-id)))))
    (emit "neighbors-20"
          (measure-ms
           (lambda ()
             (req-200
              (format nil "neighbors/~A?type=bench-link~A" hub-id
                      "&direction=out&limit=20")))))
    (emit "briefs-100"
          (measure-ms
           (lambda ()
             (req-200 (format nil "briefs?ids=~A" brief-ids)))))
    (emit "nodes-index-starts"
          (measure-ms
           (lambda ()
             (req-how (search-path "label" "starts" "item-00001")
                      "index"))))
    ;; The first page and the one after it: two requests.
    (emit "nodes-index-is-low"
          (measure-ms
           (lambda ()
             (let* ((res (req-how (search-path "kind" "is" "kind-3")
                                  "index"))
                    (next (and (listp res) (jref res :next))))
               (if next
                   (req-how (search-path "kind" "is" "kind-3" next)
                            "index")
                   :absent)))))
    ;; Steps over nodes not read since the graph was opened: the
    ;; first five of a read, then five from three quarters into the
    ;; type, which adds the walk to AFTER (design 5.1).
    (emit "nodes-read-step" (measure-steps port nil))
    (let ((deep (deep-place port items)))
      (emit "nodes-read-deep"
            (if deep (measure-steps port deep) :absent)))))

(defun run-bench (&optional (items 400000))
  "Build a scratch graph of ITEMS nodes, start the GUI, and bench routes."
  (log:config :error)
  (let* ((old-dir graph-db::*system-directory*)
         (old-reg graph-db::*store-registry*)
         (old-type-reg graph-db::*type-registry*)
         (tmp (uiop:temporary-directory))
         (tag (format nil "~D-~D" (get-universal-time) (random 1000000)))
         (sys-dir (merge-pathnames
                   (format nil "graph-db-gui-bench-sys-~A/" tag) tmp))
         (db-dir (merge-pathnames
                  (format nil "graph-db-gui-bench-db-~A/" tag) tmp))
         (port (free-tcp-port)))
    (ensure-directories-exist sys-dir)
    (ensure-directories-exist db-dir)
    (setf graph-db::*system-directory* (namestring sys-dir)
          graph-db::*store-registry* nil
          graph-db::*type-registry* nil)
    (unwind-protect
         (progn
           (setf graph-db::*system-clock*
                 (graph-db::open-system-clock graph-db::*system-directory*))
           (let ((graph (make-graph *bench-graph-name* (namestring db-dir)
                                    :buffer-pool-size 1000)))
             (multiple-value-bind (hub-id brief-ids)
                 (populate-bench-graph graph items)
               ;; Closed and opened again: a request reads its nodes
               ;; from the store, not from what the writes left cached.
               (close-graph graph :snapshot-p nil)
               (open-graph *bench-graph-name* (namestring db-dir)
                           :buffer-pool-size 1000)
               (graph-db.gui:start-gui :port port :bind "127.0.0.1")
               (sleep 0.3)
               (run-measures port hub-id brief-ids items))))
      (ignore-errors (graph-db.gui:stop-gui))
      (let ((live (lookup-graph *bench-graph-name*)))
        (when live
          (ignore-errors (close-graph live :snapshot-p nil))))
      (ignore-errors (graph-db::close-system-clock graph-db::*system-clock*))
      (setf graph-db::*system-clock* nil
            graph-db::*system-directory* old-dir
            graph-db::*store-registry* old-reg
            graph-db::*type-registry* old-type-reg)
      (ignore-errors
       (uiop:delete-directory-tree sys-dir :validate t
                                           :if-does-not-exist :ignore))
      (ignore-errors
       (uiop:delete-directory-tree db-dir :validate t
                                          :if-does-not-exist :ignore)))))
