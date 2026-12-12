;;;; The page driver's server (GH #580).
;;;;
;;;; A plain script, in no ASDF system.  The runner quickloads
;;;; graph-db/gui and lack-middleware-mount, loads this file, then
;;;; calls SERVE with a scratch root.  Three graphs; the GUI at / on
;;;; one port and the same app mounted at /gui on another; READY
;;;; ROOT MOUNTED on standard output; then it waits for standard
;;;; input to close (the runner's FIFO).

(defpackage #:graph-db/gui-page-drive
  (:use #:cl #:graph-db)
  (:export #:serve))

(in-package #:graph-db/gui-page-drive)

;;; ---------------------------------------------------------------------
;;; Schema.  Domain-neutral, and every graph's types have names of
;;; their own.
;;; ---------------------------------------------------------------------

;; CODE holds text shaped like a node's id that is no node's: the
;; workbench offers such a cell to the canvas, which refuses it (W2).
(def-vertex shelf ()
  ((name :type string)
   (code))
  :drive-library)

(def-vertex volume ()
  ((title :type string)
   (year)
   (state)
   (tags))
  :drive-library)

(def-vertex atlas (volume)
  ((scale)
   (plate :unique t)
   (region :index string-downcase))
  :drive-library)

(def-vertex stamp ()
  ((ink)
   (mark :type string))
  :drive-library)

(def-vertex reader ()
  ((name :type string))
  :drive-library)

(def-edge holds ()
  ((since))
  :drive-library)

(def-edge cites ()
  ()
  :drive-library)

;; One ordered index, as the suite's find fixture declares its own.
(def-index volume title :drive-library)

(def-vertex folder ()
  ((name :type string))
  :drive-annex)

(def-vertex crate ()
  ((label :type string))
  :drive-damaged)

(defun define-drive-views ()
  "One map view on the live *GRAPH*."
  (def-view volumes-by-title :lessp (volume :drive-library)
    (:map (lambda (v)
            (when (slot-value v 'title)
              (yield (slot-value v 'title) nil))))))

(defparameter *no-node-id* "0123456789abcdef0123456789abcdef")

;; A read's step small enough that the library's 130 nodes take
;; several (design 5.1; the server's own is 10,000).
(defparameter *drive-read-step* 40)

(defun populate-library (graph)
  "Fill GRAPH: 3 shelves; 120 volumes, every tenth without a year;
4 atlases; 2 stamps; Central holds them all and North three; three
cites; one reader, deleted."
  (let ((*graph* graph)
        (volumes '()))
    (define-drive-views)
    (with-transaction ()
      (let ((central (make-shelf :name "Central"))
            (north (make-shelf :name "North")))
        (make-shelf :name "South" :code *no-node-id*)
        (dotimes (i 120)
          (let* ((n (1+ i))
                 (v (make-volume
                     :title (format nil "Volume ~3,'0D" n)
                     :year (unless (= (mod n 10) 7) (+ 1900 n))
                     :state (if (evenp n) :on-shelf :on-loan)
                     :tags (list "drive"
                                 (format nil "bay-~D" (mod n 7))))))
            (push v volumes)
            (make-holds :from central :to v
                        :since (+ 2000 (mod n 20)))
            (when (<= n 3)
              (make-holds :from north :to v :since 2020))))
        (loop for i from 1 to 4
              for region in '("North" "north" "East" "West")
              for year from 2001
              do (make-atlas
                  :title (if (= i 4)
                             (format nil "Atlas 04~A"
                                     (make-string
                                      200 :initial-element #\x))
                             (format nil "Atlas ~2,'0D" i))
                  :plate (format nil "P-~D" i)
                  :region region
                  :scale i
                  :year year))
        ;; INK is an object, for the open node to show as one.
        (make-stamp :mark "Round"
                    :ink '((:colour . "red") (:batch . 7)))
        (make-stamp :mark "Square")
        ;; The first three volumes cite one another, in a ring.
        (let ((a (first volumes))
              (b (second volumes))
              (c (third volumes)))
          (make-cites :from a :to b)
          (make-cites :from b :to c)
          (make-cites :from c :to a))))
    ;; A type whose only node is deleted has a row in the stats (they
    ;; count stored nodes) and an empty list (P4).
    (let (reader)
      (with-transaction ()
        (setq reader (make-reader :name "Gone")))
      (with-transaction ()
        (mark-deleted reader)))
    volumes))

;;; ---------------------------------------------------------------------
;;; The three graphs.
;;; ---------------------------------------------------------------------

(defun store-location (stores name)
  (namestring
   (ensure-directories-exist
    (merge-pathnames (format nil "~A/" name) stores))))

(defun make-library (stores)
  (let ((graph (make-graph :drive-library
                           (store-location stores "drive-library")
                           :buffer-pool-size 1000)))
    (populate-library graph)
    graph))

(defun make-annex (stores)
  (let ((graph (make-graph :drive-annex
                           (store-location stores "drive-annex")
                           :buffer-pool-size 1000)))
    (let ((*graph* graph))
      (with-transaction ()
        (make-folder :name "East")
        (make-folder :name "West")))
    (let ((*graph* graph))
      (close-graph graph :snapshot-p nil))
    graph))

(defun make-damaged (stores)
  (let* ((loc (store-location stores "drive-damaged"))
         (graph (make-graph :drive-damaged loc :buffer-pool-size 1000)))
    (let ((*graph* graph))
      (with-transaction ()
        (make-crate :label "One")))
    (let ((*graph* graph))
      (close-graph graph :snapshot-p nil))
    ;; A closed store with its crash sentinel back: Open answers 409.
    (with-open-file (s (format nil "~A.dirty" loc)
                       :direction :output
                       :if-exists :supersede
                       :if-does-not-exist :create)
      (write-string "dirty" s))
    graph))

;;; ---------------------------------------------------------------------
;;; The listeners.
;;; ---------------------------------------------------------------------

(defun free-tcp-port ()
  "An unused loopback port: bind port 0, read the OS's pick, release."
  (let ((s (usocket:socket-listen "127.0.0.1" 0 :reuse-address t)))
    (unwind-protect (usocket:get-local-port s)
      (usocket:socket-close s))))

(defun start-mounted (port)
  "MAKE-GUI-APP, read-only, mounted at /gui under a one-line host, as
the suite's WITH-MOUNTED-GUI arranges it."
  (let* ((host (lambda (env)
                 (declare (ignore env))
                 (list 200 (list :content-type "text/plain")
                       (list "host application"))))
         (app (lack:builder
               (:mount "/gui" (graph-db.gui:make-gui-app :read-only t))
               host)))
    (graph-db::start-http-listener app :port port :address "127.0.0.1"
                                       :debug nil :silent t)))

(defun serve (root)
  "Build the three graphs under ROOT, serve them, and wait for
standard input to close."
  (let* ((root (uiop:ensure-directory-pathname root))
         (system (namestring
                  (ensure-directories-exist
                   (merge-pathnames "system/" root))))
         (stores (ensure-directories-exist
                  (merge-pathnames "stores/" root))))
    (log:config :error)
    (setf graph-db::*system-directory* system
          graph-db::*store-registry* nil
          graph-db::*type-registry* nil
          graph-db::*system-clock*
          (graph-db::open-system-clock system))
    (let ((root-port (free-tcp-port))
          (step graph-db.gui::*read-step*)
          mounted-port
          mounted)
      (unwind-protect
           (progn
             ;; Set, not bound: the listeners' threads read the
             ;; global value.
             (setf graph-db.gui::*read-step* *drive-read-step*)
             (make-library stores)
             (make-annex stores)
             (make-damaged stores)
             (graph-db.gui:start-gui :port root-port
                                     :bind "127.0.0.1")
             ;; Only now, with the root port held, is the next free
             ;; port certainly another one.
             (setq mounted-port (free-tcp-port))
             (setq mounted (start-mounted mounted-port))
             (format t "READY ~D ~D~%" root-port mounted-port)
             (finish-output)
             (loop (when (eq (read-line *standard-input* nil :eof)
                             :eof)
                     (return))))
        (ignore-errors (graph-db.gui:stop-gui))
        (when mounted
          (ignore-errors (graph-db::stop-http-listener mounted)))
        (setf graph-db.gui::*read-step* step)
        (dolist (name '(:drive-library :drive-annex :drive-damaged))
          (let ((graph (lookup-graph name)))
            (when (and graph (graph-db::graph-open-p graph))
              (let ((*graph* graph))
                (ignore-errors (close-graph graph :snapshot-p nil))))))
        (ignore-errors
         (graph-db::close-system-clock graph-db::*system-clock*))))))
