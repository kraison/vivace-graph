;;;; Shared by both images of tests/spacetime/migrate-across-versions.sh
;;;; (GH #636): the store's sources, and the record image one leaves for
;;;; image two.  Loaded after graph-db/rules, by either engine.

(in-package #:graph-db.spacetime)

(defvar *root* (uiop:getenv "MIGRATE_ROOT"))
(defvar *store* (concatenate 'string *root* "/store/"))
(defvar *expected* (concatenate 'string *root* "/expected.sexp"))

(setf graph-db:*system-directory*
      (namestring (ensure-directories-exist
                   (concatenate 'string *root* "/system/"))))

(def-source xv-host :xv-store
    ((host-id :initarg :host-id :accessor xv-host-id))
  :identity     (:namespace :host :key-slot host-id)
  :space        :none
  :time         :none
  :attribution  :none
  :sensitivity  (:class :public)
  :registration :none
  :indexed-text :none)

(def-source xv-app :xv-store
    ((app-id :initarg :app-id :accessor xv-app-id))
  :identity     (:namespace :app :key-slot app-id)
  :space        :none
  :time         :none
  :attribution  :none
  :sensitivity  (:class :public)
  :registration :none
  :indexed-text :none)

(defun xv-open-clock ()
  (setf graph-db:*system-clock*
        (graph-db:open-system-clock
         (namestring (ensure-directories-exist
                      (concatenate 'string *root* "/clock/"))))))

(defun xv-versions (graph claim)
  "CLAIM's retained versions, oldest first: (stamp epoch confidence
current-p) each, the epoch as CLAIM-COMMIT-EPOCH answers it."
  (reverse
   (loop for (version . nil) in (if (typep claim 'graph-db:edge)
                                     (graph-db:edge-history
                                      graph (graph-db:id claim))
                                     (graph-db:vertex-history
                                      graph (graph-db:id claim)))
         collect (list (local-time:format-rfc3339-timestring
                        nil (claim-version-stamp version))
                       (claim-commit-epoch version)
                       (claim-confidence version)
                       (and (claim-current-p version) t)))))

(defun xv-claim (graph key)
  "The one claim of identity KEY in GRAPH, current over retracted."
  (claim-by-identity-key graph key))

(defvar *checks* 0)
(defvar *failures* 0)

(defmacro xv-check (name form)
  `(progn
     (incf *checks*)
     (if (ignore-errors ,form)
         (format t "~&ok   ~A~%" ,name)
         (progn (incf *failures*)
                (format t "~&FAIL ~A~%" ,name)))))
