;;;; Image one of tests/spacetime/migrate-across-versions.sh (GH #636):
;;;; the engine at this unit's base commit writes a store in the old
;;;; forms -- a relation between two things as vertex claims, a claim
;;;; citing a claim by key, derivation key records -- and records what
;;;; its readers answer, for image two to check after the migration.

(require :asdf)
(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(let ((*standard-output* (make-broadcast-stream))
      (*error-output* (make-broadcast-stream)))
  (ql:quickload :graph-db/rules :silent t))
(format t "~&migrate: image one, graph-db from ~A~%"
        (asdf:system-source-directory :graph-db/core))

(load (merge-pathnames "common.lisp" *load-truename*))
(in-package #:graph-db.spacetime)

(def-claim-classes xv-fact :xv-store)
(graph-db.rules:def-rules-schema :xv-store)

(xv-open-clock)
(defvar *g* (graph-db:make-graph :xv-store *store*
                                 :system-clock graph-db:*system-clock*))

(defun runs (host)
  (make-xv-fact-binary
   :graph *g* :subject-namespace :host :subject-key host
   :relation "runs" :object-namespace :app :object-key "web"
   :producer "scan" :standing :observed))

(defvar *h1* nil)
(defvar *h2* nil)
(defvar *noted* nil)

(graph-db:with-transaction (:graph *g*)
  (make-xv-host :graph *g* :host-id "h1")
  (make-xv-host :graph *g* :host-id "h2")
  (make-xv-app :graph *g* :app-id "web"))
(graph-db:with-transaction (:graph *g*)
  (setf *h1* (runs "h1") *h2* (runs "h2")))
;; Two later versions of h1's claim, one commit each.
(dolist (c '(0.5d0 0.7d0))
  (graph-db:with-transaction (:graph *g*)
    (let ((copy (graph-db:copy (xv-claim *g* (claim-identity-key *h1*)))))
      (setf (claim-confidence copy) c)
      (graph-db:save copy))))
;; A claim about a claim, by key: the old form of a citation.
(graph-db:with-transaction (:graph *g*)
  (setf *noted*
        (make-xv-fact-binary
         :graph *g* :subject-namespace :host :subject-key "h1"
         :relation "noted" :object-namespace :claim
         :object-key (claim-identity-key *h1*)
         :producer "analyst" :standing :observed)))
;; A rule over the relation: its derivations are key records here.
(graph-db:with-transaction (:graph *g*)
  (graph-db.rules:make-rule
   :graph *g* :name "xv-hosts" :version "1" :family "xv-fact"
   :head "(claim ?c xv-fact \"app\" \"web\" \"hosted-on\" \"host\" ?h)"
   :body "(claim ?p xv-fact \"host\" ?h \"runs\" \"app\" \"web\")"))
(graph-db.rules:run-rule *g* "xv-hosts")
;; Retracted after the rule ran, so its derivation stays on record.
(graph-db:with-transaction (:graph *g*)
  (retract-claim (xv-claim *g* (claim-identity-key *h2*))))

(defun keys (claims) (sort (mapcar #'claim-identity-key claims) #'string<))

(let* ((h1 (xv-claim *g* (claim-identity-key *h1*)))
       (h2 (xv-claim *g* (claim-identity-key *h2*)))
       (noted (xv-claim *g* (claim-identity-key *noted*)))
       (derived (claims-by-producer *g* 'xv-fact "rule/xv-hosts"))
       (h1-versions (xv-versions *g* h1))
       (record
         (list
          :h1 (claim-identity-key h1)
          :h2 (claim-identity-key h2)
          :noted (claim-identity-key noted)
          :h1-versions h1-versions
          :h2-versions (xv-versions *g* h2)
          :noted-versions (xv-versions *g* noted)
          :h1-old-id (graph-db:string-id h1)
          :derived (keys derived)
          :premises (loop for d in derived
                          collect (cons (claim-identity-key d)
                                        (keys (graph-db.rules:premises-of
                                               *g* d))))
          :dependents (keys (graph-db.rules:dependents-of *g* h1))
          ;; As of the first version's epoch, the first version.
          :as-of-first
          (let ((v (first (claims-touching
                           *g* 'xv-fact :host "h1" :role :subject
                           :relation "runs"
                           :as-of-epoch (second (first h1-versions))))))
            (and v (claim-confidence v))))))
  (with-open-file (out *expected* :direction :output :if-exists :supersede)
    (let ((*print-readably* nil) (*package* (find-package :keyword)))
      (prin1 record out)))
  (format t "~&migrate: image one recorded ~D derived claims, ~D versions~%"
          (length (getf record :derived)) (length h1-versions)))

(graph-db:close-graph *g*)
(graph-db:close-system-clock graph-db:*system-clock*)
(format t "~&migrate: image one wrote the store~%")
