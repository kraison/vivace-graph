;;;; Image two of tests/spacetime/migrate-across-versions.sh (GH #636):
;;;; this checkout declares "runs" and "noted" links, refuses image
;;;; one's store at a plain open, migrates it with :MIGRATE, and checks
;;;; each answer image one recorded.

(require :asdf)
(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(let ((*standard-output* (make-broadcast-stream))
      (*error-output* (make-broadcast-stream)))
  (ql:quickload :graph-db/rules :silent t))
(format t "~&migrate: image two, graph-db from ~A~%"
        (asdf:system-source-directory :graph-db/core))

(load (merge-pathnames "common.lisp" *load-truename*))
(in-package #:graph-db.spacetime)

(def-claim-classes xv-fact :xv-store :links t)
(def-claim-link xv-fact runs :xv-store)
(def-claim-link xv-fact noted :xv-store)
(graph-db.rules:def-rules-schema :xv-store)

(defvar *record*
  (with-open-file (in *expected*)
    (let ((*read-eval* nil)) (read in)))
  "What image one's readers answered (common.lisp's *EXPECTED* names
the file).")
(defun want (key) (getf *record* key))
(defvar *backup* (concatenate 'string *root* "/backup/"))

(xv-open-clock)

(xv-check "a plain open refuses the store"
          (handler-case
              (progn (graph-db:open-graph :xv-store *store*) nil)
            (graph-db:store-migration-pending () t)))

(defvar *g* (graph-db:open-graph :xv-store *store*
                                 :if-migration-pending :migrate
                                 :migration-backup *backup*))

(defun keys (claims) (sort (mapcar #'claim-identity-key claims) #'string<))

(let ((graph-db::*cache-enabled* nil))
  (let ((h1 (xv-claim *g* (want :h1)))
        (h2 (xv-claim *g* (want :h2)))
        (noted (xv-claim *g* (want :noted))))
    (xv-check "the backup holds the store"
              (probe-file (concatenate 'string *backup* "heap.dat")))
    (xv-check "the record has no step in progress"
              (null (getf (graph-db:read-store-migration-record *store*)
                          :in-progress)))
    (xv-check "h1 runs web is a link claim"
              (typep h1 (claim-link-class 'xv-fact "runs")))
    (xv-check "h2 runs web is a link claim, still retracted"
              (and (typep h2 (claim-link-class 'xv-fact "runs"))
                   (not (claim-current-p h2))))
    (xv-check "h1's versions, stamps and epochs carried"
              (equal (want :h1-versions) (xv-versions *g* h1)))
    (xv-check "h2's versions carried"
              (equal (want :h2-versions) (xv-versions *g* h2)))
    (xv-check "the citation is an edge ending at the moved claim"
              (and (typep noted (claim-link-class 'xv-fact "noted"))
                   (equalp (graph-db:to noted) (graph-db:id h1))))
    (xv-check "the citation's versions carried"
              (equal (want :noted-versions) (xv-versions *g* noted)))
    (xv-check "the old id of h1 resolves to its link claim"
              (equalp (graph-db:id h1)
                      (graph-db:id
                       (graph-db:resolve-moved-node
                        *g* (graph-db::read-id-array-from-string
                             (want :h1-old-id))))))
    (xv-check "the derived claims are the same"
              (equal (want :derived)
                     (keys (claims-by-producer *g* 'xv-fact
                                               "rule/xv-hosts"))))
    (xv-check "premises-of answers as before"
              (every (lambda (entry)
                       (equal (cdr entry)
                              (keys (graph-db.rules:premises-of
                                     *g* (xv-claim *g* (car entry))))))
                     (want :premises)))
    (xv-check "dependents-of answers as before"
              (equal (want :dependents)
                     (keys (graph-db.rules:dependents-of *g* h1))))
    (xv-check "a derivation is an edge from the derived claim"
              (let ((d (xv-claim *g* (car (first (want :premises))))))
                (graph-db:outgoing-edges
                 d :graph *g*
                 :edge-type (claim-link-class 'graph-db.rules:derivation
                                              "derived-from")
                 :include-deleted-p t)))
    (xv-check "an as-of-epoch read before the move answers as before"
              (eql (want :as-of-first)
                   (let ((v (first (claims-touching
                                    *g* 'xv-fact :host "h1"
                                    :role :subject :relation "runs"
                                    :as-of-epoch
                                    (second (first (want :h1-versions)))))))
                     (and v (claim-confidence v)))))
    (xv-check "no vertex claim of runs is left live"
              (notany (lambda (c) (typep c 'xv-fact-binary))
                      (claims-by-relation *g* 'xv-fact "runs")))))

(graph-db:close-graph *g*)
(xv-check "a second open is plain and writes nothing"
          (let ((before (with-open-file
                            (in (concatenate 'string *store*
                                             "migrations.sexp"))
                          (file-length in))))
            (graph-db:close-graph (graph-db:open-graph :xv-store *store*))
            (= before (with-open-file
                          (in (concatenate 'string *store*
                                           "migrations.sexp"))
                        (file-length in)))))
(graph-db:close-system-clock graph-db:*system-clock*)
(format t "~&migrate: image two, ~D checks, ~D failed~%"
        *checks* *failures*)
(uiop:quit (if (zerop *failures*) 0 1))
