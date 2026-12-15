;;;; Image one of tests/spacetime/adopt-links.sh: a store written with
;;;; a claim family in the form without links (GH #630, design 5.8).

(require :asdf)
(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(let ((*standard-output* (make-broadcast-stream))
      (*error-output* (make-broadcast-stream)))
  (ql:quickload :graph-db/spacetime :silent t))
(in-package #:graph-db.spacetime)

(defvar *root* (uiop:getenv "ADOPT_ROOT"))
(setf graph-db:*system-directory*
      (namestring (ensure-directories-exist
                   (concatenate 'string *root* "/system/"))))

(def-source ad-thing :graph-db-adopt-test
    ((thing-id :initarg :thing-id :accessor ad-thing-id))
  :identity     (:namespace :ad-things :key-slot thing-id)
  :space        :none
  :time         :none
  :attribution  :none
  :sensitivity  (:class :public)
  :registration :none
  :indexed-text :none)

(def-claim-classes ad-fact :graph-db-adopt-test)

(defvar *g* (graph-db:make-graph
             :graph-db-adopt-test (concatenate 'string *root* "/store/")))

(graph-db:with-transaction (:graph *g*)
  (make-ad-thing :graph *g* :thing-id "a")
  (make-ad-thing :graph *g* :thing-id "b"))

(flet ((binary (relation ons okey)
         (make-ad-fact-binary
          :graph *g* :subject-namespace :ad-things :subject-key "a"
          :relation relation :producer "p" :standing :observed
          :object-namespace ons :object-key okey)))
  (graph-db:with-transaction (:graph *g*)
    (make-ad-fact-unary
     :graph *g* :subject-namespace :ad-things :subject-key "a"
     :relation "exists" :producer "p" :standing :observed)
    (binary "name" :text "alpha")
    (binary "likes" :ad-things "b")
    (binary "knows" :ad-things "b")))

(graph-db:close-graph *g*)
(format t "~&adopt-links: image one wrote the store~%")
