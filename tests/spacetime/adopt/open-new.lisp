;;;; Image two of tests/spacetime/adopt-links.sh: the same family
;;;; declared with :LINKS T opens image one's store (GH #630, design
;;;; 5.8).  The eight specs the parent owns carry over; the three on
;;;; the object side change owner and are built from the stored claims
;;;; (GH #631).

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

(def-claim-classes ad-fact :graph-db-adopt-test :links t)
;; OWNS: a relation the store does not hold.  KNOWS: one it holds as
;; vertex claims.
(def-claim-link ad-fact owns :graph-db-adopt-test)
(def-claim-link ad-fact knows :graph-db-adopt-test)

(defvar *failures* 0)

(defmacro check (what form)
  `(let ((ok (handler-case ,form
               (error (c) (format t "~&  error: ~a~%" c) nil))))
     (format t "~&~:[FAIL~;ok  ~] ~a~%" ok ,what)
     (unless ok (incf *failures*))))

(defun classes (claims)
  (sort (mapcar (lambda (c) (string (class-name (class-of c)))) claims)
        #'string<))

(defvar *g* nil)
;; The store holds KNOWS as vertex claims, work for the store's
;; migration (GH #636): a plain open refuses it; this script is about
;; adopting the form without moving it, so it opens with :OPEN.
(check "a plain open refuses a store with a relation to move"
       (handler-case
           (progn (graph-db:open-graph
                   :graph-db-adopt-test
                   (concatenate 'string *root* "/store/"))
                  nil)
         (graph-db:store-migration-pending () t)))
(check "the store opens with the family in the new form"
       (setf *g* (graph-db:open-graph
                  :graph-db-adopt-test
                  (concatenate 'string *root* "/store/")
                  :if-migration-pending :open)))
(unless *g* (uiop:quit 1))

(defun touching (key &rest keys)
  (classes (apply #'claims-touching *g* 'ad-fact :ad-things key keys)))

(check "the old claims are found by subject"
       (equal '("AD-FACT-BINARY" "AD-FACT-BINARY" "AD-FACT-BINARY"
                "AD-FACT-UNARY")
              (touching "a" :role :subject)))
(check "the old claims are found by object"
       (equal '("AD-FACT-BINARY" "AD-FACT-BINARY")
              (touching "b" :role :object)))
(check "the old claims are found by producer"
       (= 4 (length (claims-by-producer *g* 'ad-fact "p"))))
(check "the vocabulary reads the old claims on both sides"
       (and (equal '("a") (claim-keys *g* 'ad-fact :ad-things
                                      :role :subject))
            (equal '("b") (claim-keys *g* 'ad-fact :ad-things
                                      :role :object))
            (equal '("exists" "knows" "likes" "name")
                   (claim-relations *g* 'ad-fact))))
(check "an old claim's identity is still held"
       (handler-case
           (progn (graph-db:with-transaction (:graph *g*)
                    (make-ad-fact-binary
                     :graph *g* :subject-namespace :ad-things
                     :subject-key "a" :relation "likes" :producer "p"
                     :standing :observed :object-namespace :ad-things
                     :object-key "b"))
                  nil)
         (graph-db:unique-constraint-violation () t)))
(check "a link claim is written and found beside the old claims"
       (progn
         (graph-db:with-transaction (:graph *g*)
           (make-claim 'ad-fact :graph *g*
                       :subject-namespace :ad-things :subject-key "a"
                       :relation "owns" :producer "p"
                       :standing :observed
                       :object-namespace :ad-things :object-key "b"))
         (and (equal '("AD-FACT-BINARY" "AD-FACT-BINARY"
                       "AD-FACT-BINARY" "AD-FACT-UNARY" "OWNS")
                     (touching "a" :role :subject))
              (equal '("AD-FACT-BINARY" "AD-FACT-BINARY" "OWNS")
                     (touching "b" :role :object)))))
(check "a link over a relation the store holds is refused at its edge"
       (handler-case
           (progn (graph-db:with-transaction (:graph *g*)
                    (make-claim 'ad-fact :graph *g*
                                :subject-namespace :ad-things
                                :subject-key "b" :relation "knows"
                                :producer "p" :standing :observed
                                :object-namespace :ad-things
                                :object-key "a"))
                  nil)
         (claim-representation-violation (c)
           (eq :relation-has-vertex-claims
               (claim-representation-violation-reason c)))))
(check "an edge below the constructor with an old claim's identity is refused"
       (let ((a (first (graph-db:index-lookup *g* 'ad-thing
                                              '(thing-id) "a")))
             (b (first (graph-db:index-lookup *g* 'ad-thing
                                              '(thing-id) "b"))))
         (handler-case
             (progn
               (graph-db:with-transaction (:graph *g*)
                 (graph-db::make-edge
                  'owns a b 1.0
                  (loop for (k v)
                          on (%claim-encode-version-stamp
                              (%claim-encode-transaction-arg
                               (list :subject-namespace :ad-things
                                     :subject-key "a" :relation "likes"
                                     :producer "p" :standing :observed
                                     :object-namespace :ad-things
                                     :object-key "b")))
                        by #'cddr
                        collect (cons k v))
                  :graph *g*))
               nil)
           (graph-db:unique-constraint-violation () t))))

(graph-db:close-graph *g*)
(format t "~&adopt-links: ~:[~d FAILED~;PASS~*~]~%"
        (zerop *failures*) *failures*)
(uiop:quit (if (zerop *failures*) 0 1))
