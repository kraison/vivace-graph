;;;; graph-db/algorithms-io -- graph import (GML, Pajek) and Graphviz export.
;;;;
;;;; The OPTIONAL io add-on for graph-db/algorithms.  It pulls in the parsing
;;;; dependencies (cl-ppcre, yacc, parse-number) that the core algorithm
;;;; add-on deliberately avoids, so importers stay out of the embeddable core.
;;;;
;;;; The file parsers are vendored from graph-utils: they build an in-memory
;;;; projection graph (labels as node values, edge weights), which IMPORT-GML /
;;;; IMPORT-PAJEK then materialize into a real VivaceGraph in one transaction via
;;;; caller-supplied vertex/edge constructors -- the same schema-agnostic pattern
;;;; as GENERATE-GRAPH.  Graphviz export (GRAPH->DOT / VISUALIZE) is VG-native.

;;; ==================================================================
;;; Vendored graph-utils file parsers (-> projection graph)
;;; ==================================================================

(defpackage :graph-db-algorithms-io
  (:use :cl :cl-ppcre :yacc)
  (:nicknames :graph-db-aio)
  (:export #:parse-gml #:parse-pajek))

(in-package :graph-db-algorithms-io)

(defun snip (s) (subseq s 1 (1- (length s))))
(defun un-squote (s) (regex-replace-all "''" (snip s) "'"))
(defun un-dquote (s) (regex-replace-all "\"\"" (snip s) "\""))
(defun strip-whitespace (s) (regex-replace-all "(^\\s+|\\s+$)" s ""))

;; Hand-rolled replacement for the dso-lex DEFLEXER, which was dropped
;; from Quicklisp (GH #240).  Same (values class image remainder)
;; contract; rules are disjoint on the first character.
(defun scan-gml (input &optional (start 0))
  "Scan one GML token in INPUT at START.
Returns (values class image next-start).  An unterminated quoted
string returns class NIL (LEX-GML then yields NIL), not an error."
  (flet ((ws-p (ch)
           (member ch '(#\Space #\Tab #\Newline #\Return #\Page)))
         (quoted-end (qch)
           ;; Index just past the closing QCH, honoring doubled
           ;; QCH-QCH escapes; NIL when unterminated.
           (loop with i = (1+ start) with len = (length input)
                 while (< i len)
                 do (cond ((char/= (char input i) qch) (incf i))
                          ((and (< (1+ i) len)
                                (char= (char input (1+ i)) qch))
                           (incf i 2))
                          (t (return (1+ i)))))))
    (when (>= start (length input))          ; exhausted input, no match
      (return-from scan-gml (values nil nil start)))
    (let ((len (length input))
          (ch (char input start)))
      (cond ((ws-p ch)
             (values 'whitespace ""
                     (or (position-if-not #'ws-p input :start start)
                         len)))
            ((or (char= ch #\[) (char= ch #\]))
             (values 'bracket (string ch) (1+ start)))
            ((char= ch #\')
             (let ((end (quoted-end #\')))
               (if end
                   (values 'val (un-squote (subseq input start end)) end)
                   (values nil nil start))))
            ((char= ch #\")
             (let ((end (quoted-end #\")))
               (if end
                   (values 'val (un-dquote (subseq input start end)) end)
                   (values nil nil start))))
            (t
             (let ((end (or (position-if
                             (lambda (c)
                               (or (ws-p c) (find c "\"'[]")))
                             input :start start)
                            len)))
               (values 'val (strip-whitespace (subseq input start end))
                       end)))))))

(defun lex-gml (lexer input)
  (labels ((my-scan (start tokens)
             (if (> (length input) start)
                 (multiple-value-bind (class image remainder)
                     (funcall lexer input start)
                   (when class
                     (if (> (length image) 0)
                         (my-scan remainder (cons (list class image) tokens))
                         (my-scan remainder tokens))))
                 (nreverse tokens))))
    (my-scan 0 '())))

(define-parser *gml-parser*
  (:start-symbol lst-opt)
  (:terminals (val bracket sq-val dq-val))
  (lst-opt lst ())
  (lst (keyvalue lst-opt))
  (keyvalue (key value))
  (key val)
  (value val (bracket lst bracket)))

(defun build-node (node-def)
  "Build a node as (id label value)."
  (let ((node (make-list 3)))
    (labels ((walk-node (n)
               (cond ((null n) nil)
                     ((atom n) nil)
                     ((consp n)
                      (cond ((consp (first n)) (walk-node (first n)))
                            ((equal "id" (first n)) (setf (nth 0 node) (second n)))
                            ((equal "label" (first n)) (setf (nth 1 node) (second n)))
                            ((equal "value" (first n)) (setf (nth 2 node) (second n))))
                      (walk-node (second n))))))
      (walk-node (second node-def))
      node)))

(defun build-edge (edge-def)
  "Build an edge as (source target value)."
  (let ((edge (make-list 3)))
    (labels ((walk-edge (n)
               (cond ((null n) nil)
                     ((atom n) nil)
                     ((consp n)
                      (cond ((consp (first n)) (walk-edge (first n)))
                            ((equal "value" (first n)) (setf (nth 2 edge) (second n)))
                            ((equal "source" (first n)) (setf (nth 0 edge) (second n)))
                            ((equal "target" (first n)) (setf (nth 1 edge) (second n))))
                      (walk-edge (second n))))))
      (walk-edge (second edge-def))
      edge)))

(defun build-graph (gml-tree)
  (let ((graph nil) (directed? nil) (nodes nil) (edges nil)
        (id-table (make-hash-table :test 'equal)))
    (labels ((walk-tree (tree)
               (cond ((null tree) nil)
                     ((atom tree) nil)
                     ((consp tree)
                      (let ((this (first tree)))
                        (cond ((and (equal (first this) "directed")
                                    (equal (second this) "1"))
                               (setq directed? t))
                              ((equal (first this) "node") (push (build-node this) nodes))
                              ((equal (first this) "edge") (push (build-edge this) edges))))
                      (walk-tree (second tree))))))
      (walk-tree gml-tree))
    (setq graph (graph-db.projection:make-graph :directed? directed?))
    (dolist (node (nreverse nodes))
      (graph-db.projection:add-node graph (or (second node) (first node)))
      (setf (gethash (first node) id-table) (or (second node) (first node))))
    (dolist (edge (nreverse edges))
      (let ((n1 (graph-db.projection:lookup-node graph (gethash (first edge) id-table)))
            (n2 (graph-db.projection:lookup-node graph (gethash (second edge) id-table)))
            (w (if (third edge) (parse-number:parse-number (third edge)) 1)))
        (when (and n1 n2)
          (graph-db.projection:add-edge graph n1 n2 :weight w))))
    graph))

(defun parse-gml (file)
  "Parse a GML FILE into a projection graph."
  (let ((tokens nil) graph)
    (with-open-file (in file :direction :input)
      (do ((input (read-line in nil :eof) (read-line in nil :eof)))
          ((or (eql input :eof) (equal input "")))
        (setq tokens (nconc tokens (lex-gml 'scan-gml input)))))
    (let ((tree (parse-with-lexer (lambda () (values-list (pop tokens))) *gml-parser*)))
      ;; tree shape is (("graph" ("[" inner "]")) NIL): walk each top-level branch,
      ;; and for the "graph" key build from its bracketed inner list.  (graph-utils
      ;; assumed an extra nesting level here -- (first (first branch)) -- which did
      ;; not match this yacc build's output.)
      (dolist (branch tree)
        (when (and (consp branch) (equal "graph" (first branch)))
          (setq graph (build-graph (second (second branch)))))))
    graph))

(defun parse-pajek (file)
  "Parse a Pajek .net FILE into a projection graph."
  (let ((graph nil) (vertices? nil) (vertex-queue nil) (arcs? nil)
        (index (make-hash-table :test 'equal)))
    (with-open-file (in file :direction :input)
      (do ((line (read-line in nil :eof) (read-line in nil :eof)))
          ((eql line :eof))
        (setq line (regex-replace "^\\s+" line ""))
        (cond ((scan "^%" line) nil)
              ((scan "^\\*[Vv]ertices" line)
               (setq vertices? t arcs? nil))
              ((scan "^\\*[Aa]rcs" line)
               (setq graph (graph-db.projection:make-graph :directed? t))
               (dolist (value (nreverse vertex-queue))
                 (graph-db.projection:add-node graph value))
               (setq arcs? t vertices? nil))
              ((scan "^\\*[Ee]dge" line)
               (setq graph (graph-db.projection:make-graph :directed? nil))
               (dolist (value (nreverse vertex-queue))
                 (graph-db.projection:add-node graph value))
               (setq arcs? t vertices? nil))
              (vertices?
               (do-register-groups (id value rest)
                   ("^([0-9]+)\\s+(\"(?:[^\"]|\"\")*\"|\\w+)\\s+(.*)$"
                    line nil :start 0 :sharedp t)
                 (declare (ignore rest))
                 (setq value (regex-replace-all "\"" value ""))
                 (setf (gethash id index) value)
                 (push value vertex-queue)))
              (arcs?
               (destructuring-bind (source destination &optional value)
                   (split "\\s+" line)
                 (graph-db.projection:add-edge
                  graph
                  (graph-db.projection:lookup-node graph (or (gethash source index) source))
                  (graph-db.projection:lookup-node graph (or (gethash destination index) destination))
                  :weight (if (and value (scan "^[0-9.]+$" value))
                              (parse-number:parse-number value)
                              1)))))))
    graph))

;;; ==================================================================
;;; VivaceGraph-side import + Graphviz export
;;; ==================================================================

(in-package :graph-db)

(defun %materialize-parsed (pg graph vertex-constructor edge-constructor)
  "Materialize a parsed projection graph PG into VG GRAPH in one transaction.
VERTEX-CONSTRUCTOR is (INDEX LABEL) -> vertex; EDGE-CONSTRUCTOR is (FROM TO
WEIGHT) -> edge.  Returns the created vertices in index order."
  (let* ((n (graph-db.projection:node-count pg))
         (idx->vertex (make-array n :initial-element nil))
         (directed (graph-db.projection:directed? pg))
         (*graph* graph))
    (with-transaction ()
      (dotimes (i n)
        (setf (aref idx->vertex i)
              (funcall vertex-constructor i (graph-db.projection:lookup-node pg i))))
      (let ((seen (make-hash-table :test 'equal)))
        (dolist (edge (graph-db.projection:list-edges pg))
          (destructuring-bind (i j) edge
            (let ((key (if directed (cons i j) (cons (min i j) (max i j)))))
              (unless (gethash key seen)
                (setf (gethash key seen) t)
                (funcall edge-constructor (aref idx->vertex i) (aref idx->vertex j)
                         (graph-db.projection:edge-weight pg i j))))))))
    (coerce idx->vertex 'list)))

(defun import-gml (file &key (graph *graph*) vertex-constructor edge-constructor)
  "Import a GML FILE into GRAPH transactionally.  VERTEX-CONSTRUCTOR is a function
of (INDEX LABEL) returning a VG vertex; EDGE-CONSTRUCTOR a function of
\(FROM-VERTEX TO-VERTEX WEIGHT) creating an edge.  Returns the created vertices."
  (assert vertex-constructor () "import-gml requires :vertex-constructor")
  (assert edge-constructor () "import-gml requires :edge-constructor")
  (%materialize-parsed (graph-db-aio:parse-gml file) graph
                       vertex-constructor edge-constructor))

(defun import-pajek (file &key (graph *graph*) vertex-constructor edge-constructor)
  "Import a Pajek .net FILE into GRAPH transactionally.  See IMPORT-GML for the
constructor contract."
  (assert vertex-constructor () "import-pajek requires :vertex-constructor")
  (assert edge-constructor () "import-pajek requires :edge-constructor")
  (%materialize-parsed (graph-db-aio:parse-pajek file) graph
                       vertex-constructor edge-constructor))

(defun graph->dot (&key (graph *graph*) (stream *standard-output*) label-fn
                        edge-type vertex-type)
  "Write GRAPH to STREAM in Graphviz DOT format (a digraph).  LABEL-FN maps a
vertex to its node label (default: its id string); edge labels are edge weights.
EDGE-TYPE / VERTEX-TYPE may each be a single type or a list of types."
  (let ((label (or label-fn (lambda (v) (string-id (id v))))))
    (format stream "digraph graphdb {~%")
    (apply #'map-vertices (lambda (v) (format stream "  ~S;~%" (funcall label v)))
           graph (%type-args vertex-type :vertex-type :include-vertex-types))
    (apply #'map-edges
           (lambda (e)
             (let ((from (lookup-vertex (from e) :graph graph))
                   (to (lookup-vertex (to e) :graph graph)))
               (when (and from to)
                 ;; Quote + ~F the weight: edge weights round-trip as
                 ;; double-floats, and ~A would emit Lisp syntax like "1.0d0",
                 ;; which Graphviz rejects.
                 (format stream "  ~S -> ~S [label=~S];~%"
                         (funcall label from) (funcall label to)
                         (format nil "~F" (weight e))))))
           graph (%type-args edge-type :edge-type :include-edge-types))
    (format stream "}~%")
    (values)))

(defun %default-dot-file ()
  "Where VISUALIZE writes when it is not told, a native namestring."
  #-win32 "/var/tmp/graph.dot"
  #+win32 (uiop:native-namestring
           (merge-pathnames "graph.dot" (uiop:temporary-directory))))

(defun %run-graphviz (program option out-file file)
  "Have PROGRAM render FILE to OUT-FILE, which is beside it.  Returns
UIOP:RUN-PROGRAM's values, what PROGRAM said the second."
  #-win32
  (uiop:run-program (list program option "-o" out-file file)
                    :output nil :error-output :string
                    :ignore-error-status t)
  ;; It reads its arguments in the system's code page, and says so in that:
  ;; a folder with other letters goes as the one it runs in (GH #10113).
  #+win32
  (flet ((name (path)
           (subseq path (1+ (or (position-if (lambda (char)
                                               (find char "/\\:"))
                                             path :from-end t)
                                -1)))))
    (uiop:run-program (list program option "-o" (name out-file) (name file))
                      :directory (uiop:pathname-directory-pathname
                                  (merge-pathnames
                                   (uiop:parse-native-namestring file)))
                      :output nil :error-output :string
                      :external-format :latin-1
                      :ignore-error-status t)))

(defun visualize (&key (graph *graph*) (file (%default-dot-file)) render
                       (format "svg") label-fn edge-type vertex-type)
  "Write GRAPH to FILE, /var/tmp/graph.dot or on Windows graph.dot in the
temporary folder, as DOT.  When RENDER is non-nil, run Graphviz to produce a
FORMAT (e.g. \"svg\"/\"png\") rendering and return its path; RENDER selects the
layout engine: :hierarchical (dot), :circular (circo), :radial (twopi), :spring
\(fdp), or T (dot).  EDGE-TYPE / VERTEX-TYPE may each be a single type or a list
of types.  Without RENDER, returns the DOT file path."
  (with-open-file (out file :direction :output :if-exists :supersede
                            :if-does-not-exist :create)
    (graph->dot :graph graph :stream out :label-fn label-fn
                :edge-type edge-type :vertex-type vertex-type))
  (if render
      (let ((program (case render
                       (:hierarchical "dot") (:circular "circo")
                       (:radial "twopi") (:spring "fdp") (otherwise "dot")))
            (out-file (cl-ppcre:regex-replace "\\.[a-z]+$" file
                                              (format nil ".~A" format))))
        ;; An argument list, not a shell command line: a path with a
        ;; space, a quote or a ; in it is one argument (GH #461).
        (multiple-value-bind (output err status)
            (%run-graphviz program (format nil "-T~A" format) out-file file)
          (declare (ignore output))
          (unless (= 0 status)
            (error "graphviz ~A exited ~A: ~A" program status err))
          out-file))
      file))
