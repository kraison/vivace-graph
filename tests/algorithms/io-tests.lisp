;;;; Import (GML, Pajek) and Graphviz export tests.

(in-package #:graph-db/algorithms-test)

(def-suite io-suite
  :description "GML/Pajek import and Graphviz DOT export."
  :in graph-db-algorithms-suite)

(in-suite io-suite)

(defun write-temp-file (content ext)
  (let ((path (graph-db-test-scratch:make-scratch-file-name
               "gda-io" ext)))
    (with-open-file (out path :direction :output :if-exists :supersede
                              :if-does-not-exist :create)
      (write-string content out))
    path))

(defun io-vc () (lambda (i label) (declare (ignore i)) (make-an :name label)))
(defun io-ec () (lambda (a b w) (make-ae :from a :to b :weight (coerce w 'float))))

(test gml-lexer-token-stream
  "Hand-rolled SCAN-GML (GH #240) yields the dso-lex-era token stream."
  (let ((line
         (concatenate
          'string
          "  node [ id 1 label \"say \"\"hi\"\"\" tag 'it''s' ]  ")))
    (is (equal
         (list (list 'graph-db-aio::val "node")
               (list 'graph-db-aio::bracket "[")
               (list 'graph-db-aio::val "id")
               (list 'graph-db-aio::val "1")
               (list 'graph-db-aio::val "label")
               (list 'graph-db-aio::val "say \"hi\"")
               (list 'graph-db-aio::val "tag")
               (list 'graph-db-aio::val "it's")
               (list 'graph-db-aio::bracket "]"))
         (graph-db-aio::lex-gml 'graph-db-aio::scan-gml line)))))

(test gml-lexer-single-token-classes
  "Each rule in isolation: bare val, brackets, quoted vals."
  (flet ((one (s)
           (first (graph-db-aio::lex-gml 'graph-db-aio::scan-gml s))))
    (is (equal (list 'graph-db-aio::val "42.5") (one "42.5")))
    (is (equal (list 'graph-db-aio::bracket "[") (one "[")))
    (is (equal (list 'graph-db-aio::bracket "]") (one "]")))
    (is (equal (list 'graph-db-aio::val "a b") (one "'a b'")))
    (is (equal (list 'graph-db-aio::val "a b") (one "\"a b\"")))
    ;; LEX-GML drops empty images, so "" lexes to no token at all --
    ;; exactly as under dso-lex.
    (is (null (one "\"\"")))
    ;; Doubled escape flush against the closing quote at end of input.
    (is (equal (list 'graph-db-aio::val "a\"") (one "\"a\"\"\"")))))

(test gml-lexer-unterminated-string-yields-nil
  "An unterminated quoted string makes LEX-GML return NIL, as the
dso-lex lexer did (no rule matched => silent NIL)."
  (is (null (graph-db-aio::lex-gml 'graph-db-aio::scan-gml
                                   "label \"oops")))
  (is (null (graph-db-aio::lex-gml 'graph-db-aio::scan-gml
                                   "label 'oops"))))

(defparameter +pajek-text+
  "*Vertices 3
1 \"A\" 0.0 0.0
2 \"B\" 0.0 0.0
3 \"C\" 0.0 0.0
*Arcs
1 2 1.0
2 3 2.5
")

(test import-pajek-builds-graph
  "Pajek import creates the labeled vertices and weighted directed edges."
  (with-algo-graph (g)
    (let* ((file (write-temp-file +pajek-text+ "net"))
           (verts (unwind-protect
                       (import-pajek file :graph g
                                     :vertex-constructor (io-vc)
                                     :edge-constructor (io-ec))
                    (ignore-errors (delete-file file)))))
      (is (= 3 (length verts)))
      (is (equal '("A" "B" "C") (path-names verts)))
      (is (= 2 (gen-edge-count g)))
      ;; A -> B with weight 1.0
      (let ((adj (adjacent-vertices (first verts) :graph g :direction :out)))
        (is (= 1 (length adj)))
        (is (string= "B" (slot-value (car (first adj)) 'name)))
        (is (= 1.0 (cdr (first adj))))))))

(defparameter +gml-text+
  "graph [
  directed 1
  node [ id 1 label \"A\" ]
  node [ id 2 label \"B\" ]
  node [ id 3 label \"C\" ]
  edge [ source 1 target 2 value 1 ]
  edge [ source 2 target 3 value 2 ]
]
")

(test import-gml-builds-graph
  "GML import creates the labeled vertices and directed edges."
  (with-algo-graph (g)
    (let* ((file (write-temp-file +gml-text+ "gml"))
           (verts (unwind-protect
                       (import-gml file :graph g
                                   :vertex-constructor (io-vc)
                                   :edge-constructor (io-ec))
                    (ignore-errors (delete-file file)))))
      (is (= 3 (length verts)))
      (is (equal '("A" "B" "C") (sort (path-names verts) #'string<)))
      (is (= 2 (gen-edge-count g))))))

(defparameter +gml-lines-text+
  "graph
[
  directed 1
  node
  [
    id 1
    label \"A\"
  ]
  node
  [
    id 2
    label B
  ]
  node
  [
    id 3
    label \"C\"
  ]
  edge
  [
    source 1
    target 2
    value 1
  ]
  edge
  [
    source 2
    target 3
    value 2.5
  ]
]
"
  "One key to a line, as other programs write GML.")

(defun %crlf (text)
  "TEXT with a carriage return at each line's end."
  (cl-ppcre:regex-replace-all "\\n" text
                              (coerce '(#\Return #\Newline) 'string)))

(test import-reads-windows-line-ends
  "GML and Pajek files saved on Windows read as those with bare
newlines, down to the weight at a line's end (GH #10010)."
  (loop for (import text ext)
          in `((import-pajek ,+pajek-text+ "net")
               (import-gml ,+gml-lines-text+ "gml"))
        do (with-algo-graph (g)
             (let* ((file (write-temp-file (%crlf text) ext))
                    (verts (unwind-protect
                                (funcall import file :graph g
                                         :vertex-constructor (io-vc)
                                         :edge-constructor (io-ec))
                             (ignore-errors (delete-file file))))
                    (b (find "B" verts :test #'string=
                             :key (lambda (v) (slot-value v 'name)))))
               (is (equal '("A" "B" "C")
                          (sort (path-names verts) #'string<)))
               (is (= 2 (gen-edge-count g)))
               (is (= 2.5
                      (cdr (first (adjacent-vertices
                                   b :graph g :direction :out)))))))))

(test graph->dot-emits-digraph
  "graph->dot emits a digraph with the edge in DOT syntax."
  (with-populated-graph (g h '("A" "B") '(("A" "B")))
    (let ((dot (with-output-to-string (s)
                 (graph->dot :graph g :stream s
                             :label-fn (lambda (v) (slot-value v 'name))))))
      (is (search "digraph" dot))
      (is (search "\"A\" -> \"B\"" dot))
      ;; weight must be a Graphviz-valid number, not Lisp's "1.0d0"
      (is (search "label=\"1.0\"" dot))
      (is (not (search "d0" dot))))))

(defun %graphviz-dot-p ()
  "True when Graphviz's dot is on PATH."
  (ignore-errors
   (eql 0 (nth-value 2 (uiop:run-program '("dot" "-V")
                                         :ignore-error-status t)))))

(test visualize-renders-a-path-with-shell-syntax-in-it
  "VISUALIZE hands Graphviz the paths as arguments, not a shell command
line, so a directory named with a space, a quote and a ; renders (GH
#461); the shell string split it and left the quote open."
  (if (not (%graphviz-dot-p))
      (skip "no Graphviz dot on PATH")
      (with-populated-graph (g h '("A" "B") '(("A" "B")))
        (with-temp-directory (dir)
          (let* ((odd (merge-pathnames "it's a; dir/" dir))
                 (file (uiop:native-namestring
                        (merge-pathnames "g.dot" odd))))
            (ensure-directories-exist odd)
            (let ((out (visualize :graph g :file file :render t
                                  :format "svg"
                                  :label-fn (lambda (v)
                                              (slot-value v 'name)))))
              (is (string= (uiop:native-namestring
                            (merge-pathnames "g.svg" odd))
                           out))
              (is-true (probe-file out))))))))

(test visualize-renders-in-a-folder-of-any-name
  "Graphviz on Windows opens no path with letters outside the system's code
page, which a user's own temporary folder may have (GH #10113)."
  (if (not (%graphviz-dot-p))
      (skip "no Graphviz dot on PATH")
      (with-populated-graph (g h '("A" "B") '(("A" "B")))
        (with-temp-directory (dir)
          (let* ((name (map 'string #'code-char '(1046 1091 1082 239))) ; Zhuki
                 (folder (merge-pathnames
                          (make-pathname :directory (list :relative name))
                          dir))
                 (file (uiop:native-namestring
                        (merge-pathnames "g.dot" folder))))
            (ensure-directories-exist folder)
            (is (equal (uiop:native-namestring
                        (merge-pathnames "g.svg" folder))
                       (visualize :graph g :file file :render t)))
            (is-true (probe-file (merge-pathnames "g.svg" folder))))))))

(test what-graphviz-says-is-in-the-error
  "Though it names a file in letters that are no UTF-8 (GH #10113)."
  (if (not (%graphviz-dot-p))
      (skip "no Graphviz dot on PATH")
      (with-populated-graph (g h '("A" "B") '(("A" "B")))
        (with-temp-directory (dir)
          (let ((text (handler-case
                          (visualize
                           :graph g :render t
                           :file (uiop:native-namestring
                                  (merge-pathnames "g.dot" dir))
                           :format (format nil "no~C" (code-char 239)))
                        (error (e) (princ-to-string e)))))
            (is-true (search "graphviz dot exited" text) "~A" text))))))

#+win32
(test visualize-without-a-file
  "Writes graph.dot in the temporary folder: there is no /var/tmp."
  (with-populated-graph (g h '("A" "B") '(("A" "B")))
    (with-temp-directory (dir)
      (let* ((uiop:*temporary-directory* dir)
             (file (visualize :graph g)))
        (is (equal (uiop:native-namestring (merge-pathnames "graph.dot" dir))
                   file))
        (is (eql 0 (search "digraph" (uiop:read-file-string file))))))))

(test the-algorithms-stay-on-the-base-graph
  "GH #632: an edge that ends at an edge is no step of a walk and no
line of the DOT export, with the node cache on and off; degree counts
it, being the number of edges at the vertex."
  (with-populated-graph (g h '("A" "B") '(("A" "B")))
    (let* ((a (gethash "A" h))
           (ab (first (graph-db:outgoing-edges a :graph g))))
      (with-transaction ()
        (make-ae :from a :to ab :weight 1.0))
      (dolist (cached '(t nil))
        (let ((graph-db::*cache-enabled* cached))
          ;; Warm the cache with the edge under its own id.
          (graph-db:lookup-edge (id ab) :graph g)
          (is (equal '("B")
                     (mapcar (lambda (pair) (slot-value (car pair) 'name))
                             (adjacent-vertices a :graph g
                                                  :direction :out))))
          (let ((dot (with-output-to-string (s)
                       (graph->dot :graph g :stream s
                                   :label-fn (lambda (v)
                                               (slot-value v 'name))))))
            (is (search "\"A\" -> \"B\"" dot))
            (is (= 1 (count #\> dot))))
          (is (= 2 (out-degree a :graph g))))))))
