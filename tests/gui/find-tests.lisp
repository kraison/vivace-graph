;;;; Nodes listing, id lookup, and stepped read tests (GH #553, design 5.1).

(in-package #:graph-db/gui-test)

(in-suite gui-suite)

(defun find-nodes-request (query)
  (gui-request
   (if (plusp (length query))
       (format nil "/api/graphs/gui-find-graph/nodes?~A" query)
       "/api/graphs/gui-find-graph/nodes")
   :preserve-uri t))

(defun find-all (query)
  "Follow NEXT until absent; return (values nodes last-json)."
  (let ((all '())
        (seen (make-hash-table :test 'equal))
        (after nil)
        (last-json nil)
        (steps 0))
    (loop
      (incf steps)
      (when (> steps 100)
        (fail "find-all did not terminate for ~A" query)
        (return))
      (let ((q (if after
                   (format nil "~A~:[?~;&~]after=~A"
                           query (plusp (length query))
                           (drakma:url-encode after :utf-8))
                   query)))
        (multiple-value-bind (json status) (find-nodes-request q)
          (is (= 200 status))
          (setq last-json json)
          (dolist (n (jref json :nodes))
            (let ((id (jref n :id)))
              (is-false (gethash id seen) "duplicate node id ~A" id)
              (setf (gethash id seen) t)
              (push n all)))
          (let ((next (jref json :next)))
            (unless (and (stringp next) (plusp (length next)))
              (return))
            (setq after next)))))
    (values (nreverse all) last-json)))

(test nodes-list-pages-with-next
  "type=gui-doc&limit=10 pages through 36 nodes including 6 gui-reports."
  (with-find-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request "type=gui-doc&limit=10")
        (is (= 200 status))
        (is (string= "list" (jref json :how)))
        (is (= 10 (length (jref json :nodes))))
        (is-true (jref json :truncated))
        (is (stringp (jref json :next)))
        ;; The stored count is the stats', not each answer's.
        (is-false (assoc :of json)))
      (multiple-value-bind (nodes last-json)
          (find-all "type=gui-doc&limit=10")
        (is (= 36 (length nodes)))
        (is (null (jref last-json :next)))
        (is-false (jref last-json :truncated))
        (is (= 6 (count "gui-report" nodes
                        :key (lambda (n) (jref n :type))
                        :test #'string=)))
        (is (= 30 (count "gui-doc" nodes
                         :key (lambda (n) (jref n :type))
                         :test #'string=)))))))

(test nodes-rows-carry-more
  "A gui-doc row's more has exactly lang and code."
  (with-find-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request "type=gui-doc&limit=50")
        (is (= 200 status))
        (let* ((doc (find "gui-doc" (jref json :nodes)
                          :key (lambda (n) (jref n :type))
                          :test #'string=))
               (more (jref doc :more)))
          (is-true doc)
          (is (= 2 (length more)))
          (is (stringp (jref more :lang)))
          (is (stringp (jref more :code))))))))

(test nodes-by-id
  "32-hex value looks up vertex directly; missing or edge id returns none."
  (with-find-fixture ()
    (let ((rep-id (string-id (first (getf *fixture* :reports))))
          (edge-id (string-id (getf *fixture* :edge)))
          (missing-id (make-string 32 :initial-element #\f)))
      (with-gui-server ()
        (multiple-value-bind (json status)
            (find-nodes-request
             (format nil "type=gui-note&value=~A" rep-id))
          (is (= 200 status))
          (is (string= "id" (jref json :how)))
          (is (= 1 (length (jref json :nodes))))
          (is (string= "gui-report"
                       (jref (first (jref json :nodes)) :type)))
          (is (string= "gui-report" (jref json :type))))
        (multiple-value-bind (json status)
            (find-nodes-request (format nil "value=~A" rep-id))
          (is (= 200 status))
          (is (string= "id" (jref json :how)))
          (is (= 1 (length (jref json :nodes))))
          (is (string= "gui-report"
                       (jref (first (jref json :nodes)) :type))))
        (multiple-value-bind (json status)
            (find-nodes-request (format nil "value=~A" missing-id))
          (is (= 200 status))
          (is (string= "id" (jref json :how)))
          (is (null (jref json :nodes))))
        (multiple-value-bind (json status)
            (find-nodes-request (format nil "value=~A" edge-id))
          (is (= 200 status))
          (is (string= "id" (jref json :how)))
          (is (null (jref json :nodes))))))))

(test nodes-read-any-slot
  "type=gui-doc&op=contains&value=doc 1 finds Doc 10..Doc 19 with match."
  (with-find-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request
           "type=gui-doc&op=contains&value=doc%201")
        (is (= 200 status))
        (is (string= "read" (jref json :how)))
        (let ((nodes (jref json :nodes)))
          (is (= 10 (length nodes)))
          (is (equal (loop for i from 10 to 19
                           collect (format nil "Doc ~D" i))
                     (sort (mapcar (lambda (n) (jref n :name)) nodes)
                           #'string<)))
          (dolist (n nodes)
            (let ((m (jref n :match)))
              (is (string= "title" (jref m :slot)))
              (is (string= (jref n :name) (jref m :value))))))))))

(test nodes-read-any-slot-of-a-subtype
  "type=gui-doc&op=is&value=Ada matches gui-report's own author slot."
  (with-find-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request "type=gui-doc&op=is&value=Ada")
        (is (= 200 status))
        (is (string= "read" (jref json :how)))
        (let ((nodes (jref json :nodes)))
          (is (= 6 (length nodes)))
          (dolist (n nodes)
            (is (string= "gui-report" (jref n :type)))
            (let ((m (jref n :match)))
              (is (string= "author" (jref m :slot)))
              (is (string= "Ada" (jref m :value))))))))))

(test nodes-read-ignores-case-and-lists
  "Read matches numbers, ignores case, and matches elements of a list."
  (with-find-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request
           "type=gui-doc&slot=shelf&op=is&value=3")
        (is (= 200 status))
        (is (string= "read" (jref json :how)))
        (is (= 6 (length (jref json :nodes)))))
      (multiple-value-bind (json status)
          (find-nodes-request
           "type=gui-report&slot=author&op=starts&value=ADA")
        (is (= 200 status))
        (is (string= "read" (jref json :how)))
        (is (= 6 (length (jref json :nodes)))))
      (multiple-value-bind (json status)
          (find-nodes-request
           "type=gui-note&op=is&value=BETA")
        (is (= 200 status))
        (is (string= "read" (jref json :how)))
        (is (= 1 (length (jref json :nodes))))))))

(test nodes-read-stops-at-its-step
  "With *read-step* 8, read pauses at 8 with next and finishes at 36."
  (with-find-fixture ()
    (with-gui-server ()
      (let ((saved (when (boundp 'graph-db.gui::*read-step*)
                     (symbol-value 'graph-db.gui::*read-step*))))
        (unwind-protect
             (progn
               (setf (symbol-value 'graph-db.gui::*read-step*) 8)
               (multiple-value-bind (json status)
                   (find-nodes-request
                    "type=gui-doc&op=is&value=doc%2029")
                 (is (= 200 status))
                 (is (string= "read" (jref json :how)))
                 (is (= 8 (jref json :read)))
                 (is (stringp (jref json :next))))
               (multiple-value-bind (nodes last-json)
                   (find-all "type=gui-doc&op=is&value=doc%2029")
                 (is (= 36 (jref last-json :read)))
                 (is (= 1 (length nodes)))
                 (is (string= "Doc 29" (jref (first nodes) :name)))))
          (when saved
            (setf (symbol-value 'graph-db.gui::*read-step*) saved)))))))

(test nodes-read-counts-the-deleted
  "Deleted ids still count toward *read-step* so read pauses at 8."
  (with-find-fixture ()
    (let ((*graph* (getf *fixture* :graph)))
      (with-transaction ()
        (dolist (v (subseq (getf *fixture* :docs) 0 20))
          (mark-deleted (lookup-vertex (id v))))))
    (with-gui-server ()
      (let ((saved (when (boundp 'graph-db.gui::*read-step*)
                     (symbol-value 'graph-db.gui::*read-step*))))
        (unwind-protect
             (progn
               (setf (symbol-value 'graph-db.gui::*read-step*) 8)
               (multiple-value-bind (json status)
                   (find-nodes-request
                    "type=gui-doc&op=is&value=no-such")
                 (is (= 200 status))
                 (is (string= "read" (jref json :how)))
                 (is (= 8 (jref json :read)))
                 (is (stringp (jref json :next))))
               (multiple-value-bind (nodes last-json)
                   (find-all "type=gui-doc&op=is&value=no-such")
                 (is (= 36 (jref last-json :read)))
                 (is (null nodes))))
          (when saved
            (setf (symbol-value 'graph-db.gui::*read-step*) saved)))))))

(test nodes-list-is-bounded-too
  "With *read-step* 8 and limit=10, list bounds each page to 8 ids."
  (with-find-fixture ()
    (with-gui-server ()
      (let ((saved (when (boundp 'graph-db.gui::*read-step*)
                     (symbol-value 'graph-db.gui::*read-step*))))
        (unwind-protect
             (progn
               (setf (symbol-value 'graph-db.gui::*read-step*) 8)
               (let ((seen (make-hash-table :test 'equal))
                     (after nil)
                     (last-json nil)
                     (steps 0))
                 (loop
                   (incf steps)
                   (when (> steps 20)
                     (fail "list paging did not terminate")
                     (return))
                   (let ((q (if after
                                (format nil "type=gui-doc&limit=10&after=~A"
                                        (drakma:url-encode after :utf-8))
                                "type=gui-doc&limit=10")))
                     (multiple-value-bind (json status)
                         (find-nodes-request q)
                       (is (= 200 status))
                       (is (string= "list" (jref json :how)))
                       (setq last-json json)
                       (let ((rows (jref json :nodes)))
                         (is (<= (length rows) 8))
                         (dolist (n rows)
                           (let ((nid (jref n :id)))
                             (is-false (gethash nid seen))
                             (setf (gethash nid seen) t))))
                       (let ((next (jref json :next)))
                         (unless (and (stringp next) (plusp (length next)))
                           (return))
                         (setq after next)))))
                 (is (= 36 (hash-table-count seen)))
                 (is (= 36 (jref last-json :read)))))
          (when saved
            (setf (symbol-value 'graph-db.gui::*read-step*) saved)))))))

(test nodes-read-stops-at-its-limit
  "op=contains&value=doc&limit=5 stops at 5 hits with next; 30 in all."
  (with-find-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request
           "type=gui-doc&op=contains&value=doc&limit=5")
        (is (= 200 status))
        (is (string= "read" (jref json :how)))
        (is (= 5 (length (jref json :nodes))))
        (is (stringp (jref json :next)))
        (is-true (jref json :truncated)))
      (multiple-value-bind (nodes last-json)
          (find-all "type=gui-doc&op=contains&value=doc&limit=5")
        (declare (ignore last-json))
        (is (= 30 (length nodes)))))))

(test nodes-value-is-decoded
  "URL-encoded values (UTF-8, &, %) decode and match as typed."
  (with-find-fixture ()
    (with-gui-server ()
      (dolist (pair '(("caf%C3%A9" . "café au lait")
                      ("a%26b" . "a&b")
                      ("50%25" . "50%")))
        (multiple-value-bind (json status)
            (find-nodes-request
             (format nil "type=gui-note&op=contains&value=~A"
                     (car pair)))
          (is (= 200 status))
          (is (= 1 (length (jref json :nodes))))
          (is (string= (cdr pair)
                       (jref (first (jref json :nodes)) :name))))))))

(test nodes-skip-the-deleted
  "Deleting the cursor node and an unread node skips both without repeats."
  (with-find-fixture ()
    (with-gui-server ()
      (multiple-value-bind (page1 status)
          (find-nodes-request "type=gui-doc&limit=10")
        (is (= 200 status))
        (let* ((p1-nodes (jref page1 :nodes))
               (p1-ids (mapcar (lambda (n) (jref n :id)) p1-nodes))
               (last-p1-id (car (last p1-ids)))
               (next (jref page1 :next))
               (graph (getf *fixture* :graph))
               (*graph* graph)
               (unmet-id nil))
          (is (= 10 (length p1-ids)))
          (is (stringp next))
          (dolist (v (append (getf *fixture* :docs)
                             (getf *fixture* :reports)))
            (let ((sid (string-id v)))
              (unless (member sid p1-ids :test #'string=)
                (setq unmet-id sid)
                (return))))
          (is (stringp unmet-id))
          (with-transaction ()
            (mark-deleted
             (lookup-vertex (graph-db::read-id-array-from-string
                             last-p1-id)))
            (mark-deleted
             (lookup-vertex (graph-db::read-id-array-from-string
                             unmet-id))))
          (let ((rest-ids '())
                (after next))
            (loop while (and (stringp after) (plusp (length after))) do
              (multiple-value-bind (json st)
                  (find-nodes-request
                   (format nil "type=gui-doc&limit=10&after=~A"
                           (drakma:url-encode after :utf-8)))
                (is (= 200 st))
                (dolist (n (jref json :nodes))
                  (push (jref n :id) rest-ids))
                (setq after (jref json :next))))
            (is-false (member last-p1-id rest-ids :test #'string=))
            (is-false (member unmet-id rest-ids :test #'string=))
            (let ((all-ids (append p1-ids (nreverse rest-ids))))
              (is (= 35 (length all-ids)))
              (is (= 35 (length (remove-duplicates
                                 all-ids :test #'string=)))))))))))

(test walk-falls-back-to-the-count
  "When the cursor id is gone from the list, fallback skips (1- count) ids."
  (with-find-fixture ()
    (let* ((graph (getf *fixture* :graph))
           (first-walk '())
           (second-walk '())
           (tid (first (graph-db::resolve-node-type-ids
                        'gui-note :vertex :graph graph)))
           (bogus-id (make-array 16 :element-type '(unsigned-byte 8)
                                    :initial-element #xff)))
      (graph-db.gui::%walk-type
       graph 'gui-note nil
       (lambda (v)
         (push (string-id v) first-walk)
         nil))
      (setq first-walk (nreverse first-walk))
      (is (= 4 (length first-walk)))
      (graph-db.gui::%walk-type
       graph 'gui-note (list tid bogus-id 2)
       (lambda (v)
         (push (string-id v) second-walk)
         nil))
      (setq second-walk (nreverse second-walk))
      (is (= 3 (length second-walk)))
      (is (string= (second first-walk) (first second-walk))))))

(test nodes-after-of-another-search
  "An after cursor from another search or mangled answers 400 malformed-after."
  (with-find-fixture ()
    (with-gui-server ()
      (multiple-value-bind (page1 status)
          (find-nodes-request "type=gui-doc&limit=10")
        (is (= 200 status))
        (let ((next (drakma:url-encode (jref page1 :next) :utf-8)))
          (multiple-value-bind (json st)
              (find-nodes-request
               (format nil "type=gui-note&after=~A" next))
            (is (= 400 st))
            (is (string= "malformed-after" (jref json :error))))
          (multiple-value-bind (json st)
              (find-nodes-request
               (format nil
                       "type=gui-doc&slot=lang&op=contains&value=e&after=~A"
                       next))
            (is (= 400 st))
            (is (string= "malformed-after" (jref json :error))))
          (multiple-value-bind (json st)
              (find-nodes-request "type=gui-doc&after=zzz")
            (is (= 400 st))
            (is (string= "malformed-after" (jref json :error)))))))))

(test nodes-error-contract
  "unknown-slot, bad-op, missing-type, and unknown-type follow error contract."
  (with-find-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request "type=gui-doc&slot=no-such&value=x")
        (is (= 400 status))
        (is (string= "unknown-slot" (jref json :error))))
      (multiple-value-bind (json status)
          (find-nodes-request "type=gui-doc&op=Bogus&value=x")
        (is (= 400 status))
        (is (string= "bad-op" (jref json :error))))
      (multiple-value-bind (json status)
          (find-nodes-request "")
        (is (= 400 status))
        (is (string= "missing-type" (jref json :error))))
      (multiple-value-bind (json status)
          (find-nodes-request "value=not-32-hex")
        (is (= 400 status))
        (is (string= "missing-type" (jref json :error))))
      (multiple-value-bind (json status)
          (find-nodes-request "type=no-such-type")
        (is (= 404 status))
        (is (string= "unknown-type" (jref json :error)))))))

(test nodes-limit-is-capped
  "limit=5000 answers at most 200 nodes."
  (with-find-fixture ()
    (let ((*graph* (getf *fixture* :graph)))
      (with-transaction ()
        (dotimes (i 210)
          (make-gui-note :body (format nil "extra-~D" i)))))
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request "type=gui-note&limit=5000")
        (is (= 200 status))
        (is (= 200 (length (jref json :nodes))))
        (is-true (jref json :truncated))
        (is (stringp (jref json :next)))))))

(test capabilities-say-the-read-step
  "GET /api/capabilities includes readStep 10000."
  (with-gui-server ()
    (multiple-value-bind (json status ctype raw)
        (gui-request "/api/capabilities")
      (declare (ignore ctype))
      (is (= 200 status))
      (is (= 10000 (jref json :read-step)))
      (is-true (search "\"readStep\"" raw)))))

(test nodes-index-is
  "type=gui-doc&slot=lang&op=is&value=cy uses index and returns 10 nodes."
  (with-find-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request "type=gui-doc&slot=lang&op=is&value=cy")
        (is (= 200 status))
        (is (string= "index" (jref json :how)))
        (is (string= "lang" (jref json :indexed-by)))
        (is (= 10 (length (jref json :nodes))))
        (is (null (jref json :next)))))))

(test nodes-index-is-pages
  "slot=lang&op=is&value=en&limit=4 pages 16 nodes over 4 pages."
  (with-find-fixture ()
    (with-gui-server ()
      (multiple-value-bind (nodes last-json)
          (find-all "type=gui-doc&slot=lang&op=is&value=en&limit=4")
        (is (string= "index" (jref last-json :how)))
        (is (string= "lang" (jref last-json :indexed-by)))
        (is (= 16 (length nodes)))
        (is (= 10 (count "gui-doc" nodes
                         :key (lambda (n) (jref n :type))
                         :test #'string=)))
        (is (= 6 (count "gui-report" nodes
                        :key (lambda (n) (jref n :type))
                        :test #'string=)))))))

(test nodes-index-starts
  "slot=title&op=starts&value=Doc 2 uses index in order with Doc 20 first."
  (with-find-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request
           "type=gui-doc&slot=title&op=starts&value=Doc%202")
        (is (= 200 status))
        (is (string= "index" (jref json :how)))
        (is (string= "title" (jref json :indexed-by)))
        (let ((nodes (jref json :nodes)))
          (is (= 10 (length nodes)))
          (is (string= "Doc 20" (jref (first nodes) :name))))))))

(test nodes-index-starts-is-exact-case
  "slot=title&op=starts&value=doc 2 finds none (exact case)."
  (with-find-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request
           "type=gui-doc&slot=title&op=starts&value=doc%202")
        (is (= 200 status))
        (is (string= "index" (jref json :how)))
        (is (= 0 (length (jref json :nodes))))))))

(test nodes-index-contains-is-a-read
  "slot=title&op=contains&value=oc 2 falls back to read."
  (with-find-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request
           "type=gui-doc&slot=title&op=contains&value=oc%202")
        (is (= 200 status))
        (is (string= "read" (jref json :how)))
        (is (= 10 (length (jref json :nodes))))))))

(test nodes-index-of-an-ancestor
  "type=gui-report&slot=lang&op=is&value=en returns only gui-reports."
  (with-find-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request "type=gui-report&slot=lang&op=is&value=en")
        (is (= 200 status))
        (is (string= "index" (jref json :how)))
        (is (string= "lang" (jref json :indexed-by)))
        (let ((nodes (jref json :nodes)))
          (is (= 6 (length nodes)))
          (is-true (every (lambda (n)
                            (string= "gui-report" (jref n :type)))
                          nodes)))))))

(test nodes-unique-is
  "slot=code&op=is uses unique constraint; missing value returns none."
  (with-find-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request "type=gui-doc&slot=code&op=is&value=C-07")
        (is (= 200 status))
        (is (string= "index" (jref json :how)))
        (is (string= "code" (jref json :indexed-by)))
        (let ((nodes (jref json :nodes)))
          (is (= 1 (length nodes)))
          (is (string= "Doc 07" (jref (first nodes) :name)))))
      (multiple-value-bind (json status)
          (find-nodes-request "type=gui-doc&slot=code&op=is&value=no-such")
        (is (= 200 status))
        (is (string= "index" (jref json :how)))
        (is (= 0 (jref json :read)))
        (is (= 0 (length (jref json :nodes))))))))

(test nodes-index-number
  "Indexed integer slot is found by its digits."
  (with-find-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request "type=gui-doc&slot=pages&op=is&value=7")
        (is (= 200 status))
        (is (string= "index" (jref json :how)))
        (is (string= "pages" (jref json :indexed-by)))
        (let ((nodes (jref json :nodes)))
          (is (= 1 (length nodes)))
          (is (string= "Doc 07" (jref (first nodes) :name))))))))

(test nodes-index-skips-the-deleted
  "Deleting Doc 20 leaves 9 nodes for title starts Doc 2."
  (with-find-fixture ()
    (let ((*graph* (getf *fixture* :graph)))
      (with-transaction ()
        (let ((doc20 (find-if (lambda (d)
                                (string= "Doc 20" (slot-value d 'title)))
                              (getf *fixture* :docs))))
          (is-true doc20)
          (mark-deleted doc20))))
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request
           "type=gui-doc&slot=title&op=starts&value=Doc%202")
        (is (= 200 status))
        (is (string= "index" (jref json :how)))
        (is (= 9 (length (jref json :nodes))))))))

(test stats-say-what-serves-a-type
  "Stats schema.vertexTypes include served and namedBy."
  (with-find-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (gui-request "/api/graphs/gui-find-graph/stats")
        (is (= 200 status))
        (let* ((vtypes (jref (jref json :schema) :vertex-types))
               (doc (find "gui-doc" vtypes
                          :key (lambda (vt) (jref vt :name))
                          :test #'string=))
               (rep (find "gui-report" vtypes
                          :key (lambda (vt) (jref vt :name))
                          :test #'string=))
               (note (find "gui-note" vtypes
                           :key (lambda (vt) (jref vt :name))
                           :test #'string=)))
          (is-true doc)
          (is-true rep)
          (is-true note)
          (dolist (vt (list doc rep))
            (let ((served (jref vt :served)))
              (is (string= "ordered" (jref served :title)))
              (is (string= "ordered" (jref served :lang)))
              (is (string= "ordered" (jref served :pages)))
              (is (string= "unique" (jref served :code)))))
          (is (null (jref note :served)))
          ;; Stored, a type's subtypes included (design 5.6).
          (is (= 36 (jref doc :stored)))
          (is (= 6 (jref rep :stored)))
          (is (= 4 (jref note :stored)))
          (is (equal '("title") (jref doc :named-by)))
          (is (null (jref note :named-by))))))))

(test stats-say-a-types-whole-slot-list
  "allSlots has a subtype's inherited slots; slots stays its own
(GH #581)."
  (with-find-fixture ()
    (with-gui-server ()
      (let* ((json (gui-request "/api/graphs/gui-find-graph/stats"))
             (vtypes (jref (jref json :schema) :vertex-types))
             (named (lambda (name)
                      (find name vtypes :test #'string=
                            :key (lambda (vt) (jref vt :name)))))
             (doc (funcall named "gui-doc"))
             (rep (funcall named "gui-report")))
        (is (equal '("title" "lang" "code" "pages" "shelf")
                   (coerce (jref doc :all-slots) 'list)))
        (is (equal '("author") (coerce (jref rep :slots) 'list)))
        (dolist (slot '("title" "lang" "code" "pages" "shelf"
                        "author"))
          (is (find slot (jref rep :all-slots) :test #'string=)
              "gui-report's allSlots lacks ~A" slot))))))

(test index-declared-but-never-built
  "An empty graph with a declared index still reports served and answers is."
  (with-find-fixture (:empty t)
    (with-gui-server ()
      (multiple-value-bind (json status)
          (gui-request "/api/graphs/gui-find-graph/stats")
        (is (= 200 status))
        (let* ((vtypes (jref (jref json :schema) :vertex-types))
               (emp (find "gui-empty" vtypes
                          :key (lambda (vt) (jref vt :name))
                          :test #'string=)))
          (is-true emp)
          (is (string= "ordered" (jref (jref emp :served) :word)))))
      (multiple-value-bind (json status)
          (find-nodes-request "type=gui-empty&slot=word&op=is&value=a")
        (is (= 200 status))
        (is (string= "index" (jref json :how)))
        (is (= 0 (length (jref json :nodes))))))))

(test index-probe-the-canonicalizer-refuses
  "A probe value that signals in the canonicalizer is skipped."
  (with-find-fixture (:empty t)
    (let ((*graph* (getf *fixture* :graph)))
      (with-transaction ()
        (make-gui-tag :word "7")))
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request "type=gui-tag&slot=word&op=is&value=7")
        (is (= 200 status))
        (is (string= "index" (jref json :how)))
        (is (= 1 (length (jref json :nodes))))))))

(test index-probes-that-canonicalize-alike
  "Probes that canonicalize to the same key walk the range once."
  (with-find-fixture (:empty t)
    (let ((*graph* (getf *fixture* :graph)))
      (with-transaction ()
        (make-gui-tag :num 7)))
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request "type=gui-tag&slot=num&op=is&value=7")
        (is (= 200 status))
        (is (string= "index" (jref json :how)))
        (is (= 1 (length (jref json :nodes))))))))

(test unique-search-tries-every-probe
  "Unique search tries every probe and counts only hits as read."
  (with-find-fixture (:empty t)
    (let ((*graph* (getf *fixture* :graph)))
      (with-transaction ()
        (make-gui-tag :key "7")
        (make-gui-tag :key 7)))
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request "type=gui-tag&slot=key&op=is&value=7")
        (is (= 200 status))
        (is (string= "index" (jref json :how)))
        (is (= 2 (jref json :read)))
        (is (= 2 (length (jref json :nodes))))))))

(test starts-on-an-unbuilt-canonicalizing-index
  "Unbuilt canonicalizing index falls back to read for starts, index for is."
  (with-find-fixture (:empty t)
    (with-gui-server ()
      (multiple-value-bind (json status)
          (find-nodes-request "type=gui-tag&slot=word&op=starts&value=a")
        (is (= 200 status))
        (is (string= "read" (jref json :how))))
      (multiple-value-bind (json status)
          (find-nodes-request "type=gui-tag&slot=word&op=is&value=a")
        (is (= 200 status))
        (is (string= "index" (jref json :how)))))))
