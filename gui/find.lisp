;;;; Listing, id lookup, and stepped search for nodes (GH #553, design 5.1).

(in-package #:graph-db.gui)

(defparameter *read-step* 10000
  "Maximum nodes read in one stepped search request (design 5.1).")

(defparameter *max-node-limit* 200
  "Maximum rows returned by one nodes request (design 5.8).")

(define-condition malformed-after-error (error) ())

(defun %search-hash (search)
  "16-hex-character MD5 prefix identifying SEARCH."
  (let* ((str (with-standard-io-syntax
                (prin1-to-string search)))
         (digest (md5:md5sum-string str :external-format :utf-8)))
    (with-output-to-string (out)
      (dotimes (i 8)
        (format out "~(~2,'0X~)" (aref digest i))))))

(defun %safe-place-token-p (token)
  "True when TOKEN is non-empty and uses only [A-Za-z0-9_-]."
  (and (stringp token)
       (plusp (length token))
       (every (lambda (ch)
                (or (alphanumericp ch)
                    (char= ch #\_)
                    (char= ch #\-)))
              token)))

(defun %encode-place (search place)
  "Encode PLACE for SEARCH as a URL-safe [A-Za-z0-9._-] cursor string."
  (let ((h (%search-hash search))
        (parts (mapcar (lambda (x)
                         (cond ((integerp x) (format nil "~D" x))
                               ((and (arrayp x) (= (length x) 16))
                                (graph-db:string-id x))
                               ((stringp x)
                                (if (%safe-place-token-p x)
                                    x
                                    (%search-hash x)))
                               ((null x) "_")
                               (t (princ-to-string x))))
                       place)))
    (%join-strings (cons h parts) ".")))

(defun %decode-place (search string)
  "Decode STRING for SEARCH into a place list; signal on mismatch."
  (unless (and (stringp string)
               (plusp (length string))
               (every (lambda (ch)
                        (or (alphanumericp ch)
                            (char= ch #\.)
                            (char= ch #\_)
                            (char= ch #\-)))
                      string))
    (error 'malformed-after-error))
  (let ((parts (%split-char string #\.)))
    (unless (and (>= (length parts) 2)
                 (string= (first parts) (%search-hash search)))
      (error 'malformed-after-error))
    (let ((rest (cdr parts)))
      (dolist (tok rest)
        (when (zerop (length tok))
          (error 'malformed-after-error)))
      (if (or (= (length rest) 3) (= (length rest) 4))
          (let ((tid (ignore-errors
                      (parse-integer (first rest) :junk-allowed nil)))
                (id (%parse-node-id (second rest)))
                (passed (ignore-errors
                         (parse-integer (third rest) :junk-allowed nil))))
            (if (and (integerp tid) (>= tid 0)
                     id
                     (integerp passed) (plusp passed))
                (if (= (length rest) 4)
                    (let ((extra (ignore-errors
                                  (parse-integer (fourth rest)
                                                 :junk-allowed nil))))
                      (unless (and (integerp extra) (>= extra 0))
                        (error 'malformed-after-error))
                      (list tid id passed extra))
                    (list tid id passed))
                rest))
          rest))))

(defun %validate-walk-place (decoded)
  "Validate DECODED as a 3-element walk place (tid id passed)."
  (unless (and (listp decoded)
               (= (length decoded) 3)
               (integerp (first decoded))
               (>= (first decoded) 0)
               (arrayp (second decoded))
               (= (length (second decoded)) 16)
               (integerp (third decoded))
               (plusp (third decoded)))
    (error 'malformed-after-error))
  decoded)

(defun %validate-read-place (decoded)
  "Validate DECODED as (tid id passed prev-read); return (values place prev)."
  (unless (and (listp decoded)
               (= (length decoded) 4)
               (integerp (fourth decoded))
               (>= (fourth decoded) 0))
    (error 'malformed-after-error))
  (values (%validate-walk-place (subseq decoded 0 3))
          (fourth decoded)))

(defun %text-matches-p (text op needle)
  "True when string TEXT matches NEEDLE under OP (:starts, :contains, :is)."
  (and (stringp text)
       (let ((tlen (length text))
             (nlen (length needle)))
         (ecase op
           (:is (string-equal text needle))
           (:starts (and (>= tlen nlen)
                         (string-equal text needle :end1 nlen)))
           (:contains (not (null (search needle text
                                         :test #'char-equal))))))))

(defun %slot-matches-p (node slots op needle)
  "First slot in SLOTS whose text (or list element) matches NEEDLE."
  (dolist (slot slots nil)
    (when (slot-boundp node slot)
      (let ((val (slot-value node slot)))
        (cond
          ((null val) nil)
          ((and (consp val)
                (not (%alist-p val))
                (ignore-errors (list-length val)))
           (dolist (el val)
             (let ((txt (%value-text el)))
               (when (%text-matches-p txt op needle)
                 (return-from %slot-matches-p
                   (values slot txt))))))
          (t
           (let ((txt (%value-text val)))
             (when (%text-matches-p txt op needle)
               (return-from %slot-matches-p
                 (values slot txt))))))))))

(defun %type-walk-ids (graph type)
  "Sorted vertex type ids for TYPE and its subtypes in GRAPH."
  (sort (copy-list
         (graph-db::resolve-node-type-ids type :vertex :graph graph))
        #'<))

(defun %cursor-skip-count (il target-id count)
  "1-based position of TARGET-ID in index list IL, else (max 0 (1- COUNT))."
  (let ((idx 0)
        (found nil))
    (block find-cursor
      (graph-db::map-index-list
       (lambda (id)
         (incf idx)
         (when (equalp id target-id)
           (setq found idx)
           (return-from find-cursor)))
       il))
    (or found (max 0 (1- count)))))

(defun %walk-type-with-places (graph type place fn)
  "Walk stored ids of TYPE after PLACE, calling (FN live-v cur-place)."
  (let ((type-ids (%type-walk-ids graph type))
        (v-index (graph-db::vertex-index graph)))
    (when place
      (%validate-walk-place place)
      (unless (member (first place) type-ids :test #'=)
        (error 'malformed-after-error)))
    (let ((skip-tid (and place (first place))))
      (dolist (tid type-ids nil)
        (when (or (null skip-tid) (>= tid skip-tid))
          (let ((il (graph-db::get-type-index-list v-index tid)))
            (when il
              (let ((skip (if (and skip-tid (= tid skip-tid))
                              (%cursor-skip-count
                               il (second place) (third place))
                              0))
                    (pos 0))
                (graph-db::map-index-list
                 (lambda (id)
                   (incf pos)
                   (when (> pos skip)
                     (let* ((v (graph-db:lookup-vertex id :graph graph))
                            (live (and (typep v 'graph-db::vertex)
                                       (graph-db::written-p v)
                                       (not (graph-db::deleted-p v))
                                       v))
                            (here (list tid (copy-seq id) pos)))
                       (when (funcall fn live here)
                         (return-from %walk-type-with-places here)))))
                 il)))
            (when (and skip-tid (= tid skip-tid))
              (setq skip-tid nil))))))))

(defun %walk-type (graph type place fn)
  "Call FN on live vertices of TYPE and subtypes after PLACE (design 5.1).
Stops when FN returns true and returns the place after that vertex, or NIL."
  (%walk-type-with-places graph type place
                          (lambda (v here)
                            (declare (ignore here))
                            (and v (funcall fn v)))))

(defun %type-stored-count (graph type)
  "Stored vertex count summed over TYPE and its subtypes (design 5.1)."
  (let ((v-index (graph-db::vertex-index graph))
        (sum 0))
    (dolist (tid (graph-db::resolve-node-type-ids
                  type :vertex :graph graph)
             sum)
      (let ((il (graph-db::get-type-index-list v-index tid)))
        (when il
          (graph-db::map-index-list
           (lambda (id) (declare (ignore id)) (incf sum))
           il))))))

(defun %parse-find-op (raw)
  "Parse \"op\" parameter into :STARTS, :CONTAINS, :IS, or :BAD."
  (cond ((or (null raw) (zerop (length raw))) :starts)
        ((string= raw "starts") :starts)
        ((string= raw "contains") :contains)
        ((string= raw "is") :is)
        (t :bad)))

(defun %nodes-by-id-response (graph id-bytes wire-type chosen)
  "Serve GET nodes when VALUE is a 32-hex node id (design 5.1)."
  (let ((resolved (and wire-type (plusp (length wire-type))
                       (%resolve-vertex-type graph wire-type))))
    (graph-db:with-read-snapshot (graph)
      (let* ((v (graph-db:lookup-vertex id-bytes :graph graph))
             (live (and (typep v 'graph-db::vertex)
                        (graph-db::written-p v)
                        (not (graph-db::deleted-p v))
                        v))
             (type-str (cond (live
                              (%wire-symbol (class-name (class-of live))))
                             (resolved (%wire-symbol resolved))
                             (wire-type wire-type)
                             (t nil)))
             (rows (when live
                     (list (%obj (%vertex-brief
                                  live :chosen chosen :more t))))))
        (%json-response
         (list (cons :type (%maybe type-str))
               (cons :nodes (%arr rows))
               (cons :truncated (%bool nil))
               (cons :how "id")))))))

(defun %nodes-list-response (graph type place prev-read limit step chosen)
  "Serve GET nodes with no search value (design 5.1)."
  (let ((search (list :list (%wire-symbol type)))
        (rows '())
        (count 0)
        (step-read 0)
        (more-p nil)
        (last-place nil))
    (graph-db:with-read-snapshot (graph)
      (when (plusp step)
        (%walk-type-with-places
         graph type place
         (lambda (v here)
           (cond ((or (>= count limit) (>= step-read step))
                  (setq more-p t)
                  t)
                 (t
                  (incf step-read)
                  (setq last-place here)
                  (when v
                    (push (%obj (%vertex-brief
                                 v :chosen chosen :more t))
                          rows)
                    (incf count))
                  nil)))))
      (let* ((total-read (+ prev-read step-read))
             (resp (list (cons :type (%wire-symbol type))
                         (cons :nodes (%arr (nreverse rows)))
                         (cons :truncated (%bool more-p))
                         (cons :how "list")
                         (cons :read total-read)
                         (cons :of (%type-stored-count graph type)))))
        (when (and more-p last-place)
          (let ((next-str
                  (%encode-place
                   search
                   (append last-place (list total-read)))))
            (setq resp (append resp (list (cons :next next-str))))))
        (%json-response resp)))))

(defun %nodes-read-response (graph type slots slot-wire op value
                             place prev-read limit step chosen)
  "Serve GET nodes via stepped read scan (design 5.1)."
  (let ((search (list :read (%wire-symbol type)
                      (or slot-wire "") op value))
        (rows '())
        (hits 0)
        (step-read 0)
        (has-more nil)
        (last-place nil))
    (graph-db:with-read-snapshot (graph)
      (when (plusp step)
        (%walk-type-with-places
         graph type place
         (lambda (v here)
           (cond
             ((or (>= hits limit) (>= step-read step))
              (setq has-more t)
              t)
             (t
              (incf step-read)
              (setq last-place here)
              (when v
                (multiple-value-bind (mslot mtext)
                    (%slot-matches-p
                     v (or slots (%class-slot-names (class-of v))) op value)
                  (when mslot
                    (let ((brief (%vertex-brief
                                  v :chosen chosen :more t))
                          (match (%obj
                                  (list (cons :slot
                                              (%wire-symbol mslot))
                                        (cons :value mtext)))))
                      (push (%obj (append brief
                                          (list (cons :match
                                                      match))))
                            rows)
                      (incf hits)))))
              nil)))))
      (let* ((total-read (+ prev-read step-read))
             (resp (list (cons :type (%wire-symbol type))
                         (cons :nodes (%arr (nreverse rows)))
                         (cons :truncated (%bool (and has-more t)))
                         (cons :how "read")
                         (cons :read total-read)
                         (cons :of (%type-stored-count graph type)))))
        (when (and has-more last-place)
          (let ((next-str
                  (%encode-place
                   search
                   (append last-place (list total-read)))))
            (setq resp (append resp (list (cons :next next-str))))))
        (%json-response resp)))))

(def-gui-handler api-graph-nodes (params)
  (with-gui-graph (graph params)
    (let* ((wire-type (param params "type"))
           (raw-slot (param params "slot"))
           (slot-wire (and (stringp raw-slot) (plusp (length raw-slot))
                           raw-slot))
           (raw-op (param params "op"))
           (raw-value (param params "value"))
           (has-value (and (stringp raw-value) (plusp (length raw-value))))
           (id-bytes (and has-value (%parse-node-id raw-value)))
           (after-str (param params "after"))
           (has-after (and (stringp after-str) (plusp (length after-str))))
           (limit (min (%parse-limit params *default-node-limit*)
                       *max-node-limit*))
           (chosen (%request-names params graph)))
      (cond
        (id-bytes
         (%nodes-by-id-response graph id-bytes wire-type chosen))
        ((or (null wire-type) (zerop (length wire-type)))
         (gui-error 400 "missing-type"
                    "The \"type\" query parameter is required"))
        (t
         (let ((type (%resolve-vertex-type graph wire-type)))
           (if (null type)
               (gui-error 404 "unknown-type"
                          (format nil "Unknown vertex type ~A" wire-type))
               (let* ((class (find-class type))
                      (all-slots (%class-slot-names class))
                      (slot-sym (and slot-wire
                                     (%find-slot-by-wire
                                      all-slots slot-wire)))
                      (op (%parse-find-op raw-op)))
                 (cond
                   ((and slot-wire (null slot-sym))
                    (gui-error 400 "unknown-slot"
                               (format nil "Unknown slot ~A on ~A"
                                       slot-wire (%wire-symbol type))))
                   ((eq op :bad)
                    (gui-error 400 "bad-op"
                               (format nil "Invalid match operator ~A"
                                       raw-op)))
                   ((not has-value)
                    (handler-case
                        (let ((search (list :list (%wire-symbol type))))
                          (multiple-value-bind (place prev-read)
                              (if has-after
                                  (%validate-read-place
                                   (%decode-place search after-str))
                                  (values nil 0))
                            (%nodes-list-response
                             graph type place prev-read limit *read-step*
                             chosen)))
                      (malformed-after-error ()
                        (gui-error 400 "malformed-after"
                                   "Malformed \"after\" cursor"))))
                   (t
                    (handler-case
                        (let* ((sw (and slot-sym (%wire-symbol slot-sym)))
                               (search (list :read (%wire-symbol type)
                                             (or sw "") op raw-value))
                               (slots (when slot-sym
                                        (list slot-sym))))
                          (multiple-value-bind (place prev-read)
                              (if has-after
                                  (%validate-read-place
                                   (%decode-place search after-str))
                                  (values nil 0))
                            (%nodes-read-response
                             graph type slots sw op raw-value
                             place prev-read limit *read-step* chosen)))
                      (malformed-after-error ()
                        (gui-error 400 "malformed-after"
                                   "Malformed \"after\" cursor")))))))))))))
