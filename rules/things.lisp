;;;; rules/things.lisp -- the things a rule makes: how a head spells
;;;; the key of one, and who makes its node (GH #649;
;;;; docs/superpowers/specs/2026-12-23-rule-made-things-design.md).

(in-package #:graph-db.rules)

;;; The key's spelling (spec §2)

(defstruct (thing-key-term (:constructor %make-thing-key-term (parts)))
  "A head's (THING-KEY PART...), read: PARTS are strings and body
variables.  An end spelled so is a thing the rule makes."
  parts)

(defun %escape-key-part (part)
  "PART with % and / written %25 and %2F."
  (if (find-if (lambda (c) (find c "%/")) part)
      (with-output-to-string (out)
        (loop for c across part
              do (case c
                   (#\% (write-string "%25" out))
                   (#\/ (write-string "%2F" out))
                   (t (write-char c out)))))
      part))

(defun %unescape-key-part (part)
  "%ESCAPE-KEY-PART undone; a % it did not write stays as it is."
  (if (find #\% part)
      (with-output-to-string (out)
        (loop with i = 0
              while (< i (length part))
              do (let ((code (and (<= (+ i 3) (length part))
                                  (subseq part i (+ i 3)))))
                   (cond ((equal code "%25")
                          (write-char #\% out) (incf i 3))
                         ((equal code "%2F")
                          (write-char #\/ out) (incf i 3))
                         (t (write-char (char part i) out)
                            (incf i))))))
      part))

(defun %join-thing-key (parts)
  "The key PARTS, strings, spell: joined by /, every part but the last
escaped, so no two lists of one length spell one key."
  (format nil "~{~A~^/~}"
          (append (mapcar #'%escape-key-part (butlast parts))
                  (last parts))))

(defun %split-thing-key (key count)
  "The COUNT parts %JOIN-THING-KEY spelled KEY from, or NIL when KEY
has fewer."
  (let ((start 0)
        (parts '()))
    (loop repeat (1- count)
          do (let ((slash (position #\/ key :start start)))
               (unless slash
                 (return-from %split-thing-key nil))
               (push (%unescape-key-part (subseq key start slash)) parts)
               (setf start (1+ slash))))
    (nreverse (cons (subseq key start) parts))))

;;; Who makes a thing's node (spec §3)

(defvar *thing-makers* (make-hash-table :test 'eq)
  "Namespace -> the function that makes a thing's node.")

(defun register-thing-maker (namespace function)
  "Let rules make things of NAMESPACE, a keyword: FUNCTION, called with
(GRAPH NAMESPACE KEY) and *GRAPH* bound to GRAPH, returns the new node.
It runs in the run's own transaction, only for a key with no live node,
and may run again when that transaction is retried.  It makes the node
and nothing else: forward rules do not hear a claim it writes.  It takes
no lock a writer holds while committing.  Replaces an earlier maker.
Returns NAMESPACE."
  (check-type namespace keyword)
  (check-type function (and (or function symbol) (not null)))
  (setf (gethash namespace *thing-makers*) function)
  namespace)

(defun unregister-thing-maker (namespace)
  "Forget NAMESPACE's maker; true when there was one."
  (remhash namespace *thing-makers*))

(defun thing-maker (namespace)
  "NAMESPACE's maker as registered, or NIL."
  (values (gethash namespace *thing-makers*)))

;;; Finding or making one, inside a run's transaction

(defstruct (things (:constructor %make-things ()))
  "What one attempt of a write transaction knows of things.  TABLE:
(namespace . key) -> node.  CREATES: the nodes the transaction had
created when first asked, or :UNREAD.  MADE: (report key . node)
for each node made."
  (table (make-hash-table :test 'equal)) (creates :unread) (made '()))

(defvar *things* nil
  "The THINGS of the write transaction being filled
(%CALL-WRITING-CONCLUSIONS); never outlives an attempt.")

(defun %refuse-thing (namespace key format &rest args)
  (error 'rule-run-refusal
         :tag :thing-maker
         :text (format nil "thing (~(~S~) ~S): ~?"
                       namespace key format args)))

(defun %thing-there (graph namespace key)
  "The live node of the thing, or NIL; two of them refuse the run."
  ;; Not SOURCE-NODE: it walks the write set at every call.
  (when (eq :unread (things-creates *things*))
    (setf (things-creates *things*)
          (remove graph (graph-db.spacetime::%transaction-creates)
                  :key #'graph-db::node-graph :test-not #'eq)))
  (let ((nodes (remove-if #'graph-db:deleted-p
                          (graph-db.spacetime::%same-store-candidates
                           graph namespace key
                           (things-creates *things*)))))
    (when (rest nodes)
      (%refuse-thing namespace key "~D live nodes have this key"
                     (length nodes)))
    (first nodes)))

(defun %make-thing (graph namespace key)
  "The node NAMESPACE's maker makes, checked to be the thing."
  (let* ((maker (or (thing-maker namespace)
                    (%refuse-thing namespace key
                                   "no maker for ~(~S~)" namespace)))
         (node (handler-bind
                   ((error
                      (lambda (c)
                        ;; The transaction's own: it retries on it.
                        (unless (typep c 'graph-db::validation-conflict)
                          (%refuse-thing namespace key
                                         "its maker failed: ~A" c)))))
                 (let ((graph-db:*graph* graph))
                   (funcall maker graph namespace key)))))
    (handler-case (graph-db.spacetime::%verify-endpoint-node
                   node namespace key)
      (graph-db.spacetime:endpoint-mismatch (c)
        (%refuse-thing namespace key
                       "its maker returned something else: ~A" c)))
    (unless (eq graph (graph-db::node-graph node))
      (%refuse-thing namespace key
                     "its maker made it in another store"))
    node))

(defun %thing-for (graph report namespace key)
  "The node of the thing, found or else made for REPORT's rule; each is
looked up once in an attempt."
  (let ((id (cons namespace key))
        (table (things-table *things*)))
    (or (gethash id table)
        (setf (gethash id table)
              (or (%thing-there graph namespace key)
                  (let ((node (%make-thing graph namespace key)))
                    (push (list* report key node) (things-made *things*))
                    node))))))

(defconstant +thing-tries+ 3
  "Transactions a run opens before a rival's thing refuses it.")

(defun %lost-thing-p (things violation)
  "True when VIOLATION, of a unique key, says another writer holds the
key of a node THINGS made (spec §4)."
  (loop for (nil key . node) in (things-made things)
          thereis (and (equal (list key) (graph-db:ucv-value violation))
                       (typep node (graph-db:ucv-class-name violation))
                       (not (equalp (graph-db:id node)
                                    (graph-db:ucv-existing-id
                                     violation))))))
