;;;; Node naming and brief construction (GH #553, design 4).

(in-package #:graph-db.gui)

(defvar *names* nil
  "Program-supplied naming defaults: alist of (TYPE-SYMBOL . SLOT-LIST).
Bound around each request by MAKE-GUI-APP.")

(defun %split-char (string sep)
  "Split STRING on character SEP into a list of substrings."
  (loop with start = 0
        for pos = (position sep string :start start)
        collect (subseq string start pos)
        while pos
        do (setf start (1+ pos))))

(defun %class-slot-names (class)
  "Return the data slot symbols of CLASS in definition order."
  (graph-db::data-slots class))

(defun %find-slot-by-wire (slot-names wire)
  "Return the symbol in SLOT-NAMES whose wire spelling equals WIRE."
  (find wire slot-names :key #'%wire-symbol :test #'string=))

(defun %parse-names (string graph)
  "Parse \"type:slot,slot;type:slot\" into an alist of (TYPE . SLOTS).
Unknown types, unknown slots, and malformed parts are ignored."
  (when (and (stringp string) (plusp (length string)))
    (let ((result '()))
      (dolist (part (%split-char string #\;))
        (let ((colon (position #\: part)))
          (when (and colon (plusp colon) (< (1+ colon) (length part)))
            (let* ((type-str (subseq part 0 colon))
                   (slots-str (subseq part (1+ colon)))
                   (type-sym (%resolve-vertex-type graph type-str))
                   (class (and type-sym (find-class type-sym nil))))
              (when class
                (let* ((all-slots (%class-slot-names class))
                       (chosen
                         (loop for s in (%split-char slots-str #\,)
                               for sym = (and (plusp (length s))
                                              (%find-slot-by-wire
                                               all-slots s))
                               when sym collect sym)))
                  (when chosen
                    (push (cons type-sym chosen) result))))))))
      (nreverse result))))

(defun %request-names (params graph)
  "Extract and parse the \"names\" query parameter for GRAPH."
  (%parse-names (param params "names") graph))

(defun %naming-slots (class chosen)
  "Return naming slot symbols for CLASS, or :FIRST-TEXT (design 4).
Precedence: CHOSEN, then *NAMES*, then first of name/title/label."
  (let* ((type-sym (class-name class))
         (from-chosen (cdr (assoc type-sym chosen)))
         (from-default (cdr (assoc type-sym *names*))))
    (cond (from-chosen from-chosen)
          (from-default from-default)
          (t
           (let ((slots (%class-slot-names class)))
             (or (loop for candidate in '("name" "title" "label")
                       for sym = (%find-slot-by-wire slots candidate)
                       when sym return (list sym))
                 :first-text))))))

(defun %join-strings (strings sep)
  "Join STRINGS with SEP."
  (with-output-to-string (out)
    (loop for (s . rest) on strings
          do (write-string s out)
          when rest do (write-string sep out))))

(defun %value-text (value)
  "Format VALUE as a person reads it, or NIL when empty."
  (cond ((null value) nil)
        ((stringp value) value)
        ((numberp value) (princ-to-string value))
        ((keywordp value) (format nil ":~(~A~)" (symbol-name value)))
        ((symbolp value) (format nil "~(~A~)" (symbol-name value)))
        ;; A stored object: "key: value" for each pair.
        ((%alist-p value)
         (%join-strings
          (loop for (k . v) in value
                collect (format nil "~A: ~A"
                                (if (stringp k) k (%wire-symbol k))
                                (or (%value-text v) "")))
          ", "))
        ;; A proper list: its elements.  LIST-LENGTH is NIL for a
        ;; circular list and signals on a dotted one.
        ((and (listp value) (ignore-errors (list-length value)))
         (let ((parts (loop for el in value
                            for txt = (%value-text el)
                            when (and (stringp txt) (plusp (length txt)))
                              collect txt)))
           (when parts (%join-strings parts ", "))))
        (t (princ-to-string value))))

(defun %first-text-slot (node)
  "NODE's first slot, in its class's order, that holds a string."
  (loop for slot in (%class-slot-names (class-of node))
        when (and (slot-boundp node slot)
                  (let ((val (slot-value node slot)))
                    (and (stringp val) (plusp (length val)))))
          return slot))

(defun %node-name (node chosen)
  "Return the display name of NODE using CHOSEN (design 4)."
  (let* ((class (class-of node))
         (spec (%naming-slots class chosen)))
    (or (if (eq spec :first-text)
            (let ((slot (%first-text-slot node)))
              (and slot (slot-value node slot)))
            (let ((parts (loop for slot in spec
                               for txt = (when (slot-boundp node slot)
                                           (%value-text
                                            (slot-value node slot)))
                               when (and (stringp txt)
                                         (plusp (length txt)))
                                 collect txt)))
              (when parts (%join-strings parts " · "))))
        (concatenate 'string
                     (subseq (graph-db:string-id node) 0 8)
                     "…"))))

(defun %vertex-brief (v &key chosen more)
  "Return the brief alist for vertex V, with :NAME and optional :MORE."
  (let ((base (list (cons :id (graph-db:string-id v))
                    (cons :type (%wire-symbol (class-name (class-of v))))
                    (cons :name (%node-name v chosen)))))
    (if (not more)
        base
        (let* ((class (class-of v))
               (spec (%naming-slots class chosen))
               (naming (if (listp spec)
                           spec
                           (list (%first-text-slot v))))
               (extra
                 (loop for slot in (%class-slot-names class)
                       unless (member slot naming)
                         collect (cons (%wire-symbol slot)
                                       (%json-value
                                        (when (slot-boundp v slot)
                                          (slot-value v slot))))
                       into pairs
                       when (= (length pairs) 2)
                         return pairs
                       finally (return pairs))))
          (append base (list (cons :more (%obj extra))))))))
