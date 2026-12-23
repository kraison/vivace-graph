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
