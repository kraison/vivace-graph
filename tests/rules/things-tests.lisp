;;;; tests/rules/things-tests.lisp -- a rule makes the thing it
;;;; concludes about (GH #649;
;;;; docs/superpowers/specs/2026-12-23-rule-made-things-design.md).

(in-package #:graph-db/rules-test)

(in-suite rules-suite)

;;; --- the key's spelling (section 2) -----------------------------------------

(test thing-key-joins-with-slashes
  (flet ((joined (&rest parts)
           (graph-db.rules::%join-thing-key parts)))
    (is (string= "disk-full/m-17" (joined "disk-full" "m-17")))
    (is (string= "a%2Fb/c" (joined "a/b" "c")))
    (is (string= "a/b/c" (joined "a" "b/c")))
    (is (string= "50%25/x" (joined "50%" "x")))
    (is (string= "x%2Fy" (joined "x%2Fy")))))

(test thing-key-splits-back
  "Splitting a join gives the parts, and no two lists of one length
join alike, whatever slashes and percent signs the parts hold."
  (let ((parts '("" "a" "/" "%" "%2F" "a/b" "%25"))
        (lists '()))
    (dolist (a parts)
      (dolist (b parts)
        (push (list a b) lists)
        (dolist (c parts)
          (push (list a b c) lists))))
    (let ((bad (remove-if
                (lambda (list)
                  (equal list
                         (graph-db.rules::%split-thing-key
                          (graph-db.rules::%join-thing-key list)
                          (length list))))
                lists)))
      (is (null bad) "not split back: ~S" bad))
    (dolist (n '(2 3))
      (let ((keys (loop for list in lists
                        when (= n (length list))
                          collect (graph-db.rules::%join-thing-key
                                   list))))
        (is (= (length keys)
               (length (remove-duplicates keys :test #'string=))))))))

(test thing-key-does-not-split-a-shorter-key
  (is (null (graph-db.rules::%split-thing-key "a" 2)))
  (is (equal '("a") (graph-db.rules::%split-thing-key "a" 1)))
  (is (null (graph-db.rules::%split-thing-key "a%2Fb" 2))))
