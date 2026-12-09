;;;; Node naming tests over real HTTP (GH #553, design 4).

(in-package #:graph-db/gui-test)

(in-suite gui-suite)

(defun brief-names (json)
  (mapcar (lambda (n) (jref n :name)) (jref json :nodes)))

(test name-by-the-rule
  "nodes?type=gui-person gives each node a name of Alice or Bob."
  (with-gui-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (gui-request "/api/graphs/gui-test-graph/nodes?type=gui-person")
        (is (= 200 status))
        (is (equal '("Alice" "Bob")
                   (sort (brief-names json) #'string<)))))))

(test name-by-the-persons-choice
  "Person's names=gui-person:home-city,name joins with middot, skipping empty."
  (with-gui-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (gui-request (concatenate 'string
                                    "/api/graphs/gui-test-graph/nodes"
                                    "?type=gui-person"
                                    "&names=gui-person:home-city,name"))
        (is (= 200 status))
        (is (equal '("Bob" "Paris · Alice")
                   (sort (brief-names json) #'string<)))))))

(test name-ignores-what-it-does-not-know
  "Unknown types, unknown slots, and malformed parts are ignored."
  (with-gui-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (gui-request
           (concatenate 'string
                        "/api/graphs/gui-test-graph/nodes"
                        "?type=gui-person"
                        "&names=no-such:x;gui-person:no-such-slot,name;;:"))
        (is (= 200 status))
        (is (equal '("Alice" "Bob")
                   (sort (brief-names json) #'string<)))))))

(test name-by-the-programs-defaults
  "Server :names sets defaults; request &names=... overrides."
  (with-gui-fixture ()
    (with-gui-server (:names '((gui-person age)))
      (multiple-value-bind (json status)
          (gui-request "/api/graphs/gui-test-graph/nodes?type=gui-person")
        (is (= 200 status))
        (is (equal '("34" "41")
                   (sort (brief-names json) #'string<))))
      (multiple-value-bind (json status)
          (gui-request (concatenate 'string
                                    "/api/graphs/gui-test-graph/nodes"
                                    "?type=gui-person"
                                    "&names=gui-person:name"))
        (is (= 200 status))
        (is (equal '("Alice" "Bob")
                   (sort (brief-names json) #'string<)))))))

(test name-falls-to-the-first-text-slot
  "Without name/title/label, uses first string slot else 8-char id + ..."
  (with-gui-fixture ()
    (let ((*graph* (getf *fixture* :graph))
          n1 n2)
      (with-transaction ()
        (setq n1 (make-gui-zone3 :x1-y2 "north")
              n2 (make-gui-zone3 :x1-y2 7)))
      (let ((fallback (concatenate 'string
                                   (subseq (graph-db::string-id n2) 0 8)
                                   "…")))
        (with-gui-server ()
          (multiple-value-bind (json status)
              (gui-request "/api/graphs/gui-test-graph/nodes?type=gui-zone3")
            (is (= 200 status))
            (is (equal (sort (list "north" fallback) #'string<)
                       (sort (brief-names json) #'string<)))))))))

(test name-of-a-list-and-a-symbol
  "Lists join with ', ' and symbols keep stored lower-case spelling."
  (with-gui-fixture ()
    (let ((*graph* (getf *fixture* :graph)))
      (with-transaction ()
        (make-gui-person :name nil :home-city '(:a "b") :age :net-host))
      (with-gui-server ()
        (multiple-value-bind (json status)
            (gui-request
             (concatenate 'string
                          "/api/graphs/gui-test-graph/nodes"
                          "?type=gui-person"
                          "&names=gui-person:name,home-city,age"))
          (is (= 200 status))
          (is (member ":a, b · :net-host" (brief-names json)
                      :test #'string=)))))))

(test name-of-an-object
  "A stored object among the naming slots reads key: value."
  (with-gui-fixture ()
    (let ((*graph* (getf *fixture* :graph)))
      (with-transaction ()
        (make-gui-person :name nil :age 3
                         :home-city '((:city . "Oslo") (:zip . 150))))
      (with-gui-server ()
        (multiple-value-bind (json status)
            (gui-request
             (concatenate 'string
                          "/api/graphs/gui-test-graph/nodes"
                          "?type=gui-person"
                          "&names=gui-person:home-city"))
          (is (= 200 status))
          (is (member "city: Oslo, zip: 150" (brief-names json)
                      :test #'string=)))))))

(test names-intern-nothing-they-are-given
  "A type a request names is looked up, never interned."
  (with-gui-fixture ()
    (with-gui-server ()
      (gui-request
       (concatenate 'string
                    "/api/graphs/gui-test-graph/nodes"
                    "?type=no-such-type-553a"
                    "&names=no-such-type-553b:x"))
      (is (null (find-symbol "NO-SUCH-TYPE-553A" :keyword)))
      (is (null (find-symbol "NO-SUCH-TYPE-553B" :keyword))))))

(test neighborhood-briefs-have-names
  "Alice's neighborhood names its three nodes Alice, Paris, Tokyo."
  (with-gui-fixture ()
    (let ((alice-id (graph-db::string-id (getf *fixture* :alice))))
      (with-gui-server ()
        (multiple-value-bind (json status)
            (gui-request (format nil
                                 "/api/graphs/gui-test-graph/neighborhood/~A"
                                 alice-id))
          (is (= 200 status))
          (is (equal '("Alice" "Paris" "Tokyo")
                     (sort (brief-names json) #'string<))))))))

(test a-brief-keeps-id-and-type
  "The nodes answer's nodes still have id and type as before."
  (with-gui-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (gui-request "/api/graphs/gui-test-graph/nodes?type=gui-person")
        (is (= 200 status))
        (dolist (n (jref json :nodes))
          (is (stringp (jref n :id)))
          (is (stringp (jref n :type))))))))

(test node-symbols-as-stored
  "A symbol among a node's values is written as stored, not in camel
case (design 5.5).  The raw body: the decoder folds spellings."
  (with-gui-fixture ()
    (let ((*graph* (getf *fixture* :graph)) node)
      (with-transaction ()
        (setq node (make-gui-person :name "Sym" :age :net-host
                                    :home-city 'far-away)))
      (with-gui-server ()
        (multiple-value-bind (json status type raw)
            (gui-request (node-path node))
          (declare (ignore json type))
          (is (= 200 status))
          (is (search "\"age\":\":net-host\"" raw))
          (is (search "\"home-city\":\"far-away\"" raw))
          (is (null (search "netHost" raw)))
          (is (null (search "farAway" raw))))))))
