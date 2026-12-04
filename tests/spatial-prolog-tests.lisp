;;;; Tests for the spatial Prolog predicates (prolog-functors.lisp):
;;;; geo-distance/5, geo-near/5, geo-within/3.  A query needs a live *graph*,
;;;; so each is wrapped in with-test-graph.

(in-package #:graph-db/test)

(def-suite spatial-prolog-suite
  :description "Spatial Prolog predicates: geo-distance, geo-near, geo-within."
  :in graph-db-suite)

(in-suite spatial-prolog-suite)

(test geo-distance-binds-metres
  "geo-distance/5 binds its last arg to the geodesic distance."
  (with-test-graph (g)
    (declare (ignore g))
    (let ((d (first (select-flat (?d) (geo-distance 0d0 0d0 1d0 0d0 ?d)))))
      (is (numberp d))
      (is (< (abs (- d 111194.927d0)) 1d0)))))

(test geo-near-gates-on-radius
  "geo-near/5 succeeds within the radius and fails outside it (~400 m apart)."
  (with-test-graph (g)
    (declare (ignore g))
    (is (select-flat (?x)
          (geo-near 45.6720584d0 12.3424312d0 45.6736314d0 12.3473283d0 600d0)
          (= ?x t)))
    (is (null (select-flat (?x)
                (geo-near 45.6720584d0 12.3424312d0 45.6736314d0 12.3473283d0
                  100d0)
                (= ?x t))))))

(test geo-within-point-in-polygon
  "geo-within/3 succeeds for a point inside the region polygon, fails outside."
  (with-test-graph (g)
    (declare (ignore g))
    (is (select-flat (?in)
          (is ?area (make-polygon '(((12.340d0 45.670d0) (12.350d0 45.670d0)
                                     (12.350d0 45.676d0) (12.340d0 45.676d0)
                                     (12.340d0 45.670d0)))))
          (geo-within 12.3424312d0 45.6720584d0 ?area)
          (= ?in t)))
    (is (null (select-flat (?in)
                (is ?area (make-polygon '(((12.340d0 45.670d0) (12.350d0
                                                                 45.670d0)
                                           (12.350d0 45.676d0) (12.340d0
                                                                 45.676d0)
                                           (12.340d0 45.670d0)))))
                (geo-within 12.3600d0 45.6800d0 ?area)
                (= ?in t))))))

;;; Cartesian tests over bound values (GH #506): point-distance/3 and
;;; point-within/3.  A point is a list of reals or a string of decimal
;;; numbers separated by commas, as a claim key carries one.

(test point-distance-of-two-points
  "point-distance/3 binds the Euclidean distance, exact where it is
rational, for points as strings and as lists."
  (with-test-graph (g)
    (declare (ignore g))
    (is (equal '(5) (select-flat (?d) (point-distance "3,4" "0,0" ?d))))
    (is (equal '(5) (select-flat (?d)
                      (is ?a (list 3 4))
                      (is ?b (list 0 0))
                      (point-distance ?a ?b ?d))))
    (is (equal '(1/2)
               (select-flat (?d) (point-distance "0.3,0.4" "0,0" ?d))))
    (is (equal '(0)
               (select-flat (?d) (point-distance "7,7,7" "7,7,7" ?d))))
    (is (equal '(13)
               (select-flat (?d) (point-distance "-5, 0" "0,12" ?d))))
    (let ((d (first (select-flat (?d) (point-distance "1,1" "0,0" ?d)))))
      (is (typep d 'double-float))
      (is (< (abs (- d (sqrt 2d0))) 1d-12)))))

(test point-within-holds-on-the-boundary
  "point-within/3 succeeds at a distance equal to the radius, compared
exactly: 0.3 squared is 0.09 as a rational, and is not as a float."
  (with-test-graph (g)
    (declare (ignore g))
    (is (select-flat (?x) (point-within "80,50" "50,50" 30) (= ?x t)))
    (is (null (select-flat (?x)
                (point-within "81,50" "50,50" 30) (= ?x t))))
    (is (select-flat (?x) (point-within "68,74" "50,50" 30) (= ?x t)))
    (is (null (select-flat (?x)
                (point-within "69,74" "50,50" 30) (= ?x t))))
    (is (select-flat (?x) (point-within "80,50" "50,50" "30") (= ?x t)))
    (is (select-flat (?x)
          (point-within "0.8,0.5" "0.5,0.5" "0.3") (= ?x t)))
    (is (null (select-flat (?x)
                (point-within "0.81,0.5" "0.5,0.5" "0.3") (= ?x t))))
    (is (select-flat (?x) (point-within "5,5" "5,5" 0) (= ?x t)))
    (is (select-flat (?x)
          (is ?a (list 80 50))
          (point-within ?a "50,50" 30)
          (= ?x t)))))

(test an-unbound-point-fails
  "An unbound point or radius is no solution, and no error."
  (with-test-graph (g)
    (declare (ignore g))
    (is (null (select-flat (?x) (point-within ?a "50,50" 30) (= ?x t))))
    (is (null (select-flat (?x) (point-within "1,2" ?b 30) (= ?x t))))
    (is (null (select-flat (?x) (point-within "1,2" "1,2" ?r) (= ?x t))))
    (is (null (select-flat (?d) (point-distance ?a "0,0" ?d))))
    (is (null (select-flat (?d) (point-distance "0,0" ?b ?d))))))

(test a-malformed-point-signals
  "A point that is not one signals: a silent failure would read as
\"not within\" (as claim-valid-at/2 does for a malformed instant)."
  (with-test-graph (g)
    (declare (ignore g))
    (signals query-precondition-error
      (select-flat (?d) (point-distance "7,x" "0,0" ?d)))
    (signals query-precondition-error
      (select-flat (?d) (point-distance "" "0,0" ?d)))
    (signals query-precondition-error
      (select-flat (?d) (point-distance "1,,2" "0,0,0" ?d)))
    (signals query-precondition-error
      (select-flat (?d) (point-distance "#.(error),1" "0,0" ?d)))
    (signals query-precondition-error
      (select-flat (?d) (point-distance "1e3,2" "0,0" ?d)))
    (signals query-precondition-error
      (select-flat (?d) (point-distance "1.,2" "0,0" ?d)))
    (signals query-precondition-error
      (select-flat (?d) (point-distance 7 "0,0" ?d)))
    (signals query-precondition-error
      (select-flat (?d)
        (is ?a (list 1 "2"))
        (point-distance ?a "0,0" ?d)))
    (signals query-precondition-error
      (select-flat (?x) (point-within "1,2" "1,2" "wide") (= ?x t)))
    (signals query-precondition-error
      (select-flat (?x) (point-within "1,2" "1,2" -1) (= ?x t)))))

(test points-of-different-dimension-signal
  (with-test-graph (g)
    (declare (ignore g))
    (signals query-precondition-error
      (select-flat (?d) (point-distance "1,2" "1,2,3" ?d)))
    (signals query-precondition-error
      (select-flat (?x) (point-within "1" "1,2" 5) (= ?x t)))))

(test seventeen-dimensions-signal
  "A point has 1 to 16 dimensions, so one call's cost is bounded."
  (with-test-graph (g)
    (declare (ignore g))
    (is (equal '(0)
               (select-flat (?d)
                 (point-distance "1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1"
                                 "1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1" ?d))))
    (signals query-precondition-error
      (select-flat (?d)
        (point-distance "1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1"
                        "1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1" ?d)))
    (signals query-precondition-error
      (select-flat (?d)
        (point-distance
         "11111111111111111111111111111111111111111" "0" ?d)))))

(test a-digit-of-another-script-is-no-digit
  "DIGIT-CHAR-P takes some digits of other scripts and PARSE-INTEGER reads
them, unevenly; a coordinate is ASCII digits only (GH #506)."
  (with-test-graph (g)
    (declare (ignore g))
    (signals query-precondition-error
      (select-flat (?d)
        (is ?p (format nil "~c,~c" (code-char #x663) (code-char #x664)))
        (point-distance ?p "0,0" ?d)))
    (signals query-precondition-error
      (select-flat (?x)
        (is ?r (string (code-char #x663)))
        (point-within "0,0" "1,1" ?r)
        (= ?x t)))
    (signals query-precondition-error
      (select-flat (?d)
        (is ?p (format nil "1.~c,2" (code-char #x664)))
        (point-distance ?p "0,0" ?d)))))

(test float-coordinates-too-far-apart-signal
  "A squared distance that overflows a float is the precondition error
on every implementation: CCL returns an infinity where the others
signal (GH #533)."
  (with-test-graph (g)
    (declare (ignore g))
    (signals query-precondition-error
      (select-flat (?d)
        (is ?a (list 1d200)) (is ?b (list -1d200))
        (point-distance ?a ?b ?d)))
    (signals query-precondition-error
      (select-flat (?x)
        (is ?a (list 1d200)) (is ?b (list -1d200))
        (point-within ?a ?b 1) (= ?x t)))))

(test a-radius-too-large-to-square-signals
  "The radius is squared: a float too large for that signals the
precondition error, not a raw arithmetic one (GH #506)."
  (with-test-graph (g)
    (declare (ignore g))
    (signals query-precondition-error
      (select-flat (?x) (point-within "0,0" "1,1" 1d200) (= ?x t)))
    ;; A large rational radius is exact, and no error.
    (is (select-flat (?x)
          (point-within "0,0" "1,1"
                        "1000000000000000000000000000000000000")
          (= ?x t)))))
