;;;; Tests for the binary (de)serialization layer (serialize.lisp).

(in-package #:graph-db/test)

(def-suite serialize-suite
  :description "serialize / deserialize round trips."
  :in graph-db-suite)

(in-suite serialize-suite)

(defun deserialized (object)
  "Serialize OBJECT and deserialize the result, returning the round-tripped
value (DESERIALIZE's primary value only)."
  (values (deserialize (serialize object))))

(test integers
  "Positive, negative, zero, byte boundaries and bignums round-trip."
  (dolist (n (list 0 1 -1 42 -42 127 128 255 256 -256 65535 65536
                   1099511627775
                   12345678901234567890
                   -98765432109876543210))
    (is (eql n (deserialized n))
        "integer ~A did not round-trip (got ~A)" n (deserialized n))))

(test single-floats
  (dolist (f (list 0.0f0 1.0f0 -1.0f0 3.14159f0 -2.71828f0
                   most-positive-single-float most-negative-single-float))
    (is (= f (deserialized f)))))

(test double-floats
  (dolist (f (list 0.0d0 1.0d0 -1.0d0 3.141592653589793d0
                   most-positive-double-float most-negative-double-float))
    (is (= f (deserialized f)))))

(test characters
  (dolist (c (list #\a #\Z #\Space #\Newline (code-char 955) (code-char 0)))
    (is (eql c (deserialized c)))))

(test strings
  (dolist (s (list "" "hello" "with spaces and 123"
                   "unicode: héllo café ☕ λ"))
    (is (string= s (deserialized s)))))

(test booleans-and-nil
  (is (eq t (deserialized t)))
  (is (eq nil (deserialized nil)))
  (is (eq nil (deserialized '()))))

(test keywords
  (dolist (k (list :foo :bar :|Mixed Case| :||))
    (is (eq k (deserialized k)))))

(test symbols
  (dolist (s (list 'cl:list 'cl-user::some-symbol 'graph-db/test::another))
    (is (eq s (deserialized s)))))

(test proper-lists
  (dolist (l (list '() '(1) '(1 2 3)
                   '(1 "two" :three #\4 5.0d0)
                   '(1 (2 (3 (4))) 5)))
    (is (equal l (deserialized l)))))

(test dotted-lists
  (is (equal (cons 1 2) (deserialized (cons 1 2))))
  (is (equal '(1 2 . 3) (deserialized '(1 2 . 3)))))

(test general-vectors
  (dolist (v (list #() #(1 2 3) #(:a "b" 3)))
    (is (equalp v (deserialized v)))))

(test bit-vectors-are-refused
  "Every one, not only those the encoding would lose bits of, wherever it
is; a transaction that would store one changes nothing (#10017)."
  (dolist (bv (list #*1 #*0 #* #*0010
                    (make-array 3 :element-type 'bit :adjustable t
                                  :initial-element 1)))
    (signals serialization-error (serialize bv))
    (signals serialization-error (serialize (list :a bv)))
    (signals serialization-error (serialize (cons :a bv)))
    (signals serialization-error (serialize (vector 1 bv))))
  (let ((graph-db::*cache-enabled* nil))
    (with-test-graph (g)
      (signals error (with-transaction () (make-g-person :name #*0010)))
      (is (null (map-vertices #'identity g :collect-p t))))))

(test a-bit-vector-already-stored-is-read
  "As stores and peers hold it: tag 29, a count, and the bits' integer."
  (flet ((octets (&rest octets)
           (coerce octets '(simple-array (unsigned-byte 8) (*)))))
    (is (equal #*101010 (deserialize (octets 29 1 42))))
    (is (equal #*0 (deserialize (octets 29 1 0))))
    (is (equal #*1111111100000000 (deserialize (octets 29 2 0 255))))))

;; CCL has no surrogate characters: CODE-CHAR answers NIL there.
(test a-string-that-cannot-be-read-back-is-refused
  "Half of a surrogate pair is written as octets no UTF-8 reader takes, and
then nothing in the node that holds it can be read."
  (let ((half (code-char #xD800)))
    (if (null half)
        (skip "no surrogate characters here")
        (let ((bad (coerce (list #\a half) 'string))
              (graph-db::*cache-enabled* nil))
          (signals serialization-error (serialize bad))
          (signals serialization-error (serialize (list :a bad)))
          ;; Not a simple string.
          (signals serialization-error
            (serialize (make-array 2 :element-type 'character :adjustable t
                                     :initial-contents bad)))
          (signals serialization-error (serialize (make-symbol bad)))
          (signals serialization-error (serialize (intern bad :keyword)))
          (with-test-graph (g)
            (let ((v (with-transaction () (make-g-person :name "sound"))))
              (signals error
                (with-transaction ()
                  (let ((c (copy (lookup-vertex (id v)))))
                    (setf (slot-value c 'name) bad)
                    (save c))))
              (is (equal "sound"
                         (slot-value (lookup-vertex (id v)) 'name)))))))))

(test an-empty-value-ends-where-it-ends
  "DESERIALIZE of a value with more octets after it, as a key is read from
the front of a stored pair."
  (dolist (value (list "" #() :|| (code-char 0) (%bk-bytes) (fv) "a" 7 nil))
    (let* ((bytes (serialize value))
           (more (concatenate '(simple-array (unsigned-byte 8) (*))
                              bytes (serialize "more"))))
      (multiple-value-bind (back length) (deserialize more)
        (is (equalp value back))
        (is (= (length bytes) length)))))
  ;; As an index key on disk, with what the skip list stores after it.
  (let* ((id (gen-id))
         (key (graph-db::%index-key-serialize (list :|| id))))
    (is (equalp (list :|| id)
                (values (graph-db::%index-key-deserialize
                         (concatenate '(simple-array (unsigned-byte 8) (*))
                                      key (serialize "more"))))))))

(test uuids
  "A UUID object round-trips: serialize -> deserialize yields an equivalent
UUID (compared by string form, since uuid objects aren't EQUAL)."
  (let ((u (uuid:make-v4-uuid)))
    (is (string= (princ-to-string u)
                 (princ-to-string (deserialized u))))
    ;; and the serialization is stable / byte-identical on a second pass
    (is (equalp (serialize u) (serialize (deserialized u))))))

(test timestamps
  (let ((ts (local-time:now)))
    (is-true (local-time:timestamp= ts (deserialized ts)))))

(test nested-heterogeneous
  "A realistic mixed structure round-trips intact."
  (let ((obj (list :id 12345
                   :name "café"
                   :tags #(:a :b :c)
                   :scores '(1.5d0 -2.0d0)
                   :flag t
                   :nada nil
                   :pair (cons "k" 99))))
    ;; equalp (not equal) so the nested #(:a :b :c) vector compares elementwise
    (is (equalp obj (deserialized obj)))))

(test serialize-returns-octet-vector
  (let ((bytes (serialize "anything")))
    (is-true (typep bytes '(vector (unsigned-byte 8))))))

(defun fv (&rest floats)
  "A (simple-array single-float (*)) built from FLOATS."
  (make-array (length floats) :element-type 'single-float
                              :initial-contents (mapcar (lambda (x) (coerce x 'single-float))
                                                        floats)))

(test float-vector-header
  "A serialized float vector carries the float-vector tag and a correct payload length."
  (let ((bytes (serialize (fv 1.0 2.0 3.0))))
    (is (= +float-vector+ (aref bytes 0)))
    ;; header is [tag][n][length bytes...]; payload is 1 type byte + 3*4 float bytes
    (let* ((n (aref bytes 1))
           (header-length (+ 2 n))
           (payload-length (decode-length (subseq bytes 2 header-length))))
      (is (= 13 payload-length))
      (is (= (+ header-length 13) (length bytes)))
      (is (= +fv-single-float+ (aref bytes header-length))))))

(test float-vector-round-trip
  "Float vectors round-trip exactly, preserving element type and dimension."
  (dolist (v (list (fv)
                   (fv 0.0)
                   (fv 1.0 -1.0 0.5 -0.5)
                   (fv 3.14159 -2.71828 1.0e10 -1.0e-10)))
    (let ((back (deserialized v)))
      (is (typep back '(simple-array single-float (*)))
          "round-tripped value has the wrong type: ~S" (type-of back))
      (is (= (length v) (length back)))
      (dotimes (i (length v))
        (is (= (aref v i) (aref back i))
            "element ~A differs: ~A vs ~A" i (aref v i) (aref back i))))))

(defun dfv (&rest floats)
  "A (simple-array double-float (*)) built from FLOATS."
  (make-array (length floats) :element-type 'double-float
                              :initial-contents (mapcar (lambda (x) (coerce x 'double-float))
                                                        floats)))

(test double-float-vector-round-trip
  "Double-float vectors round-trip exactly, preserving element type and dimension."
  (dolist (v (list (dfv)
                   (dfv 0.0d0)
                   (dfv 1.0d0 -1.0d0 0.5d0 -0.5d0)
                   (dfv 3.141592653589793d0 -2.718281828459045d0 1.0d20 -1.0d-20)))
    (let ((back (deserialized v)))
      (is (typep back '(simple-array double-float (*)))
          "expected simple-array double-float (*), got ~S" (type-of back))
      (is (equalp v back)))))

(test extract-all-subseqs-linear-scaling
  "Deserializing a large vector does not exhibit quadratic memory allocation (Issue #81)."
  (let* ((n 4000)
         (v (make-array n :initial-contents (loop for i from 0 below n collect (mod i 100))))
         (bytes (serialize v))
         (before #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0)
         (back (deserialize bytes))
         (after #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0)
         (consed (- after before)))
    (is (equalp v back))
    #+sbcl
    (is (< consed 1000000) "4,000 element vector deserialization consed ~:D bytes (expected <1MB, was >24MB when O(N^2))" consed)))

(test float-vector-extremes
  "Boundary float32 values survive the round trip bit-exactly."
  (let ((v (fv most-positive-single-float most-negative-single-float
               least-positive-single-float least-negative-single-float)))
    (let ((back (deserialized v)))
      (dotimes (i (length v))
        (is (= (aref v i) (aref back i)))))))

(test float-vector-large-dimension
  "A realistic embedding dimension round-trips (exercises multi-byte lengths)."
  (let ((v (make-array 1536 :element-type 'single-float)))
    (dotimes (i 1536)
      (setf (aref v i) (coerce (/ (- i 768) 768.0) 'single-float)))
    (let ((back (deserialized v)))
      (is (= 1536 (length back)))
      (is (every #'= v back)))))

(test non-simple-single-float-vector-uses-generic-path
  "An adjustable or fill-pointered single-float vector is not simple, so
%SERIALIZE-FLOAT-VECTOR's (SIMPLE-ARRAY SINGLE-FLOAT (*)) declaration would
choke on it. SERIALIZE's dispatch must fall through to the generic elementwise
+VECTOR+ path for these instead of routing them into the float-vector fast
path -- it round-trips correctly either way, but only the generic path is
type-safe for a non-simple array."
  (let ((adjustable (make-array 3 :element-type 'single-float :adjustable t
                                  :initial-contents '(1.0 2.0 3.0)))
        (fill-pointered (make-array 4 :element-type 'single-float :fill-pointer 3
                                      :initial-contents '(1.0 2.0 3.0 0.0))))
    (dolist (v (list adjustable fill-pointered))
      (let ((bytes (serialize v)))
        (is (= +vector+ (aref bytes 0))
            "expected the generic +VECTOR+ tag, not +FLOAT-VECTOR+, for a non-simple array")
        (let ((back (deserialized v)))
          (is (equalp (coerce v 'vector) back)))))))

(test float-vector-rejects-misaligned-payload
  "A corrupt payload errors rather than silently decoding to a short vector."
  (let ((bytes (serialize (fv 1.0 2.0))))
    ;; drop one trailing byte: payload is now 8 bytes after the type byte, not 9
    (let ((truncated (subseq bytes 0 (1- (length bytes)))))
      (signals error (deserialize truncated)))))

(test float-vector-rejects-what-it-did-not-write
  "Floats cut short, and an element type no version wrote."
  (let ((strange (serialize (fv 1.0))))
    (dolist (vector (list (fv 1.0 2.0)
                          (make-array 2 :element-type 'double-float
                                        :initial-element 1.5d0)))
      (let ((bytes (serialize vector)))
        (signals error
          (graph-db::deserialize-help graph-db::+float-vector+
                                      (subseq bytes 3 (1- (length bytes)))))))
    (setf (aref strange 3) 99)
    (signals error (deserialize strange))))

(test float-vector-nan-and-infinity-behaviour
  "Pin whatever ieee-floats does with non-finite values, so a later change to
that library cannot alter stored data silently. Embeddings must never contain
these -- AS-EMBEDDING rejects them at ingest (Task 4) -- but the codec's
behaviour should still be known rather than assumed.

Probed directly against this repo's live serialize/deserialize path (SBCL
2.5.5, 2026-07-20): IEEE-FLOATS:ENCODE-FLOAT32 signals a SIMPLE-ERROR (\"Can't
decode NaN or infinity: ...\") for both single-float-positive-infinity and a
quiet NaN.  That happens at the ENCODE step inside SERIALIZE -- never even
reaching the DESERIALIZE-HELP decoder added in this task -- and SERIALIZE's
:AROUND method wraps it into a GRAPH-DB:SERIALIZATION-ERROR.  So the codec does
not silently corrupt non-finite data: it refuses to store it at all."
  (let ((inf #+sbcl sb-ext:single-float-positive-infinity
             #+ecl si:single-float-positive-infinity
             ;; No exported single-float infinity on CCL (#437).
             #+ccl (coerce ccl::double-float-positive-infinity
                           'single-float)))
    (let ((v (make-array 1 :element-type 'single-float :initial-element inf)))
      (signals serialization-error (deserialized v)))))

(test generic-vectors-unaffected
  "Non-single-float vectors still take their existing paths."
  (let ((tv (vector 1 "two" :three)))
    (is (equalp tv (deserialized tv))))
  ;; An octet vector serializes as a tagged +blob+ object, round-tripping through
  ;; SERIALIZE/DESERIALIZE to an equivalent (vector (unsigned-byte 8)).
  (let ((bv (make-array 3 :element-type '(unsigned-byte 8)
                          :initial-contents '(1 2 3))))
    (is (equalp bv (deserialized bv))
        "(UNSIGNED-BYTE 8) octet vector round-trips through serialize/deserialize")))

(test octet-vector-raw-bytes-and-node-slot-contracts
  "Tests caller requirements for octet vector serialization across gen-vertex-id, gen-edge-id, and raw bytes pass-through."
  (let ((v-id (graph-db::gen-vertex-id))
        (e-id (graph-db::gen-edge-id))
        (raw-blob (make-array 32 :element-type '(unsigned-byte 8) :initial-element 255)))
    ;; Check vertex ID raw bytes serialization returns identity byte vector
    (is (typep (graph-db::serialize-raw-bytes v-id) '(vector (unsigned-byte 8))))
    (is (eq v-id (graph-db::serialize-raw-bytes v-id)))
    ;; Check edge ID raw bytes serialization returns identity byte vector
    (is (typep (graph-db::serialize-raw-bytes e-id) '(vector (unsigned-byte 8))))
    (is (eq e-id (graph-db::serialize-raw-bytes e-id)))
    ;; Check raw blob serialization returns identity byte vector via serialize-raw-bytes
    (is (typep (graph-db::serialize-raw-bytes raw-blob) '(vector (unsigned-byte 8))))
    (is (eq raw-blob (graph-db::serialize-raw-bytes raw-blob)))
    ;; A vector that is not octets has no raw form: its serialization.
    (is (equalp (serialize #(1 2)) (graph-db::serialize-raw-bytes #(1 2))))))





(test timestamps-before-the-local-time-epoch
  "⚠ LOCAL-TIME:DAY-OF is days since 2000-03-01 and is NEGATIVE before it.
SERIALIZE writes it with LDB -- a faithful two's-complement low-64-bits --
so the bytes on disk were always right; only the read was unsigned, which
silently turned every pre-2000 timestamp into a bogus year (GH #153).  The
TIMESTAMPS test above uses NOW and so could never see this."
  (dolist (s '("1999-12-31T23:59:58Z"     ; day -61
               "2000-02-29T23:59:59Z"     ; the day before the epoch, -1
               "2000-03-01T00:00:00Z"     ; the epoch itself, day 0
               "1970-01-01T00:00:00Z"     ; the Unix epoch, deeply negative
               "1900-01-01T00:00:00Z"))
    (let ((ts (local-time:parse-timestring s)))
      (is (local-time:timestamp= ts (deserialized ts))
          "~a did not survive a serialize/deserialize round trip" s))))

(test a-negative-day-survives-as-a-negative-day
  "The failure mode was not a wrong timestamp but a HUGE POSITIVE day: -61
read back as 18446744073709551555.  Pinning the sign directly, so a future
codec change cannot satisfy TIMESTAMP= by some other route."
  (let* ((ts (local-time:parse-timestring "1999-12-31T23:59:58Z"))
         (round-tripped (deserialized ts)))
    (is (minusp (local-time:day-of ts)))
    (is (= (local-time:day-of ts) (local-time:day-of round-tripped)))))
