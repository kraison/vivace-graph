(in-package :graph-db)

;; Every random octet of an id comes from the system at the call, never
;; from a RANDOM-STATE: see %SYSTEM-RANDOM-BYTES (GH #10028, #298).

(defun generate-uuid-name ()
  "Generate a byte array for V5 UUID generation using time and random bytes"
  (multiple-value-bind (sec msec)
      #+sbcl (sb-ext:get-time-of-day)
      #-sbcl (%posix-gettimeofday)
    (let ((name (make-array 40 :element-type '(unsigned-byte 8)))
          (offset 0))
      (dolist (part (list sec msec))
        (dotimes (i (ceiling (integer-length part) 8))
          (setf (aref name offset) (ldb (byte 8 (* i 8)) part))
          (incf offset)))
      (replace name (%system-random-bytes (- 40 offset)) :start1 offset))))

(defun %stamp-uuid-version (id version)
  "Stamp VERSION and the RFC 9562 variant on the 16 octets ID.  => ID."
  (setf (aref id 6) (dpb version (byte 4 4) (aref id 6))
        (aref id 8) (dpb #b10 (byte 2 6) (aref id 8)))
  id)

(defun gen-v4-uuid ()
  "A random version 4 uuid, as 16 octets."
  (%stamp-uuid-version (%system-random-bytes 16) 4))

(defun gen-v8-uuid (store-tag)
  "A UUIDv8 (RFC 9562 vendor layout) node id: 110 random bits, the
12-bit STORE-TAG in the low nibble of byte 14 plus byte 15, version and
variant stamped.  The tag is the O(1) resolver's index (GH #169)."
  (declare (type (unsigned-byte 12) store-tag))
  (let ((id (%stamp-uuid-version (%system-random-bytes 16) 8)))
    (setf (aref id 14) (dpb (ldb (byte 4 8) store-tag) (byte 4 0)
                            (aref id 14))
          (aref id 15) (ldb (byte 8 0) store-tag))
    id))

(defun gen-v5-uuid (namespace)
  "Generates a version 5 (name based SHA1) uuid.  Code stolen from the UUID library."
  (declare (optimize (speed 3) (safety 0)))
  (let ((name (generate-uuid-name))
        (digester (ironclad:make-digest :sha1)))
    (ironclad:update-digest digester namespace)
    (ironclad:update-digest digester name)
    (let ((hash (ironclad:produce-digest digester)))
      (let ((id (subseq hash 0 16)))
        (let ((time-high
               (dpb #b0101
                    (byte 4 12)
                    (logior (ash (aref hash 6) 8)
                            (aref hash 7)))))
          (loop for i from 7 downto 6
             do (setf (aref id i)
                      (ldb (byte 8 (* 8 (- 7 i))) time-high)))
          (setf (aref id 8)
                (dpb #b10 (byte 2 6) (aref hash 8)))
          id)))))

(defun uuid-v8-p (id)
  "True when ID's version nibble says v8 -- our tagged layout.  Legacy
ids are v5 (GH #169)."
  (= #x8 (ldb (byte 4 4) (aref id 6))))

(defun id-store-tag (id)
  "ID's 12-bit store tag, or NIL for a non-v8 id.  Never read the tag
bytes of a v5 id: they are SHA1 output and would name a random store."
  (when (uuid-v8-p id)
    (logior (ash (ldb (byte 4 0) (aref id 14)) 8)
            (aref id 15))))

(declaim (inline gen-edge-id))
(defun gen-edge-id (&optional store-tag)
  (if store-tag (gen-v8-uuid store-tag) (gen-v5-uuid *edge-namespace*)))

(declaim (inline gen-vertex-id))
(defun gen-vertex-id (&optional store-tag)
  (if store-tag (gen-v8-uuid store-tag) (gen-v5-uuid *vertex-namespace*)))
