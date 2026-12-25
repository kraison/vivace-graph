(in-package #:graph-db/test)

(def-suite crc32c-suite :in graph-db-suite)
(in-suite crc32c-suite)

(test crc32c-digits
  (let ((v (map '(simple-array (unsigned-byte 8) (*))
                #'char-code "123456789")))
    (is (= #xE3069283 (graph-db::crc32c v)))))

(test crc32c-zeros
  (let ((v (make-array 32 :element-type '(unsigned-byte 8)
                          :initial-element 0)))
    (is (= #x8A9136AA (graph-db::crc32c v)))))

(test crc32c-ones
  (let ((v (make-array 32 :element-type '(unsigned-byte 8)
                          :initial-element #xff)))
    (is (= #x62A8AB43 (graph-db::crc32c v)))))

(test crc32c-ascending
  (let ((v (make-array 32 :element-type '(unsigned-byte 8))))
    (dotimes (i 32) (setf (aref v i) i))
    (is (= #x46DD794E (graph-db::crc32c v)))))

(test crc32c-every-split
  (let ((v (make-array 1000 :element-type '(unsigned-byte 8))))
    (dotimes (i 1000) (setf (aref v i) (random 256)))
    (let ((whole (graph-db::crc32c v)))
      (dotimes (i 1001)
        (let ((prefix (graph-db::crc32c v :end i)))
          (is (= whole (graph-db::crc32c v :start i :crc prefix))))))))

(test crc32c-subsequence
  (let ((v (make-array 5 :element-type '(unsigned-byte 8)
                         :initial-contents '(1 2 3 4 5))))
    (is (= (graph-db::crc32c (subseq v 1 4))
           (graph-db::crc32c v :start 1 :end 4)))
    (is (= (graph-db::crc32c (subseq v 1)) (graph-db::crc32c v :start 1)))
    (is (= (graph-db::crc32c (subseq v 0 4)) (graph-db::crc32c v :end 4)))))

(test crc32c-empty-range
  (let ((v (make-array 2 :element-type '(unsigned-byte 8))))
    (is (= 0 (graph-db::crc32c v :start 1 :end 1)))))
