(in-package #:graph-db)

;; Reflected Castagnoli polynomial for the commit log (GH #10077).
(defparameter *crc32c-table*
  (let ((table (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (i 256 table)
      (let ((value i))
        (loop repeat 8
              do (setf value (logxor (ash value -1)
                                     (if (oddp value) #x82F63B78 0))))
        (setf (aref table i) value)))))

(declaim (notinline crc32c))

(defun crc32c (octets &key (start 0) end (crc 0))
  "Return the CRC-32C of OCTETS from START below END, continuing CRC."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum start)
           (type (or null fixnum) end)
           (type (unsigned-byte 32) crc)
           (optimize (speed 3) (safety 1)))
  (let ((table *crc32c-table*)
        (sum (logxor crc #xffffffff)))
    (declare (type (simple-array (unsigned-byte 32) (256)) table)
             (type (unsigned-byte 32) sum))
    (loop for i from start below (or end (length octets))
          for index = (logand #xff (logxor sum (aref octets i)))
          do (setf sum (logxor (ash sum -8) (aref table index))))
    (logxor sum #xffffffff)))
