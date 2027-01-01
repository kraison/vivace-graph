(in-package :graph-db)

;;; What a hub has sent to each of its devices (GH #569).
;;;
;;; A device can hold a node that its manifest does not have: the ack was
;;; lost, or the manifest was, which is in memory and starts empty each time
;;; the device is registered.  So a pull does not purge by the manifest but
;;; by this: every node the device was sent and has not said it purged.  It
;;; is on disk before the first of the nodes goes out, in disclosed/, a file
;;; of ids for each device.
;;;
;;; So a purge can name a node that never arrived.  That tells the device an
;;; id, of a node it was cleared for; the other way round it would keep one
;;; that did arrive.

(defstruct (disclosure (:constructor make-disclosure (file)))
  "What one device was sent.  IDS has, for each node, the number of the pull
that last shipped it, and 0 for one from before the hub was opened.  PULLS is
the number of the last pull, OPEN has those that are not over, and ALONE is the
one that has overlapped with no other, or NIL."
  file
  ;; Each session is a thread, and CCL's tables are private to one unless told.
  (ids (make-id-table :synchronized t))
  (pulls 0)
  (open '())
  (alone nil))

(defun read-disclosure (file)
  "The DISCLOSURE kept in FILE, empty when there is none."
  (let* ((disclosure (make-disclosure file))
         (ids (disclosure-ids disclosure)))
    (when (probe-file file)
      (with-open-file (in file :element-type '(unsigned-byte 8))
        (loop
          (let ((id (make-byte-vector 16)))
            (when (< (read-sequence id in) 16)
              (return))
            (setf (gethash id ids) 0)))))
    disclosure))

;; NOTINLINE for the test that has it fail, as REHOME-AUTHORED-OP is.
(declaim (notinline write-disclosure))
(defun write-disclosure (disclosure)
  "Put DISCLOSURE on disk.  A hub killed here has the old list or the new,
and so has one that lost power: a checkpoint does not hold disclosed/,
so that serving a pull waits for none, and the list is flushed here
instead (the checkpoint design, section 16, point 14; GH #10119)."
  (let* ((file (disclosure-file disclosure))
         (tmp (format nil "~A.tmp" (namestring file))))
    (ensure-directories-exist file)
    (with-open-file (out tmp :direction :output
                             :element-type '(unsigned-byte 8)
                             :if-exists :supersede :if-does-not-exist :create)
      (loop for id being the hash-keys of (disclosure-ids disclosure)
            do (write-sequence id out)))
    (%flush-written (%native-path (pathname tmp)))
    (%rename-file tmp file)
    (%posix-fsync-directory
     (%native-path (uiop:pathname-directory-pathname (pathname file))))))

(defun device-disclosure (hub origin-id)
  "HUB's DISCLOSURE for the device ORIGIN-ID, read when it is first asked for.
The caller holds the DISCLOSURES-LOCK."
  (or (gethash origin-id (disclosures hub))
      (setf (gethash origin-id (disclosures hub))
            (read-disclosure
             (merge-pathnames (format nil "disclosed/~A.dat"
                                      (peer-id->hex origin-id))
                              (location hub))))))

(defun begin-pull (hub origin-id)
  "=> the number of a new pull of the device ORIGIN-ID, for END-PULL."
  (with-recursive-lock-held ((disclosures-lock hub))
    (let* ((disclosure (device-disclosure hub origin-id))
           (pull (incf (disclosure-pulls disclosure))))
      (setf (disclosure-alone disclosure)
            (if (disclosure-open disclosure) nil pull))
      (push pull (disclosure-open disclosure))
      pull)))

(defun end-pull (hub origin-id pull)
  "Note that PULL was acknowledged, or will not be."
  (with-recursive-lock-held ((disclosures-lock hub))
    (let ((disclosure (device-disclosure hub origin-id)))
      (setf (disclosure-open disclosure)
            (remove pull (disclosure-open disclosure))))))

(defun latest-pull-p (hub origin-id pull)
  "True unless the device ORIGIN-ID has begun another pull since PULL.  That one
may have purged what PULL shipped, so an ack of PULL no longer says what the
device holds."
  (with-recursive-lock-held ((disclosures-lock hub))
    (= pull (disclosure-pulls (device-disclosure hub origin-id)))))

(defun disclose-nodes (hub origin-id ids &optional (pull 0))
  "Note that PULL is about to send the device ORIGIN-ID the nodes IDS, or,
without PULL, that it has them.  That is on disk when this returns; a failed
write signals."
  (with-recursive-lock-held ((disclosures-lock hub))
    (let* ((disclosure (device-disclosure hub origin-id))
           (known (disclosure-ids disclosure))
           (new (remove-if (lambda (id) (gethash id known)) ids))
           (written-p (null new)))
      (unwind-protect
           (progn
             (dolist (id ids)
               (setf (gethash id known) (max pull (gethash id known 0))))
             (when new
               (write-disclosure disclosure)
               (setf written-p t)))
        ;; Known here and not on disk, the next pull would send them.
        (unless written-p
          (dolist (id new)
            (remhash id known)))))))

(defun disclosed-outside (hub origin-id scope)
  "The nodes the device ORIGIN-ID was sent that are not in the id table SCOPE."
  (with-recursive-lock-held ((disclosures-lock hub))
    (loop for id being the hash-keys of (disclosure-ids
                                         (device-disclosure hub origin-id))
          unless (gethash id scope)
            collect id)))

(defun retract-nodes (hub origin-id ids pull)
  "Note that the device ORIGIN-ID has purged the nodes IDS, as it said in answer
to PULL.  One that PULL itself shipped is there again, and stays on the list.
They all do when another pull overlapped with PULL: it may have shipped one, and
which of the two came last is not known.  The next pull purges them again."
  (with-recursive-lock-held ((disclosures-lock hub))
    (let* ((disclosure (device-disclosure hub origin-id))
           (known (disclosure-ids disclosure))
           (gone (when (eql pull (disclosure-alone disclosure))
                   (remove-if (lambda (id)
                                (member (gethash id known) (list nil pull)))
                              ids))))
      (when gone
        (dolist (id gone)
          (remhash id known))
        (write-disclosure disclosure)))))
