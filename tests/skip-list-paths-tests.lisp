;;;; skip-list.lisp's paths the main suite never took (GH #604): its
;;;; printed form, an open where there is no list, the node at address
;;;; zero, a level outside a byte, the torn-read report, and the retries
;;;; that only a race between two writers reaches.

(in-package #:graph-db/test)

(def-suite skip-list-paths-suite
  :description "skip-list.lisp: refusals, edges and race retries."
  :in graph-db-suite)

(in-suite skip-list-paths-suite)

(test a-skip-list-prints-its-length-and-whether-it-allows-duplicates
  (with-temp-memory (heap)
    (let ((one (sl-three heap))
          (two (make-integer-skip-list heap :duplicates-allowed-p t)))
      (is (search "LENGTH 3," (princ-to-string one)))
      (is (search "DUPLICATES NOT ALLOWED" (princ-to-string one)))
      (is (search "DUPLICATES ALLOWED" (princ-to-string two))))))

(test opening-a-skip-list-where-there-is-none-is-refused
  (with-temp-memory (heap)
    (let ((sl (sl-three heap))
          (other (graph-db::allocate heap 32)))
      (graph-db::set-byte heap other 0)
      (flet ((open-at (address)
               (graph-db::open-skip-list
                :address address :heap heap
                :key-equal '= :key-comparison '<
                :key-serializer 'serialize :key-deserializer 'deserialize
                :value-serializer 'serialize
                :value-deserializer 'deserialize)))
        (is (equal (skip-list-to-list sl)
                   (skip-list-to-list
                    (open-at (graph-db::%sl-address sl)))))
        (signals error (open-at other))))))

(test reading-the-node-at-address-zero-answers-nil
  (with-temp-memory (heap)
    (is (null (graph-db::read-skip-node (sl-three heap) 0)))))

(test a-node-level-outside-one-byte-is-refused
  "The level is stored in one byte."
  (with-temp-memory (heap)
    (let ((sl (sl-three heap)))
      (signals error (graph-db::make-skip-node sl 2 "two" -1))
      (signals error (graph-db::make-skip-node sl 2 "two" 256)))))

(test a-torn-read-reports-the-address-size-and-extent
  "Signalled on ECL only (READ-SKIP-NODE-BYTES)."
  (let ((text (princ-to-string
               (make-condition 'graph-db::skip-list-torn-read-error
                               :addr 4096 :size 77777 :max-len 8192))))
    (is (search "4096" text))
    (is (search "77777" text))
    (is (search "8192" text))))

;;; Another writer's step between a search and its locks.  Only a race
;;; reaches these retries, so a swapped engine function puts the other
;;; writer's operation there.

(defun call-with-swapped (name wrapper thunk)
  "Call THUNK with NAME's function replaced: each call goes to WRAPPER,
with the original function first.  The original is back afterwards."
  (let ((orig (fdefinition name)))
    (unwind-protect
         (progn (setf (fdefinition name)
                      (lambda (&rest args) (apply wrapper orig args)))
                (funcall thunk))
      (setf (fdefinition name) orig))))

(defun sl-before-first-grab (competing thunk)
  "Call THUNK.  The first time it takes stripe locks, call COMPETING
just before, in the same thread: another writer's operation, landing
between THUNK's search and its locks."
  (let ((pending t))
    (call-with-swapped 'graph-db::%grab-stripes
                       (lambda (orig sl stripes)
                         (when pending
                           (setf pending nil)
                           (funcall competing))
                         (funcall orig sl stripes))
                       thunk)))

(test an-add-whose-predecessor-is-removed-meanwhile-retries
  "The add would link after 3, which another writer removes before the
add takes its locks.  The add finds 3 marked, searches again and links
after 1."
  (with-temp-memory (heap)
    (let ((sl (sl-three heap)))
      (is-true (sl-before-first-grab
                (lambda () (is-true (remove-from-skip-list sl 3)))
                (lambda () (add-to-skip-list sl 4 "four"))))
      (is (equal '(1 4 5) (mapcar #'car (skip-list-to-list sl))))
      (is (= 3 (graph-db::%sl-length sl))))))

(test a-remove-whose-node-is-removed-meanwhile-answers-nil
  (with-temp-memory (heap)
    (let ((sl (sl-three heap)))
      (is (null (sl-before-first-grab
                 (lambda () (is-true (remove-from-skip-list sl 3)))
                 (lambda () (remove-from-skip-list sl 3)))))
      (is (equal '(1 5) (mapcar #'car (skip-list-to-list sl))))
      (is (= 2 (graph-db::%sl-length sl))))))

(test a-remove-whose-predecessor-is-removed-meanwhile-retries
  (with-temp-memory (heap)
    (let ((sl (sl-three heap)))
      (is-true (sl-before-first-grab
                (lambda () (is-true (remove-from-skip-list sl 1)))
                (lambda () (remove-from-skip-list sl 3))))
      (is (equal '(5) (mapcar #'car (skip-list-to-list sl))))
      (is (= 1 (graph-db::%sl-length sl))))))

(test a-remove-whose-predecessor-gains-a-successor-meanwhile-retries
  "Another writer adds 2 between 1 and the node being removed."
  (with-temp-memory (heap)
    (let ((sl (sl-three heap)))
      (is-true (sl-before-first-grab
                (lambda () (is-true (add-to-skip-list sl 2 "two")))
                (lambda () (remove-from-skip-list sl 3))))
      (is (equal '(1 2 5) (mapcar #'car (skip-list-to-list sl))))
      (is (= 3 (graph-db::%sl-length sl))))))

(defun sl-race-half-linked (sl node operation)
  "Call OPERATION in a thread while NODE is linked but not yet marked
whole, as another writer leaves it mid-add.  Once OPERATION has found
NODE so, finish that writer's add.  => OPERATION's value, whether it
returned within 10 s, and whether it met NODE half linked."
  (let ((seen (bt:make-semaphore)) (done (bt:make-semaphore))
        (met nil) (result nil))
    (call-with-swapped
     'graph-db::%sn-fully-linked-p
     (lambda (orig sl* n)
       (let ((whole (funcall orig sl* n)))
         (when (and (not whole) (not met)
                    (= (graph-db::%sn-addr n) (graph-db::%sn-addr node)))
           (setf met t)
           (bt:signal-semaphore seen))
         whole))
     (lambda ()
       (let ((thread (bt:make-thread
                      (lambda ()
                        (unwind-protect (setf result (funcall operation))
                          (bt:signal-semaphore done)))
                      :name "sl-race")))
         (bt:wait-on-semaphore seen :timeout 10)
         (graph-db::set-node-fully-linked sl node)
         (graph-db::incf-skip-list-count sl)
         (if (bt:wait-on-semaphore done :timeout 10)
             (values result t met)
             (progn (ignore-errors (bt:destroy-thread thread))
                    (values nil nil met))))))))

(test an-add-of-a-key-another-writer-is-linking-waits-for-it
  "The list allows no duplicates, so the add waits for the other
writer to finish, then refuses the key."
  (with-temp-memory (heap)
    (let* ((sl (sl-three heap))
           (node (sl-half-add sl 2 "first")))
      (multiple-value-bind (result finished met)
          (sl-race-half-linked sl node
                               (lambda () (add-to-skip-list sl 2 "second")))
        (is-true met "the add never met the node half linked")
        (is-true finished "the add did not return within 10 s")
        (is (null result)))
      (is (string= "first" (sl-find-value sl 2)))
      (is (equal '(1 2 3 5) (mapcar #'car (skip-list-to-list sl))))
      (is (= 4 (graph-db::%sl-length sl))))))

(test a-remove-of-a-key-another-writer-is-linking-waits-for-it
  (with-temp-memory (heap)
    (let* ((sl (sl-three heap))
           (node (sl-half-add sl 2 "two")))
      (multiple-value-bind (result finished met)
          (sl-race-half-linked sl node
                               (lambda () (remove-from-skip-list sl 2)))
        (is-true met "the remove never met the node half linked")
        (is-true finished "the remove did not return within 10 s")
        (is-true result))
      (is (equal '(1 3 5) (mapcar #'car (skip-list-to-list sl))))
      (is (= 3 (graph-db::%sl-length sl))))))

(test a-tail-made-in-a-reused-block-ends-the-list
  "GH #638: the allocator hands a freed block back uncleared.  A tail
made in one reads zero forward pointers, so NODE-FORWARD stops there."
  (with-temp-memory (heap)
    (let* ((size (graph-db::%sn-size
                  (graph-db::%sl-tail (make-integer-skip-list heap))))
           (blocks (loop repeat 2 collect (graph-db::allocate heap size))))
      (dolist (b blocks)
        (dotimes (i size) (graph-db::set-byte heap (+ b i) #xFF))
        (graph-db::free heap b))
      (let* ((sl (make-integer-skip-list heap))
             (tail (graph-db::%sn-addr (graph-db::%sl-tail sl)))
             (fresh (let ((graph-db::*cache-enabled* nil))
                      (graph-db::read-skip-node sl tail))))
        (is-true (member tail blocks) "precondition: the tail reused a block")
        (is (every #'zerop (graph-db::%sn-pointers fresh)))
        (is (null (graph-db::node-forward sl fresh)))))))
