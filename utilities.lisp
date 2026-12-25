(in-package :graph-db)

(defun %rename-file (old new)
  "%POSIX-RENAME of a file, of pathnames or Lisp namestrings."
  (%posix-rename (%native-path (pathname old))
                 (%native-path (pathname new))))

(defun %directory-pathname (path)
  "The directory at PATH, a pathname or a Lisp namestring, with or without
a last slash.  Trap: UIOP:ENSURE-DIRECTORY-PATHNAME escapes the last name of
one without a second time, so that a^b becomes a^^b (GH #10009)."
  (if (uiop:directory-pathname-p path)
      (pathname path)
      (uiop:ensure-directory-pathname
       (concatenate 'string (namestring path) "/"))))

(defun dbg (fmt &rest args)
  (apply #'format t fmt args)
  (terpri))

(defun ignore-warning (condition)
  (declare (ignore condition))
  (muffle-warning))

(defmacro holding-off-interrupts (&body body)
  "BODY, which no time limit, other interrupt or end of its thread cuts:
what comes meanwhile is acted on after it, unless a caller holds it off
too.  Trap: nothing ends a BODY that never returns.  ECL lets some in all
the same (GH #10047); a Lisp not named here runs BODY alone (GH #10029)."
  #+sbcl
  ;; A deadline is no interrupt: a wait for a lock looks at it itself.
  `(sb-sys:with-deadline (:seconds nil :override t)
     (sb-sys:without-interrupts ,@body))
  #+ccl `(ccl:without-interrupts ,@body)
  #+ecl `(mp:without-interrupts ,@body)
  #+lispworks `(mp:with-interrupts-blocked ,@body)      ; not tried
  #-(or sbcl ccl ecl lispworks) `(progn ,@body))

(defmacro keeping-warnings ((collect) &body body)
  "BODY, with each warning it signals logged, handed to the function COLLECT
and muffled, so that no handler outside leaves BODY.  A warning without a
MUFFLE-WARNING restart, which SIGNAL makes, passes by (GH #10029)."
  (let ((keep (gensym "KEEP")) (c (gensym "C")))
    `(let ((,keep ,collect))
       (handler-bind ((warning (lambda (,c)
                                 (when (find-restart 'muffle-warning ,c)
                                   (log:warn "~A" ,c)
                                   (funcall ,keep ,c)
                                   (muffle-warning ,c)))))
         ,@body))))

(defmacro with-warnings-after (&body body)
  "BODY, and then the warnings it signalled.  => BODY's values."
  (let ((kept (gensym "KEPT")))
    `(let ((,kept '()))
       (multiple-value-prog1
           (keeping-warnings ((lambda (c) (push c ,kept)))
             ,@body)
         (mapc #'warn (nreverse ,kept))))))

(defun get-random-bytes (&optional (count 16))
  "COUNT random octets from the system, in a fresh vector."
  (%system-random-bytes count))

(defun print-byte-array (stream array
                         &optional colon amp (delimiter #\Space))
  (declare (ignore colon amp delimiter))
  (loop
     :for x :across array
     :do (format stream "~A" (code-char x))))

#+lispworks
(fli:define-c-struct timeval
    (tv-sec time-t)
  (tv-usec suseconds-t))
#+lispworks(fli:define-c-typedef time-t :long)
#+lispworks(fli:define-c-typedef suseconds-t #+linux :long #+darwin :int)
#+lispworks(fli:define-foreign-function (gettimeofday/ffi "gettimeofday")
               ((tv (:pointer (:struct timeval)))
                (tz :pointer))
             :result-type :int)
(defun gettimeofday ()
  "Wall-clock time since the Unix epoch as (VALUES SECONDS MICROSECONDS).
EVERY branch returns those two values, in those units (GH #100).  It previously
returned a single rational on SBCL and two values on CCL, and multiplied the
microseconds by 1000 on LispWorks, so no caller could be correct everywhere; ECL
had no branch at all, making the whole body empty and the result NIL.

The final branch is the portable CFFI implementation, so an implementation with
no native arm gets a correct answer rather than silently falling through to NIL."
  #+sbcl
  (sb-ext:get-time-of-day)
  #+(and ccl (not windows))
  (ccl:rlet ((tv :timeval))
            (let ((err (ccl:external-call "gettimeofday" :address tv :address (ccl:%null-ptr) :int)))
              (assert (zerop err) nil "gettimeofday failed")
              (values (ccl:pref tv :timeval.tv_sec)
                      (ccl:pref tv :timeval.tv_usec))))
  #+lispworks
  (fli:with-dynamic-foreign-objects ((tv (:struct timeval)))
    (let ((ret (gettimeofday/ffi tv fli:*null-pointer*)))
      (assert (zerop ret) nil "gettimeofday failed")
      (let ((secs
              (fli:foreign-slot-value tv 'tv-sec
                                      :type 'time-t
                                      :object-type '(:struct timeval)))
            (usecs
              (fli:foreign-slot-value tv 'tv-usec
                                      :type 'suseconds-t
                                      :object-type '(:struct timeval))))
        ;; tv_usec is MICROseconds; the old (* 1000 usecs) returned nanoseconds
        ;; and disagreed with every other branch.  Untested -- no LispWorks here.
        (values secs usecs))))
  #-(or sbcl (and ccl (not windows)) lispworks)
  (%posix-gettimeofday))

(defvar *unix-epoch-difference*
  (encode-universal-time 0 0 0 1 1 1970 0))

(defun universal-to-unix-time (universal-time)
  (- universal-time *unix-epoch-difference*))

(defun unix-to-universal-time (unix-time)
  (+ unix-time *unix-epoch-difference*))

(defun get-unix-time ()
  (universal-to-unix-time (get-universal-time)))

(defun line-count (file)
  (with-open-file (in file)
    (loop
       for x from 0
       for line = (read-line in nil :eof)
       until (eql line :eof)
       finally (return x))))

(defun last1 (lst)
  (first (last lst)))

(defun flatten (x)
  (labels ((rec (x acc)
             (cond ((null x) acc)
                   ((atom x) (cons x acc))
                   (t (rec (car x) (rec (cdr x) acc))))))
    (rec x nil)))

(defun continue-p ()
  "Ask user if we should continue looking for solutions."
  (case (read-char)
    (#\; t)
    (#\. nil)
    (#\newline (continue-p))
    (otherwise
      (format t " Type ; to see more or . to stop")
      (continue-p))))

(defun reuse-cons (x y x-y)
  "Return (cons x y), or reuse x-y if it is equal to (cons x y)"
  (if (and (eql x (car x-y)) (eql y (cdr x-y)))
      x-y
      (cons x y)))

(defun find-all (item sequence &rest keyword-args
                 &key (test #'eql) test-not &allow-other-keys)
  "Find all those elements of sequence that match item,
  according to the keywords.  Doesn't alter sequence."
  (if test-not
      (apply #'remove item sequence
             :test-not (complement test-not) keyword-args)
      (apply #'remove item sequence
             :test (complement test) keyword-args)))

(defun find-anywhere (item tree)
  "Does item occur anywhere in tree?  If so, return it."
  (cond ((eql item tree) tree)
        ((atom tree) nil)
        ((find-anywhere item (first tree)))
        ((find-anywhere item (rest tree)))))

(defun find-if-anywhere (predicate tree)
  "Does predicate apply to any atom in the tree?"
  (if (atom tree)
      (funcall predicate tree)
      (or (find-if-anywhere predicate (first tree))
          (find-if-anywhere predicate (rest tree)))))

(defun unique-find-anywhere-if (predicate tree &optional found-so-far)
  "return a list of leaves of tree satisfying predicate, with duplicates removed."
  (if (atom tree)
      (if (funcall predicate tree)
          (adjoin tree found-so-far)
          found-so-far)
      (unique-find-anywhere-if
       predicate
       (first tree)
       (unique-find-anywhere-if predicate (rest tree) found-so-far))))

(defun length=1 (list)
  "Is this a list of exactly one element?"
  (and (consp list) (null (cdr list))))

(defun new-interned-symbol (&rest args)
  "Concatenate ARGS -- symbols, strings and integers -- into an interned
symbol.  Spelled from SYMBOL-NAME and ~D, not the printer, so a caller's
*PRINT-CASE* or *PRINT-BASE* cannot change the name (GH #342)."
  (intern (apply #'concatenate 'string
                 (mapcar (lambda (arg)
                           (if (integerp arg)
                               (format nil "~D" arg)
                               (string arg)))
                         args))))

(defun gen-id ()
  "A random version 4 uuid, as 16 octets."
  (gen-v4-uuid))

;; The fold is as wide as a fixnum HERE: 62 bits on SBCL, 61 on ECL, 60
;; on CCL.  A wider fold returns bignums, and a CCL custom-hash table
;; misses keys whose code is a bignum (GH #424, #425).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +fixnum-fold-bits+ (integer-length most-positive-fixnum))
  (defconstant +fixnum-fold-mask+ (1- (ash 1 +fixnum-fold-bits+))))
(deftype fixnum-fold-word () `(unsigned-byte ,+fixnum-fold-bits+))

(declaim (inline %fixnum-hash-bytes))
(defun %fixnum-hash-bytes (bytes &optional (seed 0))
  "A consing-free fixnum hash of BYTES (a byte vector, normally a 16-byte
id) mixed into SEED: a fixnum-wide multiply-add fold.  For IN-MEMORY hash
tables only -- the on-disk linear hash places buckets with %HASH, whose
value is part of the store format (GH #373; replacing it is GH #375).
Anything that is not a byte vector falls back to SXHASH."
  (declare (optimize (speed 3) (safety 1))
           (type fixnum-fold-word seed))
  (let ((h seed))
    (declare (type fixnum-fold-word h))
    (if (typep bytes '(simple-array (unsigned-byte 8) (*)))
        (locally (declare (type (simple-array (unsigned-byte 8) (*)) bytes))
          (dotimes (i (length bytes) h)
            (setf h (logand (+ (* h 1000003) (aref bytes i))
                            +fixnum-fold-mask+))))
        (logand (+ (* h 1000003) (sxhash bytes)) +fixnum-fold-mask+))))

(defun parse-uuid-block (string start end)
  (parse-integer string :start start :end end :radix 16))

(defun read-uuid-from-string (string)
  "Creates an uuid from the string represenation of an uuid. (example input string
6ba7b810-9dad11d180b400c04fd430c8)"
  (setq string (remove #\- string))
  (unless (= (length string) 32)
    (error "~@<Could not parse ~S as UUID: string representation ~
has invalid length (~D). A valid UUID string representation has 32 ~
characters.~@:>" string (length string)))
  (make-instance 'uuid:uuid
                 :time-low      (parse-uuid-block string  0 8)
                 :time-mid      (parse-uuid-block string  8 12)
                 :time-high     (parse-uuid-block string 12 16)
                 :clock-seq-var (parse-uuid-block string 16 18)
                 :clock-seq-low (parse-uuid-block string 18 20)
                 :node          (parse-uuid-block string 20 32)))

(defun read-id-array-from-string (string)
  (let ((array (make-array 16 :element-type '(unsigned-byte 8))))
    (loop for i from 3 downto 0
       do (setf (aref array (- 3 i))
                (ldb (byte 8 (* 8 i)) (parse-uuid-block string  0 8))))
    (loop for i from 5 downto 4
       do (setf (aref array i)
                (ldb (byte 8 (* 8 (- 5 i))) (parse-uuid-block string  8 12))))
    (loop for i from 7 downto 6
       do (setf (aref array i)
                (ldb (byte 8 (* 8 (- 7 i))) (parse-uuid-block string 12 16))))
    (setf (aref array 8) (ldb (byte 8 0) (parse-uuid-block string 16 18)))
    (setf (aref array 9) (ldb (byte 8 0) (parse-uuid-block string 18 20)))
    (loop for i from 15 downto 10
       do (setf (aref array i)
                (ldb (byte 8 (* 8 (- 15 i))) (parse-uuid-block string 20 32))))
    array))

(defun free-memory ()
  #+sbcl
  (- (sb-kernel::dynamic-space-size) (sb-kernel:dynamic-usage))
  #+ccl
  (ccl::%freebytes)
  ;; ECL has no cheap free-memory query; report "plenty" so the optional
  ;; force-GC path (guarded by *allow-force-gc-p*, off by default) never trips.
  ;; LispWorks: no query written yet; NIL broke that comparison (#607).
  #+(or ecl lispworks)
  most-positive-fixnum)

(defun djb-hash (seq)
  ;; Not used
  (unless (typep seq 'sequence)
    (setq seq (format nil "~A" seq)))
  (let ((hash 5381))
    (dotimes (i (length seq))
      (let ((item (elt seq i)))
        (typecase item
          (integer   nil)
          (character (setq item (char-code item)))
          (float     (setq item (truncate item)))
          (otherwise (setq item 1)))
        (setf hash (+ (+ hash (ash hash -5)) item))))
    hash))

(defun fast-djb-hash (seq)
  ;; Not used
  (let ((hash 5381))
    (dotimes (i (length seq))
      (setf hash (+ (+ hash (ash hash -5)) (elt seq i))))
    hash))

(defun proper-listp (x)
  "Is x a proper (non-dotted) list?"
  (or (null x)
      (and (consp x) (proper-listp (rest x)))))

(defun make-byte-vector (length)
  (make-array `(,length) :element-type '(unsigned-byte 8) :initial-element 0))

(defmacro with-gensyms (syms &body body)
  `(let ,(loop for s in syms collect `(,s (gensym)))
    ,@body))

(defun dump-hash (hash)
  (loop for k being the hash-keys in hash using (hash-value v)
       do (dbg "~S:~% ~S" k v)))

(defun %symbol-package-name (symbol)
  (let ((package (symbol-package symbol)))
    (if package (package-name package) "")))

(defun %symbol< (x y)
  "By name, and then by package: symbols of one name in two packages
were neither before nor after each other (GH #576)."
  (let ((nx (symbol-name x)) (ny (symbol-name y)))
    (or (string< nx ny)
        (and (string= nx ny)
             (string< (%symbol-package-name x) (%symbol-package-name y))))))

(defun %symbol> (x y)
  (%symbol< y x))

(defun key-equal (x y)
  "True when X and Y are one key of a view or index: EQUAL, or equal in
value where EQUAL looks at identity -- numbers by =, timestamps, uuids,
and lists and vectors of such.  A key read back from an index is a new
object, so EQUAL alone found no entry for one (GH #576).  Neither is then
LESS-THAN the other."
  (or (equal x y)
      (typecase x
        (number (and (numberp y) (= x y)))
        (timestamp (and (typep y 'timestamp) (timestamp= x y)))
        (uuid:uuid (and (typep y 'uuid:uuid) (uuid:uuid= x y)))
        (cons (and (consp y)
                   (key-equal (car x) (car y))
                   (key-equal (cdr x) (cdr y))))
        (string nil)
        (vector (and (vectorp y)
                     (not (stringp y))
                     (= (length x) (length y))
                     (every #'key-equal x y))))))

(defun %vector-key-precedes-p (x y before)
  "True when the vector X comes before Y: at the first items that are not
KEY-EQUAL, by BEFORE; when one is the start of the other, the shorter."
  (if (and (typep x '(simple-array (unsigned-byte 8) (*)))
           (typep y '(simple-array (unsigned-byte 8) (*))))
      (let ((at (mismatch x y)))        ; an id, most often
        (and at
             (< at (length y))
             (or (= at (length x)) (< (aref x at) (aref y at)))))
      (loop for i from 0 below (min (length x) (length y))
            for a = (aref x i)
            for b = (aref y i)
            unless (key-equal a b)
              return (funcall before a b)
            finally (return (< (length x) (length y))))))

(defun %real-hash-form (x)
  "X as a double-float when one is X exactly, so that reals that are =
have one form, and a lazy image can write it.  Both zeros are 0.0d0."
  (let ((d (handler-case (coerce x 'double-float)
             (error () nil))))
    (cond ((null d) x)
          ((zerop d) 0.0d0)
          ((= x d) d)
          (t x))))

(defun key-hash-form (key)
  "KEY as the key of an EQUAL hash table, in which keys that are KEY-EQUAL
are EQUAL: a real as a double-float where one is it exactly, a timestamp
or uuid as a list of its value under a symbol of this package, a vector
as one of its items, a list element by element (GH #577, #657).  The form
of a form is itself.  A tally keyed by it keeps KEY beside it wherever the
key goes on."
  (typecase key
    (real (%real-hash-form key))
    (timestamp (list '%key-hash-timestamp
                     (day-of key) (sec-of key) (nsec-of key)))
    (uuid:uuid (list '%key-hash-uuid (princ-to-string key)))
    (cons (if (member (car key) '(%key-hash-timestamp %key-hash-uuid))
              key
              (cons (key-hash-form (car key)) (key-hash-form (cdr key)))))
    (string key)
    (vector (cons '%key-hash-vector (map 'list #'key-hash-form key)))
    (t key)))

(defgeneric less-than (x y)
  (:documentation
   "Generic less-than operator.  Allows comparison of apples and oranges.")
  ;; Sentinels for generic skip lists
  (:method ((x (eql +min-sentinel+)) y) t)
  (:method ((x (eql +max-sentinel+)) y) nil)

  (:method ((x (eql +min-sentinel+)) (y number))  t)
  (:method ((x (eql +min-sentinel+)) (y symbol))  t)
  (:method ((x (eql +min-sentinel+)) (y (eql t))) t)
  (:method ((x (eql +min-sentinel+)) (y null))    t)
  (:method ((x (eql +min-sentinel+)) (y list))    t)
  (:method ((x number)  (y (eql +min-sentinel+))) nil)
  (:method ((x symbol)  (y (eql +min-sentinel+))) nil)
  (:method ((x (eql t)) (y (eql +min-sentinel+))) nil)
  (:method ((x null)    (y (eql +min-sentinel+))) nil)
  (:method ((x list)    (y (eql +min-sentinel+))) nil)

  (:method ((x (eql +max-sentinel+)) (y number))  nil)
  (:method ((x (eql +max-sentinel+)) (y symbol))  nil)
  (:method ((x (eql +max-sentinel+)) (y string))  nil)
  (:method ((x (eql +max-sentinel+)) (y (eql t))) nil)
  (:method ((x (eql +max-sentinel+)) (y null))    nil)
  (:method ((x (eql +max-sentinel+)) (y list))    nil)
  (:method ((x number)  (y (eql +max-sentinel+))) t)
  (:method ((x symbol)  (y (eql +max-sentinel+))) t)
  (:method ((x string)  (y (eql +max-sentinel+))) t)
  (:method ((x (eql t)) (y (eql +max-sentinel+))) t)
  (:method ((x null)    (y (eql +max-sentinel+))) t)
  (:method ((x list)    (y (eql +max-sentinel+))) t)

  ;; +NULL-COMPONENT+: above +MIN-SENTINEL+, below every real value (GH #107).
  (:method ((x (eql +null-component+)) (y (eql +null-component+))) nil)
  (:method ((x (eql +min-sentinel+))   (y (eql +null-component+))) t)
  (:method ((x (eql +null-component+)) (y (eql +min-sentinel+)))   nil)
  (:method ((x (eql +null-component+)) (y (eql +max-sentinel+)))   t)
  (:method ((x (eql +max-sentinel+))   (y (eql +null-component+))) nil)
  (:method ((x (eql +null-component+)) (y number))  t)
  (:method ((x (eql +null-component+)) (y string))  t)
  (:method ((x (eql +null-component+)) (y symbol))  t)
  (:method ((x (eql +null-component+)) (y (eql t))) t)
  (:method ((x (eql +null-component+)) (y cons))    t)
  (:method ((x (eql +null-component+)) (y timestamp))  t)
  (:method ((x (eql +null-component+)) (y uuid:uuid))  t)
  (:method ((x (eql +null-component+)) (y null))    nil)
  (:method ((x number)  (y (eql +null-component+))) nil)
  (:method ((x string)  (y (eql +null-component+))) nil)
  (:method ((x symbol)  (y (eql +null-component+))) nil)
  (:method ((x (eql t)) (y (eql +null-component+))) nil)
  (:method ((x cons)    (y (eql +null-component+))) nil)
  (:method ((x timestamp)  (y (eql +null-component+))) nil)
  (:method ((x uuid:uuid)  (y (eql +null-component+))) nil)
  (:method ((x null)    (y (eql +null-component+))) t)

  (:method ((x (eql t))   (y null))      nil)
  (:method ((x null)      (y (eql t)))   t)
  (:method ((x (eql t))   y)             t)
  (:method ((x null)      y)             t)
  ;; NIL and T are symbols and lists too, so a method on those would
  ;; otherwise place them both ways (GH #571).  So would a number and a
  ;; list, and a timestamp or uuid and +MIN-SENTINEL+.
  (:method ((x (eql t))   (y (eql t)))   nil)
  (:method ((x symbol)    (y null))      nil)
  (:method ((x symbol)    (y (eql t)))   nil)
  (:method ((x timestamp) (y null))      nil)
  (:method ((x timestamp) (y (eql t)))   nil)
  (:method ((x uuid:uuid) (y null))      nil)
  (:method ((x uuid:uuid) (y (eql t)))   nil)
  (:method ((x cons)      (y (eql t)))   nil)
  (:method ((x cons)      (y number))    nil)
  (:method ((x timestamp) (y (eql +min-sentinel+))) nil)
  (:method ((x uuid:uuid) (y (eql +min-sentinel+))) nil)

  (:method ((x symbol)    (y symbol))    (%symbol< x y))
  (:method ((x string)    (y string))    (string< x y))
  (:method ((x number)    (y number))    (< x y))
  (:method ((x timestamp) (y timestamp)) (timestamp< x y))
  (:method ((x uuid:uuid) (y uuid:uuid)) (string<
                                          (uuid:print-bytes nil x)
                                          (uuid:print-bytes nil y)))

  ;; Lexicographic list ordering base cases.  Without these, the recursion bottoms
  ;; out at (less-than NIL NIL) -> T via ((x null) y), so an equal list compares as
  ;; LESS THAN itself -- which silently corrupts a skip list keyed by composite
  ;; (list ...) keys (e.g. an :ORIGIN-scoped unique key (origin value)).  These
  ;; must precede the null/list catch-alls below (they are strictly more specific).
  (:method ((x null) (y null))           nil)   ; equal empty lists -- neither precedes
  (:method ((x cons) (y null))           nil)   ; a non-empty list is NOT < the empty list
  (:method ((x null) (y cons))           t)     ; the empty list precedes any non-empty one
  (:method ((x list) (y list))           (or (less-than (car x) (car y))
                                             (and (key-equal (car x) (car y))
                                                  (less-than (cdr x) (cdr y)))))
  (:method ((x list) y)                  t)
  (:method (x        (y list))           nil)

  (:method ((x number)    y)            t)
  (:method ((x number)    (y (eql t)))  nil)
  (:method ((x number)    (y null))     nil)
  (:method (x             (y number))   nil)

  (:method ((x string)    (y symbol))    nil)
  (:method ((x symbol)    (y string))    t)

  (:method ((x symbol)    (y timestamp)) nil)
  (:method ((x timestamp) (y symbol))    t)

  (:method ((x symbol)    (y uuid:uuid)) nil)
  (:method ((x uuid:uuid) (y symbol))    t)

  (:method ((x string)    (y timestamp)) nil)
  (:method ((x timestamp) (y string))    t)

  (:method ((x string)    (y uuid:uuid)) nil)
  (:method ((x uuid:uuid) (y string))    t)

  (:method ((x uuid:uuid) (y timestamp)) nil)
  (:method ((x timestamp) (y uuid:uuid)) t)

  ;; Characters had no place, and signalled; they come after the other
  ;; symbols and before strings (GH #576).
  (:method ((x character) (y character)) (char< x y))
  (:method ((x character) y)             nil)
  (:method ((x character) (y string))    t)
  (:method ((x character) (y (eql +max-sentinel+))) t)
  (:method ((x string)    (y character)) nil)
  (:method ((x symbol)    (y character)) t)
  (:method ((x timestamp) (y character)) t)
  (:method ((x uuid:uuid) (y character)) t)

  ;; Vectors come after lists and before timestamps (GH #657).  A string
  ;; is a vector too, and NIL and T are symbols: those have their own.
  (:method ((x vector)    (y vector))    (%vector-key-precedes-p
                                          x y #'less-than))
  (:method ((x vector)    (y (eql +min-sentinel+)))   nil)
  (:method ((x vector)    (y (eql +max-sentinel+)))   t)
  (:method ((x vector)    (y (eql +null-component+))) nil)
  (:method ((x (eql +null-component+)) (y vector))    t)
  (:method ((x vector)    (y null))      nil)
  (:method ((x vector)    (y (eql t)))   nil)
  (:method ((x vector)    (y timestamp)) t)
  (:method ((x timestamp) (y vector))    nil)
  (:method ((x vector)    (y uuid:uuid)) t)
  (:method ((x uuid:uuid) (y vector))    nil)
  (:method ((x vector)    (y symbol))    t)
  (:method ((x symbol)    (y vector))    nil)
  (:method ((x vector)    (y character)) t)
  (:method ((x vector)    (y string))    t)
  (:method ((x string)    (y vector))    nil))

(defun %part-ordered-p (part)
  "Has PART, a key or an atom in one, an order, and does it equal itself?"
  (typecase part
    ((or integer string symbol) t)
    (float (= part part))               ; a NaN does not, or signals
    ((simple-array (unsigned-byte 8) (*)) t)
    (cons (loop for tail = part then (cdr tail)
                while (consp tail)
                always (%part-ordered-p (car tail))
                finally (return (%part-ordered-p tail))))
    (vector (every #'%part-ordered-p part))
    ;; Of no kind that LESS-THAN knows: this signals.
    (t (not (less-than part part)))))

(defun check-entry-order (key place)
  "Signal INDEX-ENTRY-ERROR when KEY, or a part of it, has no order: it
could not be found again, or a search that met it would signal.  PLACE,
as in that error, is the index's."
  (unless (ignore-errors (%part-ordered-p key))
    (error 'index-entry-error :key key :place place :reason :no-order)))

(defun key-vector< (v1 v2)
  (cond ((= (array-dimension v1 0) 0)
         nil)
        ((< (aref v1 0) (aref v2 0))
         t)
        ((= (aref v1 0) (aref v2 0))
         (key-vector< (subseq v1 1) (subseq v2 1)))
        (t
         nil)))

(defun key-vector<= (v1 v2)
  (cond ((= (array-dimension v1 0) 0)
         t)
        ((< (aref v1 0) (aref v2 0))
         t)
        ((= (aref v1 0) (aref v2 0))
         (key-vector<= (subseq v1 1) (subseq v2 1)))
        (t
         nil)))

(defgeneric greater-than (x y)
  (:documentation
   "Generic greater-than operator.  Allows comparison of apples and oranges.")
  ;; Sentinels for generic skip lists
  (:method ((x (eql +min-sentinel+)) y) nil)
  (:method ((x (eql +max-sentinel+)) y) t)

  (:method ((x (eql +min-sentinel+)) (y number))  nil)
  (:method ((x (eql +min-sentinel+)) (y symbol))  nil)
  (:method ((x (eql +min-sentinel+)) (y (eql t))) nil)
  (:method ((x (eql +min-sentinel+)) (y null))    nil)
  (:method ((x (eql +min-sentinel+)) (y list))    nil)
  (:method ((x number)  (y (eql +min-sentinel+))) t)
  (:method ((x symbol)  (y (eql +min-sentinel+))) t)
  (:method ((x (eql t)) (y (eql +min-sentinel+))) t)
  (:method ((x null)    (y (eql +min-sentinel+))) t)
  (:method ((x list)    (y (eql +min-sentinel+))) t)

  (:method ((x (eql +max-sentinel+)) (y number))  t)
  (:method ((x (eql +max-sentinel+)) (y symbol))  t)
  (:method ((x (eql +max-sentinel+)) (y string))  t)
  (:method ((x (eql +max-sentinel+)) (y (eql t))) t)
  (:method ((x (eql +max-sentinel+)) (y null))    t)
  (:method ((x (eql +max-sentinel+)) (y list))    t)
  (:method ((x number)  (y (eql +max-sentinel+))) nil)
  (:method ((x symbol)  (y (eql +max-sentinel+))) nil)
  (:method ((x string)  (y (eql +max-sentinel+))) nil)
  (:method ((x (eql t)) (y (eql +max-sentinel+))) nil)
  (:method ((x null)    (y (eql +max-sentinel+))) nil)
  (:method ((x list)    (y (eql +max-sentinel+))) nil)

  (:method ((x (eql t))   (y null))      t)
  (:method ((x null)      (y (eql t)))   nil)
  (:method ((x (eql t))   y)             nil)
  (:method ((x null)      y)             nil)
  ;; LESS-THAN's order, the other way round (GH #571).
  (:method ((x symbol)    (y null))      t)
  (:method ((x symbol)    (y (eql t)))   t)
  (:method ((x timestamp) (y null))      t)
  (:method ((x timestamp) (y (eql t)))   t)
  (:method ((x uuid:uuid) (y null))      t)
  (:method ((x uuid:uuid) (y (eql t)))   t)
  (:method ((x cons)      (y (eql t)))   t)
  (:method ((x cons)      (y number))    t)
  (:method ((x timestamp) (y (eql +min-sentinel+))) t)
  (:method ((x uuid:uuid) (y (eql +min-sentinel+))) t)

  (:method ((x symbol)    (y symbol))    (%symbol> x y))
  (:method ((x string)    (y string))    (string> x y))
  (:method ((x number)    (y number))    (> x y))
  (:method ((x timestamp) (y timestamp)) (timestamp> x y))
  (:method ((x uuid:uuid) (y uuid:uuid)) (string>
                                          (uuid:print-bytes nil x)
                                          (uuid:print-bytes nil y)))

  ;; Lexicographic list ordering base cases (symmetric with LESS-THAN's).
  (:method ((x null) (y null))           nil)   ; equal empty lists
  (:method ((x cons) (y null))           t)     ; a non-empty list follows the empty one
  (:method ((x null) (y cons))           nil)   ; the empty list is NOT > a non-empty one
  (:method ((x list) (y list))           (or (greater-than (car x) (car y))
                                             (and (key-equal (car x) (car y))
                                                  (greater-than (cdr x) (cdr y)))))
  (:method ((x list) y)                  nil)
  (:method (x        (y list))           t)

  (:method ((x number)    y)            nil)
  (:method ((x number)    (y (eql t)))  t)
  (:method ((x number)    (y null))     t)
  (:method (x             (y number))   t)

  (:method ((x string)    (y symbol))    t)
  (:method ((x symbol)    (y string))    nil)

  (:method ((x symbol)    (y timestamp)) t)
  (:method ((x timestamp) (y symbol))    nil)

  (:method ((x symbol)    (y uuid:uuid)) t)
  (:method ((x uuid:uuid) (y symbol))    nil)

  (:method ((x string)    (y timestamp)) t)
  (:method ((x timestamp) (y string))    nil)

  (:method ((x string)    (y uuid:uuid)) t)
  (:method ((x uuid:uuid) (y string))    nil)

  (:method ((x uuid:uuid) (y timestamp)) t)
  (:method ((x timestamp) (y uuid:uuid)) nil)

  (:method ((x character) (y character)) (char> x y))
  (:method ((x character) y)             t)
  (:method ((x character) (y string))    nil)
  (:method ((x character) (y (eql +max-sentinel+))) nil)
  (:method ((x string)    (y character)) t)
  (:method ((x symbol)    (y character)) nil)
  (:method ((x timestamp) (y character)) nil)
  (:method ((x uuid:uuid) (y character)) nil)

  ;; Vectors come after lists and before timestamps (GH #657).  A string
  ;; is a vector too, and NIL and T are symbols: those have their own.
  (:method ((x vector)    (y vector))    (%vector-key-precedes-p
                                          y x #'less-than))
  (:method ((x vector)    (y (eql +min-sentinel+)))   t)
  (:method ((x vector)    (y (eql +max-sentinel+)))   nil)
  (:method ((x vector)    (y (eql +null-component+))) t)
  (:method ((x (eql +null-component+)) (y vector))    nil)
  (:method ((x vector)    (y null))      t)
  (:method ((x vector)    (y (eql t)))   t)
  (:method ((x vector)    (y timestamp)) nil)
  (:method ((x timestamp) (y vector))    t)
  (:method ((x vector)    (y uuid:uuid)) nil)
  (:method ((x uuid:uuid) (y vector))    t)
  (:method ((x vector)    (y symbol))    nil)
  (:method ((x symbol)    (y vector))    t)
  (:method ((x vector)    (y character)) nil)
  (:method ((x vector)    (y string))    nil)
  (:method ((x string)    (y vector))    t))

(defun key-vector> (v1 v2)
  (cond ((= (array-dimension v1 0) 0)
         nil)
        ((> (aref v1 0) (aref v2 0))
         t)
        ((= (aref v1 0) (aref v2 0))
         (key-vector> (subseq v1 1) (subseq v2 1)))
        (t
         nil)))

#+ccl
(defun do-grab-lock-with-timeout (lock whostate timeout)
  (if timeout
      (or (ccl:try-lock lock)
          ;; The predicate's arguments are &REST: the lock itself, not a
          ;; list of it (GH #432).
          (ccl:process-wait-with-timeout whostate
                                         (round
                                          (* timeout ccl:*ticks-per-second*))
                                         #'ccl:try-lock lock))
      (ccl:grab-lock lock)))

#+ccl
(defun do-with-lock (lock whostate timeout fn)
  (if timeout
      (and
       (do-grab-lock-with-timeout lock whostate timeout)
       (unwind-protect
            (funcall fn)
         (ccl:release-lock lock)))
      (ccl:with-lock-grabbed (lock) (funcall fn))))

(defmacro with-lock ((lock &key whostate timeout) &body body)
  "Wait for lock available, then execute the body while holding the lock."
  #+ccl
  `(do-with-lock ,lock ,whostate ,timeout (lambda () ,@body))
  #+lispworks
  `(mp:with-lock (,lock) ,@body)
  #+ecl
  `(mp:with-lock (,lock) ,@body)
  #+sbcl
  `(sb-thread:with-recursive-lock (,lock)
     (progn ,@body)))

(defun make-semaphore ()
  #+sbcl (sb-thread:make-semaphore)
  #+lispworks(mp:make-semaphore)
  #+ccl (ccl:make-semaphore)
  ;; ECL: BT apiv1 uses %semaphore structs (not native mp:semaphore) for its
  ;; signal/wait implementations.  graph-db (:use #:bordeaux-threads), so this
  ;; defun redefines bordeaux-threads:make-semaphore for the whole image.
  ;; Return a %semaphore-compatible object so bt:signal/wait-on-semaphore work.
  #+ecl (bordeaux-threads::make-%semaphore
         :lock (bordeaux-threads:make-lock "semaphore")
         :condition-variable (bordeaux-threads:make-condition-variable)
         :counter 0))

(defmacro with-locked-hash-table ((table) &body body)
  #+lispworks
  `(progn ,@body)
  #+ccl
  `(progn ,@body)
  #+ecl
  `(progn ,@body)
  #+sbcl
  `(sb-ext:with-locked-hash-table (,table)
     (progn ,@body)))

;; CCL's native read-write lock admits new readers while a writer waits,
;; so readers that re-enter back to back starve it (GH #118: the segment
;; scanners).  The wrapper gates NEW readers while a writer is queued,
;; which is rw-lock.lisp's FIFO in effect; a thread already holding the
;; lock on either side is never gated, or it would wait on a writer that
;; waits on it.  Predicate RW-LOCK-P comes with the struct.
#+ccl
(defstruct (rw-lock (:constructor %make-rw-lock ()))
  (native (ccl:make-read-write-lock))
  (writers-waiting 0 :type fixnum)
  (writer nil))

#+ccl
(defvar *rw-locks-read-held* '()
  "The RW-LOCKs this thread holds on the read side, innermost first.")

#+ccl
(defun %rw-gate-readers (lock)
  (unless (or (eq (rw-lock-writer lock) ccl:*current-process*)
              (member lock *rw-locks-read-held* :test #'eq))
    (loop while (plusp (rw-lock-writers-waiting lock))
          do (ccl:process-allow-schedule))))

#+ccl
(defmacro with-read-lock ((lock) &body body)
  (let ((l (gensym "LOCK")))
    `(let ((,l ,lock))
       (%rw-gate-readers ,l)
       (ccl:with-read-lock ((rw-lock-native ,l))
         (let ((*rw-locks-read-held* (cons ,l *rw-locks-read-held*)))
           ,@body)))))

#+ccl
(defmacro with-write-lock ((lock) &body body)
  (let ((l (gensym "LOCK")) (queued (gensym "QUEUED")) (prev (gensym "PREV")))
    `(let ((,l ,lock) (,queued t))
       (ccl::atomic-incf (rw-lock-writers-waiting ,l))
       (unwind-protect
            (ccl:with-write-lock ((rw-lock-native ,l))
              (ccl::atomic-decf (rw-lock-writers-waiting ,l))
              (setf ,queued nil)
              (let ((,prev (rw-lock-writer ,l)))
                (setf (rw-lock-writer ,l) ccl:*current-process*)
                (unwind-protect (progn ,@body)
                  (setf (rw-lock-writer ,l) ,prev))))
         (when ,queued
           (ccl::atomic-decf (rw-lock-writers-waiting ,l)))))))

#+ccl
(defun make-rw-lock ()
  (%make-rw-lock))

#+ccl
(defun acquire-write-lock (lock &key wait-p)
  "CCL: WAIT-P is ignored, the native lock has no try form (GH #118)."
  (declare (ignore wait-p))
  (ccl::atomic-incf (rw-lock-writers-waiting lock))
  (unwind-protect
       (let ((locked (ccl:make-lock-acquisition)))
         (declare (dynamic-extent locked))
         (ccl::write-lock-rwlock (rw-lock-native lock) locked)
         (when (ccl::lock-acquisition.status locked)
           (setf (rw-lock-writer lock) ccl:*current-process*)
           lock))
    (ccl::atomic-decf (rw-lock-writers-waiting lock))))

#+ccl
(defun release-write-lock (lock)
  (setf (rw-lock-writer lock) nil)
  (ccl::unlock-rwlock (rw-lock-native lock)))

;;; A plan of steps (GH #10043): what a commit is to store, worked out
;;; before it takes effect.

(defvar *planned-steps* :none
  "The steps PLAN-OR-DO recorded, newest first, or :NONE where it does
them.")

(defmacro planned-steps (&body body)
  "Run BODY with what it does through PLAN-OR-DO recorded, not done.
=> the steps in order, for STORE-PLANNED-STEPS."
  `(let ((*planned-steps* '()))
     ,@body
     (nreverse *planned-steps*)))

(defun planning-p ()
  (listp *planned-steps*))

(defun plan-or-do (function &rest arguments)
  "Call FUNCTION, a symbol, on ARGUMENTS, or record that in the plan that
is being made."
  (if (planning-p)
      (progn (push (cons function arguments) *planned-steps*) nil)
      (apply function arguments)))

(defun store-planned-steps (steps)
  (loop for (function . arguments) in steps
        do (apply function arguments)))
