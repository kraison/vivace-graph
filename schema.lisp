(in-package :graph-db)

(defstruct schema
  (lock (make-recursive-lock))
  (type-table
   #+sbcl (make-hash-table :test 'eql :synchronized t)
   #+ccl (make-hash-table :test 'eql :shared t)
   #+lispworks (make-hash-table :test 'eql :single-thread nil)
   #+ecl (make-hash-table :test 'eql
                          #+graph-db-ecl-sync-hash :synchronized
                          #+graph-db-ecl-sync-hash t))
  (class-locks
   #+sbcl (make-hash-table :test 'eql :synchronized t)
   #+ccl (make-hash-table :test 'eql :shared t)
   #+lispworks (make-hash-table :test 'eql :single-thread nil)
   #+ecl (make-hash-table :test 'eql
                          #+graph-db-ecl-sync-hash :synchronized
                          #+graph-db-ecl-sync-hash t))
  ;; DEAD since GH #186 moved assignment to the image registry: nothing reads
  ;; either slot, and RENUMBER-SCHEMA leaves them stale on purpose (the
  ;; registry's counters are the live ones).  They stay because CL-STORE
  ;; restores every schema.dat ever written through this struct definition.
  (next-edge-id 1 :type (unsigned-byte 32))
  (next-vertex-id 1 :type (unsigned-byte 32))
  ;; MVCC: graph-wide default number of prior node versions the reaper retains
  ;; regardless of epoch safety (0 = keep none beyond what active readers need).
  ;; Appended last so cl-store can still restore pre-MVCC schema.dat.
  (keep-revisions 0 :type (unsigned-byte 32)))

;; ECL's DEFSTRUCT defines a SETF *expander* for each accessor but no callable
;; (SETF SCHEMA-LOCK) function.  OPEN-GRAPH (graph.lisp) is compiled before
;; this struct and emits a call to the function form (setf (schema-lock ...)),
;; so on ECL we must provide that function.  The inner SETF here expands via
;; the defstruct setf-expander (a direct slot store), so there is no recursion.
#+ecl
(defun (setf schema-lock) (new-value schema)
  (setf (schema-lock schema) new-value))

;; Same ECL workaround for SCHEMA-KEEP-REVISIONS: MAKE-GRAPH / OPEN-GRAPH
;; (graph.lisp, compiled before this struct) emit (setf (schema-keep-revisions ...))
;; as a function call, which ECL's defstruct does not provide.
#+ecl
(defun (setf schema-keep-revisions) (new-value schema)
  (setf (schema-keep-revisions schema) new-value))

(defstruct node-type
  name
  parent-type
  id
  graph-name
  slots
  package
  constructor
  ;; MVCC: per-type override for how many prior versions the reaper retains.
  ;; NIL = inherit the graph-level schema default.  Appended last for cl-store
  ;; restore compatibility with pre-MVCC schema.dat.
  (keep-revisions nil))

(defgeneric instantiate-node-type (node-type-def graph))

(defmacro with-write-locked-class ((name graph) &body body)
  `(let ((rw-lock (gethash ,name (schema-class-locks (schema ,graph)))))
     (with-write-lock (rw-lock)
       ,@body)))

(defmacro with-read-locked-class ((name graph) &body body)
  `(let ((rw-lock (gethash ,name (schema-class-locks (schema ,graph)))))
     (with-read-lock (rw-lock)
       ,@body)))

(defun list-edge-types (&optional (graph *graph*))
  (nconc (list 0)
         (loop
            for key being the hash-keys
            in (gethash :edge (schema-type-table (schema graph)))
            if (numberp key)
            collecting key)))

(defun list-vertex-types (&optional (graph *graph*))
  (nconc (list 0)
         (loop
            for key being the hash-keys
            in (gethash :vertex (schema-type-table (schema graph)))
            if (numberp key)
            collecting key)))

(defmethod init-schema ((graph graph))
  (let ((schema (make-schema)))
    (setf (schema graph) schema)
    (setf (gethash :edge (schema-type-table (schema graph)))
          #+sbcl (make-hash-table :test 'eql :synchronized t)
          #+ccl (make-hash-table :test 'eql :shared t)
          #+lispworks (make-hash-table :test 'eql :single-thread nil)
          #+ecl (make-hash-table :test 'eql
                          #+graph-db-ecl-sync-hash :synchronized
                          #+graph-db-ecl-sync-hash t))
    (setf (gethash :vertex (schema-type-table (schema graph)))
          #+sbcl (make-hash-table :test 'eql :synchronized t)
          #+ccl (make-hash-table :test 'eql :shared t)
          #+lispworks (make-hash-table :test 'eql :single-thread nil)
          #+ecl (make-hash-table :test 'eql
                          #+graph-db-ecl-sync-hash :synchronized
                          #+graph-db-ecl-sync-hash t))
    (setf (gethash 'edge (schema-class-locks schema))
          (make-rw-lock))
    (setf (gethash 'vertex (schema-class-locks schema))
          (make-rw-lock))
    (slot-value graph 'schema)))

(defmethod save-schema ((schema schema) (graph graph))
  "Write SCHEMA to GRAPH's schema.dat, whole (GH #10036).  The file holds
no lock: a copy is written with its lock slots cleared, since another
thread may take the live schema's meanwhile (GH #10049)."
  (with-recursive-lock-held ((schema-lock schema))
    (let ((image (copy-schema (schema graph))))
      (setf (schema-class-locks image) nil)
      (setf (schema-lock image) nil)
      (%atomic-cl-store image (format nil "~A/schema.dat" (location graph)))
      schema)))

(defmethod restore-schema-locks ((schema schema))
  "Recreate the runtime per-class rw-locks for a schema just restored from disk.
Locks are never persisted (SAVE-SCHEMA writes a copy without them, since
the lock objects are runtime-only), so a restored schema's CLASS-LOCKS slot is
nil.  Rebuild it with the base VERTEX / EDGE locks plus one rw-lock per
already-registered node type, keyed by the type NAME -- the same key
WITH-WRITE-LOCKED-CLASS / INSTANTIATE-NODE-TYPE use.  This preserves the
persisted type-ids (unlike re-running INIT-SCHEMA from scratch)."
  (let ((locks #+sbcl (make-hash-table :test 'eql :synchronized t)
               #+ccl (make-hash-table :test 'eql :shared t)
               #+lispworks (make-hash-table :test 'eql :single-thread nil)
               #+ecl (make-hash-table :test 'eql
                          #+graph-db-ecl-sync-hash :synchronized
                          #+graph-db-ecl-sync-hash t)))
    (setf (gethash 'vertex locks) (make-rw-lock)
          (gethash 'edge locks) (make-rw-lock))
    ;; The type-table nests sub-tables (by parent type) whose VALUES include the
    ;; node-type metas; make a lock for each registered type by name.
    (maphash (lambda (parent sub)
               (declare (ignore parent))
               (when (hash-table-p sub)
                 (maphash (lambda (k v)
                            (declare (ignore k))
                            (when (node-type-p v)
                              (setf (gethash (node-type-name v) locks)
                                    (make-rw-lock))))
                          sub)))
             (schema-type-table schema))
    (setf (schema-class-locks schema) locks)
    schema))

(defun %normalize-parent-type (parent)
  (cond ((or (eql parent :edge) (eql parent 'edge)) :edge)
        ((or (eql parent :vertex) (eql parent 'vertex)) :vertex)
        (t (error "Unknown parent type ~S" parent))))

(defun assign-type-id (name parent)
  "The type-id for NAME under PARENT, minted if this system has not seen it
before.  Ids come from the image-level registry, not the per-graph counters
this replaced, so one symbol names one id in every store of the system and no
two symbols share one (GH #186).  Keyed on the package-qualified symbol.

REGISTRY-INTERN, never REGISTRY-ID-FOR: the latter is lock-free, so its NIL
is a hint, not proof of absence, and only INTERN re-reads under the lock.
Signals SYSTEM-DIRECTORY-REQUIRED when *SYSTEM-DIRECTORY* is NIL."
  (registry-intern (ensure-type-registry) name
                   (%normalize-parent-type parent)))

(defmethod schema-string-representation ((schema schema))
  "Return a string representation of SCHEMA. Two schemas with the same
node structure will have EQUALP string representations. This is meant
for a quick test of replication compatibility, not guaranteed equality
testing."
  (with-output-to-string (stream)
    (loop with parent-alist = (alexandria:hash-table-alist
                               (schema-type-table schema))
          for (parent . table) in (sort parent-alist #'string<
                                        :key 'car)
          do
          (format stream "~A~%" parent)
          (loop with node-types = (remove-if-not #'node-type-p
                                                 (alexandria:hash-table-values table))
                for node-type in (sort node-types #'string<
                                       :key 'node-type-name)
                do
                (format stream "  ~A~%" (node-type-name node-type))
                (loop with slots = (mapcar 'first (node-type-slots node-type))
                      for slot in (sort slots #'string<)
                      do (format stream "   ~A~%" slot))))))

(defmethod schema-digest ((schema schema))
  "Return a digest of the string representation of SCHEMA. Used in
replication for a quick schema compatibility check."
  (with-output-to-string (stream)
    (map nil
         (lambda (octet)
           (format stream "~(~2,'0X~)" octet))
         ;; :utf-8 (canonical) not :utf8 -- CCL's external-format normalizer
         ;; rejects :utf8.  Same octets on every impl, so the digest is stable.
         (md5:md5sum-string (schema-string-representation schema)
                             :external-format :utf-8))))

(defmethod all-node-types ((graph graph))
  (let ((types nil))
    (maphash (lambda (parent table)
               (push (intern (symbol-name parent)) types)
               (maphash (lambda (child ctable)
                          (declare (ignore ctable))
                          (when (and (not (keywordp child))
                                     (not (numberp child)))
                            (push child types)))
                        table))
             (schema-type-table (schema graph)))
    types))

(defun lookup-node-type-by-id (id parent &key (graph *graph*))
  (assert (and (integerp id) (>= id 0) (< id +max-node-types+)))
  (let ((meta (gethash id (gethash parent (schema-type-table (schema graph))))))
    meta))

(define-condition ambiguous-node-type-name (error)
  ((name :initarg :name :reader ambiguous-type-name)
   (parent :initarg :parent :reader ambiguous-type-parent)
   (candidates :initarg :candidates :reader ambiguous-type-candidates))
  (:report
   (lambda (c s)
     (format s "The bare type name ~S names ~D registered ~(~A~) types: ~
~{~A~^, ~}.  A bare name resolves only when unique; use the ~
package-qualified symbol (GH #190)."
             (ambiguous-type-name c)
             (length (ambiguous-type-candidates c))
             (ambiguous-type-parent c)
             (mapcar #'%qualified-type-name-string
                     (ambiguous-type-candidates c))))))

(defun %qualified-type-name-string (symbol)
  "SYMBOL printed package-qualified regardless of the ambient *PACKAGE* --
the package is the discriminator in every message that uses this (GH #190)."
  (let ((*package* (find-package :keyword)))
    (prin1-to-string symbol)))

(defun %resolve-bare-type-name (name parent graph)
  "The unique registered PARENT-kind type whose SYMBOL-NAME matches bare
NAME, as the schema's real (package-qualified) key.  NIL when none match;
AMBIGUOUS-NODE-TYPE-NAME when more than one does -- resolving a genuinely
ambiguous name by definition order is the wrong-class read GH #190 exists
to forbid.  Scans only symbol->id entries: keyword keys may survive in a
schema.dat written before #190 and can point at a clobbered id."
  (let ((sub (gethash parent (schema-type-table (schema graph))))
        (matches nil))
    (when sub
      ;; Unlocked MAPHASH, like ALL-NODE-TYPES / SCHEMA-DIGEST: a schema
      ;; mutation racing this scan can transiently miss or double-see an
      ;; entry.  Accepted exposure, not a bug (GH #190).
      (maphash (lambda (key value)
                 (when (and (symbolp key) (not (keywordp key))
                            (integerp value)
                            (string= (symbol-name key) (symbol-name name)))
                   (push key matches)))
               sub))
    (cond ((null matches) nil)
          ((null (cdr matches)) (first matches))
          (t (error 'ambiguous-node-type-name
                    :name name :parent parent
                    :candidates (sort matches #'string<
                                      :key #'%qualified-type-name-string))))))

(defun lookup-node-type-by-name (name parent &key (graph *graph*))
  "The NODE-TYPE metadata NAME names among GRAPH's PARENT (:VERTEX/:EDGE)
types, or NIL.  A keyword NAME is a bare-name designator: it resolves to
the unique matching type or signals AMBIGUOUS-NODE-TYPE-NAME (GH #190).  A
non-keyword symbol is the type's identity and is looked up directly."
  (let ((key (if (keywordp name)
                 (%resolve-bare-type-name name parent graph)
                 name)))
    (when key
      (let ((id (gethash key (gethash parent
                                      (schema-type-table (schema graph))))))
        (when id
          (lookup-node-type-by-id id parent :graph graph))))))

(defmethod update-node-type ((meta node-type) (graph graph))
  ;; Two keys, not three: the keyword alias this also wrote was
  ;; package-blind -- two same-named types clobbered one entry (GH #190).
  (setf (gethash (node-type-id meta)
                 (gethash (node-type-parent-type meta)
                          (schema-type-table (schema graph))))
        meta)
  (setf (gethash (node-type-name meta)
                 (gethash (node-type-parent-type meta)
                          (schema-type-table (schema graph))))
        (node-type-id meta))
  (finalize-inheritance (find-class (node-type-name meta)))
  (save-schema (schema graph) graph))

(define-condition divergent-node-type-redefinition (style-warning)
  ((name :initarg :name :reader divergent-type-name)
   (graph-name :initarg :graph-name :reader divergent-type-graph-name)
   (other-graphs :initarg :other-graphs
                 :reader divergent-type-other-graphs))
  (:report
   (lambda (c s)
     (format s "Node type ~S is being defined for ~S with a slot set ~
that differs from its definition for ~{~S~^, ~}.  All of these name ONE ~
CLOS class, so the last definition loaded determines the slots; data ~
stored under the other slot set stays on disk but becomes unreachable ~
through the API (GH #196, GH #53).  Keep the slot sets identical, or ~
use different type names."
             (divergent-type-name c)
             (divergent-type-graph-name c)
             (divergent-type-other-graphs c)))))

(defun %warn-if-divergent-across-stores (meta)
  "STYLE-WARNING when META's class symbol is already registered under a
DIFFERENT graph-name with a non-EQUAL slot list.  Identical slots are the
multi-store feature and stay silent; a same-store redefinition is schema
evolution and is not this guard's business (GH #196)."
  (let ((divergent nil))
    (maphash
     (lambda (graph-name metas)
       ;; EQUAL, not EQ: GRAPH-NAME may be a string (GH #53's
       ;; strchk-one fixture), and EQ would misdiagnose a same-store
       ;; redefinition as cross-store divergence (GH #196).
       (unless (equal graph-name (node-type-graph-name meta))
         (let ((other (find (node-type-name meta) metas
                            :key #'node-type-name)))
           (when (and other
                      (not (equal (node-type-slots other)
                                  (node-type-slots meta))))
             (push graph-name divergent)))))
     *schema-node-metadata*)
    (when divergent
      (warn 'divergent-node-type-redefinition
            :name (node-type-name meta)
            :graph-name (node-type-graph-name meta)
            :other-graphs (nreverse divergent)))))

(define-condition default-store-not-open-error (error)
  ;; R1: the spec REJECTED silently writing to *GRAPH* when the class's
  ;; declared store is not open -- placement determines recovery policy,
  ;; so a silent fallback quietly changes durability (GH #167).
  ((class-name :initarg :class-name
               :reader default-store-not-open-class)
   (store :initarg :store :reader default-store-not-open-store))
  (:report (lambda (c s)
             (let ((store (default-store-not-open-store c)))
               (if store
                   (format s "MAKE-~A: no :GRAPH argument and the ~
class's default store ~S is not open.  Open it, or pass :GRAPH ~
explicitly (GH #167)."
                           (default-store-not-open-class c) store)
                   (format s "MAKE-~A: no :GRAPH argument and the ~
class has no default store (:DEFAULT-STORE NIL).  Pass :GRAPH ~
explicitly (GH #172)."
                           (default-store-not-open-class c)))))))

;; A test swaps it (CLAUDE.md, engine traps).
(declaim (notinline %find-registered-node-type))
(defun %find-registered-node-type (name kind &optional prefer-store)
  "The registered META whose class symbol is NAME (EQ -- package-aware)
and parent KIND. A class may be registered under more than one store
(GH #186); PREFER-STORE's own list is checked first so the choice is
deterministic, then every store is scanned as a fallback. NIL if
nowhere (GH #167)."
  (flet ((scan (metas)
           (find-if (lambda (m)
                      (and (eq (node-type-name m) name)
                           (eq (node-type-parent-type m) kind)))
                    metas)))
    (when prefer-store
      (let ((hit (scan (gethash prefer-store *schema-node-metadata*))))
        (when hit (return-from %find-registered-node-type hit))))
    (maphash (lambda (store metas)
               (declare (ignore store))
               (let ((hit (scan metas)))
                 (when hit
                   (return-from %find-registered-node-type hit))))
             *schema-node-metadata*)
    nil))

(defun %ensure-type-in-store (name kind graph)
  "NAME's meta in GRAPH's schema, adopting it lazily on first write: a
store learns a foreign class the moment a node of it is written there,
durably via INSTANTIATE-NODE-TYPE's own SAVE-SCHEMA (GH #167, R3)."
  (or (lookup-node-type-by-name name kind :graph graph)
      (let ((meta (%find-registered-node-type
                   name kind (graph-name graph))))
        (unless meta
          (error "Node type ~S (~S) is not registered anywhere."
                 name kind))
        ;; It writes schema.dat: past the gate, then the schema's
        ;; lock (store-gate.lisp, GH #10119).
        (with-store-gate (graph)
          (with-recursive-lock-held ((schema-lock (schema graph)))
            (or (lookup-node-type-by-name name kind :graph graph)
                (progn (instantiate-node-type meta graph)
                       (lookup-node-type-by-name name kind
                                                  :graph graph))))))))

(defun adopt-node-type-by-id (id kind &key (graph *graph*))
  "In an open's replay (*ADOPT-TYPES-AT-DECODE*): the meta of the type
ID of KIND, :VERTEX or :EDGE, which GRAPH's schema lacks, adopted as
the first write of such a node adopted it; NIL at any other time, and
for an id the registry does not hold.  A schema restored from a
checkpoint is older than the adoption, which no log record says
(GH #10120, decision 8).  It writes schema.dat: not for a read."
  (when *adopt-types-at-decode*
    (let ((name (gethash id (registry-ids-table (ensure-type-registry)
                                                kind))))
      (when name
        (%ensure-type-in-store name kind graph)
        (lookup-node-type-by-id id kind :graph graph)))))

(defun %default-store-graph (class-name store-name explicit)
  "R1 resolution: EXPLICIT graph if given, else the OPEN graph named
STORE-NAME, else refuse -- never *GRAPH* (GH #167)."
  (or explicit
      (lookup-graph store-name)
      (error 'default-store-not-open-error
             :class-name class-name :store store-name)))

;;; R1 (GH #172): one installation path for source- and runtime-defined
;;; types.  DEF-NODE-TYPE's expansion keeps only the literal DEFCLASS and
;;; hands everything else to %INSTALL-NODE-TYPE, so a class built from
;;; persisted metadata gets the identical helpers, functors, registration
;;; and instantiation.  Spec:
;;; docs/superpowers/specs/2026-08-24-runtime-schema-172-design.md

;; Defined in prolog-functors.lisp: the functor bodies need VAR-DEREF,
;; which is a macro there, so they cannot live in this file (GH #172).
(declaim (ftype (function (symbol) t) %install-edge-functors))

;; Defined in runtime-schema.lisp: manifest I/O lives with READ-SCHEMA-
;; MANIFEST so both sides of the file agree on record shape (GH #172, R2).
(declaim (ftype (function (list) t) %append-schema-manifest-record))
;; The unlocked writer %SCHEMA-MANIFEST-APPEND-IF-CHANGED calls directly,
;; and the lock it and %APPEND-SCHEMA-MANIFEST-RECORD both take -- taken
;; exactly once per call, never nested (GH #172, review round 2).
(declaim (ftype (function (list) t) %write-schema-manifest-record))
(declaim (special *schema-manifest-lock*))
;; %SEED-SCHEMA-MANIFEST-CACHE (I-1, review round 3) reads the manifest
;; back through the same file this file also writes.
(declaim (ftype (function (t) (values list list &optional unsigned-byte))
                read-schema-manifest))

(defvar *schema-provenance* :source
  "Bound to :RUNTIME around CREATE-VERTEX-TYPE/CREATE-EDGE-TYPE so
%INSTALL-NODE-TYPE's manifest record captures who defined the type;
DEF-VERTEX/DEF-EDGE leave it at the default (GH #172, R2).")

;; Homed here, not runtime-schema.lisp, so NODE-CLASS.LISP's SETF sees a
;; real DEFVAR: node-class.lisp depends only on "schema" in the .asd
;; (review round 3, M-4).
(defvar *schema-check-slots-present-p* nil
  "T once any class in this image has a :CHECK slot.  Set by
COMPUTE-EFFECTIVE-SLOT-DEFINITION (node-class.lisp); read by
VALIDATE-VALUE-CONSTRAINTS so a schema with no :CHECK pays nothing
(GH #172, R5).")

(eval-when (:compile-toplevel :load-toplevel :execute)
(defun %normalize-slot-specs (slot-specs)
  "Supply a default :ACCESSOR and :INITARG for every CLOS-style spec in
SLOT-SPECS (a bare symbol becomes a one-element list).  Returns the
normalized specs; both DEF-NODE-TYPE and the runtime path use it so the
two agree on slot shape (GH #172)."
  (mapcar
   (lambda (spec)
     (let ((s1 (if (listp spec)
                   (if (find :accessor spec)
                       spec
                       (append spec (list :accessor (first spec))))
                   (list spec :accessor spec))))
       (if (find :initarg s1)
           s1
           (append s1 (list :initarg (intern (symbol-name (first s1))
                                             :keyword))))))
   slot-specs))


(defun %schema-symbol-package (name)
  "The package NAME's generated helpers and functors are interned in.
DEF-NODE-TYPE used to intern them in the expansion-time *PACKAGE*, which
for source code is the package NAME itself was read into (GH #172)."
  (or (symbol-package name) *package*))
) ; eval-when: both are called at DEF-NODE-TYPE expansion time

(defun %collect-constructor-slots (name make-args)
  "The (:SLOT . value) alist MAKE-<NAME> hands to MAKE-VERTEX/MAKE-EDGE:
NAME's data slots that appear in MAKE-ARGS.  Read at call time, so a
redefined class takes effect immediately (GH #172)."
  (remove-if
   'null
   (mapcar (lambda (slot-name)
             (let* ((key (intern (symbol-name slot-name) :keyword))
                    (pos (position key make-args)))
               (when pos
                 (cons key (nth (1+ pos) make-args)))))
           (data-slots (find-class name)))))

(defun %make-constructor-closure (name graph-name kind)
  "The MAKE-<NAME> function for node type NAME of KIND in store
GRAPH-NAME (GH #172)."
  (if (eq kind :edge)
      (lambda (&rest make-args
               &key (graph nil) id deleted-p revision from to weight
               &allow-other-keys)
        (let ((graph (%default-store-graph name graph-name graph)))
          (make-edge (node-type-id
                      (%ensure-type-in-store name :edge graph))
                     from to weight
                     (%collect-constructor-slots name make-args)
                     :id id :revision revision :deleted-p deleted-p
                     :graph graph)))
      (lambda (&rest make-args
               &key (graph nil) id deleted-p revision
               &allow-other-keys)
        (let ((graph (%default-store-graph name graph-name graph)))
          (make-vertex (node-type-id
                        (%ensure-type-in-store name :vertex graph))
                       (%collect-constructor-slots name make-args)
                       :id id :revision revision :deleted-p deleted-p
                       :graph graph)))))

(defun %make-lookup-closure (name kind)
  "The LOOKUP-<NAME> function: id -> node, skipping deleted nodes unless
:INCLUDE-DELETED-P (GH #172)."
  (if (eq kind :edge)
      (lambda (id &key include-deleted-p)
        (let ((thing (lookup-edge id)))
          (when (and (typep thing name)
                     (or include-deleted-p (not (deleted-p thing))))
            thing)))
      (lambda (id &key include-deleted-p)
        (let ((thing (lookup-vertex id)))
          (when (and (typep thing name)
                     (or include-deleted-p (not (deleted-p thing))))
            thing)))))

(defun %install-node-helpers (name kind graph-name)
  "Install <NAME>-P, LOOKUP-<NAME> and MAKE-<NAME> as functions in
NAME's own package.  Skipped, with a warning naming NAME, when that
package is COMMON-LISP or KEYWORD -- neither tolerates new symbols
(GH #172)."
  (let ((pkg (%schema-symbol-package name)))
    (if (member pkg (list (find-package :common-lisp)
                          (find-package :keyword)))
        (warn "Skipping helper install for ~S: its package ~A is ~
locked (GH #172)." name (package-name pkg))
        (flet ((helper (string fn)
                 (setf (fdefinition
                        (intern (format nil string (symbol-name name))
                                pkg))
                       fn)))
          (helper "~A-P" (lambda (thing) (typep thing name)))
          (helper "LOOKUP-~A" (%make-lookup-closure name kind))
          (helper "MAKE-~A"
                  (%make-constructor-closure name graph-name kind))))
    name))

(defvar *schema-graph-name-registrants* (make-hash-table :test 'equal)
  "GRAPH-NAME -> alist of (TRUENAME . TYPE-NAMES): which loaded file
registered which types under each graph name.  Survives the load-time
(SETF (GETHASH name *SCHEMA-NODE-METADATA*) NIL) clear idiom, which is
exactly what lets %WARN-IF-CROSS-FILE-CLOBBER see that another file's
registrations were discarded (GH #198).")

(define-condition schema-graph-name-cross-file-style-warning
    (style-warning)
  ((graph-name :initarg :graph-name :reader cross-file-graph-name)
   (registering-file :initarg :registering-file
                     :reader cross-file-registering-file)
   (previous-file :initarg :previous-file
                  :reader cross-file-previous-file))
  (:report
   (lambda (c s)
     (format s "Graph name ~S is being claimed by ~A, and the types ~A ~
registered under it earlier are gone -- a load-time clear of the name ~
discarded them.  Two files claiming one graph name erase each other, ~
and the failures surface in the OTHER file, the one that did nothing ~
wrong.  Give each file its own graph name (GH #198)."
             (cross-file-graph-name c)
             (cross-file-registering-file c)
             (cross-file-previous-file c)))))

(defun %warn-if-cross-file-clobber (graph-name type-name)
  "STYLE-WARNING when the file now registering TYPE-NAME under GRAPH-NAME
finds that some OTHER file's registrations there have all vanished --
the two-files-one-graph-name clobber (GH #198).  Silent for same-file
reloads, REPL/runtime definitions (no load truename), and a second file
merely ADDING types while the first file's are still present.  Records
this registration's source file either way.  Accepted false negative:
the check hangs off registration, so a file that only CLEARS and
registers nothing never triggers it."
  (let ((here (or *compile-file-truename* *load-truename*)))
    (when here
      (let ((regs (gethash graph-name *schema-graph-name-registrants*))
            (metas (gethash graph-name *schema-node-metadata*)))
        (dolist (entry regs)
          (destructuring-bind (file . names) entry
            (when (and (not (equal file here))
                       names
                       (notany (lambda (n)
                                 (find n metas :key #'node-type-name))
                               names))
              (warn 'schema-graph-name-cross-file-style-warning
                    :graph-name graph-name
                    :registering-file here :previous-file file)
              ;; Warn once per discarded file, not once per type the
              ;; clobbering file goes on to register.
              (setf regs (remove entry regs)))))
        (let ((mine (assoc here regs :test #'equal)))
          (if mine
              (pushnew type-name (cdr mine))
              (push (cons here (list type-name)) regs)))
        (setf (gethash graph-name *schema-graph-name-registrants*)
              regs)))))

(defun %register-node-type-meta (meta)
  "Put META in *SCHEMA-NODE-METADATA* under its own store, replacing any
entry for the same class IN PLACE.  A class may be registered under more
than one store (#186); only this store's list is touched, and position
still governs UPDATE-SCHEMA's instantiation order (GH #53, #167)."
  (let* ((graph-name (node-type-graph-name meta))
         (metas (gethash graph-name *schema-node-metadata*))
         (pos (position (node-type-name meta) metas
                        :key #'node-type-name)))
    (%warn-if-cross-file-clobber graph-name (node-type-name meta))
    (if pos
        (setf (nth pos metas) meta)
        (setf (gethash graph-name *schema-node-metadata*)
              (append metas (list meta))))
    meta))

(defvar *node-type-provenance* (make-hash-table :test 'eq)
  "TYPE-NAME -> :SOURCE/:RUNTIME, set by %INSTALL-NODE-TYPE.  Consulted by
INSTANTIATE-NODE-TYPE, which re-asserts a manifest row under whatever
*SYSTEM-DIRECTORY* is current every time a store (re)opens with this
type -- a source type defined once at load time, before any store or
system directory existed, otherwise could never appear in a manifest
written later (GH #172, R2).")

(defun %schema-manifest-type-record (meta provenance)
  "The (:TYPE ...) manifest plist for META, tagged with PROVENANCE
(GH #172, R2)."
  (let* ((name (node-type-name meta))
         (kind (node-type-parent-type meta))
         (base (ecase kind (:vertex (find-class 'vertex))
                          (:edge (find-class 'edge)))))
    (list :type name :kind kind
          :parents (mapcar #'class-name
                           (remove base (class-direct-superclasses
                                         (find-class name))))
          :slots (node-type-slots meta)
          :default-store (node-type-graph-name meta)
          :keep-revisions (node-type-keep-revisions meta)
          :provenance provenance
          :time (get-universal-time))))

;; Review round 1, I3: keyed on (NAME . *SYSTEM-DIRECTORY*), not just
;; NAME -- tests (and any image) rebind *SYSTEM-DIRECTORY* per store, and
;; a cache hit against a PRIOR directory must never suppress the real
;; write to a new one (mirrors *EDGE-OCCUPANCY-LOADED-FILE*'s reasoning).
(defvar *schema-manifest-type-cache* (make-hash-table :test 'equal)
  "(NAME . SYSTEM-DIRECTORY) -> the last %SCHEMA-MANIFEST-TYPE-RECORD
plist appended for NAME under that directory, WITH :TIME REMOVED (which
always differs and so must not defeat the comparison).  Lets
INSTANTIATE-NODE-TYPE's re-append skip a redundant write on repeated
opens/redefinitions with an unchanged row (GH #172, review round 1,
I3).")

(defun %schema-manifest-record-sans-time (record)
  (let ((copy (copy-list record)))
    (remf copy :time)
    copy))

;; I-1 (review round 3): the cache above is per-IMAGE, so a fresh image's
;; first call for each name always misses -- without this, INSTANTIATE-
;; NODE-TYPE would re-append every type row on every boot, forever, and
;; DESCRIBE-SCHEMA's :SINCE would list the whole schema after any reopen.
(defvar *schema-manifest-seeded-directories* (make-hash-table :test 'equal)
  "*SYSTEM-DIRECTORY* values whose on-disk rows have already been loaded
into *SCHEMA-MANIFEST-TYPE-CACHE* this image (GH #172, review round 3,
I-1).  One %READ-SCHEMA-MANIFEST per directory suffices: seeding fills
the cache for every name the file already has a row for, so a fresh
image's first write for each name compares against the FILE, not
against an empty cache.")

(defun %seed-schema-manifest-cache ()
  "Populate *SCHEMA-MANIFEST-TYPE-CACHE* from schema-manifest.dat under
*SYSTEM-DIRECTORY*, once per directory per image.  Caller holds
*SCHEMA-MANIFEST-LOCK* (GH #172, review round 3, I-1)."
  (unless (gethash *system-directory* *schema-manifest-seeded-directories*)
    (dolist (record (nth-value 1 (read-schema-manifest *system-directory*)))
      (setf (gethash (cons (getf record :type) *system-directory*)
                     *schema-manifest-type-cache*)
           (%schema-manifest-record-sans-time record)))
    (setf (gethash *system-directory* *schema-manifest-seeded-directories*)
         t)))

(defun %clear-schema-manifest-cache ()
  "Reset the in-image manifest-dedup cache and its seeded-directory set.
Tests use this to simulate a fresh image without restarting SBCL
(GH #172, review round 3, I-1)."
  (with-lock-held (*schema-manifest-lock*)
    (clrhash *schema-manifest-type-cache*)
    (clrhash *schema-manifest-seeded-directories*))
  (values))

(defvar *record-manifest-rows* t
  "NIL suppresses every manifest type-row append.  Bound NIL by
%MATERIALIZE-SCHEMA: the rows it installs came OUT of the manifest, so
re-appending them would add one identical row per type on every boot,
with a fresh :TIME that lies to DESCRIBE-SCHEMA's :SINCE (GH #172,
review round 1, M-1).  ENSURE-NAMESPACE's :RECORD-P is the same rule
for namespace rows.")

(defvar *manifest-silent-types* (make-hash-table :test 'eq)
  "Type names created with :RECORD-P NIL (CREATE-VERTEX-TYPE /
CREATE-EDGE-TYPE, GH #381): no manifest TYPE row at creation and none
when a store later instantiates the type, so a consumer that keeps its
own record leaves no orphan rows.  Consulted at the one append choke
point; cleared when the type is re-created with the default.")

(defun %schema-manifest-append-if-changed (name record)
  "Append RECORD unless it is EQUAL, ignoring :TIME, to the last row
this image wrote for NAME under the current *SYSTEM-DIRECTORY* -- a
reopen storm must not keep growing the manifest (GH #172, review round
1, I3).  The whole check-write-cache sequence runs under
*SCHEMA-MANIFEST-LOCK*, taken ONCE here (calling
%WRITE-SCHEMA-MANIFEST-RECORD directly, not %APPEND-SCHEMA-MANIFEST-
RECORD, which would nest the same non-recursive lock).  The cache is
updated ONLY when the write actually lands: caching before the outcome
is known would let one transient failure (disk full, unwritable
directory) silently drop the row for the rest of the session -- before
this fix, every reopen kept retrying instead (GH #172, review round
2).  *RECORD-MANIFEST-ROWS* NIL skips the append outright (M-1).  A
directory not yet seen this image is seeded from its on-disk rows
first, so a fresh image's first call compares against the FILE, not an
empty cache (review round 3, I-1)."
  (when (and *record-manifest-rows*
             (not (gethash name *manifest-silent-types*)))
    (with-lock-held (*schema-manifest-lock*)
      (%seed-schema-manifest-cache)
      (let* ((key (cons name *system-directory*))
             (sans-time (%schema-manifest-record-sans-time record)))
        (unless (equal sans-time
                       (gethash key *schema-manifest-type-cache*))
          (when (%write-schema-manifest-record record)
            (setf (gethash key *schema-manifest-type-cache*)
                  sans-time)))))))

(defvar *node-type-definition-hooks* '()
  "Functions of one argument, a just-defined node type's NAME, run by
%INSTALL-NODE-TYPE after the class is finalized and before its helpers
are installed.  A schema lint that must see every later definition
registers here (disjointness.lisp, GH #157) rather than being forward-
referenced from this file.  A hook that signals refuses the definition.")

(defun %install-node-type (meta)
  "Everything DEF-NODE-TYPE's expansion does except the DEFCLASS: warn on
cross-store divergence, finalize the class, install the generated
helpers and (for edges) the Prolog functors, register META, and
instantiate it into its default store if that store is open.  The class
named by META must already exist.  Returns META (GH #172)."
  (let* ((name (node-type-name meta))
         (kind (node-type-parent-type meta)))
    (%warn-if-divergent-across-stores meta)
    ;; FIXME: why is this necessary when inheriting from another node
    ;; subclass?
    (finalize-inheritance (find-class name))
    (dolist (hook *node-type-definition-hooks*)
      (funcall hook name))
    (%install-node-helpers name kind (node-type-graph-name meta))
    (when (eq kind :edge)
      (%install-edge-functors name))
    (%register-node-type-meta meta)
    (setf (gethash name *node-type-provenance*) *schema-provenance*)
    ;; R2: the manifest describes the WHOLE schema, source and runtime
    ;; alike -- both paths funnel through here.  A type whose default
    ;; store is not open (or NIL, R4) still gets this one row; see
    ;; INSTANTIATE-NODE-TYPE for the re-assertion on store open.
    (%schema-manifest-append-if-changed
     name (%schema-manifest-type-record meta *schema-provenance*))
    (let ((graph (lookup-graph (node-type-graph-name meta))))
      (when graph
        (instantiate-node-type meta graph)))
    meta))

(defmacro def-node-type (name parent-types slot-specs graph-name
                         &key keep-revisions)
  "Define a persistent node type NAME whose default store is GRAPH-NAME.  This
is the machinery behind DEF-VERTEX and DEF-EDGE; you normally use those
instead.  NAME's package comes from the ambient *PACKAGE* at macroexpansion
time, not from this form -- namespace and default store are independent axes
(GH #167); the generated helpers and functors are interned in NAME's own
package (GH #172).

PARENT-TYPES is the superclass list, ending in VERTEX or EDGE.  Single
inheritance is the convention; the macro enforces neither, and DEFCLASS
accepts several -- a DEF-DISJOINT declaration is what forbids a class
under two of a set (GH #157).
SLOT-SPECS are CLOS-style slot definitions (a bare symbol, or (name :type ...)
etc.); an :accessor and :initarg are supplied automatically when omitted.

Expands to a (defclass ... (:metaclass node-class)) plus generated helpers:
MAKE-<NAME> (constructor), LOOKUP-<NAME> (id -> node, skipping deleted unless
:include-deleted-p), and <NAME>-P (predicate).  For edges it also defines the
Prolog functors <NAME>/2 and <NAME>/3.  The type metadata is registered under
GRAPH-NAME and instantiated into that store if it is already open, so a type
may be defined before or after its default store is created.  MAKE-<NAME>
places a new node in GRAPH-NAME when :GRAPH is omitted (open, or else
DEFAULT-STORE-NOT-OPEN-ERROR); an explicit :GRAPH always overrides the
default and adopts the type into that store lazily on first write if it is
not already known there (GH #167, R1/R3)."
  (let ((specs (%normalize-slot-specs slot-specs))
        (kind (intern (symbol-name (last1 parent-types)) :keyword)))
    `(progn
       ;; No cross-graph uniqueness check: type-ids are system-wide as of
       ;; #186, so one class may be instantiated in more than one store.
       ;; Divergent slot sets across stores warn instead (GH #196).
       (defclass ,name (,@parent-types)
         (,@specs)
         (:metaclass node-class))
       ;; Everything else -- helpers, edge functors, registration,
       ;; instantiation -- is the shared path the runtime schema builder
       ;; uses too (GH #172, R1).
       (%install-node-type
        (make-node-type
         :name ',name
         :parent-type ',kind
         :graph-name ',graph-name
         :slots ',specs
         :package (package-name *package*)
         :constructor ',(intern (format nil "MAKE-~A" (symbol-name name))
                                (%schema-symbol-package name))
         :keep-revisions ,keep-revisions)))))

(defmacro def-vertex (name parent-types slot-specs graph-name &key keep-revisions)
  "Define a vertex (node) type NAME whose default store is GRAPH-NAME.

PARENT-TYPES is a list of other vertex types to inherit from (often empty;
single inheritance is the convention, not enforced -- see DEF-NODE-TYPE);
VERTEX is appended automatically.  SLOT-SPECS are CLOS-style typed slots.
Generates MAKE-NAME / LOOKUP-NAME / NAME-P and slot accessors.  Example:
  (def-vertex user () ((username :type string)) :social-app)
MAKE-NAME places a new vertex in GRAPH-NAME when :GRAPH is omitted (it must
be open), or in an explicit :GRAPH, adopting the type there lazily on first
write (GH #167).  :KEEP-REVISIONS N overrides, for this type, how many prior
MVCC versions the reaper retains (NIL = inherit the graph default).
See DEF-NODE-TYPE for full details and DEF-EDGE for relationships."
  `(def-node-type ,name (,@parent-types vertex) ,slot-specs ,graph-name
     :keep-revisions ,keep-revisions))

(defmacro def-edge (name parent-types slot-specs graph-name &key keep-revisions)
  "Define an edge (relationship) type NAME whose default store is GRAPH-NAME.

Like DEF-VERTEX but the type inherits from EDGE, so its constructor also takes
:FROM, :TO and :WEIGHT.  Generates MAKE-NAME / LOOKUP-NAME / NAME-P, slot
accessors, and the Prolog query functors NAME/2 and NAME/3.  An edge is
placed by its own class default exactly like a vertex, independent of which
store its endpoints live in (GH #167).  :KEEP-REVISIONS N overrides this
type's retained-version count (NIL = inherit the graph default).
Example:
  (def-edge follows () () :social-app)
  ... (make-follows :from alice :to bob)"
  `(def-node-type ,name (,@parent-types edge) ,slot-specs ,graph-name
     :keep-revisions ,keep-revisions))

(defmethod node-type-diff ((meta1 node-type) (meta2 node-type))
  (let ((new-slots (set-difference (node-type-slots meta2)
                                   (node-type-slots meta1)
                                   :test 'equalp))
        (removed-slots (set-difference (node-type-slots meta1)
                                       (node-type-slots meta2)
                                       :test 'equalp)))
    (values (or new-slots removed-slots
                ;; A changed :keep-revisions also counts as a redefinition.
                (not (eql (node-type-keep-revisions meta1)
                          (node-type-keep-revisions meta2))))
            new-slots removed-slots)))

(define-condition schema-classes-not-loaded (error)
  ((graph-name :initarg :graph-name :reader scnl-graph-name)
   (location   :initarg :location   :reader scnl-location)
   (missing    :initarg :missing    :reader scnl-missing))
  (:report
   (lambda (c s)
     (format s "Cannot open graph ~S at ~A: ~D node type~:P in its ~
                schema.dat have no CLOS class in this image:~{ ~S~}.  ~
                schema.dat persists type METADATA (ids, names, slots) ~
                for type-id stability -- never classes -- so the ~
                schema's DEF-VERTEX / DEF-EDGE forms must be loaded ~
                BEFORE OPEN-GRAPH.  Nothing is corrupt and no recovery ~
                is needed (GH #144)."
             (scnl-graph-name c) (scnl-location c)
             (length (scnl-missing c)) (scnl-missing c)))))

(defun %check-schema-classes-loaded (graph)
  "Signal SCHEMA-CLASSES-NOT-LOADED naming EVERY restored node type with
no CLOS class, rather than letting the open die later with a bare
CLASS-NOT-FOUND-ERROR from GC-HEAP's node sweep -- an error that never
mentions the schema, from a store that was never corrupt (GH #144).
Runs on the reopen path only, after the schema.dat restore and before
.dirty is written, so a failed open strands nothing."
  (let ((missing (remove-if (lambda (name) (find-class name nil))
                            (mapcar #'first
                                    (%store-schema-claims
                                     (schema graph))))))
    (when missing
      (error 'schema-classes-not-loaded
             :graph-name (graph-name graph)
             :location (location graph)
             :missing missing))))

(defun %store-schema-claims (schema)
  "(values CLAIMS HIGHEST) for SCHEMA's persisted type table.

CLAIMS is (SYMBOL PARENT ID) for every type the store answers to BY NAME.
STALE is the same shape for every id the table OCCUPIES that its own name
lookup no longer returns: a store's history can leave old metadata behind,
and nodes on disk still carry that id (spec §10.1).  The first says what must
agree with the registry; the second says which ids must stay out of the
registry's reach.

The sub-tables are double-keyed (id -> meta, symbol -> id); schemas written
before GH #190 may also carry stale keyword aliases, which the key
discrimination below skips."
  (let ((claims nil)
        (stale nil))
    (dolist (parent '(:vertex :edge) (values (nreverse claims)
                                             (nreverse stale)))
      (let ((sub (gethash parent (schema-type-table schema)))
            (occupied nil))
        (when sub
          (maphash
           (lambda (key value)
             (cond ((and (integerp key) (node-type-p value))
                    (push (cons key (node-type-name value)) occupied))
                   ((and (symbolp key) (not (keywordp key))
                         (integerp value))
                    (push (list key parent value) claims))))
           sub)
          ;; An occupied id the NAME lookup no longer returns is stale: the
          ;; metadata is unreachable but node heads still carry the id.
          (dolist (cell occupied)
            (unless (eql (car cell) (gethash (cdr cell) sub))
              (push (list (cdr cell) parent (car cell)) stale))))))))

(defun %reconcile-claims (registry claims stale location)
  "Adopt or refuse, under REGISTRY's append lock.  See
RECONCILE-SCHEMA-WITH-REGISTRY for the policy; this is the half that writes."
  (let ((tables (list (cons :vertex (registry-ids-table registry :vertex))
                      (cons :edge   (registry-ids-table registry :edge)))))
    (dolist (claim claims)
      (destructuring-bind (symbol parent id) claim
        (let ((known (registry-id-for registry symbol parent))
              (holder (gethash id (cdr (assoc parent tables)))))
          (cond ((and known (eql known id)))    ; already agreed
                (known
                 (error 'store-registry-conflict
                        :reason :name-at-two-ids :location location
                        :type-name symbol :parent parent
                        :store-id id :registry-id known))
                ((and holder (not (eq holder symbol)))
                 (error 'store-registry-conflict
                        :reason :id-at-two-names :location location
                        :type-name symbol :parent parent
                        :store-id id :holder holder))
                (t
                 (%registry-adopt registry symbol parent id)
                 (setf (gethash id (cdr (assoc parent tables))) symbol))))))
    ;; Stale ids: metadata the name lookup no longer reaches, but node heads
    ;; still do.  One ABOVE the registry's high-water mark is next in line to
    ;; be handed to another type and there is no honest way to reserve it --
    ;; the registry records symbols, not holes -- so refuse.
    ;;
    ;; One at or below the mark is TOLERATED, and that is a policy choice
    ;; about already-orphaned metadata rather than a proof of safety:
    ;; %REGISTRY-ASSIGN never reaches it, but %REGISTRY-ADOPT takes an
    ;; arbitrary id and this very function calls it, so a later adopt still
    ;; can (GH #202).  Such a store owes a renumbering (§10.1); say so.
    (dolist (entry stale)
      (destructuring-bind (symbol parent id) entry
        (if (> id (registry-highest-id registry parent))
            (error 'store-registry-conflict
                   :reason :stale-id :location location
                   :type-name symbol :parent parent :store-id id)
            (log:warn "~A holds ~(~A~) type ~S at id ~D as well as ~D; ~
nodes at the older id are only carried across by a renumbering migration ~
(:RENUMBER-P T, spec §10.1, GH #186)."
                      location parent symbol id
                      (registry-id-for registry symbol parent)))))))

(defmacro with-schema-frozen (() &body body)
  "Run BODY with schema replay AND type-id reconciliation suppressed, so a
store opens exactly as it stands on disk.

This is how you READ a store the registry does not agree with -- a class
census, a backup, the before-and-after of an adoption run.  An ordinary open
refuses such a store, and correctly: it has to be renumbered before this
system may keep writing through it (GH #186, spec §10.1).

Two things a frozen open does not do: it does not teach the store types
declared since it was closed, and it does not check its ids against the
registry.  Writes made through it therefore go out under the STORE's ids,
which is what a legacy store wants and what a store you intend to keep in
this system must not have."
  `(let ((*schema-update-suppressed* t))
     ,@body))

(defun reconcile-schema-with-registry (graph)
  "Make GRAPH's persisted type-ids and the image registry agree, or refuse.

The invariant every other part of #186 assumes and none of them establishes:
a type-id in a store's schema means what the registry says it means.
INSTANTIATE-NODE-TYPE keeps a persisted id without telling the registry, and
mints a new one from a counter that has never seen that store's ids, so
without this an ordinary upgrade -- open an existing store under a fresh
system directory, then ship one more DEF-VERTEX -- mints an id the store
already uses and UPDATE-NODE-TYPE overwrites it.  It also makes the peer type
table honest: the table is the registry and the wire carries store ids.

Per type the store names:
  - the registry does not know the symbol, and nothing else holds its id:
    ADOPT the store's id.  Adopting records what is already on disk; it is
    not recomputation, so D14 stands, and it is the single-store case of
    REGISTRY-SEED-FROM-STORES;
  - the registry gives the symbol a DIFFERENT id, or gives that id to another
    symbol: refuse, naming both sides.  Reconciling here would mean rewriting
    every node of the losing type because a store was opened.

Adoption raises the registry's counters past every id it takes, so a later
mint cannot collide.  Runs before UPDATE-SCHEMA instantiates anything, which
is the only point at which that ordering is guaranteed."
  (let ((registry (ensure-type-registry)))
    (multiple-value-bind (claims stale) (%store-schema-claims (schema graph))
      ;; Read-only pass first: agreement is the overwhelmingly common case and
      ;; the append flock is system-wide, so taking it on every open would
      ;; serialise every store's open against every other's.  A store with
      ;; ANY orphaned id does take it on every open, to reclassify and warn
      ;; under the post-adoption mark; such a store owes a renumbering and is
      ;; rare (§10.1).
      (when (or (some (lambda (claim)
                        (destructuring-bind (symbol parent id) claim
                          (not (eql id (registry-id-for registry symbol
                                                        parent)))))
                      claims)
                stale)
        (with-registry-append-lock (registry)
          ;; Re-derived under the lock: WITH-REGISTRY-APPEND-LOCK re-reads the
          ;; file, so the decisions above are hints, not conclusions.
          (%reconcile-claims registry claims stale
                             (ignore-errors (location graph))))))))

(defmethod instantiate-node-type :around ((meta node-type) (graph graph))
  ;; It writes schema.dat, under the schema's lock: the gate comes
  ;; first (store-gate.lisp, GH #10119).
  (with-store-gate (graph) (call-next-method)))

(defmethod instantiate-node-type ((meta node-type) (graph graph))
  ;; R4 (GH #167): edge classes maintain a store-occupancy hint at the
  ;; moment they are instantiated into a store -- covers both the
  ;; declared-store path and lazy cross-store adoption, since both flow
  ;; through here.  Re-instantiation at UPDATE-SCHEMA/reopen is a no-op:
  ;; %NOTE-EDGE-OCCUPANCY only appends when the (name, store) pair is new.
  (when (eq (node-type-parent-type meta) :edge)
    (%note-edge-occupancy (node-type-name meta) (graph-name graph)))
  ;; R2 (GH #172): a store's own graph-open re-asserts its schema rows
  ;; into whatever *SYSTEM-DIRECTORY* is current -- the only way a type
  ;; defined once, before any system directory existed, still shows up
  ;; in a manifest read later.  Sourced from the REGISTERED meta for
  ;; META's own declared store, not META itself: a #186 cross-store
  ;; adoption or a stale on-disk read can hand this method a META that
  ;; was never %REGISTER-NODE-TYPE-META'd under its claimed store, and
  ;; that stray must never overwrite the canonical row a #196-divergent
  ;; variant elsewhere would otherwise clobber it with (review round 1,
  ;; I3).  %SCHEMA-MANIFEST-APPEND-IF-CHANGED then skips the write
  ;; entirely when it would be a no-op, so a reopen storm does not keep
  ;; growing the manifest.
  (let* ((name (node-type-name meta))
         (registered (or (%find-registered-node-type
                          name (node-type-parent-type meta)
                          (node-type-graph-name meta))
                         meta)))
    (%schema-manifest-append-if-changed
     name
     (%schema-manifest-type-record
      registered (or (gethash name *node-type-provenance*) :source))))
  (with-recursive-lock-held ((schema-lock (schema graph)))
    (let ((cl (find-class (node-type-name meta) nil)))
      ;; Drop EVERY memoized CLASS-SLOTS-derived answer for this class and its
      ;; subclasses, not just the geometry one for this class: re-instantiating a
      ;; node type is a schema mutation, and a subclass's effective slots change
      ;; with its superclass.  (FINALIZE-INHERITANCE :AFTER normally covers this;
      ;; this keeps the guarantee on any path that reaches here without it.)
      (when (typep cl 'node-class) (%invalidate-node-class-caches cl)))
    ;; Check if this type exists and if it differs from old spec
    (log:debug "Looking up ~A: ~A ~A" meta (node-type-name meta) (node-type-parent-type meta))
    ;; :GRAPH GRAPH, not the ambient *GRAPH*: this branch decides whether the
    ;; type is new TO THIS STORE, and since #186 that decides whether it takes
    ;; the store's existing id or asks the registry for one.  *GRAPH* is bound
    ;; to GRAPH on the open/create paths but is NIL (or another store) when a
    ;; DEF-VERTEX is evaluated at runtime against an already-open graph.
    (let ((old-meta (lookup-node-type-by-name (node-type-name meta)
                                              (node-type-parent-type meta)
                                              :graph graph)))
      (if (node-type-p old-meta)
          (multiple-value-bind (changes-p new-slots removed-slots)
              (node-type-diff old-meta meta)
            (setf (node-type-id meta) (node-type-id old-meta))
            (if changes-p
                (progn
                  ;; FIXME: what to do with slot changes-p
                  (log:debug "REMOVED SLOTS FOR ~S:~% ~S"
                             (node-type-name meta) removed-slots)
                  (log:debug "NEW SLOTS FOR ~S:~% ~S"
                             (node-type-name meta) new-slots)
                  (update-node-type meta graph))
                old-meta))
          ;; Else new TO THIS STORE: the id comes from the system-wide
          ;; registry, keyed on the type's NAME (GH #186).  Assigned here and
          ;; not in UPDATE-NODE-TYPE because only this branch knows the store
          ;; has no id of its own yet -- the redefinition branch above must
          ;; keep the one already written into every node of that type.
          ;; Unconditional, not guarded on (NULL (NODE-TYPE-ID META)):
          ;; *SCHEMA-NODE-METADATA* holds one META per graph-name, and it
          ;; outlives the store, so a second, fresh store opened under that
          ;; name would find the first store's id still on it and adopt it
          ;; instead of asking the registry.
          (progn
            (setf (gethash (node-type-name meta)
                           (schema-class-locks (schema graph)))
                  (make-rw-lock))
            (setf (node-type-id meta)
                  (assign-type-id (node-type-name meta)
                                  (node-type-parent-type meta)))
            (update-node-type meta graph))))))


(defmethod update-schema ((graph-name symbol))
  (let ((graph (lookup-graph graph-name)))
    (if graph
        (update-schema graph)
        (error "Cannot update schema for graph ~A: graph not open!" graph-name))))

(defmethod update-schema :around ((graph graph))
  ;; As INSTANTIATE-NODE-TYPE: the gate, then the schema's lock.
  (with-store-gate (graph) (call-next-method)))

(defmethod update-schema ((graph graph))
  ;; *SCHEMA-UPDATE-SUPPRESSED* is bound by MIGRATE-GRAPH, which installs by
  ;; hand the schema each of its two opens is to have, and by
  ;; WITH-SCHEMA-FROZEN (GH #186).  Minting registry ids here for a schema
  ;; discarded on the next form is how the registry ends up holding ids no
  ;; store uses; adopting a contradicted store's would be the same mistake
  ;; the other way.
  (if *schema-update-suppressed*
      ;; Remember it: START-REPLICATION refuses a graph whose ids were never
      ;; checked, because the wire carries them (see CHECK-REPLICABLE).
      (setf (schema-frozen-p graph) t)
      (progn
        ;; BEFORE the replay, not after: the replay is what mints, and a
        ;; mint is only safe once the registry knows every id this store
        ;; occupies (#186).
        (reconcile-schema-with-registry graph)
        (with-recursive-lock-held ((schema-lock (schema graph)))
          (let ((node-metadata (gethash (graph-name graph)
                                        *schema-node-metadata*)))
            ;; The list is maintained oldest-first (GH #53); apply in order.
            (dolist (meta node-metadata)
              (instantiate-node-type meta graph)))
          (save-schema (schema graph) graph)))))
