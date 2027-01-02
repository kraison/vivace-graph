;; ASDF package description for graph-db              -*- Lisp -*-

(defpackage :graph-db-system (:use :cl :asdf))
(in-package :graph-db-system)

;; Hunchentoot loads OpenSSL unless told not to, and Windows has none.  A
;; program that wants TLS from Hunchentoot loads it before this file
;; (docs/windows.md, #10003).
#+win32
(unless (find-package :hunchentoot)
  (pushnew :hunchentoot-no-ssl *features*))

;; CORE: the embeddable engine -- storage (mmap), graph, spatial index, prolog
;; query, transactions, on-disk WAL/backup.  NO HTTP server and NO network
;; replication transport, so it drops :hunchentoot :ningle :clack :usocket.
;; This is the target for the offline Android field app (cross-compiled under
;; ECL); the app calls in-process, not over HTTP.  The full :graph-db system
;; below is core + graph-db/replication + graph-db/query + rest.lisp, and
;; stays behaviour-identical for existing consumers.
(defsystem graph-db/core
  :name "VivaceGraph (embeddable core)"
  :maintainer "Kevin Raison"
  :author "Kevin Raison <last name @ chatsubo dot net>"
  :license "MIT with an X11-style advertising clause; see LICENSE"
  :version "5.3.1"
  :depends-on (:bordeaux-threads
               :alexandria
               :iterate
               :cffi
               :cl-ppcre
               :uuid
               :split-sequence
               #+sbcl :sb-concurrency
               #+(or ccl lispworks) :closer-mop
               :cl-store
               ;; No :cl-fad: directory listing and walking is UIOP's, which
               ;; ships with ASDF (GH #461).
               :local-time
               :ieee-floats
               ;; No :cl-json: no core file reads or writes JSON; graph-db/query
               ;; and graph-db declare it where they use it (GH #462).
               ;; log4cl's compile-time machinery breaks ECL cross-compilation;
               ;; the Android core build sets :graph-db-stub-log and uses the
               ;; no-op log-stub instead.  Desktop/SBCL keeps real log4cl.
               #-graph-db-stub-log :log4cl
               :md5)
  :components (;;(:file "uuid")
               #+graph-db-stub-log (:file "log-stub")
               (:file "package" #+graph-db-stub-log :depends-on #+graph-db-stub-log ("log-stub"))
               (:file "cl-store-ecl" :depends-on ("package"))
               (:file "globals" :depends-on ("package"))
               (:file "conditions" :depends-on ("package"))
               ;; the operating system's calls: win32.lisp on Windows
               (:file "posix" #+win32 :pathname #+win32 "win32"
                :depends-on ("globals"))
               ;; "posix" for %POSIX-GETTIMEOFDAY, the portable fallback arm of
               ;; GETTIMEOFDAY (GH #100).
               (:file "utilities" :depends-on ("globals" "posix"))
               ;; What a checkpoint holds, and its flush (GH #10118).
               (:file "store-flush" :depends-on ("utilities"))
               ;; What a checkpoint closes (GH #10119).
               (:file "store-gate"
                :depends-on ("utilities" "conditions" "store-flush"))
               (:file "tried-lock" :depends-on ("utilities")) ; GH #10056
               (:file "crc32c" :depends-on ("utilities")) ; GH #10077
               (:file "queue" :depends-on ("utilities"))
               (:file "mailbox" :depends-on ("queue"))
               #+(or sbcl lispworks ecl) (:file "rw-lock" :depends-on ("queue"))
               #+win32 (:file "win32-map" :depends-on ("posix"))
               #+(or sbcl lispworks ecl)
               (:file "mmap" :depends-on ("rw-lock" "posix" "store-gate"
                                          #+win32 "win32-map"))
               #-(or sbcl lispworks ecl)
               (:file "mmap" :depends-on ("queue" "posix" "store-gate"))
               (:file "pcons" :depends-on ("mmap"))
               (:file "node-id" :depends-on ("package" "globals" "posix"))
               (:file "buffer-pool" :depends-on ("pcons" "node-id"))
               (:file "serialize" :depends-on ("conditions" "buffer-pool" "cl-store-ecl"))
               ;; Shared print/read control-set macros for every line-
               ;; oriented sidecar file below (GH #226).  Only needs
               ;; "package"; placed just before its first user.
               (:file "sidecar-io" :depends-on ("package"))
               ;; The image-level epoch clock (GH #168).  No graph dependency,
               ;; so it loads early and tests without one.
               (:file "system-clock" :depends-on ("serialize" "utilities" "sidecar-io"))
               ;; The image-level type-id registry (GH #186).  Same shape as
               ;; system-clock: no graph dependency, loads early.
               (:file "type-registry" :depends-on ("serialize" "utilities" "sidecar-io"))
               ;; The image-level store-id registry (GH #169).  Same shape
               ;; as type-registry; graph-class references +MAX-STORE-TAG+.
               (:file "store-registry" :depends-on ("type-registry"))
               ;; The edge store-occupancy sidecar (GH #167, spec R4):
               ;; registry-adjacent, no graph dependency of its own.
               (:file "type-occupancy" :depends-on ("type-registry"))
               (:file "geometry" :depends-on ("serialize"))
               (:file "geometry-ops" :depends-on ("geometry"))
               (:file "geohash" :depends-on ("package"))
               (:file "linear-hash" :depends-on ("serialize"))
               (:file "allocator" :depends-on ("serialize"))
               (:file "segment" :depends-on ("allocator" "mmap"))
               (:file "graph-class" :depends-on ("globals" "store-registry"))
               (:file "cursors" :depends-on ("package"))
               (:file "skip-list" :depends-on ("allocator" "linear-hash"))
               (:file "skip-list-cursors" :depends-on ("skip-list" "cursors"))
               (:file "mem-skip-list" :depends-on ("skip-list-cursors"))
               ;; EXPERIMENTAL third ordered-map backend: an mmap-backed B+ tree
               ;; (locality-oriented alternative to the skip list; see
               ;; docs/next-work-handoff.md).  Reuses skip-list-cursors' SKIP-NODE
               ;; struct + cursor protocol; lives in the same heap as the skip list.
               (:file "bplus-tree" :depends-on ("skip-list-cursors" "allocator"))
               (:file "spatial-index" :depends-on ("skip-list-cursors" "geometry" "geohash" "geometry-ops"))
               (:file "index-list" :depends-on ("linear-hash" "allocator"))
               (:file "ve-index" :depends-on ("skip-list-cursors" "index-list" "graph-class"))
               (:file "vev-index" :depends-on ("index-list" "graph-class"))
               (:file "type-index" :depends-on ("vev-index"))
               (:file "graph" :depends-on
                      ("ve-index" "vev-index" "type-index" "linear-hash" "allocator"
                       "spatial-index" "posix"))
               (:file "stats" :depends-on ("graph"))
               ;; "type-registry" for ASSIGN-TYPE-ID / ENSURE-TYPE-REGISTRY
               ;; (#186); it only built before because that component happens
               ;; to precede this one in the list.
               (:file "schema" :depends-on ("stats" "type-registry" "type-occupancy"))
               ;; ENSURE-NAMESPACE / CREATE-VERTEX-TYPE / CREATE-EDGE-TYPE
               ;; (GH #172, R4): the runtime twins of DEF-VERTEX/DEF-EDGE.
               (:file "runtime-schema" :depends-on ("schema"))
               ;; DESCRIBE-SCHEMA / EXPORT-SCHEMA-SOURCE (GH #172, R6):
               ;; read-only visibility tooling over the manifest+metas.
               (:file "schema-tools" :depends-on ("runtime-schema"))
               ;; Reads a store's schema.dat and heap header, so it cannot
               ;; live in "type-registry" -- "schema" depends on THAT (#186).
               (:file "type-seeding"
                :depends-on ("schema" "allocator" "mmap"))
               (:file "node-class" :depends-on ("schema"))
               (:file "views" :depends-on ("node-class"))
               (:file "primitive-node" :depends-on ("views"))
               (:file "vertex" :depends-on ("primitive-node"))
               (:file "edge" :depends-on ("vertex"))
               (:file "gc" :depends-on ("edge" "vertex" "views"))
               ;; GH #10077
               (:file "commit-log" :depends-on ("serialize" "crc32c" "posix"))
               (:file "transactions" :depends-on ("graph-class" "type-index" "vev-index" "ve-index" "edge" "vertex" "gc" "spatial-index" "posix" "system-clock" "commit-log"))
               (:file "tx-overlay" :depends-on ("transactions")) ; GH #408
               ;; A whole copy of a store's files (GH #10119).
               (:file "checkpoint"
                :depends-on ("transactions" "store-gate" "store-flush"))
               ;; The restore from one at an open (GH #10120).
               (:file "store-restore" :depends-on ("checkpoint"))
               ;; GH #10043: a commit's changes to the views.
               (:file "view-plan" :depends-on ("views" "transactions"))
               (:file "transaction-restore" :depends-on ("transactions"))
               (:file "transaction-log-streaming" :depends-on ("transactions"))
               ;; Shadow generations (GH #170): quiesce/copy/reopen a store
               ;; (GRAPH) under a leased epoch range (TRANSACTIONS).  Placed
               ;; just before BACKUP, which it does not depend on -- it needs
               ;; only the graph and transaction layers.
               (:file "shadow-store" :depends-on ("graph" "transactions"))
               (:file "system-restore" :depends-on ("shadow-store"))
               (:file "backup" :depends-on ("edge" "type-seeding"))
               (:file "replication" :depends-on ("backup"))
               (:file "txn-log" :depends-on ("replication"))
               (:file "functor" :depends-on ("vertex" "edge" "views" "schema"))
               (:file "prologc" :depends-on ("functor"))
               (:file "prolog-tabling" :depends-on ("prologc"))
               (:file "prolog-functors" :depends-on ("prologc" "geometry" "geometry-ops"))
               (:file "prolog-graph-predicates"
                :depends-on ("prolog-functors" "prolog-tabling"))
               (:file "spatial-query" :depends-on ("prolog-functors" "transactions" "spatial-index" "geometry-ops"))
               (:file "interface" :depends-on
                      ("schema" "edge" "vertex" "views" "transactions"
                       "tx-overlay"))
               (:file "traverse" :depends-on ("interface"))
               (:file "memory-graph" :depends-on ("traverse" "transactions" "graph" "mem-skip-list"))
               (:file "unique-constraint" :depends-on ("traverse" "transactions" "graph" "memory-graph" "node-class" "schema"))
               (:file "index" :depends-on ("unique-constraint" "spatial-query" "interface"))
               ;; explain-goals: the static account of a goal list (GH #124)
               (:file "prolog-explain" :depends-on ("index"))
               ;; Counting index (GH #361): its own registry and graph
               ;; slot, parallel to DEF-INDEX's.
               (:file "count-index" :depends-on ("index"))
               (:file "count-journal" :depends-on ("count-index"))
               ;; GH #10043.
               (:file "write-plan" :depends-on ("count-journal" "view-plan"))
               ;; Declarative value constraints (GH #149).  After INDEX for
               ;; %SPEC-IDENTITY; no index of its own to build.
               (:file "value-constraint" :depends-on ("index"))
               ;; Cardinality constraints (GH #155): counts through the
               ;; commit view value-constraint.lisp defines.
               (:file "cardinality" :depends-on ("value-constraint"))
               ;; Domain and range (GH #156): the other endpoint, through
               ;; the commit view.
               (:file "domain-range" :depends-on ("value-constraint"))
               ;; GH #301: validate without committing; needs every
               ;; family's collectors loaded.
               (:file "evaluator" :depends-on ("cardinality"
                                               "domain-range"))
               ;; Disjointness over vertex types (GH #157, 4a): a schema
               ;; lint, hooked into %INSTALL-NODE-TYPE.
               (:file "disjointness" :depends-on ("schema" "index"))
               ;; The per-(owner . slot) spatial index registry.  Loaded LAST so it
               ;; can see the MOP helpers (node-class), the graph, the memory-graph
               ;; backend and the ordered-index factory; TRANSACTIONS.LISP,
               ;; GRAPH.LISP and SPATIAL-QUERY.LISP reach it through DECLAIM FTYPE
               ;; forward declarations.
               (:file "spatial-registry" :depends-on ("index"))
               (:file "store-migration" :depends-on ("index"))))

;; REPLICATION: core + the usocket network transport, but NO HTTP server.  This is
;; the master/slave + hub/peer replication layer -- transaction-streaming (usocket
;; framing + master/slave packet primitives), peer-merge (the pure per-field Branch B
;; conflict resolver), peer-disclosure (what a hub sent each device), and
;; peer-streaming (hub/device pull+push transport).  It drops
;; :hunchentoot :ningle :clack, so it is loadable under ECL and is the target for the
;; offline Android field device (which must replicate but cannot run the HTTP stack).
;; graph-db/core has already compiled+loaded all engine files, so these need no
;; intra-file :depends-on -- the system-level dependency guarantees order.
(defsystem graph-db/replication
  :name "VivaceGraph (replication transport)"
  :maintainer "Kevin Raison"
  :author "Kevin Raison <last name @ chatsubo dot net>"
  :version "5.3.1"
  :depends-on (:graph-db/core
               :usocket)
  :serial t
  :components ((:file "transaction-streaming")
               ;; peer replication Branch B: the pure per-field conflict resolver
               ;; (loaded before the transport that will call it).
               (:file "peer-merge")
               ;; what a hub has sent each device, and has to purge (GH #569).
               (:file "peer-disclosure")
               ;; peer replication transport (hub/device pull); needs usocket and
               ;; the master/slave packet primitives in transaction-streaming.
               (:file "peer-streaming")))

;; The web-free query subsystem (GH #322): the JSON pattern DSL and,
;; from Task 2 on, the free-text Prolog guard.  Depends on core only so
;; a consumer that wants a bounded query tool never loads a web stack.
(defsystem graph-db/query
  :name "VivaceGraph guarded query"
  :description "The JSON pattern DSL and the free-text Prolog guard,
web-free.  docs/guarded-query.md; GH #322."
  :maintainer "Kevin Raison"
  :author "Kevin Raison <last name @ chatsubo dot net>"
  :version "5.3.1"
  :depends-on (:graph-db/core
               :cl-json)
  :pathname "query/"
  :serial t
  :components ((:file "package")
               (:file "compiled-cache")
               (:file "dsl")
               (:file "guard"))
  :in-order-to ((test-op (test-op :graph-db/query-test))))

(defsystem graph-db/query-test
  :name "VivaceGraph guarded-query test suite"
  :description "FiveAM tests driving GRAPH-DB.QUERY:RUN-GUARDED-PROLOG
directly, web-free (GH #322)."
  :maintainer "Kevin Raison"
  :author "Kevin Raison <last name @ chatsubo dot net>"
  :version "5.3.1"
  :depends-on (:graph-db/query :graph-db/test-scratch :fiveam)
  :pathname "tests/query/"
  :serial t
  :components ((:file "package") (:file "suite") (:file "guard-tests")
               (:file "compiled-cache-tests"))
  :perform (test-op (op c)
             (unless (uiop:symbol-call :graph-db/query-test
                                       :run-query-tests)
               (error "graph-db query tests failed."))))

;; Rules as versioned producers (GH #304): S1 makes claims Prolog facts.
(defsystem graph-db/rules
  :name "VivaceGraph rules"
  :description "Claims as Prolog facts, and rules as versioned producers.
docs/rules.md; GH #304."
  :maintainer "Kevin Raison"
  :author "Kevin Raison <last name @ chatsubo dot net>"
  :version "5.3.1"
  :depends-on (:graph-db/spacetime :graph-db/query)
  :pathname "rules/"
  :serial t
  :components ((:file "package") (:file "facts") (:file "schema")
               (:file "things")          ; GH #649
               (:file "compile") (:file "run") (:file "delta")
               (:file "forward") (:file "thresholds")
               (:file "productions") (:file "standing")
               (:file "sequenced")
               (:file "migrate"))           ; GH #636
  :in-order-to ((test-op (test-op :graph-db/rules-test))))

(defsystem graph-db/rules-test
  :name "VivaceGraph rules test suite"
  :description "FiveAM tests for claims as Prolog facts (GH #330)."
  :depends-on (:graph-db/rules :graph-db/test-scratch :fiveam)
  :pathname "tests/rules/"
  :serial t
  :components ((:file "package") (:file "suite") (:file "facts-tests")
               (:file "schema-tests") (:file "compile-tests")
               (:file "run-tests") (:file "fixpoint-tests")
               (:file "scope-tests") (:file "forward-tests")
               (:file "explain-tests") (:file "touched-tests")
               (:file "validity-tests") ; GH #499
               (:file "stated-period-tests")
               (:file "union-tests")
               (:file "valid-now-tests")
               (:file "sequenced-tests")
               (:file "blocker-tests")
               (:file "text-tests")      ; GH #531
               (:file "link-tests")      ; GH #630
               (:file "producer-edge-tests") ; GH #646
               (:file "derivation-edge-tests") ; GH #636
               (:file "things-tests")    ; GH #649
               (:file "cost-tests"))     ; GH #658
  :perform (test-op (op c)
             (unless (uiop:symbol-call :graph-db/rules-test
                                       :run-rules-tests)
               (error "graph-db rules tests failed."))))

;; FULL: replication + the HTTP API leaf (rest, clack/ningle).  graph-db/replication
;; (and transitively graph-db/core) has already compiled+loaded the engine + transport,
;; so rest needs no intra-file :depends-on -- the system-level dependency guarantees
;; order.  Stays behaviour-identical for existing consumers, which keep
;; depending on :graph-db.
(defsystem graph-db
  :name "VivaceGraph"
  :maintainer "Kevin Raison"
  :author "Kevin Raison <last name @ chatsubo dot net>"
  :license "MIT with an X11-style advertising clause; see LICENSE"
  :version "5.3.1"
  :depends-on (:graph-db/replication
               :graph-db/query
               :cl-json
               :hunchentoot
               :ningle
               :clack
               ;; Load Clack's Hunchentoot backend up front instead of relying on
               ;; clack:clackup's lazy find-package-or-load at runtime: that lazy
               ;; path re-plans :clack, which can signal ASDF SYSTEM-OUT-OF-DATE on
               ;; some Quicklisp dists (e.g. clack + a newer lack) and silently
               ;; leave the handler unregistered -> ":HUNCHENTOOT is unknown handler."
               :clack-handler-hunchentoot
               ;; http-listener.lisp builds the app as clackup does.
               :lack
               ;; No :trivial-shell: rest.lisp runs htpasswd and openssl
               ;; with UIOP, as argument lists, never through /bin/sh (GH #461).
               :usocket)
  :serial t
  :components ((:file "http-listener") ; GH #614
               (:file "rest"))
  :in-order-to ((test-op (test-op :graph-db/test))))

;; OPTIONAL GUI cockpit backend (GH #269, design doc
;; docs/superpowers/specs/2026-08-27-vg-gui-v1-design.md).  Own subsystem,
;; NOT an extension of rest.lisp: an operational, private surface
;; (roster/open/close/stats + the explorer's batch endpoints) on a
;; different evolution clock than the public REST API.  Static frontend
;; assets live in gui/static/ and resolve via
;; asdf:system-relative-pathname.
(defsystem graph-db/gui
  :name "VivaceGraph GUI backend"
  :description "Web cockpit for VivaceGraph: roster, open/close, stats,
and read-only neighborhood exploration."
  :maintainer "Kevin Raison"
  :author "Kevin Raison <last name @ chatsubo dot net>"
  :version "5.3.1"
  ;; :flexi-streams is not new to the image (rest.lisp uses it, and
  ;; hunchentoot pulls it in) -- declared because api.lisp now decodes
  ;; a POST body's octets itself for the query endpoint (GH #278).
  ;; :md5 is already in the image; find.lisp hashes search cursors with it.
  :depends-on (:graph-db :ningle :clack :cl-json :lack-component
               :flexi-streams :md5)
  :pathname "gui/"
  :serial t
  :components ((:file "package")
               (:file "api")
               (:file "names")
               (:file "find")
               (:file "walk")
               ;; The free-text Prolog surface and its read guard (GH
               ;; #279).  After "api" (it reuses the error contract, the
               ;; graph resolution macro and the query envelope), before
               ;; "server" (which routes to it and sets its flag).
               (:file "prolog")
               (:file "server"))
  :in-order-to ((test-op (test-op :graph-db/gui-test))))

(defsystem graph-db/gui-test
  :name "VivaceGraph GUI test suite"
  :description "FiveAM + drakma tests driving the GUI API over real HTTP."
  ;; :cl-ppcre is already in the image (graph-db/core depends on it) --
  ;; declared because the vendored-asset test scans the frontend sources
  ;; for CodeMirror entry points with it (GH #279).
  ;; :lack and :lack-middleware-mount: the mount tests build the host
  ;; arrangement of GH #384 with LACK:BUILDER.
  :depends-on (:graph-db/gui :graph-db/test-scratch :fiveam :drakma
               :usocket :flexi-streams :bordeaux-threads :cl-ppcre
               :lack :lack-middleware-mount)
  :pathname "tests/gui/"
  :serial t
  :components ((:file "package")
               (:file "suite")
               (:file "gui-tests")
               (:file "names-tests")
               (:file "find-tests")
               (:file "walk-tests"))
  :perform (test-op (op c)
                    (unless (uiop:symbol-call :graph-db/gui-test
                                              :run-gui-tests)
                      (error "graph-db GUI tests failed."))))

(defsystem graph-db/test-scratch
  :name "VivaceGraph shared test scratch-space manager"
  :description "Per-run scratch parent + stale sweep for all suites (GH #214)."
  ;; It turns the engine's tripwire on for every test system (GH
  ;; #10119); on Windows only the engine can tell a link (GH #10010).
  :depends-on (:graph-db/core)
  :pathname "tests/"
  :components ((:file "scratch")))

(defsystem graph-db/concurrency-test
  :name "VivaceGraph concurrency test suite"
  :description "FiveAM thread-safety and concurrency tests for graph-db."
  :depends-on (:graph-db :graph-db/test-scratch :fiveam :bordeaux-threads)
  :pathname "tests/concurrency/"
  :serial t
  :components ((:file "package")
               (:file "suite")
               (:file "helpers")
               (:file "rw-lock-tests")
               (:file "rw-lock-paths-tests") ; GH #604
               (:file "transaction-tests")
               (:file "data-structure-tests")
               (:file "graph-ops-tests")
               (:file "spatial-tests")
               (:file "view-tests")
               (:file "prolog-tests")
               (:file "acid-regression-tests"))
  :perform (test-op (op c)
                    (unless (uiop:symbol-call
                             :graph-db/concurrency-test :run-concurrency-tests)
                      (error "graph-db concurrency tests failed."))))

(defsystem graph-db/acid-test
  :name "VivaceGraph ACID compliance tests"
  :depends-on (:graph-db :graph-db/test-scratch :fiveam :bordeaux-threads)
  :pathname "tests/acid/"
  :serial t
  :components ((:file "package")
               (:file "suite")
               (:file "atomicity-tests")
               (:file "isolation-tests")
               (:file "durability-tests"))
  :perform (test-op (op c)
              (unless (uiop:symbol-call :graph-db/acid-test :run-acid-tests)
                (error "graph-db ACID tests failed."))))

(defsystem graph-db/stress-test
  :name "VivaceGraph stress test suite"
  :description "Single-threaded scale and correctness stress tests for graph-db."
  :depends-on (:graph-db :graph-db/test-scratch :fiveam)
  :pathname "tests/stress/"
  :serial t
  :components ((:file "package")
               (:file "suite")
               (:file "storage-stress")
               (:file "graph-stress")
               (:file "transaction-stress")
               (:file "view-stress")
               (:file "unique-stress")
               (:file "index-stress"))
  :perform (test-op (op c)
                    (unless (uiop:symbol-call :graph-db/stress-test :run-stress-tests)
                      (error "graph-db stress tests failed."))))

(defsystem graph-db/concurrent-stress-test
  :name "VivaceGraph concurrent stress test suite"
  :description "Multi-threaded scale and stability tests for graph-db."
  :depends-on (:graph-db :graph-db/test-scratch :fiveam
               :bordeaux-threads)
  :pathname "tests/concurrent-stress/"
  :serial t
  :components ((:file "package")
               (:file "suite")
               (:file "graph-storm")
               (:file "transaction-storm")
               (:file "view-storm")
               (:file "unique-storm")
               (:file "index-storm")
               (:file "mixed-storm")
               (:file "mmap-remap-stress"))
  :perform (test-op (op c)
                    (unless (uiop:symbol-call
                             :graph-db/concurrent-stress-test
                             :run-concurrent-stress-tests)
                      (error "graph-db concurrent stress tests failed."))))

(defsystem graph-db/perf-test
  :name "VivaceGraph performance benchmark suite"
  :description "SBCL-focused performance benchmarks for graph-db (measurement, not pass/fail)."
  :depends-on (:graph-db :graph-db/spacetime :graph-db/rules
               :graph-db/test-scratch :bordeaux-threads)
  :pathname "tests/perf/"
  :serial t
  :components ((:file "package")
               (:file "suite")
               (:file "benchmarks")
               ;; baseline blessing + regression gating (GH #253)
               (:file "check")
               ;; B+ tree vs skip-list side-by-side (in-package :graph-db so it can
               ;; trace both read paths); entry point (graph-db::bplus-bench).
               (:file "bplus-bench")
               ;; edges under claims, spec sec.9 (GH #372)
               (:file "spacetime-bench")
               ;; a relationship between two nodes, each way (GH #630)
               (:file "claim-edges-bench")
               ;; a claim about a claim, three ways (GH #632)
               (:file "edge-ends-bench")
               ;; a derived claim's edge to its rule, three ways (GH #646)
               (:file "rule-edge-bench")
               ;; the store's migration: claims moved a second (GH #636)
               (:file "store-migration-bench")
               ;; a memory graph's commits and opens (GH #10079)
               (:file "memory-commit-rate")
               ;; an open of a commit log, by its size (GH #10080)
               (:file "log-open-rate")
               ;; paging a namespace by key, first page vs last (GH #451)
               (:file "rules-bench")
               ;; the Prolog Engine 5.0 before-and-after cases (GH #45)
               (:file "prolog-bench")
               ;; replication, peer syncs and view walks, with a child
               ;; image for the second end (GH #574)
               (:file "replication-bench"))
  :perform (test-op (op c)
                    (uiop:symbol-call :graph-db/perf-test :run-perf)))

(defsystem graph-db/profiler
  :name "VivaceGraph Profiler"
  :description "Reusable SBCL-focused performance profiling tool (sb-sprof + sb-profile) for VivaceGraph."
  ;; GRAPH-DB/GEOS is required, not optional: without it the entire GEOS
  ;; topology layer (union/intersection/difference/make-valid/area) is not
  ;; fbound, so the profiler registered a single :GEOS function and the
  ;; real-world coverage workload could not run at all.
  :depends-on (:graph-db :graph-db/geos :cl-ppcre :alexandria :parse-float
               :cl-typesetting :cl-pdf :cl-pdf-parser)
  :pathname "profiling/"
  :serial t
  :components ((:file "package")
               (:file "registry")
               (:file "sprof")
               (:file "profile")
               (:file "harness")
               (:module "modules"
                :components ((:file "mmap")
                             (:file "serialization")
                             (:file "index")
                             (:file "graph")
                             (:file "transactions")
                             (:file "views")
                             (:file "spatial")
                             (:file "prolog")
                             (:file "real_world")
                             (:file "suite")))
               (:module "reporting"
                :components ((:file "pdf")))))




;; OPTIONAL graph-algorithms add-on: analysis algorithms (shortest path,
;; ranking, components, flow, ...) ported from the standalone graph-utils
;; library onto VivaceGraph's persistent MVCC model.  Depends only on the
;; embeddable core (no HTTP), so it is usable from graph-db/core deployments.
(defsystem graph-db/algorithms
  :name "VivaceGraph graph algorithms"
  :description "Graph analysis algorithms (Mode B native + Mode A projection)."
  :depends-on (:graph-db/core)
  :pathname "algorithms/"
  :serial t
  :components ((:file "fib-heap")
               (:file "common")
               (:file "shortest-path")
               (:file "structure")
               (:file "ranking")
               (:file "projection")
               (:file "dense")
               (:file "flow")
               (:file "generation")
               (:file "prolog")))

;; OPTIONAL io add-on: GML/Pajek import + Graphviz export.  Kept separate so the
;; parsing deps (yacc, parse-number) stay out of the core algorithm
;; add-on and the embeddable core.  The GML lexer is hand-rolled here
;; since dso-lex left Quicklisp (GH #240).
(defsystem graph-db/algorithms-io
  :name "VivaceGraph graph-algorithms IO"
  :description "Optional GML/Pajek import + Graphviz export for graph-db/algorithms."
  ;; Graphviz runs through UIOP:RUN-PROGRAM, not trivial-shell (GH #461).
  :depends-on (:graph-db/algorithms :cl-ppcre :yacc :parse-number)
  :pathname "algorithms/"
  :serial t
  :components ((:file "io")))

(defsystem graph-db/algorithms-test
  :name "VivaceGraph graph-algorithms test suite"
  :description "FiveAM tests for graph-db/algorithms."
  :depends-on (:graph-db/algorithms :graph-db/algorithms-io
               :graph-db/test-scratch :fiveam)
  :pathname "tests/algorithms/"
  :serial t
  :components ((:file "package")
               (:file "suite")
               (:file "fixtures")
               (:file "fib-heap-tests")
               (:file "shortest-path-tests")
               (:file "structure-tests")
               (:file "ranking-tests")
               (:file "projection-tests")
               (:file "dense-tests")
               (:file "flow-tests")
               (:file "generation-tests")
               (:file "io-tests")
               (:file "prolog-tests"))
  :perform (test-op (op c)
                    (unless (uiop:symbol-call :graph-db/algorithms-test
                                              :run-algorithm-tests)
                      (error "graph-db algorithm tests failed."))))

;; OPTIONAL GEOS add-on: a thin in-house CFFI binding to libgeos_c giving the
;; spatial layer exact polygon topology, validity repair, and distance.  Core
;; graph-db does NOT depend on this; loading it is what flips *geos-available-p*.
;; Loads gracefully (no crash) when libgeos_c is absent.
(defsystem graph-db/geos
  :name "VivaceGraph GEOS integration"
  :description "Optional libgeos_c binding: exact spatial topology + validity repair."
  :depends-on (:graph-db :cffi :bordeaux-threads)
  :pathname "geos/"
  :serial t
  :components ((:file "geos-ffi")
               (:file "geos-context")
               (:file "geos-bridge")
               (:file "geos-ops")))

(defsystem graph-db/geos-test
  :name "VivaceGraph GEOS test suite"
  :description "FiveAM tests for the optional GEOS integration."
  :depends-on (:graph-db/geos :graph-db/test-scratch :fiveam
               :bordeaux-threads)
  :pathname "tests/geos/"
  :serial t
  :components ((:file "package")
               (:file "suite")
               (:file "load-tests")
               (:file "bridge-tests")
               (:file "ops-tests")
               (:file "query-tests")
               (:file "makevalid-tests")
               (:file "overlay-tests")
               (:file "storm-tests")
               (:file "oracle-tests")
               (:file "perf-bench"))
  :perform (test-op (op c)
                    (unless (uiop:symbol-call :graph-db/geos-test :run-geos-tests)
                      (error "graph-db GEOS tests failed."))))

;; OPTIONAL spacetime add-on: temporal extents, the Allen interval algebra,
;; and standing.  Pure value types and total functions -- core graph-db does
;; NOT depend on this, and this reserves no serialize type byte (GH #130).
(defsystem graph-db/spacetime
  :name "VivaceGraph spacetime (temporal substrate)"
  :description "The claim record and source-onboarding contract over
cl-temporal-extent."
  :depends-on (:graph-db/core :local-time
               (:version :cl-temporal-extent "0.5.0"))
  :pathname "spacetime/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "claim")
               (:file "claim-query")
               (:file "source")
               (:file "resolve")
               ;; Edges under claims: write-time linking (GH #369).
               ;; After RESOLVE for NAMESPACE-SOURCES / SOURCE-CONTRACT.
               (:file "link")
               ;; A claim stored as the edge between its ends (GH
               ;; #630): link relations and their commit rules.
               (:file "claim-link")
               (:file "register")
               ;; Membership disjointness (GH #157 4b): needs
               ;; claim-query's RETRACT-CLAIM/CLAIM-CURRENT-P and core's
               ;; commit view + *COMMIT-VALIDATORS* seam.
               (:file "membership")
               ;; Temporal claim families (GH #296): the extent-overlap
               ;; validator; needs membership's post-commit overlay.
               (:file "temporal")
               ;; RELATED/3 and CLAIMED/4 over the endpoint edges (GH
               ;; #369); needs claim-query's CLAIM-CURRENT-P.
               (:file "functors")
               (:file "migrate")))

(defsystem graph-db/spacetime-test
  :name "VivaceGraph spacetime test suite"
  :description "FiveAM tests for graph-db/spacetime."
  ;; GRAPH-DB/CORE (not the full GRAPH-DB) so conformance-tests.lisp can
  ;; drive EXTENT->SEXP output through the real GRAPH-DB:SERIALIZE /
  ;; GRAPH-DB:DESERIALIZE rather than a structural predicate (#130).  It is
  ;; already a transitive dependency via GRAPH-DB/SPACETIME; listed
  ;; explicitly here so the test system's needs are not implicit.
  ;; GRAPH-DB/GEOS so register-tests.lisp can exercise the EXACT path: an
  ;; extended geometry's overlap fraction needs GEOMETRY-INTERSECTION, and
  ;; without the add-on REGISTER-GEOMETRY correctly refuses to answer at
  ;; all (#138, design §6).  The GEOS-dependent test skips when libgeos_c
  ;; is absent, as tests/geos/ does.
  ;; GRAPH-DB/QUERY: endpoint-edge-tests.lisp drives RELATED/3 and
  ;; CLAIMED/4 through RUN-GUARDED-PROLOG (GH #369, spec sec.6.3).
  :depends-on (:graph-db/spacetime :graph-db/core :graph-db/geos
               :graph-db/query :graph-db/test-scratch :fiveam)
  :pathname "tests/spacetime/"
  :serial t
  :components ((:file "package")
               (:file "suite")
               (:file "claim-tests")
               (:file "claim-identity-tests")
               (:file "claim-query-tests")
               (:file "claim-concurrency-tests")
               (:file "source-tests")
               (:file "resolve-tests")
               ;; Draws on MAKE-U/MAKE-B and WITH-CLAIM-GRAPH from the
               ;; claim test files above (#131 Task 7).
               (:file "conformance-tests")
               (:file "claim-standing-guard-tests")    ; GH #149
               (:file "claim-transaction-tests")       ; GH #148
               (:file "register-tests")                ; GH #138
               (:file "membership-tests")              ; GH #157 4b
               (:file "temporal-tests")                ; GH #296
               (:file "epoch-tests")                   ; GH #347
               (:file "vocabulary-tests")              ; GH #350
               (:file "endpoint-edge-tests")             ; GH #369
               (:file "link-sweep-tests")               ; GH #372
               (:file "touched-tests")                  ; GH #392
               (:file "validity-index-tests")           ; GH #499
               (:file "claim-link-tests")               ; GH #630
               (:file "producer-edge-tests")            ; GH #646
               (:file "source-node-tests")              ; GH #647
               (:file "cost-tests")                     ; GH #658
               (:file "migrate-tests"))                 ; GH #636
  :perform (test-op (op c)
                    (unless (uiop:symbol-call :graph-db/spacetime-test
                                              :run-spacetime-tests)
                      (error "graph-db spacetime tests failed."))))

(defsystem graph-db/test
  :name "VivaceGraph test suite"
  :description "FiveAM unit tests for graph-db."
  ;; :graph-db/perf-test is load-only here: perf/check-tests exercises the
  ;; pure check-perf comparison logic (GH #253); no benchmark ever runs.
  :depends-on (:graph-db :graph-db/test-scratch :graph-db/perf-test
               :fiveam :drakma
               ;; who uses a macro (store-gate-tests, GH #10119)
               (:feature :sbcl (:require "sb-introspect")))
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "suite")
               (:file "serialize-tests")
               ;; node-class-tests defines only bare NODE-CLASS metaobjects (no
               ;; graph, no schema registration), so it has no ordering
               ;; constraint against the graph-level files below.
               (:file "node-class-tests")
               ;; Mostly a throwaway MAKE-SCHEMA and raw mmap'd byte layouts
               ;; (#166), but it ALSO declares its own graph (:ti-gc-reopen-
               ;; test, for the GC-marking regression test) -- distinct from
               ;; *integration-graph-name*, so it is not exposed to the
               ;; graph-tests reload hazard noted below, same reasoning as
               ;; multi-graph-tests.  Still no ordering constraint against
               ;; the graph-level files below.
               (:file "type-id-width-tests")
               (:file "geometry-tests")
               (:file "geometry-ops-tests")
               (:file "geohash-tests")
               (:file "allocator-tests")
               (:file "spatial-index-tests")
               (:file "segment-tests")
               (:file "mmap-paths-tests")    ; GH #604
               (:file "linear-hash-tests")
               (:file "linear-hash-paths-tests") ; GH #604
               (:file "skip-list-tests")
               (:file "tried-lock-tests")      ; GH #10056
               (:file "crc32c-tests")          ; GH #10077
               (:file "skip-list-paths-tests") ; GH #604
               (:file "buffer-pool-tests")   ; GH #604
               (:file "primitive-node-paths-tests") ; GH #604
               (:file "transactions-paths-tests") ; GH #604
               (:file "graph-stats-tests")   ; GH #641, #642
               (:file "bplus-tree-tests")    ; GH #404, #405
               (:file "index-list-tests")
               (:file "type-index-tests")
               (:file "graph-tests")
               ;; segment-integration-tests declares si-doc/si-sub under
               ;; *integration-graph-name*; it must load AFTER graph-tests,
               ;; whose load-time (setf (gethash *integration-graph-name*
               ;; *schema-node-metadata*) nil) idempotent-reload guard would
               ;; otherwise wipe si-doc/si-sub's registration if it ran later
               ;; (segment-integration-tests used to sit above, before
               ;; graph-tests -- discovered when CREATE-POPULATES-THE-SEGMENT
               ;; tried to MAKE-SI-DOC and hit "NIL is not of type NODE-TYPE").
               (:file "segment-integration-tests")
               (:file "segment-query-tests")
               ;; multi-graph-tests declares its own graph names (:mg-alpha /
               ;; :mg-beta / :mg-gamma), distinct from *integration-graph-name*,
               ;; so it is not exposed to the graph-tests reload hazard noted
               ;; above.  Appended here anyway, after every file in this run's
               ;; segment-integration lineage, rather than inserted earlier --
               ;; the same "append, don't insert" discipline that hazard was a
               ;; regression test for, so a future file with a colliding graph
               ;; name can't rediscover it the hard way.
               (:file "multi-graph-tests")
               (:file "type-mapping-tests")
               (:file "graph-spatial-tests")
               (:file "spatial-hook-tests")
               (:file "spatial-query-tests")
               (:file "spatial-intersect-tests")
               (:file "spatial-scope-tests")
               (:file "spatial-multi-slot-tests")  ; #60
               (:file "subset-replication-tests")
               (:file "peer-lamport-tests")
               (:file "peer-merge-tests")
               (:file "peer-merge-apply-tests")
               (:file "peer-rehome-tests")
               (:file "peer-conflict-tests")
               (:file "peer-default-merge-tests") ; GH #566
               (:file "peer-type-table-tests")
               (:file "peer-wire-v2-tests")
               (:file "peer-scope-tests")
               (:file "view-tests")
               (:file "view-walk-tests")       ; GH #568
               (:file "view-lock-tests")       ; GH #575
               (:file "query-tests")
               (:file "prolog-mutation-tests")
               (:file "prolog-functor-tests")
               (:file "prolog-functors-paths-tests") ; GH #604
               (:file "clause-indexing-tests")
               (:file "tracer-explain-tests")
               (:file "tabling-tests")
               (:file "aggregation-tests")
               (:file "graph-predicate-tests")
               (:file "spatial-prolog-tests")
               (:file "traverse-tests")
               (:file "write-path-tests")
               (:file "slot-mutation-tests")
               (:file "reopen-tests")
               (:file "map-vertices-untyped-tests") ; GH #219
               (:file "backup-tests")
               (:file "transaction-restore-tests") ; GH #604
               (:file "mvcc-tests")
               (:file "system-clock-tests")       ; GH #168
               (:file "type-registry-tests")      ; GH #186
               (:file "global-type-id-tests")     ; GH #186
               (:file "type-id-seeding-tests")    ; GH #186
               (:file "keyword-alias-tests")      ; GH #190
               (:file "store-registry-tests")     ; GH #169
               (:file "store-resolver-tests")     ; GH #169
               (:file "detach-tests")             ; GH #170
               (:file "read-snapshot-leak-tests") ; GH #181, #211
               (:file "system-restore-tests")     ; GH #171
               (:file "package-namespace-tests")  ; GH #167
               (:file "runtime-schema-tests")     ; GH #172
               (:file "sidecar-io-tests")         ; GH #226, #227
               (:file "posix-tests")              ; GH #182
               #+win32
               (:file "win32-tests")              ; GH #10003
               (:file "rest-tests")
               (:file "rest-http-tests")
               (:file "prolog-stress-tests")
               (:file "memory-graph-tests")
               (:file "node-id-tests")            ; GH #10028
               (:file "unique-constraint-tests")
               (:file "unique-constraint-paths-tests") ; GH #604
               (:file "index-tests")
               (:file "key-order-tests")     ; GH #571
               (:file "count-index-tests")   ; GH #361
               (:file "subclass-index-tests") ; GH #585
               (:file "late-declaration-tests") ; GH #601
               (:file "mixin-owner-tests")   ; GH #631
               (:file "edge-ends-tests")     ; GH #632
               (:file "count-journal-tests") ; GH #521
               (:file "count-rebuild-tests") ; GH #538
               (:file "bplus-recovery-tests") ; GH #528
               (:file "skip-list-close-tests") ; GH #637
               (:file "replicated-apply-tests") ; GH #504
               (:file "slave-connection-tests") ; GH #547, #549
               (:file "recovered-log-tests") ; GH #551, #556
               (:file "applied-flag-tests")  ; GH #10027
               ;; GH #10029; ECL lets interrupts in (GH #10047).
               #-ecl
               (:file "commit-steps-tests")
               #-ecl
               (:file "store-exchange-tests") ; GH #10010
               (:file "commit-plan-tests")   ; GH #10043
               (:file "commit-log-tests")    ; GH #10077
               ;; GH #10077; its helpers are commit-steps-tests'.
               #-ecl
               (:file "commit-durability-tests")
               #-ecl
               (:file "commit-feed-tests")   ; GH #10078
               (:file "mailbox-tests") ; GH #557
               (:file "read-your-own-writes-tests") ; GH #408
               (:file "schema-retraction-tests")   ; GH #139, #140
               (:file "index-prolog-tests")        ; GH #102
               (:file "value-constraint-tests")     ; GH #149
               (:file "cardinality-tests")          ; GH #155
               (:file "domain-range-tests")         ; GH #156
               (:file "evaluator-tests")            ; GH #301
               (:file "disjointness-tests")         ; GH #157
               (:file "peer-unique-tests")
               (:file "peer-recovery-tests") ; GH #555
               (:file "peer-rejection-tests")           ; GH #151
               (:file "peer-unpushed-tests")   ; GH #564
               (:file "peer-clock-tests")      ; GH #565
               (:file "peer-disclosure-tests") ; GH #569
               (:file "peer-index-tests")
               (:file "peer-vector-tests")     ; GH #567
               (:file "peer-purged-commit-tests") ; GH #572
               (:file "peer-cut-pull-tests")   ; GH #573
               (:file "peer-stamps-tests")     ; GH #10041
               (:file "peer-compact-tests")    ; GH #570
               (:file "memory-log-tests")      ; GH #10079
               #-ecl
               (:file "peer-feed-tests")       ; GH #10078
               (:file "store-files-tests")     ; GH #10009
               (:file "open-hygiene-tests")    ; GH #222, #224
               (:file "store-flush-tests")     ; GH #10118
               (:file "store-gate-tests")      ; GH #10119
               (:file "checkpoint-tests")      ; GH #10119
               (:file "store-restore-tests")   ; GH #10120
               (:file "restore-model-tests")   ; GH #10120
               (:file "disk-room-tests")       ; GH #10008
               (:file "scratch-cleanup-tests")  ; GH #214
               (:file "ci-tiering-tests")       ; GH #340
               (:file "codebase-notes-tests")
               (:file "perf/check-tests")       ; GH #253
               (:file "store-migration-tests"))
  :perform (test-op (op c)
                    (unless (uiop:symbol-call :graph-db/test :run-tests)
                      (error "graph-db test suite failed."))))

;; The fast CI tier (docs/ci.md, GH #340): the same suite minus the three
;; that are 71% of its wall time for 8% of its checks.  Pull requests run
;; this; a push to experiment still runs GRAPH-DB in full.
(defsystem graph-db/fast-test
  :name "VivaceGraph test suite, fast tier"
  :description "GRAPH-DB/TEST minus *SLOW-SUITES*; docs/ci.md, GH #340."
  :depends-on (:graph-db/test)
  :perform (test-op (op c)
                    (let ((slow (symbol-value
                                 (uiop:find-symbol* :*slow-suites*
                                                    :graph-db/test))))
                      (unless (uiop:symbol-call :graph-db/test :run-tests
                                                :exclude slow)
                        (error "graph-db fast-tier test suite failed.")))))
