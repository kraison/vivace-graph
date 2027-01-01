(in-package #:cl-user)

(defpackage #:graph-db
  (:use #:cl
        #:bordeaux-threads
        #:local-time
        #+ccl #:closer-mop
        #+lispworks #:clos
        #+ecl #:clos
        #+sbcl #:sb-mop
        #+sbcl #:sb-pcl)
  ;; NOW is a rule-body functor (rules/facts.lisp NOW/1): the query
  ;; guard interns a goal head by name here, and without the shadow it
  ;; would find LOCAL-TIME:NOW instead (#456).
  (:shadow #:now)
  #+sbcl (:shadowing-import-from "SB-EXT" "WORD")
  #+ccl (:shadowing-import-from "CLOSER-MOP" "STANDARD-METHOD")
  #+ccl (:shadowing-import-from "CLOSER-MOP" "FINALIZE-INHERITANCE")
  #+ccl (:shadowing-import-from "CLOSER-MOP" "STANDARD-GENERIC-FUNCTION")
  #+ccl (:shadowing-import-from "CLOSER-MOP" "DEFMETHOD")
  #+ccl (:shadowing-import-from "CLOSER-MOP" "DEFGENERIC")
  #+ccl (:shadowing-import-from "CLOSER-MOP" "STANDARD-CLASS")
  #+ccl (:shadowing-import-from "CLOSER-MOP" "COMPUTE-DISCRIMINATING-FUNCTION")
  #+ccl (:shadowing-import-from "CLOSER-MOP" "COMPUTE-APPLICABLE-METHODS-USING-CLASSES")
  #+ccl (:shadowing-import-from "CLOSER-MOP" "COMPUTE-EFFECTIVE-METHOD")
  #+ccl (:shadowing-import-from "CLOSER-MOP" "METHOD-FUNCTION")
  #+ccl (:shadowing-import-from "CLOSER-MOP" "MAKE-METHOD-LAMBDA")
  (:export
           ;; image-level epoch clock (GH #168)
           #:*system-clock*
           #:system-clock
           #:open-system-clock
           #:close-system-clock
           #:system-clock-in-use
           #:system-clock-in-use-location
           #:clock-next-epoch
           #:clock-current-epoch
           #:clock-peek-epoch
           #:clock-observe-epoch
           #:clock-lease-epochs
           #:journal-append
           #:journal-records
           #:system-journal-corrupt
           #:journal-corrupt-file
           #:journal-corrupt-position
           #:journal-corrupt-cause
           #:system-journal-torn-tail
           #:journal-torn-file
           #:journal-torn-position
           #:graph-system-clock
           #:attach-to-system-clock
           ;; Detach quiescence protocol (GH #170).
           #:accepting-p
           #:store-not-accepting-error
           #:store-not-accepting-name
           #:store-not-accepting-reason
           #:detach-drain-timeout
           #:detach-timeout-name
           #:detach-timeout-seconds
           #:store-detachment
           #:store-detachment-graph-name
           #:store-detachment-location
           #:store-detachment-store-id
           #:store-detachment-lease-start
           #:store-detachment-lease-end
           #:detach-store
           #:reattach-store
           #:pin-read-epoch
           #:unpin-read-epoch
           #:detach-unsupported-graph-error
           #:detach-unsupported-graph-error-graph
           #:detach-unsupported-graph-error-operation
           ;; Shadow generations (GH #170).
           #:shadow-store
           #:abandon-shadow
           #:open-shadow-graph
           #:discard-shadow
           #:swap-in-shadow
           #:swap-recovered-warning
           #:swap-recovered-warning-original
           #:shadow-recovery-failed
           #:shadow-recovery-failed-original
           #:shadow-recovery-failed-recovery
           #:shadow-recovery-failed-retired
           #:graph-shadow-p
           #:graph-epoch-lease
           #:epoch-lease
           #:epoch-lease-start
           #:epoch-lease-next
           #:epoch-lease-end
           #:epoch-lease-exhausted
           #:epoch-lease-exhausted-name
           #:epoch-lease-exhausted-end
           ;; Recovery policy + WAL-suppressed fast path (GH #170 Task 4).
           #:store-recovery-policy
           #:set-store-recovery-policy
           #:fast-load-requires-derivable
           #:fast-load-requires-derivable-location
           #:fast-load-requires-derivable-policy
           #:wal-suppressed-p
           #:recovery-policy-mismatch-warning
           #:recovery-policy-mismatch-warning-location
           #:recovery-policy-mismatch-warning-requested
           #:recovery-policy-mismatch-warning-on-disk
           ;; whole-system restore (GH #171)
           #:retired-generations #:swap-record-missing-warning
           #:swap-record-missing-path
           #:generation-store #:generation-location #:generation-retired
           #:generation-swap-epoch #:generation-live-from #:generation-eras
           #:generation-journaled-p
           #:generation-present-p #:generation-policy
           #:prune-retired-generations #:retention-required-error
           #:retention-required-generations
           #:plan-system-restore #:restore-refused-error
           #:restore-refused-reasons #:restore-refused-epoch
           #:restore-system #:restore-inexact-warning
           #:restore-inexact-manifest #:read-restore-manifest
           #:repair-interrupted-swap
           ;; image-level type-id registry (GH #186)
           #:type-registry
           #:open-type-registry
           #:close-type-registry
           #:type-registry-busy
           #:type-registry-busy-location
           #:type-registry-package-missing-error
           #:type-registry-package-missing-name
           #:type-registry-package-missing-file
           #:registry-id-for
           #:registry-intern
           #:registry-entries
           #:*system-directory*
           #:*type-registry*
           #:system-directory-required
           #:system-directory-required-operation
           ;; .dirty refusal (GH #246)
           #:store-not-closed-cleanly-error
           #:store-not-closed-location
           #:store-not-closed-found
           #:files-not-trusted-warning
           #:files-not-trusted-location
           #:files-not-trusted-found
           #:checkpoint-inside-write-error               ; GH #10119
           #:no-whole-checkpoint-error                   ; GH #10120
           #:no-whole-checkpoint-location
           #:no-whole-checkpoint-found
           #:no-whole-checkpoint-why
           #:trust-files
           #:unlogged-change-error
           #:unlogged-change-location
           #:unlogged-change-checkpoint
           #:unlogged-change-now
           #:restore-anyway
           #:store-restored-warning
           #:store-restored-location
           #:store-restored-checkpoint
           #:store-restored-replayed
           #:store-open-finding
           #:*refuse-untrusted-files*
           #:checkpoint-graph
           #:graph-checkpoint-id
           #:store-closed-cleanly-p
           #:store-stop-kind
           #:dirty-marker-already-gone-warning
           #:store-already-exists-error                  ; GH #587
           #:store-already-exists-location
           #:dirty-marker-already-gone-location
           ;; a close that lost something (GH #10021)
           #:flush-failed-warning
           #:flush-failed-path
           #:close-lost-writes-error
           #:close-lost-writes-location
           #:close-lost-writes-files
           #:dirty-marker-left-error
           #:dirty-marker-left-warning
           #:dirty-marker-left-location
           #:dirty-marker-left-cause
           ;; a disk that is almost full (GH #10008)
           #:*minimum-disk-room*
           #:disk-room-low-error
           #:index-entry-error
           #:index-entry-error-key
           #:index-entry-error-place
           #:index-entry-error-reason
           #:write-during-commit-error
           #:write-during-commit-error-operation
           #:write-during-commit-error-node
           #:write-during-commit-error-slot
           #:disk-room-low-location
           #:disk-room-low-room
           #:disk-room-low-needed
           #:older-transaction-unsettled-error
           #:commit-log-damaged-error
           #:log-behind-data-error
           #:unfinished-peer-op-error
           #:unfinished-peer-op-error-name
           #:unfinished-peer-op-error-id
           #:apply-unrecorded
           #:commit-not-durable
           #:commit-not-durable-transaction-id
           #:commit-not-durable-store
           #:commit-not-durable-cause
           #:log-append-error
           #:log-append-cause
           #:commit-log-damaged-file
           #:commit-log-damaged-offset
           #:log-behind-data-location
           #:graph-durability
           #:*log-flush-interval*
           #:*log-keep-size*
           #:older-transaction-file
           #:older-transaction-cause
           ;; edge store-occupancy sidecar (GH #167)
           #:edge-type-stores
           ;; image-level store-id registry (GH #169)
           #:ensure-store-registry
           #:store-registry-intern
           #:store-registry-id-for
           #:store-registry-name-for
           #:store-registry-full
           #:store-id
           #:+store-tag-bits+
           #:+max-store-tag+
           #:uuid-v8-p
           #:id-store-tag
           ;; GH #169: the tagged-id resolver and detached-read markers.
           #:resolve-node-graph
           #:lookup-vertex-anywhere
           #:unresolved-node
           #:unresolved-node-p
           #:unresolved-node-id
           #:unresolved-node-store-id
           #:unresolved-node-store-name
           #:store-detached-error
           #:store-detached-name
           #:store-detached-id
           #:store-id-collision-error
           #:store-id-collision-id
           #:store-id-collision-existing-name
           #:store-id-collision-existing-location
           #:store-id-collision-new-name
           #:store-id-collision-new-location
           ;; GH #169: BACKUP warns on a dangling cross-store edge.
           #:dangling-edge-warning
           #:dangling-edge-id
           #:dangling-edge-endpoint-id
           #:dangling-edge-store-id
           ;; GH #186: a store's persisted type-ids disagree with the
           ;; image registry.  Operator-facing -- the remedy is a seeding
           ;; run plus a renumbering migration, not a retry.
           #:store-registry-conflict
           #:store-registry-conflict-location
           #:store-registry-conflict-type-name
           #:store-registry-conflict-parent
           #:store-registry-conflict-store-id
           #:store-registry-conflict-registry-id
           #:store-registry-conflict-reason
           #:store-registry-conflict-holder
           ;; GH #186: replication refuses a graph opened frozen.
           #:frozen-graph-cannot-replicate
           #:frozen-graph-cannot-replicate-graph-name
           #:frozen-graph-cannot-replicate-location
           ;; Open a store the registry disagrees with, to read it.
           #:with-schema-frozen
           ;; tm-next-epoch/tm-current-epoch/tm-peek-epoch are internal:
           ;; TRANSACTION-MANAGER itself is unexported, and TM-NEXT-EPOCH
           ;; burns epochs -- not consumer API (GH #179).
           #:make-graph
           #:*default-heap-size*
           #:*default-index-size*
           #:*index-backend*
           #:graph-index-backend
           #:graph-spatial-index-backend
           #:open-graph
           #:close-graph
           #:lookup-graph
           #:graph-stats
           ;; The manager lock's two settings (tried-lock.lisp, GH #10056).
           #:*lock-tries*
           #:*lock-triers*
           #:*lock-patience*           ; GH #10063
           #:check-data-integrity
           #:snapshot
           #:*snapshot-keep*                                ; GH #441
           #:replay
           ;; Vector segments (dense-vector index + cosine kNN query layer).
           #:vector-search
           #:rebuild-vector-segment-batched
           #:regenerate-vector-segments         ; GH #567
           #:segment-scan
           #:segment-score-subset
           #:segment-closed                     ; GH #54
           #:reset-vector-segment               ; GH #365
           #:vector-segment-in-use
           #:vector-dimension-mismatch                   ; GH #10120
           ;; Presize a segment's capacity up front (GH #170 Task 5) -- turns
           ;; a mid-apply VECTOR-SEGMENT-CAPACITY-EXHAUSTED into an upfront one.
           #:presize-vector-segment
           ;; Signalled pre-durability when a commit would grow a segment past
           ;; its mmap reservation.  Exported so a caller can tell "reopen the
           ;; graph / raise the reservation and retry" apart from a genuine data
           ;; error; the accessors go with it (as UCV-* do) so that decision can
           ;; be made from the numbers rather than by parsing the report text.
           #:vector-segment-capacity-exhausted
           #:vsce-owner #:vsce-slot #:vsce-required
           #:vsce-reserved #:vsce-needed-bytes
           #:vsce-path #:vsce-reason
           ;; The one knob that actually raises a segment's mmap reservation
           ;; ceiling (see VECTOR-SEGMENT-CAPACITY-EXHAUSTED's report and
           ;; %SEG-RESERVATION-FOR).  Exported so raising it before OPEN-GRAPH
           ;; is a supported call, not the internal-symbol surgery
           ;; (GRAPH-DB::*SEGMENT-MIN-RESERVATION*) it used to require;
           ;; *MMAP-RESERVATION-MULTIPLIER* and *MMAP-MIN-RESERVATION*
           ;; deliberately stay internal here -- they reach every mapped file
           ;; in the graph (heap, indexes, linear hashes), not just segments,
           ;; so exporting them is a broader API decision than this fix.
           #:*segment-min-reservation*
           ;; The kill-switch for growth-by-relocation.  Exported for the same
           ;; reason as the floor above: turning relocation off is a supported
           ;; operational decision (it restores the old, strictly-safe
           ;; pre-durability abort), not internal-symbol surgery.
           #:*segment-relocate-on-exhaustion*
           ;; The kill-switch for the CHEAP half of the same mechanism: growth
           ;; by claiming the adjacent address range, which relocation is only
           ;; the fallback for.  Exported alongside it for the same reason.
           #:*segment-extend-adjacent-on-exhaustion*
           #:location
           #:schema
           #:indexes
           #:*graph*
           #:execute-tx
           #:transaction-p
           #:graph-name
           #:transaction-error
           #:transaction-file-id-mismatch
           #:transaction-file-patch-error
           #:cross-graph-transaction-error
           #:duplicate-node-class-error
           #:master-host
           #:replication-ended-by
           #:slave-behind-error
           #:slave-behind-error-have
           #:slave-behind-error-starts-above
           #:replication-port
           #:slave-socket
           #:replication-key
           #:master-txn-id
           #:stop-replication-p
           #:execute-tx-action
           #:write-last-txn-id
           #:read-last-txn-id
           #:start-replication
           #:stop-replication
           #:stop-buffer-pool
           #:set-buffer-pool-size
           #:*buffer-pool-size*

           #:start-rest
           #:stop-rest
           #:def-rest-procedure
           #:*rest-procedures*
           #:def-query
           #:*rest-queries*
           #:*query-params*
           #:*query-default-limit*
           #:*query-default-max-inferences*
           #:*query-default-timeout*
           #:clamp-row-cap #:probe-limit    ; the one row-cap rule (GH #328)
           #:query-param-error
           ;; checked query preconditions, typed (GH #286)
           #:query-precondition-error #:query-precondition-error-reason
           #:decode-dsl-json #:decode-json-string-keys ; GH #284
           #:peer-type-class-not-loaded-error     ; GH #200

           #:with-transaction
           #:*read-own-writes*                    ; GH #408
           #:with-read-snapshot
           #:call-with-read-snapshot
           ;; GH #115: node-local time travel
           #:with-as-of
           #:latest-epoch
           #:as-of-skipped-count
           #:as-of-refused
           #:as-of-refused-graph
           #:as-of-refused-epoch
           #:as-of-refused-reason
           #:version-reaped-error
           #:version-reaped-id
           #:version-reaped-epoch
           #:version-reaped-oldest-epoch
           #:version-reaped-oldest-revision
           #:lookup-object
           #:update-node
           #:delete-node
           #:commit
           #:rollback
           #:transaction-committed-p
           #:*transaction*
           #:*read-snapshots*
           #:read-transaction
           #:no-transaction-in-progress
           #:attach-with-active-transactions
           #:mutating-unregistered-node
           #:copying-uncommitted-node

           #:def-node-type
           #:def-vertex
           #:def-edge
           #:edge-exists-p
           #:lookup-node-type-by-name
           #:ambiguous-node-type-name
           #:ambiguous-type-name
           #:ambiguous-type-parent
           #:ambiguous-type-candidates
           #:divergent-node-type-redefinition
           #:divergent-type-name
           #:divergent-type-graph-name
           #:divergent-type-other-graphs
           #:schema-graph-name-cross-file-style-warning
           #:cross-file-graph-name
           #:cross-file-registering-file
           #:cross-file-previous-file

           ;; packages as namespaces (GH #167)
           #:default-store-not-open-error
           #:default-store-not-open-class
           #:default-store-not-open-store

           ;; runtime schema definition API (GH #172)
           #:ensure-namespace
           #:create-vertex-type
           #:ensure-index #:ensure-unique        ; GH #378
           #:create-edge-type
           #:materialize-schema
           #:register-schema-function
           #:find-schema-function
           #:schema-function-unresolved
           #:materialize-unresolved-functions
           #:unresolved-function-names
           #:materialize-unresolved-parents
           #:unresolved-parent-names
           #:instantiate-node-type
           #:*schema-node-metadata*
           #:read-schema-manifest

           ;; shared sidecar print/read discipline (GH #226, #227)
           #:sidecar-records-skipped
           #:sidecar-skipped-file
           #:sidecar-skipped-count
           #:sidecar-skipped-first-position

           ;; visibility tooling (GH #172, R6)
           #:describe-schema
           #:export-schema-source
           #:with-write-locked-class
           #:with-read-locked-class
           #:schema-class-locks
           #+(or sbcl ecl) #:make-rw-lock
           #+(or sbcl ecl) #:with-read-lock
           #+(or sbcl ecl) #:with-write-lock
           #+(or sbcl ecl) #:acquire-read-lock
           #+(or sbcl ecl) #:release-read-lock
           #+(or sbcl ecl) #:acquire-write-lock
           #+(or sbcl ecl) #:release-write-lock
           #+(or sbcl ecl) #:rw-lock-p

           #:vertex
           #:edge
           #:generic-edge
           #:generic-vertex
           #:make-vertex
           #:make-edge
           #:lookup-vertex
           #:lookup-edge
           #:lookup-edge-end
           #:node-rank
           #:edge-rank-cycle
           #:edge-rank-cycle-node
           ;; MVCC: public read path over the versions KEEP-REVISIONS retains
           #:vertex-history
           #:edge-history
           #:node-history
           ;; MVCC: a version's committing epoch (GH #347)
           #:commit-epoch
           #:to
           #:from
           #:weight
           #:id
           #:string-id
           #:node-to-alist
           #:type-id
           #:revision
           #:deleted-p
           #:active-edge-p
           #:*edge-liveness-only*
           #:data
           #:traverse
           #:traversal-path
           #:end-vertex
           #:map-vertices
           #:map-edges
           #:outgoing-edges
           #:incoming-edges
           #:node-slot-value
           #:copy
           #:save
           #:mark-deleted
           #:stale-revision-error
           ;; unique constraints (issue #6)
           #:unique-constraint-violation
           #:ucv-class-name #:ucv-slot-name #:ucv-value #:ucv-existing-id
           #:rebuild-unique-indexes
           #:regenerate-unique-indexes
           ;; multi-slot uniqueness constraint (issue #107)
           #:def-unique
           #:unique-lookup                              ; GH #415
           ;; general ordered index (:index slot option / def-index)
           #:def-index
           ;; counting index (GH #361)
           #:def-count-index #:undef-count-index
           ;; schema retraction: withdraw a declaration (GH #139, #140)
           #:undef-index #:undef-unique
           #:schema-withdrawal-matched-nothing              ; GH #152
           #:schema-classes-not-loaded                      ; GH #144
           #:scnl-graph-name #:scnl-location #:scnl-missing
           #:snapshot-refused-warning                       ; GH #127
           #:snapshot-refused-file #:snapshot-refused-reason
           #:swmn-kind #:swmn-owner #:swmn-graph-name #:swmn-name #:swmn-slots
           ;; declarative value constraints (GH #149)
           #:def-value-constraint #:undef-value-constraint
           #:value-constraint-violation
           #:vcv-class-name #:vcv-slot-name #:vcv-value
           #:vcv-expected #:vcv-reason #:vcv-node-id
           #:check-value-constraints
           ;; Cardinality constraints (GH #155)
           #:def-cardinality #:undef-cardinality
           #:cardinality-violation
           #:cdv-class-name #:cdv-edge-type #:cdv-direction
           #:cdv-actual #:cdv-min #:cdv-max #:cdv-node-id
           #:check-cardinality-constraints
           ;; Domain and range (GH #156)
           #:def-domain-range #:undef-domain-range
           #:domain-range-violation
           ;; deterministic refusals + refused peer pushes (GH #151)
           #:constraint-violation #:vector-dimension-violation
           #:peer-refusal-text                         ; GH #584
           #:peer-rejection #:peer-rejection-op-id #:peer-rejection-origin
           #:peer-rejection-lamport #:peer-rejection-device-seq
           #:peer-rejection-condition #:peer-rejection-message
           #:peer-rejection-at #:get-peer-rejections
           #:record-peer-rejection #:clear-peer-rejections
           #:make-merge-policy                  ; GH #566
           #:compact-device #:device-not-compactable ; GH #570
           #:store-replacement-cut-short ; GH #570
           #:drv-edge-type #:drv-end #:drv-reason #:drv-actual
           #:drv-expected #:drv-node-id #:drv-endpoint-id
           #:check-domain-range-constraints
           ;; The commit view + subsystem validator seam (#109 note; #157 4b)
           #:make-commit-view #:view-node #:view-old-node #:view-writes
           ;; GH #301: the evaluator entry point
           #:validate-writes #:validation-report
           #:validate-transaction #:writes                 ; GH #320
           #:validation-report-violations #:validation-report-family-counts
           #:validation-report-checked-counts #:validation-report-spec-counts
           #:commit-view-graph #:*commit-validators*
           #:*after-commit-hooks*                           ; #456
           ;; Disjointness over vertex types (GH #157, 4a)
           #:def-disjoint #:undef-disjoint #:disjointness-violation
           #:djv-classes #:djv-offender #:djv-name
           #:check-disjointness
           #:vc-violation-spec #:vc-violation-node-id
           #:vc-violation-class-name #:vc-violation-slot
           #:vc-violation-actual #:vc-violation-expected
           #:vc-violation-reason
           #:unregister-index-spec #:unregister-unique-tuple-spec
           #:unregister-count-index-spec                    ; GH #361
           #:index-lookup #:index-range #:map-index
           #:map-index-prefixes #:index-count            ; GH #350
           #:count-index-lookup #:map-count-index        ; GH #361
           ;; index-backed generator predicates for Prolog (GH #102)
           #:find-by-slot/4 #:find-slot-range/5
           #:find-by-unique/4                           ; GH #415
           #:rebuild-secondary-indexes #:regenerate-secondary-indexes

           #:def-view
           #:*view-rv*
           #:yield
           #:map-view
           #:map-reduced-view
           #:invoke-graph-view
           #:make-view
           #:delete-view
           #:save-views
           #:restore-views
           #:install-views
           #:get-view-table-for-class
           #:regenerate-view
           #:regenerate-all-views
           #:lookup-view-group
           #:lookup-view
           #:with-write-locked-view-group
           #:with-read-locked-view-group
           #:view-group-lock

           ;; Prolog
           #:def-global-prolog-functor
           #:def-prolog-compiler-macro
           #:compile-body
           #:args
           #:*prolog-global-functors*
           ;; GH #333: the fixpoint's delta, bound by RUN-RULES around
           ;; a recursive stratum for RULE-DELTA/2 to generate over.
           #:*rule-delta*
           ;; GH #333: producers a fixpoint round's CLAIM/7 must not
           ;; answer from, bound by %RUN-STRATUM around every round.
           #:*claim-exclude-producers*
           ;; GH #333, C1: a fixpoint run's own derivation, indexed
           ;; like CLAIM/7's routes so a rule with more than one
           ;; recursive goal still sees its other goal's answers.
           #:derived-index #:make-derived-index #:derived-index-by-subject
           #:derived-index-by-object #:derived-index-all
           #:*claim-derived-this-run*
           #:deref-exp
           #:unify
           #:select
           #:?
           #:?-
           #:q-
           #:!
           #:cut
           #:once
           #:forall
           #:call
           #:var-deref
           #:undo-bindings
           #:replace-?-vars
           #:variables-in
           #:make-functor-symbol
           #:*trail*
           #:*var-counter*
           #:*functor*
           #:*clause-indexing*
           #:*prolog-port-hook* #:*prolog-port-depth*
           #:call-with-prolog-ports #:with-prolog-ports
           #:explain-goals #:register-access-path #:profile-goals
           #:make-functor
           #:maybe-add-undo-bindings
           #:compile-clause
           #:show-prolog-vars
           #:prolog-error
           #:prolog-error-ball
           #:prolog-throw
           #:prolog-resource-error
           ;; one running query's control (GH #519)
           #:query-control #:make-query-control
           #:query-control-stop #:query-control-inferences
           #:*query-control* #:request-query-stop #:query-stopped-p
           #:prolog-unstratified-error
           ;; cost-boundedness classification (GH #285)
           #:declare-functor-cost-unbounded #:functor-cost-unbounded-p
           #:cost-unbounded-predicate-names #:prolog-cost-unbounded-error
           #:prolog-permission-error
           #:*inference-budget*
           #:*allow-cost-unbounded*
           #:*default-inference-budget*
           #:*default-query-timeout*
           #:*allowed-effects*
           #:*default-allowed-effects*
           #:require-effect
           #:prolog-ignore
           #:delete-functor
           #:set-functor-fn
           #:*seen-table*
           #:*select-flat*
           #:*select-list*
           #:select-count
           #:*select-skip*
           #:*select-current-count*
           #:*select-current-skip*
           #:select-one
           #:select-flat
           #:select-first
           #:do-query
           #:map-query
           #:valid-prolog-query-p
           #:init-prolog
           #:*prolog-graph*
           #:*prolog-trace*
           #:*clause-body-rewriters*
           #:trace-prolog
           #:untrace-prolog
           #:table-functor #:untable-functor #:functor-tabled-p
           #:clear-query-cache #:query-cache-stats
           #:*compiled-query-cache-size* #:*compile-query-after*
           #:make-node-table
           #:node-equal

           ;; --- spatial extension (public API) ---
           ;; geometry values
           #:geometry
           #:geometryp
           #:make-point
           #:make-linestring
           #:make-polygon
           #:make-multipolygon
           #:geometry-kind
           #:geometry-coordinates
           #:geometry-coordinate-pairs
           #:do-geometry-coordinates
           #:map-geometry-coordinates
           #:geometry-lon
           #:geometry-lat
           #:geometry-bbox
           #:geometry-empty-p
           ;; geometry operations
           #:geodesic-distance
           #:point-in-ring-p
           #:point-in-polygon-rings-p
           #:geometry-contains-point-p
           #:bbox-overlap-p
           #:geometry-distance
           ;; topology refine seam (exact with the optional graph-db/geos add-on,
           ;; dependency-free fallbacks otherwise)
           #:geometry-intersects-p
           #:geometry-contains-geometry-p
           #:geometry-make-valid
           #:geometry-valid-p
           #:geometry-distance-exact
           #:geometry-geodesic-distance
           #:geometry-union
           #:geometry-intersection
           #:geometry-difference
           #:geometry-buffer
           #:geometry-area
           #:geometry-geodesic-area
           #:geometry-geodesic-length
           #:geos-available-p
           #:geos-shutdown
           #:*geos-available-p*
           #:*geos-version*
           #:*geos-makevalid-available-p*
           #:geos-error
           #:geos-required-for-operation
           ;; geohash
           #:geohash-encode
           #:geohash-decode
           #:geohash-bbox
           #:geohash-cell-size
           #:geohash-covering
           #:geohash-neighbor
           #:geohash-neighbors
           ;; spatial index
           #:spatial-indexes
           #:spatial-index-for
           #:all-spatial-indexes
           #:class-spatial-index-keys
           #:graph-default-spatial-precision
           #:graph-default-spatial-max-cells
           #:spatial-precision-spec
           #:spatial-max-cells-spec
           #:spatial-index-p
           #:make-spatial-index
           #:open-spatial-index
           #:spatial-index-precision
           #:spatial-index-max-cells
           #:spatial-index-precision-counts
           #:spatial-index-coarsest-precision
           #:spatial-index-address
           #:spatial-index-insert
           #:spatial-index-remove
           #:spatial-index-query-bbox
           #:spatial-index-query-radius
           #:map-spatial-index-bbox
           #:map-spatial-index-radius
           #:delete-spatial-index
           #:rebuild-spatial-indexes
           #:regenerate-spatial-index
           #:regenerate-spatial-indexes
           ;; declaring a spatial index's grid precision: the reader for the
           ;; (slot :spatial-precision N) slot option, its one declaration surface
           #:spatial-precision-spec
           #:install-spatial-indexes
           ;; write-path protocol (applications specialize these, #60)
           #:node-geometry
           #:node-geometries
           #:node-slot-geometry
           #:*spatial-unnamed-slot-policy*
           ;; subset replication (field devices)
           #:replication-filter
           #:make-spatial-replication-filter
           ;; index-backed queries + Prolog functors
           #:find-nodes-within
           #:find-nodes-intersecting
           #:find-nodes-near
           #:find-nearest-k
           #:find-within/3
           #:find-intersects/3
           #:find-near/5
           #:find-nearest/5
           ;; the same with the geometry slot in third position (#60)
           #:find-within/4
           #:find-intersects/4
           #:find-near/6
           #:find-nearest/6
           #:geo-distance/5
           #:geo-near/5
           #:geo-within/3
           ;; Cartesian tests over bound values (#506)
           #:point-distance/3
           #:point-within/3
           ;; graph algorithms (optional graph-db/algorithms add-on)
           ;; -- shared
           #:with-algorithm-snapshot
           #:algorithm-vertex
           #:adjacent-vertices
           #:all-vertices
           ;; -- shortest paths (Mode B native)
           #:shortest-path
           #:a-star
           #:single-source-shortest-paths
           ;; -- structure (Mode B native)
           #:out-degree
           #:in-degree
           #:degree
           #:degree-distribution
           #:distance-map
           #:connected-components
           #:spanning-tree
           #:eccentricity
           #:graph-center
           ;; -- ranking (Mode B native)
           #:page-rank
           #:page-rank-distribution
           #:hub-authority-values
           #:sim-rank
           ;; -- in-memory projection (Mode A)
           #:with-graph-projection
           #:build-projection
           #:projection
           #:projection-index
           #:projection-vertex
           #:projection-shortest-path
           ;; -- dense / matrix family (Mode A projection)
           #:all-pairs-shortest-paths
           #:all-pairs-result
           #:apsp-distance
           #:apsp-path
           #:graph-clustering
           #:minimum-cut
           ;; -- flow family (Mode A projection)
           #:maximum-flow
           #:bipartite-p
           #:maximum-matching
           ;; -- random graph generation (transactional builders)
           #:generate-graph
           ;; -- io: import + Graphviz export (optional graph-db/algorithms-io)
           #:import-gml
           #:import-pajek
           #:graph->dot
           #:visualize
           ;; -- store migration (#636)
           #:def-store-migration
           #:migrate-store
           #:store-migration-pending
           #:store-migration-pending-location
           #:store-migration-pending-steps
           #:*store-migration-preflight-checks*
           #:store-migration-order-error
           #:store-migration-order-error-reason
           #:store-migration-order-error-step
           #:store-migration-order-error-other
           #:store-migration-failed
           #:store-migration-failed-step
           #:store-migration-failed-cause
           #:read-store-migration-record
           #:write-store-migration-record
           #:store-migration-candidates
           #:pending-store-migrations
           #:store-migration-order
           #:*store-migrations*
           #:drop-stored-slots
           #:resolve-moved-node
           ))
