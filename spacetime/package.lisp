;;;; Package for graph-db/spacetime -- the temporal substrate (GH #130).
;;;;
;;;; Its own package rather than GRAPH-DB: a public API exported from
;;;; GRAPH-DB would mean editing core's package.lisp, and core gains nothing
;;;; from this programme (design §1.2).

(in-package #:cl-user)

(defpackage #:graph-db.spacetime
  ;; The temporal layer is cl-temporal-extent (#159).  It is :USEd and its
  ;; symbols re-exported below, so a consumer of GRAPH-DB.SPACETIME sees the
  ;; same API it always did.
  (:use #:cl #:temporal-extent)
  (:export
   ;; conditions -- the first four are cl-temporal-extent's, re-exported
   #:spacetime-error #:invalid-standing #:invalid-bound #:invalid-extent
   #:missing-claim-identity-component
   #:missing-claim-identity-component-slot
   ;; standing
   #:standing #:standingp #:standing-absence-p #:standing-present-p
   #:check-standing #:+standings+ #:+absence-standings+
   ;; bound
   #:bound #:bound-p #:make-bound #:exact-bound #:unknown-bound
   #:bound-earliest #:bound-latest #:bound-exact-p #:bound-unknown-p
   #:bound-compare
   ;; extent
   #:temporal-extent #:temporal-extent-p #:+precisions+
   #:make-interval #:make-instant
   #:make-granule-interval #:make-granule-instant #:granule-bounds
   #:extent-kind #:extent-start #:extent-end #:extent-precision
   #:extent-semantics #:extent-standing #:extent-instant-p
   #:extent->sexp #:sexp->extent
   ;; allen
   #:temporal-relation #:temporal-relation-p
   #:temporal-relation-relations #:temporal-relation-standings
   #:temporal-relation-semantics
   #:+allen-relations+ #:+allen-inverses+ #:allen-inverse
   #:allen-relations #:allen-relation #:allen-definite-p
   #:extent-before-p #:extent-meets-p #:extent-overlaps-p
   #:extent-finished-by-p #:extent-contains-p #:extent-starts-p
   #:extent-equals-p #:extent-started-by-p #:extent-during-p
   #:extent-finishes-p #:extent-overlapped-by-p #:extent-met-by-p
   #:extent-after-p
   ;; claim (GH #131)
   #:def-claim-classes #:claim-family #:claim-family-parent
   #:claim-family-unary #:claim-family-binary
   #:claim-family-object #:claim-family-link
   #:claim-family-vertex-types
   #:claim-family-producer-links
   ;; claims as edges (GH #630)
   #:def-claim-link #:create-claim-link #:make-claim
   #:map-claims #:claim-family-in-store-p
   #:claim-holds-p #:*claim-walk-instant*
   #:endpoint-has-link-claims #:endpoint-has-link-claims-node
   #:endpoint-has-link-claims-claim
   #:unresolved-link-endpoint #:unresolved-link-endpoint-role
   #:unresolved-link-endpoint-namespace #:unresolved-link-endpoint-key
   #:unresolved-link-endpoint-reason
   #:claim-link-class #:claim-link-classes #:claim-link-relation
   #:claim-link-conflict #:claim-link-conflict-reason
   #:claim-representation-violation
   #:claim-representation-violation-reason
   #:claim-subject-namespace #:claim-subject-key
   #:claim-object-namespace #:claim-object-key
   #:claim-relation #:claim-producer #:claim-rule-version
   #:claim-method #:claim-standing #:claim-confidence
   #:claim-extent-sexp #:claim-geometry
   #:claim-precision-m #:claim-fraction                 ; GH #138
   #:claim-extent #:claims-touching
   #:claim-namespaces #:claim-relations #:claim-keys     ; GH #350
   #:claim-identity-key                                ; GH #303
   #:claim-by-identity-key #:claims-by-identity-key   ; GH #632
   #:split-claim-identity-key                          ; GH #321
   #:malformed-claim-identity-key
   #:claim-version-stamp                               ; GH #300
   #:claim-commit-epoch                                ; GH #347
   #:claim-moved-from                                  ; GH #636
   #:claim-carried-epoch                               ; GH #636
   #:moved-claim                                       ; GH #636
   #:*migration-excluded-families*                     ; GH #636
   #:unresolved-link-ends                              ; GH #636
   #:migration-unresolved-ends                         ; GH #636
   #:migration-unresolved-ends-ends                    ; GH #636
   #:migration-refused-on-peer-store                   ; GH #636
   #:migration-refused-on-peer-store-steps             ; GH #636
   #:move-link-claims                                  ; GH #636
   #:epoch-axis-unavailable                            ; GH #347
   #:epoch-axis-unavailable-graph-name
   #:reaped-claim #:reaped-claim-p #:reaped-claim-id   ; GH #300
   #:claim-transaction-extent-sexp                     ; GH #148
   #:claim-transaction-extent #:claim-recorded-at
   #:claim-current-p #:retract-claim                   ; GH #162
   #:reopen-claim                                     ; GH #396
   #:transaction-extent-immutable
   #:claims-by-producer #:delete-claims-by-producer   ; GH #145
   #:claims-by-relation                               ; GH #448
   #:claim-touched-at #:claims-touched-after          ; GH #392
   #:canonical-relation-p #:canonical-producer-p      ; GH #160
   #:canonical-namespace-p                             ; GH #327
   #:transaction-extent-step                           ; GH #158
   ;; membership disjointness (GH #157 4b)
   #:def-disjoint-membership #:undef-disjoint-membership
   #:membership-disjointness-violation
   #:mdv-name #:mdv-subject-namespace #:mdv-subject-key #:mdv-members
   #:check-disjoint-memberships
   #:unknown-claim-family
   #:claim-family-conflict                             ; GH #323
   ;; temporal claim families (GH #296)
   #:claim-family-temporal-p #:extent-sexp-start-key
   ;; extents-disjoint-p is cl-temporal-extent's since its 0.2.0 (#1 there)
   #:extents-disjoint-p #:extents-intersect-p #:extent-disjointness-violation
   #:edv-claim-class #:edv-subject-namespace #:edv-subject-key
   #:edv-object-namespace #:edv-object-key #:edv-relation
   #:edv-conflicting-ids #:check-extent-disjointness
   ;; source onboarding contract (GH #132)
   #:def-source #:register-source #:unregister-source
   #:source-contract #:+source-facets+
   #:source-store-unknown #:source-store-unknown-class      ; GH #378
   #:source-facets #:source-facets-p #:source-facets-class
   #:source-facets-graph #:source-facets-identity #:source-facets-space
   #:source-facets-time #:source-facets-attribution
   #:source-facets-sensitivity #:source-facets-registration
   #:source-facets-indexed-text
   #:missing-source-facet #:invalid-source-facet #:not-a-source
   #:resolve-endpoint #:source-disclosable-p #:+disclosure-classes+
   #:source-node                                          ; GH #647
   #:unknown-namespace #:ambiguous-endpoint #:ambiguous-endpoint-classes
   #:resolution-in-transaction #:namespace-sources
   #:unopened-source-graph #:unopened-source-graph-class
   #:unopened-source-graph-graph-name
   ;; registration (GH #138)
   #:register-geometry #:register-node
   ;; edges under claims (GH #369)
   #:subject-of #:object-of
   #:make-subject-of #:make-object-of
   #:subject-of-p #:object-of-p
   #:lookup-subject-of #:lookup-object-of
   #:subject-of/2 #:subject-of/3 #:object-of/2 #:object-of/3
   ;; producer records (GH #646)
   #:def-producer-namespace
   #:producer-of #:make-producer-of #:producer-of-p #:lookup-producer-of
   #:producer-of/2 #:producer-of/3
   #:claim-endpoint #:claim-endpoints #:node-claims
   #:endpoint-link-skipped #:endpoint-link-skipped-claim
   #:endpoint-link-skipped-namespace #:endpoint-link-skipped-key
   #:endpoint-link-skipped-classes
   #:endpoint-mismatch #:endpoint-mismatch-node
   #:endpoint-mismatch-namespace #:endpoint-mismatch-key
   #:endpoint-mismatch-reason
   #:related/3 #:claimed/4
   ;; the linking sweep (GH #372)
   #:*link-claims-at-write* #:link-claim-endpoints))
