;; Qmega-strand-protocol
;; Distributed node management system for quantum mesh participants
;; Handles creation, modification, and tracking of node entities
;; within a cryptographically secured distributed architecture

;; ====================================
;; System Configuration Constants
;; ====================================

(define-constant NEXUS-CONTROLLER tx-sender)

(define-constant ERR-ACCESS-DENIED (err u500))
(define-constant ERR-NODE-MISSING (err u501))
(define-constant ERR-DUPLICATE-ENTRY (err u502))
(define-constant ERR-MALFORMED-DATA (err u503))
(define-constant ERR-FORBIDDEN-OP (err u504))

;; ====================================
;; Node Entity Storage Maps
;; ====================================

(define-map quantum-node-registry
  { node-id: uint }
  {
    node-label: (string-ascii 50),
    owner-principal: principal,
    genesis-block: uint,
    description-text: (string-ascii 160),
    tag-collection: (list 5 (string-ascii 30))
  }
)

(define-map node-interaction-logs
  { node-id: uint }
  {
    last-ping: uint,
    connection-count: uint,
    recent-operation: (string-ascii 50)
  }
)

(define-map access-control-matrix
  { node-id: uint, accessor-principal: principal }
  { access-allowed: bool }
)

;; ====================================
;; Global State Variables
;; ====================================

(define-data-var total-registered-nodes uint u0)

;; ====================================
;; Validation Helper Functions
;; ====================================

(define-private (node-exists-check (node-id uint))
  (is-some (map-get? quantum-node-registry { node-id: node-id }))
)

(define-private (single-tag-validator (tag-item (string-ascii 30)))
  (and
    (> (len tag-item) u0)
    (< (len tag-item) u31)
  )
)

(define-private (tag-collection-validator (tag-list (list 5 (string-ascii 30))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u5)
    (is-eq (len (filter single-tag-validator tag-list)) (len tag-list))
  )
)

(define-private (ownership-verification (node-id uint) (principal-addr principal))
  (match (map-get? quantum-node-registry { node-id: node-id })
    node-record (is-eq (get owner-principal node-record) principal-addr)
    false
  )
)

(define-private (enhanced-node-validation (node-id uint))
  (and
    (node-exists-check node-id)
    (< node-id (+ (var-get total-registered-nodes) u1))
  )
)

;; ====================================
;; Primary Registration Functions
;; ====================================

(define-public (register-quantum-node
    (node-label (string-ascii 50)) 
    (description-text (string-ascii 160)) 
    (tag-collection (list 5 (string-ascii 30))))
  (let
    (
      (next-node-id (+ (var-get total-registered-nodes) u1))
    )
    (asserts! (and (> (len node-label) u0) (< (len node-label) u51)) ERR-MALFORMED-DATA)
    (asserts! (and (> (len description-text) u0) (< (len description-text) u161)) ERR-MALFORMED-DATA)
    (asserts! (tag-collection-validator tag-collection) ERR-MALFORMED-DATA)

    (map-insert quantum-node-registry
      { node-id: next-node-id }
      {
        node-label: node-label,
        owner-principal: tx-sender,
        genesis-block: block-height,
        description-text: description-text,
        tag-collection: tag-collection
      }
    )

    (map-insert access-control-matrix
      { node-id: next-node-id, accessor-principal: tx-sender }
      { access-allowed: true }
    )

    (var-set total-registered-nodes next-node-id)
    (ok next-node-id)
  )
)

(define-public (establish-node-presence
    (node-label (string-ascii 50)) 
    (description-text (string-ascii 160)) 
    (tag-collection (list 5 (string-ascii 30))))
  (let
    (
      (assigned-node-id (+ (var-get total-registered-nodes) u1))
    )
    (asserts! (and (> (len node-label) u0) (< (len node-label) u51)) ERR-MALFORMED-DATA)
    (asserts! (and (> (len description-text) u0) (< (len description-text) u161)) ERR-MALFORMED-DATA)
    (asserts! (tag-collection-validator tag-collection) ERR-MALFORMED-DATA)

    (map-insert quantum-node-registry
      { node-id: assigned-node-id }
      {
        node-label: node-label,
        owner-principal: tx-sender,
        genesis-block: block-height,
        description-text: description-text,
        tag-collection: tag-collection
      }
    )

    (map-insert access-control-matrix
      { node-id: assigned-node-id, accessor-principal: tx-sender }
      { access-allowed: true }
    )

    (var-set total-registered-nodes assigned-node-id)
    (ok assigned-node-id)
  )
)

;; ====================================
;; Node Interaction Tracking
;; ====================================

(define-public (log-node-ping (node-id uint))
  (let
    (
      (current-log-data (default-to 
        { last-ping: u0, connection-count: u0, recent-operation: "None" }
        (map-get? node-interaction-logs { node-id: node-id })))
    )
    (asserts! (node-exists-check node-id) ERR-NODE-MISSING)
    (map-set node-interaction-logs
      { node-id: node-id }
      {
        last-ping: block-height,
        connection-count: (+ (get connection-count current-log-data) u1),
        recent-operation: "ping"
      }
    )
    (ok true)
  )
)

(define-public (record-node-activity (node-id uint) (operation-type (string-ascii 30)))
  (let
    (
      (existing-log (default-to 
        { last-ping: u0, connection-count: u0, recent-operation: "None" }
        (map-get? node-interaction-logs { node-id: node-id })))
    )
    (asserts! (node-exists-check node-id) ERR-NODE-MISSING)
    (asserts! (> (len operation-type) u0) ERR-MALFORMED-DATA)

    (map-set node-interaction-logs
      { node-id: node-id }
      {
        last-ping: block-height,
        connection-count: (+ (get connection-count existing-log) u1),
        recent-operation: operation-type
      }
    )
    (ok true)
  )
)

;; ====================================
;; Node Modification Functions
;; ====================================

(define-public (modify-node-label (node-id uint) (updated-label (string-ascii 50)))
  (let
    (
      (node-record (unwrap! (map-get? quantum-node-registry { node-id: node-id }) ERR-NODE-MISSING))
    )
    (asserts! (node-exists-check node-id) ERR-NODE-MISSING)
    (asserts! (is-eq (get owner-principal node-record) tx-sender) ERR-FORBIDDEN-OP)

    (map-set quantum-node-registry
      { node-id: node-id }
      (merge node-record { node-label: updated-label })
    )
    (ok true)
  )
)

(define-public (update-node-tags (node-id uint) (revised-tags (list 5 (string-ascii 30))))
  (let
    (
      (node-record (unwrap! (map-get? quantum-node-registry { node-id: node-id }) ERR-NODE-MISSING))
    )
    (asserts! (node-exists-check node-id) ERR-NODE-MISSING)
    (asserts! (is-eq (get owner-principal node-record) tx-sender) ERR-FORBIDDEN-OP)
    (asserts! (tag-collection-validator revised-tags) ERR-MALFORMED-DATA)

    (map-set quantum-node-registry
      { node-id: node-id }
      (merge node-record { tag-collection: revised-tags })
    )
    (ok true)
  )
)

(define-public (revise-complete-node-data (node-id uint) (updated-label (string-ascii 50)) 
                                         (updated-description (string-ascii 160)) (updated-tags (list 5 (string-ascii 30))))
  (let
    (
      (node-record (unwrap! (map-get? quantum-node-registry { node-id: node-id }) ERR-NODE-MISSING))
    )
    (asserts! (node-exists-check node-id) ERR-NODE-MISSING)
    (asserts! (is-eq (get owner-principal node-record) tx-sender) ERR-FORBIDDEN-OP)
    (asserts! (> (len updated-label) u0) ERR-MALFORMED-DATA)
    (asserts! (< (len updated-label) u51) ERR-MALFORMED-DATA)
    (asserts! (tag-collection-validator updated-tags) ERR-MALFORMED-DATA)

    (map-set quantum-node-registry
      { node-id: node-id }
      (merge node-record { 
        node-label: updated-label, 
        description-text: updated-description, 
        tag-collection: updated-tags 
      })
    )
    (ok true)
  )
)

;; ====================================
;; Advanced Node Operations
;; ====================================

(define-public (streamlined-tag-modification (node-id uint) (replacement-tags (list 5 (string-ascii 30))))
  (begin
    (asserts! (node-exists-check node-id) ERR-NODE-MISSING)
    (asserts! (tag-collection-validator replacement-tags) ERR-MALFORMED-DATA)
    (map-set quantum-node-registry
      { node-id: node-id }
      (merge (unwrap! (map-get? quantum-node-registry { node-id: node-id }) ERR-NODE-MISSING) 
             { tag-collection: replacement-tags })
    )
    (ok "Node tags have been successfully modified")
  )
)

(define-public (validate-node-ownership (node-id uint) (candidate-principal principal))
  (let
    (
      (node-record (unwrap! (map-get? quantum-node-registry { node-id: node-id }) ERR-NODE-MISSING))
    )
    (ok (is-eq candidate-principal (get owner-principal node-record)))
  )
)

(define-public (enforce-access-restriction (node-id uint) (target-principal principal))
  (let
    (
      (node-record (unwrap! (map-get? quantum-node-registry { node-id: node-id }) ERR-NODE-MISSING))
    )
    (asserts! (is-eq (get owner-principal node-record) target-principal) ERR-FORBIDDEN-OP)
    (ok true)
  )
)

;; ====================================
;; Additional Utility Functions
;; ====================================

(define-public (rapid-tag-replacement (node-id uint) (fresh-tags (list 5 (string-ascii 30))))
  (let
    (
      (node-record (unwrap! (map-get? quantum-node-registry { node-id: node-id }) ERR-NODE-MISSING))
    )
    (asserts! (node-exists-check node-id) ERR-NODE-MISSING)
    (asserts! (is-eq (get owner-principal node-record) tx-sender) ERR-FORBIDDEN-OP)
    (asserts! (tag-collection-validator fresh-tags) ERR-MALFORMED-DATA)

    (map-set quantum-node-registry
      { node-id: node-id }
      (merge node-record { tag-collection: fresh-tags })
    )
    (ok true)
  )
)

(define-public (establish-quantum-presence 
    (node-label (string-ascii 50)) 
    (description-text (string-ascii 160)) 
    (tag-collection (list 5 (string-ascii 30))))
  (let
    (
      (allocated-id (+ (var-get total-registered-nodes) u1))
    )
    (asserts! (and (> (len node-label) u0) (< (len node-label) u51)) ERR-MALFORMED-DATA)
    (asserts! (and (> (len description-text) u0) (< (len description-text) u161)) ERR-MALFORMED-DATA)
    (asserts! (tag-collection-validator tag-collection) ERR-MALFORMED-DATA)

    (map-insert quantum-node-registry
      { node-id: allocated-id }
      {
        node-label: node-label,
        owner-principal: tx-sender,
        genesis-block: block-height,
        description-text: description-text,
        tag-collection: tag-collection
      }
    )

    (map-insert access-control-matrix
      { node-id: allocated-id, accessor-principal: tx-sender }
      { access-allowed: true }
    )

    (var-set total-registered-nodes allocated-id)
    (ok allocated-id)
  )
)

