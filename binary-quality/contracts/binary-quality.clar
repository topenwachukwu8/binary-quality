;; BinaryQuality - Enterprise Blockchain Quality Assurance Platform
;; Core smart contract implementing binary quality scoring and compliance tracking

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_BATCH_NOT_FOUND (err u101))
(define-constant ERR_INVALID_SCORE (err u102))
(define-constant ERR_BATCH_ALREADY_EXISTS (err u103))
(define-constant ERR_INVALID_THRESHOLD (err u104))
(define-constant ERR_RECALL_ALREADY_TRIGGERED (err u105))
(define-constant ERR_QAN_NOT_AUTHORIZED (err u106))

;; Data Variables
(define-data-var quality-threshold uint u500000) ;; 0.5 in fixed-point (6 decimals)
(define-data-var recall-count uint u0)
(define-data-var total-batches uint u0)

;; Data Maps

;; Product batch information with Quality DNA
(define-map product-batches
  { batch-id: (string-ascii 64) }
  {
    manufacturer: principal,
    product-type: (string-ascii 32),
    creation-time: uint,
    current-quality-score: uint, ;; Fixed-point with 6 decimals (1000000 = 1.0)
    compliance-status: bool,
    recall-triggered: bool,
    quality-dna-hash: (buff 32),
    last-updated: uint,
    location: (string-ascii 64),
    temperature: int,
    humidity: uint
  }
)

;; Quality Attestation Nodes (QANs) registry
(define-map quality-nodes
  { node-id: (string-ascii 32) }
  {
    operator: principal,
    location: (string-ascii 64),
    authorized: bool,
    reputation-score: uint,
    attestations-count: uint,
    node-type: (string-ascii 16)
  }
)

;; Quality timeline for each batch
(define-map quality-timeline
  { batch-id: (string-ascii 64), timestamp: uint }
  {
    quality-score: uint,
    attestation-node: (string-ascii 32),
    sensor-data-hash: (buff 32),
    compliance-check: bool,
    environmental-conditions: (string-ascii 128)
  }
)

;; Supplier reputation tracking
(define-map supplier-reputation
  { supplier: principal }
  {
    total-batches: uint,
    high-quality-batches: uint,
    reputation-score: uint,
    premium-eligible: bool
  }
)

;; Compliance requirements by product type
(define-map compliance-requirements
  { product-type: (string-ascii 32) }
  {
    min-quality-threshold: uint,
    required-certifications: (list 5 (string-ascii 32)),
    temperature-range: { min: int, max: int },
    max-transit-time: uint
  }
)

;; Read-only functions

(define-read-only (get-batch-info (batch-id (string-ascii 64)))
  (map-get? product-batches { batch-id: batch-id })
)

(define-read-only (get-quality-score (batch-id (string-ascii 64)))
  (match (map-get? product-batches { batch-id: batch-id })
    batch (ok (get current-quality-score batch))
    ERR_BATCH_NOT_FOUND
  )
)

(define-read-only (get-compliance-status (batch-id (string-ascii 64)))
  (match (map-get? product-batches { batch-id: batch-id })
    batch (ok (get compliance-status batch))
    ERR_BATCH_NOT_FOUND
  )
)

(define-read-only (is-recall-triggered (batch-id (string-ascii 64)))
  (match (map-get? product-batches { batch-id: batch-id })
    batch (ok (get recall-triggered batch))
    ERR_BATCH_NOT_FOUND
  )
)

(define-read-only (get-node-info (node-id (string-ascii 32)))
  (map-get? quality-nodes { node-id: node-id })
)

(define-read-only (get-supplier-reputation (supplier principal))
  (map-get? supplier-reputation { supplier: supplier })
)

(define-read-only (get-quality-threshold)
  (ok (var-get quality-threshold))
)

(define-read-only (get-platform-stats)
  (ok {
    total-batches: (var-get total-batches),
    recall-count: (var-get recall-count),
    quality-threshold: (var-get quality-threshold)
  })
)

;; Administrative functions

(define-public (set-quality-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (and (>= new-threshold u0) (<= new-threshold u1000000)) ERR_INVALID_THRESHOLD)
    (var-set quality-threshold new-threshold)
    (ok true)
  )
)

(define-public (register-quality-node 
    (node-id (string-ascii 32))
    (operator principal)
    (location (string-ascii 64))
    (node-type (string-ascii 16)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-set quality-nodes
      { node-id: node-id }
      {
        operator: operator,
        location: location,
        authorized: true,
        reputation-score: u1000000,
        attestations-count: u0,
        node-type: node-type
      }
    )
    (ok true)
  )
)

(define-public (authorize-node (node-id (string-ascii 32)) (authorized bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (match (map-get? quality-nodes { node-id: node-id })
      node (begin
        (map-set quality-nodes
          { node-id: node-id }
          (merge node { authorized: authorized })
        )
        (ok true)
      )
      ERR_BATCH_NOT_FOUND
    )
  )
)

;; Core Quality Functions

(define-public (create-product-batch
    (batch-id (string-ascii 64))
    (product-type (string-ascii 32))
    (initial-quality-score uint)
    (quality-dna-hash (buff 32))
    (location (string-ascii 64))
    (temperature int)
    (humidity uint))
  (begin
    (asserts! (is-none (map-get? product-batches { batch-id: batch-id })) ERR_BATCH_ALREADY_EXISTS)
    (asserts! (and (>= initial-quality-score u0) (<= initial-quality-score u1000000)) ERR_INVALID_SCORE)
    
    ;; Create batch record
    (map-set product-batches
      { batch-id: batch-id }
      {
        manufacturer: tx-sender,
        product-type: product-type,
        creation-time: block-height,
        current-quality-score: initial-quality-score,
        compliance-status: (>= initial-quality-score (var-get quality-threshold)),
        recall-triggered: false,
        quality-dna-hash: quality-dna-hash,
        last-updated: block-height,
        location: location,
        temperature: temperature,
        humidity: humidity
      }
    )
    
    ;; Update supplier reputation
    (update-supplier-reputation tx-sender initial-quality-score)
    
    ;; Increment total batches
    (var-set total-batches (+ (var-get total-batches) u1))
    
    (ok true)
  )
)

(define-public (update-quality-score
    (batch-id (string-ascii 64))
    (new-score uint)
    (node-id (string-ascii 32))
    (sensor-data-hash (buff 32))
    (environmental-conditions (string-ascii 128)))
  (let ((node-info (unwrap! (map-get? quality-nodes { node-id: node-id }) ERR_BATCH_NOT_FOUND))
        (batch-info (unwrap! (map-get? product-batches { batch-id: batch-id }) ERR_BATCH_NOT_FOUND)))
    
    ;; Verify node is authorized
    (asserts! (get authorized node-info) ERR_QAN_NOT_AUTHORIZED)
    (asserts! (and (>= new-score u0) (<= new-score u1000000)) ERR_INVALID_SCORE)
    
    ;; Update batch quality score
    (map-set product-batches
      { batch-id: batch-id }
      (merge batch-info {
        current-quality-score: new-score,
        compliance-status: (>= new-score (var-get quality-threshold)),
        last-updated: block-height
      })
    )
    
    ;; Record quality timeline entry
    (map-set quality-timeline
      { batch-id: batch-id, timestamp: block-height }
      {
        quality-score: new-score,
        attestation-node: node-id,
        sensor-data-hash: sensor-data-hash,
        compliance-check: (>= new-score (var-get quality-threshold)),
        environmental-conditions: environmental-conditions
      }
    )
    
    ;; Update node reputation
    (update-node-reputation node-id)
    
    ;; Check if recall should be triggered
    (if (< new-score (var-get quality-threshold))
      (trigger-smart-recall batch-id)
      (ok true)
    )
  )
)

(define-public (update-batch-location
    (batch-id (string-ascii 64))
    (new-location (string-ascii 64))
    (temperature int)
    (humidity uint))
  (let ((batch-info (unwrap! (map-get? product-batches { batch-id: batch-id }) ERR_BATCH_NOT_FOUND)))
    
    ;; Update batch location and environmental data
    (map-set product-batches
      { batch-id: batch-id }
      (merge batch-info {
        location: new-location,
        temperature: temperature,
        humidity: humidity,
        last-updated: block-height
      })
    )
    
    (ok true)
  )
)

;; Smart Recall Protocol
(define-public (trigger-smart-recall (batch-id (string-ascii 64)))
  (let ((batch-info (unwrap! (map-get? product-batches { batch-id: batch-id }) ERR_BATCH_NOT_FOUND)))
    
    (asserts! (not (get recall-triggered batch-info)) ERR_RECALL_ALREADY_TRIGGERED)
    (asserts! (< (get current-quality-score batch-info) (var-get quality-threshold)) ERR_INVALID_THRESHOLD)
    
    ;; Trigger recall
    (map-set product-batches
      { batch-id: batch-id }
      (merge batch-info { recall-triggered: true })
    )
    
    ;; Increment recall count
    (var-set recall-count (+ (var-get recall-count) u1))
    
    (ok true)
  )
)

;; Compliance Management
(define-public (set-compliance-requirements
    (product-type (string-ascii 32))
    (min-threshold uint)
    (temp-min int)
    (temp-max int)
    (max-transit uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set compliance-requirements
      { product-type: product-type }
      {
        min-quality-threshold: min-threshold,
        required-certifications: (list),
        temperature-range: { min: temp-min, max: temp-max },
        max-transit-time: max-transit
      }
    )
    
    (ok true)
  )
)

;; Private helper functions
(define-private (update-supplier-reputation (supplier principal) (quality-score uint))
  (let ((current-rep (default-to 
        { total-batches: u0, high-quality-batches: u0, reputation-score: u1000000, premium-eligible: false }
        (map-get? supplier-reputation { supplier: supplier }))))
    
    (let ((new-total (+ (get total-batches current-rep) u1))
          (new-high-quality (if (>= quality-score (var-get quality-threshold))
                              (+ (get high-quality-batches current-rep) u1)
                              (get high-quality-batches current-rep))))
      
      (let ((new-reputation (if (> new-total u0)
                              (/ (* new-high-quality u1000000) new-total)
                              u1000000)))
        
        (map-set supplier-reputation
          { supplier: supplier }
          {
            total-batches: new-total,
            high-quality-batches: new-high-quality,
            reputation-score: new-reputation,
            premium-eligible: (>= new-reputation u800000) ;; 80% threshold for premium
          }
        )
      )
    )
  )
)

(define-private (update-node-reputation (node-id (string-ascii 32)))
  (match (map-get? quality-nodes { node-id: node-id })
    node (let ((new-reputation (+ (get reputation-score node) u10000)))
           (map-set quality-nodes
             { node-id: node-id }
             (merge node { 
               attestations-count: (+ (get attestations-count node) u1),
               reputation-score: (if (<= new-reputation u1000000) new-reputation u1000000)
             })))
    false
  )
)
