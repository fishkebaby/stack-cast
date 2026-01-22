;; StackCast - Decentralized Backup and State Recovery
;; A simplified implementation for versioned state snapshots

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-version (err u103))
(define-constant err-time-locked (err u104))

;; Data Variables
(define-data-var snapshot-counter uint u0)

;; Data Maps
;; Store snapshots with versioning
(define-map snapshots
  { owner: principal, version: uint }
  {
    state-hash: (buff 32),
    timestamp: uint,
    block-height: uint,
    metadata: (string-ascii 256),
    time-lock: uint
  }
)

;; Track latest version per user
(define-map user-latest-version principal uint)

;; Backup node registry
(define-map backup-nodes
  principal
  {
    active: bool,
    stake-amount: uint,
    snapshots-stored: uint
  }
)

;; Recovery requests
(define-map recovery-requests
  { owner: principal, request-id: uint }
  {
    target-version: uint,
    initiated-at: uint,
    status: (string-ascii 20)
  }
)

;; Read-only functions
(define-read-only (get-snapshot (owner principal) (version uint))
  (map-get? snapshots { owner: owner, version: version })
)

(define-read-only (get-latest-version (owner principal))
  (default-to u0 (map-get? user-latest-version owner))
)

(define-read-only (get-backup-node (node principal))
  (map-get? backup-nodes node)
)

(define-read-only (get-total-snapshots)
  (var-get snapshot-counter)
)

;; Public functions

;; Create a new state snapshot
(define-public (create-snapshot (state-hash (buff 32)) (metadata (string-ascii 256)) (time-lock uint))
  (let
    (
      (current-version (+ (get-latest-version tx-sender) u1))
      (current-height block-height)
    )
    (asserts! (> time-lock u0) err-invalid-version)
    
    ;; Store the snapshot
    (map-set snapshots
      { owner: tx-sender, version: current-version }
      {
        state-hash: state-hash,
        timestamp: block-height,
        block-height: current-height,
        metadata: metadata,
        time-lock: time-lock
      }
    )
    
    ;; Update user's latest version
    (map-set user-latest-version tx-sender current-version)
    
    ;; Increment global counter
    (var-set snapshot-counter (+ (var-get snapshot-counter) u1))
    
    (ok current-version)
  )
)

;; Register as a backup node operator
(define-public (register-backup-node (stake-amount uint))
  (begin
    (asserts! (>= stake-amount u1000) (err u105)) ;; Minimum stake
    
    (map-set backup-nodes
      tx-sender
      {
        active: true,
        stake-amount: stake-amount,
        snapshots-stored: u0
      }
    )
    (ok true)
  )
)

;; Increment snapshot count for backup node
(define-public (record-backup-storage (node principal))
  (let
    (
      (node-data (unwrap! (map-get? backup-nodes node) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set backup-nodes
      node
      (merge node-data { snapshots-stored: (+ (get snapshots-stored node-data) u1) })
    )
    (ok true)
  )
)

;; Initiate recovery to a previous version
(define-public (initiate-recovery (target-version uint) (request-id uint))
  (let
    (
      (snapshot (unwrap! (get-snapshot tx-sender target-version) err-not-found))
      (current-height block-height)
    )
    ;; Check if time-lock has expired
    (asserts! (>= current-height (+ (get timestamp snapshot) (get time-lock snapshot))) err-time-locked)
    
    (map-set recovery-requests
      { owner: tx-sender, request-id: request-id }
      {
        target-version: target-version,
        initiated-at: current-height,
        status: "pending"
      }
    )
    (ok true)
  )
)

;; Complete recovery (simplified - would verify merkle proofs in production)
(define-public (complete-recovery (request-id uint))
  (let
    (
      (request (unwrap! (map-get? recovery-requests { owner: tx-sender, request-id: request-id }) err-not-found))
    )
    (asserts! (is-eq (get status request) "pending") err-unauthorized)
    
    (map-set recovery-requests
      { owner: tx-sender, request-id: request-id }
      (merge request { status: "completed" })
    )
    (ok (get target-version request))
  )
)

;; Deactivate backup node
(define-public (deactivate-backup-node)
  (let
    (
      (node-data (unwrap! (map-get? backup-nodes tx-sender) err-not-found))
    )
    (map-set backup-nodes
      tx-sender
      (merge node-data { active: false })
    )
    (ok true)
  )
)