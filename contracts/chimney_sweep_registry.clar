;; title: chimney_sweep_registry
;; version: 1.0.0
;; summary: Smart contract for Chimney Sweep Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-REGISTERED u409)
(define-constant ERR-INVALID-RATING u400)

(define-data-var next-sweep-id uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map sweepers
  { sweeper-id: uint }
  {
    address: principal,
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    rating: uint,
    total-jobs: uint,
    registered-at: uint,
    active: bool
  }
)

(define-map service-history
  { job-id: uint }
  {
    sweeper-id: uint,
    customer: principal,
    property-address: (string-ascii 150),
    service-date: uint,
    cost-stx: uint,
    customer-rating: uint
  }
)

(define-map sweeper-by-address
  { address: principal }
  { sweeper-id: uint }
)

(define-public (register-sweeper (name (string-ascii 100)) (license-number (string-ascii 50)))
  (let
    ((sweeper-id (var-get next-sweep-id))
     (existing (map-get? sweeper-by-address { address: tx-sender })))
    (if (is-some existing)
      (err ERR-ALREADY-REGISTERED)
      (begin
        (map-set sweepers
          { sweeper-id: sweeper-id }
          {
            address: tx-sender,
            name: name,
            license-number: license-number,
            rating: u0,
            total-jobs: u0,
            registered-at: burn-block-height,
            active: true
          }
        )
        (map-set sweeper-by-address { address: tx-sender } { sweeper-id: sweeper-id })
        (var-set next-sweep-id (+ sweeper-id u1))
        (ok sweeper-id)
      )
    )
  )
)

(define-public (record-service-job (sweeper-id uint) (customer principal) (property-address (string-ascii 150)) (cost-stx uint))
  (let
    ((sweeper (map-get? sweepers { sweeper-id: sweeper-id }))
     (job-id (var-get next-sweep-id)))
    (if (is-none sweeper)
      (err ERR-NOT-FOUND)
      (begin
        (map-set service-history
          { job-id: job-id }
          {
            sweeper-id: sweeper-id,
            customer: customer,
            property-address: property-address,
            service-date: burn-block-height,
            cost-stx: cost-stx,
            customer-rating: u0
          }
        )
        (ok job-id)
      )
    )
  )
)

(define-public (rate-service (job-id uint) (rating uint))
  (let ((job (map-get? service-history { job-id: job-id })))
    (if (is-none job)
      (err ERR-NOT-FOUND)
      (if (or (> rating u5) (< rating u1))
        (err ERR-INVALID-RATING)
        (ok (map-set service-history { job-id: job-id } (merge (unwrap-panic job) { customer-rating: rating })))
      )
    )
  )
)

(define-public (deactivate-sweeper (sweeper-id uint))
  (let ((sweeper (map-get? sweepers { sweeper-id: sweeper-id })))
    (if (is-none sweeper)
      (err ERR-NOT-FOUND)
      (if (is-eq tx-sender (var-get contract-owner))
        (ok (map-set sweepers { sweeper-id: sweeper-id } (merge (unwrap-panic sweeper) { active: false })))
        (err ERR-UNAUTHORIZED)
      )
    )
  )
)

(define-read-only (get-sweeper-profile (sweeper-id uint))
  (map-get? sweepers { sweeper-id: sweeper-id })
)

(define-read-only (get-sweeper-by-address (address principal))
  (map-get? sweeper-by-address { address: address })
)

(define-read-only (get-job-details (job-id uint))
  (map-get? service-history { job-id: job-id })
)
