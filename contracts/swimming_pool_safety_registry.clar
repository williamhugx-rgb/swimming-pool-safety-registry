;; title: swimming_pool_safety_registry
;; version: 1.0.0
;; summary: Smart contract for Swimming Pool Safety Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-map pools
  { pool-id: uint }
  {
    name: (string-ascii 100),
    owner: principal,
    location: (string-ascii 200),
    capacity: uint,
    safety-rating: uint,
    last-inspection: uint,
    is-active: bool
  }
)

(define-map inspections
  { inspection-id: uint }
  {
    pool-id: uint,
    inspector: principal,
    inspection-date: uint,
    violations-found: uint,
    passed: bool,
    notes: (string-ascii 500)
  }
)

(define-data-var next-pool-id uint u1)
(define-data-var next-inspection-id uint u1)
(define-data-var total-registered-pools uint u0)

(define-public (register-pool (name (string-ascii 100)) (location (string-ascii 200)) (capacity uint))
  (let
    (
      (pool-id (var-get next-pool-id))
    )
    (if (> capacity u0)
      (begin
        (map-set pools
          { pool-id: pool-id }
          {
            name: name,
            owner: tx-sender,
            location: location,
            capacity: capacity,
            safety-rating: u100,
            last-inspection: burn-block-height,
            is-active: true
          }
        )
        (var-set next-pool-id (+ pool-id u1))
        (var-set total-registered-pools (+ (var-get total-registered-pools) u1))
        (ok pool-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (submit-inspection (pool-id uint) (violations-found uint) (passed bool) (notes (string-ascii 500)))
  (let
    (
      (pool (map-get? pools { pool-id: pool-id }))
      (inspection-id (var-get next-inspection-id))
      (new-rating (if passed u100 (if (> violations-found u5) u40 u70)))
    )
    (match pool
      pool-data
      (begin
        (map-set inspections
          { inspection-id: inspection-id }
          {
            pool-id: pool-id,
            inspector: tx-sender,
            inspection-date: burn-block-height,
            violations-found: violations-found,
            passed: passed,
            notes: notes
          }
        )
        (map-set pools
          { pool-id: pool-id }
          (merge pool-data { safety-rating: new-rating, last-inspection: burn-block-height })
        )
        (var-set next-inspection-id (+ inspection-id u1))
        (ok inspection-id)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-pool (pool-id uint))
  (let
    (
      (pool (map-get? pools { pool-id: pool-id }))
    )
    (match pool
      pool-data
      (if (is-eq (get owner pool-data) tx-sender)
        (begin
          (map-set pools
            { pool-id: pool-id }
            (merge pool-data { is-active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-pool-info (pool-id uint))
  (map-get? pools { pool-id: pool-id })
)

(define-read-only (get-inspection-history (inspection-id uint))
  (map-get? inspections { inspection-id: inspection-id })
)

(define-read-only (get-pool-safety-rating (pool-id uint))
  (let
    (
      (pool (map-get? pools { pool-id: pool-id }))
    )
    (match pool
      pool-data
      (ok (get safety-rating pool-data))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-total-pools)
  (var-get total-registered-pools)
)
