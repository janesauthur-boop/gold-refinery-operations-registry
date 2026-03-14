;; title: gold_refinery_operations_registry
;; version: 1.0.0
;; summary: Smart contract for Gold Refinery Operations Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-WEIGHT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-PURITY u422)

(define-data-var refinery-counter uint u0)
(define-data-var batch-counter uint u0)

(define-map refineries
  {refinery-id: uint}
  {
    name: (string-ascii 100),
    owner: principal,
    location: (string-ascii 150),
    capacity: uint,
    created-at: uint,
    active: bool
  }
)

(define-map batches
  {batch-id: uint}
  {
    refinery-id: uint,
    raw-gold-weight: uint,
    refined-gold-weight: uint,
    purity-percentage: uint,
    processing-date: uint,
    completed: bool
  }
)

(define-map refinery-owners
  {owner: principal}
  {refinery-ids: (list 20 uint)}
)

(define-read-only (get-refinery (refinery-id uint))
  (map-get? refineries {refinery-id: refinery-id})
)

(define-read-only (get-batch (batch-id uint))
  (map-get? batches {batch-id: batch-id})
)

(define-read-only (get-total-refineries)
  (var-get refinery-counter)
)

(define-public (register-refinery (name (string-ascii 100)) (location (string-ascii 150)) (capacity uint))
  (let
    (
      (new-id (+ (var-get refinery-counter) u1))
    )
    (if (> capacity u0)
      (begin
        (map-set refineries
          {refinery-id: new-id}
          {
            name: name,
            owner: tx-sender,
            location: location,
            capacity: capacity,
            created-at: burn-block-height,
            active: true
          }
        )
        (var-set refinery-counter new-id)
        (ok new-id)
      )
      (err ERR-INVALID-WEIGHT)
    )
  )
)

(define-public (create-batch (refinery-id uint) (raw-weight uint) (refined-weight uint) (purity uint))
  (let
    (
      (refinery (map-get? refineries {refinery-id: refinery-id}))
      (new-batch-id (+ (var-get batch-counter) u1))
    )
    (match refinery
      refinery-data
        (if (and (is-eq (get owner refinery-data) tx-sender) (get active refinery-data))
          (if (and (> raw-weight u0) (> refined-weight u0) (<= purity u100))
            (begin
              (map-set batches
                {batch-id: new-batch-id}
                {
                  refinery-id: refinery-id,
                  raw-gold-weight: raw-weight,
                  refined-gold-weight: refined-weight,
                  purity-percentage: purity,
                  processing-date: burn-block-height,
                  completed: false
                }
              )
              (var-set batch-counter new-batch-id)
              (ok new-batch-id)
            )
            (err ERR-INVALID-PURITY)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (complete-batch (batch-id uint))
  (let
    (
      (batch (map-get? batches {batch-id: batch-id}))
    )
    (match batch
      batch-data
        (let
          (
            (refinery (map-get? refineries {refinery-id: (get refinery-id batch-data)}))
          )
          (match refinery
            refinery-data
              (if (is-eq (get owner refinery-data) tx-sender)
                (begin
                  (map-set batches
                    {batch-id: batch-id}
                    (merge batch-data {completed: true})
                  )
                  (ok true)
                )
                (err ERR-UNAUTHORIZED)
              )
            (err ERR-NOT-FOUND)
          )
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-refinery (refinery-id uint))
  (let
    (
      (refinery (map-get? refineries {refinery-id: refinery-id}))
    )
    (match refinery
      refinery-data
        (if (is-eq (get owner refinery-data) tx-sender)
          (begin
            (map-set refineries
              {refinery-id: refinery-id}
              (merge refinery-data {active: false})
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)
