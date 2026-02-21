;; title: environmental_fine_collection_registry
;; version: 1.0.0
;; summary: Smart contract for Environmental Fine Collection Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-ALREADY-PAID u409)
(define-constant ERR-NOT-ENFORCER u403)

(define-data-var total-fines-collected uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map fines
  { fine-id: uint }
  {
    violator: principal,
    amount: uint,
    reason: (string-ascii 100),
    issued-at: uint,
    paid: bool,
    paid-at: uint
  }
)

(define-map fine-counter
  { counter: (string-ascii 10) }
  { count: uint }
)

(define-map enforcers
  { address: principal }
  { active: bool }
)

(define-data-var fine-id-counter uint u1)

(define-public (issue-fine (violator principal) (amount uint) (reason (string-ascii 100)))
  (begin
    (asserts! (is-enforcer tx-sender) (err ERR-NOT-ENFORCER))
    (asserts! (> amount u0) (err ERR-INVALID-AMOUNT))
    (let ((fine-id (var-get fine-id-counter)))
      (map-set fines
        { fine-id: fine-id }
        {
          violator: violator,
          amount: amount,
          reason: reason,
          issued-at: burn-block-height,
          paid: false,
          paid-at: u0
        }
      )
      (var-set fine-id-counter (+ fine-id u1))
      (ok fine-id)
    )
  )
)

(define-public (pay-fine (fine-id uint))
  (let ((fine-data (map-get? fines { fine-id: fine-id })))
    (match fine-data
      fine-record
        (begin
          (asserts! (not (get paid fine-record)) (err ERR-ALREADY-PAID))
          (asserts! (is-eq tx-sender (get violator fine-record)) (err ERR-UNAUTHORIZED))
          (try! (stx-transfer? (get amount fine-record) tx-sender (var-get contract-owner)))
          (map-set fines
            { fine-id: fine-id }
            (merge fine-record
              {
                paid: true,
                paid-at: burn-block-height
              }
            )
          )
          (var-set total-fines-collected (+ (var-get total-fines-collected) (get amount fine-record)))
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (register-enforcer (enforcer principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (map-set enforcers { address: enforcer } { active: true })
    (ok true)
  )
)

(define-public (revoke-enforcer (enforcer principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (map-set enforcers { address: enforcer } { active: false })
    (ok true)
  )
)

(define-read-only (get-fine (fine-id uint))
  (map-get? fines { fine-id: fine-id })
)

(define-read-only (get-total-collected)
  (ok (var-get total-fines-collected))
)

(define-read-only (is-enforcer (address principal))
  (match (map-get? enforcers { address: address })
    enforcer-data (get active enforcer-data)
    false
  )
)
