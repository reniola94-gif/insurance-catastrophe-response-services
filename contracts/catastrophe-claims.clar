
(define-map claims
  { claim-id: uint }
  {
    policyholder: principal,
    amount: uint,
    status: (string-ascii 20),
    surge-factor: uint,
    created-block: uint
  }
)

(define-map adjuster-deployments
  { adjuster-id: uint }
  {
    adjuster: principal,
    location: (string-ascii 100),
    claims-assigned: uint,
    active: bool
  }
)

(define-data-var claim-counter uint u0)
(define-data-var adjuster-counter uint u0)
(define-data-var disaster-surge-level uint u0)
(define-data-var contract-owner principal tx-sender)

(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-AMOUNT (err u400))
(define-constant ERR-CLAIM-NOT-FOUND (err u404))
(define-constant ERR-ADJUSTER-NOT-FOUND (err u405))

(define-public (file-claim (amount uint) (location (string-ascii 100)))
  (begin
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (let ((claim-id (var-get claim-counter)))
      (map-set claims
        { claim-id: claim-id }
        {
          policyholder: tx-sender,
          amount: amount,
          status: "pending",
          surge-factor: (var-get disaster-surge-level),
          created-block: u0
        }
      )
      (var-set claim-counter (+ claim-id u1))
      (ok claim-id)
    )
  )
)

(define-public (deploy-adjuster (location (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (let ((adjuster-id (var-get adjuster-counter)))
      (map-set adjuster-deployments
        { adjuster-id: adjuster-id }
        {
          adjuster: tx-sender,
          location: location,
          claims-assigned: u0,
          active: true
        }
      )
      (var-set adjuster-counter (+ adjuster-id u1))
      (ok adjuster-id)
    )
  )
)

(define-public (update-surge-level (new-level uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (var-set disaster-surge-level new-level)
    (ok new-level)
  )
)

(define-public (process-claim (claim-id uint) (approved bool))
  (let ((claim (map-get? claims { claim-id: claim-id })))
    (match claim
      claim-data
        (begin
          (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
          (map-set claims
            { claim-id: claim-id }
            (merge claim-data { status: (if approved "approved" "denied") })
          )
          (ok true)
        )
      ERR-CLAIM-NOT-FOUND
    )
  )
)

(define-public (assign-claim-to-adjuster (claim-id uint) (adjuster-id uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (let (
      (claim (map-get? claims { claim-id: claim-id }))
      (adjuster (map-get? adjuster-deployments { adjuster-id: adjuster-id }))
    )
      (match claim
        claim-data
          (match adjuster
            adjuster-data
              (begin
                (asserts! (get active adjuster-data) (err u409))
                (map-set adjuster-deployments
                  { adjuster-id: adjuster-id }
                  (merge adjuster-data { claims-assigned: (+ (get claims-assigned adjuster-data) u1) })
                )
                (ok true)
              )
            ERR-ADJUSTER-NOT-FOUND
          )
        ERR-CLAIM-NOT-FOUND
      )
    )
  )
)

(define-read-only (get-claim (claim-id uint))
  (map-get? claims { claim-id: claim-id })
)

(define-read-only (get-adjuster (adjuster-id uint))
  (map-get? adjuster-deployments { adjuster-id: adjuster-id })
)

(define-read-only (get-surge-level)
  (var-get disaster-surge-level)
)

(define-read-only (get-claim-count)
  (var-get claim-counter)
)

