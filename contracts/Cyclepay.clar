(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-registered (err u101))
(define-constant err-already-registered (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-insufficient-balance (err u104))
(define-constant err-invalid-recycler (err u105))
(define-constant err-cooldown-active (err u106))

(define-fungible-token cyclepay)

(define-map recyclers
  principal
  {
    total-recycled: uint,
    last-recycled: uint,
    reputation: uint,
    rewards-claimed: uint
  }
)

(define-map recycling-centers
  principal
  {
    verified: bool,
    total-processed: uint
  }
)

(define-map material-rewards
  uint
  {
    plastic: uint,
    glass: uint,
    paper: uint,
    metal: uint
  }
)

(define-data-var minimum-cooldown uint u86400)
(define-data-var rewards-pool uint u1000000)
(define-data-var total-recycled uint u0)

(define-public (register-recycler)
  (let
    (
      (recycler tx-sender)
    )
    (asserts! (is-none (map-get? recyclers recycler)) err-already-registered)
    (ok (map-set recyclers recycler {
      total-recycled: u0,
      last-recycled: u0,
      reputation: u0,
      rewards-claimed: u0
    }))
  )
)

(define-public (register-recycling-center)
  (let
    (
      (center tx-sender)
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set recycling-centers center {
      verified: true,
      total-processed: u0
    }))
  )
)

(define-public (submit-recycling (material-type uint) (amount uint))
  (let
    (
      (recycler tx-sender)
      (current-time stacks-block-height)
      (recycler-data (unwrap! (map-get? recyclers recycler) err-not-registered))
      (cooldown-passed (> (- current-time (get last-recycled recycler-data)) (var-get minimum-cooldown)))
    )
    (asserts! cooldown-passed err-cooldown-active)
    (asserts! (> amount u0) err-invalid-amount)
    (ok (map-set recyclers recycler
      (merge recycler-data {
        total-recycled: (+ (get total-recycled recycler-data) amount),
        last-recycled: current-time,
        reputation: (+ (get reputation recycler-data) u1)
      })
    ))
  )
)

(define-public (claim-rewards)
  (let
    (
      (recycler tx-sender)
      (recycler-data (unwrap! (map-get? recyclers recycler) err-not-registered))
      (unclaimed-recycling (- (get total-recycled recycler-data) (get rewards-claimed recycler-data)))
      (reward-amount (* unclaimed-recycling u10))
    )
    (asserts! (> unclaimed-recycling u0) err-invalid-amount)
    (asserts! (<= reward-amount (var-get rewards-pool)) err-insufficient-balance)
    (try! (ft-mint? cyclepay reward-amount recycler))
    (var-set rewards-pool (- (var-get rewards-pool) reward-amount))
    (ok (map-set recyclers recycler
      (merge recycler-data {
        rewards-claimed: (get total-recycled recycler-data)
      })
    ))
  )
)

(define-public (transfer-rewards (recipient principal) (amount uint))
  (let
    (
      (sender tx-sender)
    )
    (try! (ft-transfer? cyclepay amount sender recipient))
    (ok true)
  )
)

(define-read-only (get-recycler-info (recycler principal))
  (ok (map-get? recyclers recycler))
)

(define-read-only (get-recycling-center-info (center principal))
  (ok (map-get? recycling-centers center))
)

(define-read-only (get-rewards-pool)
  (ok (var-get rewards-pool))
)

(define-read-only (get-total-recycled)
  (ok (var-get total-recycled))
)