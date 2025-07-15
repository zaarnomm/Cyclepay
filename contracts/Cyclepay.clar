(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-registered (err u101))
(define-constant err-already-registered (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-insufficient-balance (err u104))
(define-constant err-invalid-recycler (err u105))
(define-constant err-cooldown-active (err u106))
(define-constant err-invalid-partnership (err u107))
(define-constant err-request-not-found (err u108))
(define-constant err-request-expired (err u109))
(define-constant err-already-fulfilled (err u110))
(define-constant err-insufficient-bid (err u111))
(define-constant err-invalid-status (err u112))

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
(define-data-var next-request-id uint u1)
(define-data-var partnership-fee uint u50)

(define-map recycling-requests
  uint
  {
    center: principal,
    material-type: uint,
    quantity-needed: uint,
    premium-rate: uint,
    expiry-height: uint,
    status: uint,
    winning-bid: uint,
    winning-recycler: (optional principal)
  }
)

(define-map request-bids
  {request-id: uint, recycler: principal}
  {
    bid-amount: uint,
    estimated-delivery: uint,
    commitment-bond: uint
  }
)

(define-map partnership-scores
  {center: principal, recycler: principal}
  {
    completed-requests: uint,
    total-volume: uint,
    reliability-score: uint,
    partnership-level: uint
  }
)

(define-map active-partnerships
  principal
  {
    partner: principal,
    partnership-type: uint,
    start-height: uint,
    performance-bonus: uint,
    exclusive-contract: bool
  }
)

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

(define-public (create-recycling-request (material-type uint) (quantity-needed uint) (premium-rate uint) (duration-blocks uint))
  (let
    (
      (request-id (var-get next-request-id))
      (center tx-sender)
      (expiry-height (+ stacks-block-height duration-blocks))
      (center-data (unwrap! (map-get? recycling-centers center) err-invalid-recycler))
    )
    (asserts! (get verified center-data) err-invalid-recycler)
    (asserts! (> quantity-needed u0) err-invalid-amount)
    (asserts! (> premium-rate u0) err-invalid-amount)
    (asserts! (> duration-blocks u1440) err-invalid-amount)
    (map-set recycling-requests request-id {
      center: center,
      material-type: material-type,
      quantity-needed: quantity-needed,
      premium-rate: premium-rate,
      expiry-height: expiry-height,
      status: u0,
      winning-bid: u0,
      winning-recycler: none
    })
    (var-set next-request-id (+ request-id u1))
    (ok request-id)
  )
)

(define-public (place-bid (request-id uint) (bid-amount uint) (estimated-delivery uint))
  (let
    (
      (recycler tx-sender)
      (request-data (unwrap! (map-get? recycling-requests request-id) err-request-not-found))
      (recycler-data (unwrap! (map-get? recyclers recycler) err-not-registered))
      (commitment-bond (/ (* bid-amount u10) u100))
    )
    (asserts! (< stacks-block-height (get expiry-height request-data)) err-request-expired)
    (asserts! (is-eq (get status request-data) u0) err-already-fulfilled)
    (asserts! (> bid-amount u0) err-invalid-amount)
    (asserts! (<= commitment-bond (ft-get-balance cyclepay recycler)) err-insufficient-balance)
    (try! (ft-transfer? cyclepay commitment-bond recycler (as-contract tx-sender)))
    (ok (map-set request-bids {request-id: request-id, recycler: recycler} {
      bid-amount: bid-amount,
      estimated-delivery: estimated-delivery,
      commitment-bond: commitment-bond
    }))
  )
)

(define-public (accept-bid (request-id uint) (chosen-recycler principal))
  (let
    (
      (center tx-sender)
      (request-data (unwrap! (map-get? recycling-requests request-id) err-request-not-found))
      (bid-data (unwrap! (map-get? request-bids {request-id: request-id, recycler: chosen-recycler}) err-insufficient-bid))
    )
    (asserts! (is-eq (get center request-data) center) err-owner-only)
    (asserts! (< stacks-block-height (get expiry-height request-data)) err-request-expired)
    (asserts! (is-eq (get status request-data) u0) err-already-fulfilled)
    (map-set recycling-requests request-id
      (merge request-data {
        status: u1,
        winning-bid: (get bid-amount bid-data),
        winning-recycler: (some chosen-recycler)
      })
    )
    (ok true)
  )
)

(define-public (fulfill-request (request-id uint))
  (let
    (
      (recycler tx-sender)
      (request-data (unwrap! (map-get? recycling-requests request-id) err-request-not-found))
      (bid-data (unwrap! (map-get? request-bids {request-id: request-id, recycler: recycler}) err-insufficient-bid))
      (center (get center request-data))
      (premium-reward (* (get quantity-needed request-data) (get premium-rate request-data)))
      (partnership-key {center: center, recycler: recycler})
      (current-partnership (default-to {completed-requests: u0, total-volume: u0, reliability-score: u0, partnership-level: u0} 
                                       (map-get? partnership-scores partnership-key)))
    )
    (asserts! (is-eq (some recycler) (get winning-recycler request-data)) err-invalid-partnership)
    (asserts! (is-eq (get status request-data) u1) err-invalid-status)
    (try! (ft-mint? cyclepay premium-reward recycler))
    (try! (ft-transfer? cyclepay (get commitment-bond bid-data) (as-contract tx-sender) recycler))
    (map-set recycling-requests request-id
      (merge request-data {status: u2})
    )
    (map-set partnership-scores partnership-key {
      completed-requests: (+ (get completed-requests current-partnership) u1),
      total-volume: (+ (get total-volume current-partnership) (get quantity-needed request-data)),
      reliability-score: (+ (get reliability-score current-partnership) u10),
      partnership-level: (if (> (get completed-requests current-partnership) u5) u2 u1)
    })
    (ok true)
  )
)

(define-public (establish-partnership (partner principal) (partnership-type uint))
  (let
    (
      (initiator tx-sender)
      (partnership-key {center: initiator, recycler: partner})
      (existing-score (map-get? partnership-scores partnership-key))
      (fee-amount (var-get partnership-fee))
    )
    (asserts! (is-some existing-score) err-invalid-partnership)
    (asserts! (>= (get completed-requests (unwrap-panic existing-score)) u3) err-invalid-partnership)
    (asserts! (<= fee-amount (ft-get-balance cyclepay initiator)) err-insufficient-balance)
    (try! (ft-transfer? cyclepay fee-amount initiator (as-contract tx-sender)))
    (ok (map-set active-partnerships initiator {
      partner: partner,
      partnership-type: partnership-type,
      start-height: stacks-block-height,
      performance-bonus: (if (is-eq partnership-type u2) u25 u10),
      exclusive-contract: (is-eq partnership-type u2)
    }))
  )
)

(define-public (claim-partnership-bonus)
  (let
    (
      (claimer tx-sender)
      (partnership-data (unwrap! (map-get? active-partnerships claimer) err-invalid-partnership))
      (partner (get partner partnership-data))
      (partnership-key {center: claimer, recycler: partner})
      (score-data (unwrap! (map-get? partnership-scores partnership-key) err-invalid-partnership))
      (bonus-multiplier (get performance-bonus partnership-data))
      (volume-bonus (* (get total-volume score-data) bonus-multiplier))
    )
    (asserts! (> (- stacks-block-height (get start-height partnership-data)) u14400) err-cooldown-active)
    (asserts! (> (get completed-requests score-data) u0) err-invalid-amount)
    (try! (ft-mint? cyclepay volume-bonus claimer))
    (ok (map-set active-partnerships claimer
      (merge partnership-data {start-height: stacks-block-height})
    ))
  )
)

(define-read-only (get-recycling-request (request-id uint))
  (ok (map-get? recycling-requests request-id))
)

(define-read-only (get-request-bid (request-id uint) (recycler principal))
  (ok (map-get? request-bids {request-id: request-id, recycler: recycler}))
)

(define-read-only (get-partnership-score (center principal) (recycler principal))
  (ok (map-get? partnership-scores {center: center, recycler: recycler}))
)

(define-read-only (get-active-partnership (principal-address principal))
  (ok (map-get? active-partnerships principal-address))
)

(define-read-only (get-next-request-id)
  (ok (var-get next-request-id))
)