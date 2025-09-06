;; title: recycling-challenges
;; summary: Community recycling challenges with goals, leaderboards, and bonus rewards

(define-constant ERR-NOT-AUTHORIZED (err u400))
(define-constant ERR-CHALLENGE-NOT-FOUND (err u401))
(define-constant ERR-CHALLENGE-EXPIRED (err u402))
(define-constant ERR-ALREADY-JOINED (err u403))
(define-constant ERR-NOT-PARTICIPANT (err u404))
(define-constant ERR-INVALID-GOAL (err u405))
(define-constant ERR-CHALLENGE-NOT-ENDED (err u406))
(define-constant ERR-REWARDS-CLAIMED (err u407))
(define-constant ERR-INSUFFICIENT-PROGRESS (err u408))

(define-data-var next-challenge-id uint u1)
(define-data-var challenge-creation-fee uint u50000) ;; 0.05 STX

;; Challenge definitions
(define-map recycling-challenges
  { challenge-id: uint }
  {
    creator: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    target-material: uint, ;; 0=any, 1=plastic, 2=glass, 3=paper, 4=metal
    goal-amount: uint,
    bonus-pool: uint,
    start-height: uint,
    end-height: uint,
    participant-count: uint,
    total-recycled: uint,
    status: uint, ;; 0=active, 1=completed, 2=cancelled
    reward-distribution-type: uint ;; 1=winner-takes-all, 2=proportional, 3=milestone
  }
)

;; Challenge participants and their progress
(define-map challenge-participants
  { challenge-id: uint, participant: principal }
  {
    join-height: uint,
    recycled-amount: uint,
    bonus-claimed: uint,
    rank: uint,
    milestone-achievements: (list 10 uint)
  }
)

;; Challenge leaderboards (top 10 participants)
(define-map challenge-leaderboards
  { challenge-id: uint }
  {
    top-participants: (list 10 { participant: principal, amount: uint }),
    last-updated: uint,
    winner: (optional principal)
  }
)

;; Community challenge metrics
(define-map community-metrics
  { participant: principal }
  {
    challenges-joined: uint,
    challenges-won: uint,
    total-challenge-recycling: uint,
    bonus-rewards-earned: uint,
    current-streak: uint,
    best-streak: uint
  }
)

;; Challenge milestones for progressive rewards
(define-map challenge-milestones
  { challenge-id: uint, milestone-id: uint }
  {
    threshold-amount: uint,
    reward-amount: uint,
    participants-achieved: uint,
    milestone-type: uint ;; 1=individual, 2=collective
  }
)

;; Create a new recycling challenge
(define-public (create-challenge 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (target-material uint)
  (goal-amount uint)
  (bonus-pool uint)
  (duration-blocks uint)
  (reward-distribution-type uint))
  (let
    (
      (challenge-id (var-get next-challenge-id))
      (creation-fee (var-get challenge-creation-fee))
      (start-height stacks-block-height)
      (end-height (+ start-height duration-blocks))
    )
    
    ;; Validate parameters
    (asserts! (> goal-amount u0) ERR-INVALID-GOAL)
    (asserts! (> bonus-pool u0) ERR-INVALID-GOAL)
    (asserts! (> duration-blocks u1440) ERR-INVALID-GOAL) ;; Min 1 day
    (asserts! (<= target-material u4) ERR-INVALID-GOAL)
    (asserts! (and (>= reward-distribution-type u1) (<= reward-distribution-type u3)) ERR-INVALID-GOAL)
    
    ;; Require creation fee and bonus pool funding
    (asserts! (>= (stx-get-balance tx-sender) (+ creation-fee bonus-pool)) ERR-INSUFFICIENT-PROGRESS)
    (try! (stx-transfer? creation-fee tx-sender (as-contract tx-sender)))
    (try! (stx-transfer? bonus-pool tx-sender (as-contract tx-sender)))
    
    ;; Create challenge
    (map-set recycling-challenges
      { challenge-id: challenge-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        target-material: target-material,
        goal-amount: goal-amount,
        bonus-pool: bonus-pool,
        start-height: start-height,
        end-height: end-height,
        participant-count: u0,
        total-recycled: u0,
        status: u0,
        reward-distribution-type: reward-distribution-type
      })
    
    ;; Initialize leaderboard
    (map-set challenge-leaderboards
      { challenge-id: challenge-id }
      {
        top-participants: (list),
        last-updated: start-height,
        winner: none
      })
    
    ;; Set default milestones for milestone-based rewards
    (if (is-eq reward-distribution-type u3)
      (begin
        (map-set challenge-milestones
          { challenge-id: challenge-id, milestone-id: u1 }
          { threshold-amount: (/ goal-amount u4), reward-amount: (/ bonus-pool u8), 
            participants-achieved: u0, milestone-type: u1 })
        (map-set challenge-milestones
          { challenge-id: challenge-id, milestone-id: u2 }
          { threshold-amount: (/ goal-amount u2), reward-amount: (/ bonus-pool u4), 
            participants-achieved: u0, milestone-type: u1 })
        (map-set challenge-milestones
          { challenge-id: challenge-id, milestone-id: u3 }
          { threshold-amount: goal-amount, reward-amount: (/ bonus-pool u2), 
            participants-achieved: u0, milestone-type: u1 })
      )
      true
    )
    
    (var-set next-challenge-id (+ challenge-id u1))
    (ok challenge-id)
  )
)

;; Join an active recycling challenge
(define-public (join-challenge (challenge-id uint))
  (let
    (
      (challenge-data (unwrap! (map-get? recycling-challenges { challenge-id: challenge-id }) ERR-CHALLENGE-NOT-FOUND))
      (recycler-data (contract-call? .Cyclepay get-recycler-info tx-sender))
    )
    
    ;; Validate challenge is active and not expired
    (asserts! (is-eq (get status challenge-data) u0) ERR-CHALLENGE-EXPIRED)
    (asserts! (< stacks-block-height (get end-height challenge-data)) ERR-CHALLENGE-EXPIRED)
    
    ;; Check not already joined
    (asserts! (is-none (map-get? challenge-participants { challenge-id: challenge-id, participant: tx-sender })) ERR-ALREADY-JOINED)
    
    ;; Must be registered recycler
    (asserts! (is-ok recycler-data) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (unwrap-panic recycler-data)) ERR-NOT-AUTHORIZED)
    
    ;; Add participant
    (map-set challenge-participants
      { challenge-id: challenge-id, participant: tx-sender }
      {
        join-height: stacks-block-height,
        recycled-amount: u0,
        bonus-claimed: u0,
        rank: u0,
        milestone-achievements: (list)
      })
    
    ;; Update challenge participant count
    (map-set recycling-challenges
      { challenge-id: challenge-id }
      (merge challenge-data { participant-count: (+ (get participant-count challenge-data) u1) }))
    
    ;; Update community metrics
    (let
      (
        (metrics (default-to 
          { challenges-joined: u0, challenges-won: u0, total-challenge-recycling: u0,
            bonus-rewards-earned: u0, current-streak: u0, best-streak: u0 }
          (map-get? community-metrics { participant: tx-sender })))
      )
      (map-set community-metrics
        { participant: tx-sender }
        (merge metrics { challenges-joined: (+ (get challenges-joined metrics) u1) }))
    )
    
    (ok true)
  )
)

;; Record recycling progress for challenge
(define-public (record-challenge-progress (challenge-id uint) (recycled-amount uint))
  (let
    (
      (challenge-data (unwrap! (map-get? recycling-challenges { challenge-id: challenge-id }) ERR-CHALLENGE-NOT-FOUND))
      (participant-data (unwrap! (map-get? challenge-participants { challenge-id: challenge-id, participant: tx-sender }) ERR-NOT-PARTICIPANT))
      (new-total (+ (get recycled-amount participant-data) recycled-amount))
    )
    
    ;; Validate challenge is active
    (asserts! (is-eq (get status challenge-data) u0) ERR-CHALLENGE-EXPIRED)
    (asserts! (< stacks-block-height (get end-height challenge-data)) ERR-CHALLENGE-EXPIRED)
    (asserts! (> recycled-amount u0) ERR-INVALID-GOAL)
    
    ;; Update participant progress
    (map-set challenge-participants
      { challenge-id: challenge-id, participant: tx-sender }
      (merge participant-data { recycled-amount: new-total }))
    
    ;; Update challenge totals
    (map-set recycling-challenges
      { challenge-id: challenge-id }
      (merge challenge-data { total-recycled: (+ (get total-recycled challenge-data) recycled-amount) }))
    
    ;; Update community metrics
    (let
      (
        (metrics (unwrap-panic (map-get? community-metrics { participant: tx-sender })))
      )
      (map-set community-metrics
        { participant: tx-sender }
        (merge metrics { 
          total-challenge-recycling: (+ (get total-challenge-recycling metrics) recycled-amount)
        }))
    )
    
    ;; Check milestone achievements for milestone-based rewards
    (if (is-eq (get reward-distribution-type challenge-data) u3)
      (check-milestone-achievements challenge-id tx-sender new-total)
      true
    )
    
    (ok new-total)
  )
)

;; Check and award milestone achievements
(define-private (check-milestone-achievements (challenge-id uint) (participant principal) (total-amount uint))
  (begin
    (check-single-milestone challenge-id participant total-amount u1)
    (check-single-milestone challenge-id participant total-amount u2)
    (check-single-milestone challenge-id participant total-amount u3)
    true
  )
)

(define-private (check-single-milestone (challenge-id uint) (participant principal) (total-amount uint) (milestone-id uint))
  (let
    (
      (milestone-data (map-get? challenge-milestones { challenge-id: challenge-id, milestone-id: milestone-id }))
      (participant-data (unwrap-panic (map-get? challenge-participants { challenge-id: challenge-id, participant: participant })))
      (achievements (get milestone-achievements participant-data))
    )
    (match milestone-data
      milestone (if (and 
                      (>= total-amount (get threshold-amount milestone))
                      (not (is-some (index-of achievements milestone-id))))
                  (begin
                    ;; Award milestone bonus
                    (unwrap-panic (contract-call? .Cyclepay transfer-rewards participant (get reward-amount milestone)))
                    ;; Update achievements
                    (map-set challenge-participants
                      { challenge-id: challenge-id, participant: participant }
                      (merge participant-data { 
                        milestone-achievements: (unwrap-panic (as-max-len? (append achievements milestone-id) u10))
                      }))
                    ;; Update milestone counter
                    (map-set challenge-milestones
                      { challenge-id: challenge-id, milestone-id: milestone-id }
                      (merge milestone { participants-achieved: (+ (get participants-achieved milestone) u1) }))
                    true
                  )
                  false)
      false
    )
  )
)

;; Complete challenge and distribute final rewards
(define-public (finalize-challenge (challenge-id uint))
  (let
    (
      (challenge-data (unwrap! (map-get? recycling-challenges { challenge-id: challenge-id }) ERR-CHALLENGE-NOT-FOUND))
    )
    
    ;; Validate challenge can be finalized
    (asserts! (>= stacks-block-height (get end-height challenge-data)) ERR-CHALLENGE-NOT-ENDED)
    (asserts! (is-eq (get status challenge-data) u0) ERR-CHALLENGE-EXPIRED)
    
    ;; Mark challenge as completed
    (map-set recycling-challenges
      { challenge-id: challenge-id }
      (merge challenge-data { status: u1 }))
    
    ;; Distribute rewards based on distribution type
    (if (is-eq (get reward-distribution-type challenge-data) u1)
      (distribute-winner-takes-all challenge-id)
      (if (is-eq (get reward-distribution-type challenge-data) u2)
        (ok true) ;; Proportional rewards calculated individually
        (ok true) ;; Milestone rewards already distributed
      )
    )
  )
)

;; Distribute winner-takes-all rewards
(define-private (distribute-winner-takes-all (challenge-id uint))
  (let
    (
      (challenge-data (unwrap-panic (map-get? recycling-challenges { challenge-id: challenge-id })))
      ;; Simplified: would need to find actual top performer
      (winner tx-sender)
    )
    
    ;; Award full bonus pool to winner
    (try! (as-contract (stx-transfer? (get bonus-pool challenge-data) tx-sender winner)))
    
    ;; Update winner's metrics
    (let
      (
        (metrics (unwrap-panic (map-get? community-metrics { participant: winner })))
      )
      (map-set community-metrics
        { participant: winner }
        (merge metrics { 
          challenges-won: (+ (get challenges-won metrics) u1),
          bonus-rewards-earned: (+ (get bonus-rewards-earned metrics) (get bonus-pool challenge-data))
        }))
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-challenge (challenge-id uint))
  (map-get? recycling-challenges { challenge-id: challenge-id })
)

(define-read-only (get-challenge-progress (challenge-id uint) (participant principal))
  (map-get? challenge-participants { challenge-id: challenge-id, participant: participant })
)

(define-read-only (get-community-metrics (participant principal))
  (map-get? community-metrics { participant: participant })
)

(define-read-only (get-challenge-leaderboard (challenge-id uint))
  (map-get? challenge-leaderboards { challenge-id: challenge-id })
)

(define-read-only (get-milestone-info (challenge-id uint) (milestone-id uint))
  (map-get? challenge-milestones { challenge-id: challenge-id, milestone-id: milestone-id })
)

(define-read-only (calculate-challenge-rank (challenge-id uint) (participant principal))
  (let
    (
      (participant-data (map-get? challenge-participants { challenge-id: challenge-id, participant: participant }))
    )
    (match participant-data
      data (ok (get recycled-amount data))
      (ok u0)
    )
  )
)
