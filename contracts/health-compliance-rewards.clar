;; title: health-compliance-rewards
;; version: 1.0.0
;; summary: Token rewards for patients maintaining medication adherence and healthcare providers supporting compliance
;; description: This contract implements a comprehensive reward system that incentivizes medication adherence
;;              through token rewards and gamification elements while supporting healthcare providers

;; traits
;;

;; token definitions
;; Fungible token for health compliance rewards
(define-fungible-token health-token)

;; constants
(define-constant ERR-UNAUTHORIZED (err u4001))
(define-constant ERR-NOT-FOUND (err u4002))
(define-constant ERR-INVALID-INPUT (err u4003))
(define-constant ERR-INSUFFICIENT-BALANCE (err u4004))
(define-constant ERR-REWARD-EXPIRED (err u4005))
(define-constant ERR-ALREADY-CLAIMED (err u4006))
(define-constant ERR-INVALID-MILESTONE (err u4007))
(define-constant ERR-PROVIDER-LIMIT-EXCEEDED (err u4008))

(define-constant CONTRACT-OWNER tx-sender)
(define-constant TOKEN-DECIMALS u6) ;; 6 decimal places
(define-constant BASE-REWARD-AMOUNT u100000000) ;; 100 tokens with 6 decimals
(define-constant ADHERENCE-BONUS-MULTIPLIER u2) ;; 2x bonus for high adherence
(define-constant STREAK-BONUS-THRESHOLD u7) ;; 7 days for streak bonus
(define-constant PROVIDER-REWARD-PERCENTAGE u10) ;; 10% of patient rewards go to providers

;; Reward tiers based on adherence rates
(define-constant TIER-BRONZE u70)   ;; 70% adherence
(define-constant TIER-SILVER u80)   ;; 80% adherence
(define-constant TIER-GOLD u90)     ;; 90% adherence
(define-constant TIER-PLATINUM u95) ;; 95% adherence

;; Maximum rewards per period to prevent abuse
(define-constant MAX-DAILY-PATIENT-REWARDS u500000000)  ;; 500 tokens
(define-constant MAX-DAILY-PROVIDER-REWARDS u1000000000) ;; 1000 tokens
(define-constant MAX-MILESTONE-REWARDS u2000000000)     ;; 2000 tokens

;; data vars
(define-data-var total-tokens-minted uint u0)
(define-data-var total-rewards-distributed uint u0)
(define-data-var rewards-system-enabled bool true)
(define-data-var token-mint-limit uint u1000000000000000) ;; 1 billion tokens total supply
(define-data-var authorized-minters (list 20 principal) (list))
(define-data-var reward-multiplier-active bool true)
(define-data-var community-pool-balance uint u0)

;; data maps
;; Patient reward balances and history
(define-map patient-rewards
  { patient: principal }
  {
    total-earned: uint,
    total-claimed: uint,
    current-streak: uint, ;; Days of consecutive adherence
    longest-streak: uint,
    tier-level: (string-ascii 20),
    last-reward-date: uint,
    adherence-score: uint, ;; Current adherence percentage
    bonus-multiplier: uint,
    lifetime-medications: uint,
    achievement-count: uint
  }
)

;; Healthcare provider rewards and incentives
(define-map provider-rewards
  { provider: principal }
  {
    total-earned: uint,
    total-claimed: uint,
    patients-supported: uint,
    average-patient-improvement: uint,
    quality-bonus: uint,
    last-reward-date: uint,
    provider-tier: (string-ascii 20),
    specialization-bonus: uint,
    community-contributions: uint,
    performance-rating: uint
  }
)

;; Reward milestones and achievements
(define-map patient-milestones
  { patient: principal, milestone-id: uint }
  {
    milestone-name: (string-ascii 50),
    milestone-type: (string-ascii 30), ;; adherence, streak, improvement, etc.
    target-value: uint,
    current-progress: uint,
    reward-amount: uint,
    achieved: bool,
    achieved-date: (optional uint),
    claimed: bool,
    expiry-date: uint
  }
)

;; Daily reward claims tracking
(define-map daily-reward-claims
  { participant: principal, date: uint }
  {
    adherence-rewards: uint,
    streak-bonuses: uint,
    milestone-rewards: uint,
    provider-bonuses: uint,
    total-claimed: uint,
    claim-transactions: (list 20 uint) ;; Transaction amounts
  }
)

;; Reward pools for different categories
(define-map reward-pools
  { pool-type: (string-ascii 30) }
  {
    pool-balance: uint,
    total-allocated: uint,
    daily-distribution-limit: uint,
    participants-count: uint,
    last-refill-date: uint,
    pool-multiplier: uint,
    minimum-balance: uint,
    auto-refill-enabled: bool
  }
)

;; Gamification elements and challenges
(define-map health-challenges
  { challenge-id: uint }
  {
    challenge-name: (string-ascii 60),
    challenge-description: (string-ascii 200),
    challenge-type: (string-ascii 30), ;; individual, community, provider
    start-date: uint,
    end-date: uint,
    target-metric: (string-ascii 40),
    target-value: uint,
    reward-pool: uint,
    participants: (list 100 principal),
    current-leaders: (list 10 principal),
    completion-rate: uint,
    is-active: bool
  }
)

;; Token staking and governance
(define-map token-staking
  { staker: principal }
  {
    staked-amount: uint,
    staking-start-date: uint,
    staking-duration: uint, ;; in days
    reward-rate: uint, ;; percentage per year
    unclaimed-rewards: uint,
    last-claim-date: uint,
    voting-power: uint,
    early-withdrawal-penalty: uint
  }
)

;; Community governance and voting
(define-map governance-proposals
  { proposal-id: uint }
  {
    proposal-title: (string-ascii 100),
    proposal-description: (string-ascii 300),
    proposer: principal,
    proposal-type: (string-ascii 40), ;; reward-change, feature-add, policy-update
    voting-start: uint,
    voting-end: uint,
    yes-votes: uint,
    no-votes: uint,
    total-voting-power: uint,
    execution-status: (string-ascii 20),
    minimum-quorum: uint
  }
)

;; public functions

;; Claim adherence rewards for patients
(define-public (claim-adherence-reward
  (adherence-rate uint)
  (medications-taken uint)
  (streak-days uint)
  )
  (let (
    (patient tx-sender)
    (current-date (/ stacks-stacks-block-height u144))
    (base-reward (calculate-adherence-reward adherence-rate))
    (streak-bonus (calculate-streak-bonus streak-days))
    (tier-multiplier (get-tier-multiplier adherence-rate))
    (total-reward (* (+ base-reward streak-bonus) tier-multiplier))
  )
    (asserts! (var-get rewards-system-enabled) ERR-UNAUTHORIZED)
    (asserts! (<= adherence-rate u100) ERR-INVALID-INPUT)
    (asserts! (> medications-taken u0) ERR-INVALID-INPUT)
    
    ;; Check daily limits
    (let (
      (today-claims (get-daily-claims patient current-date))
    )
      (asserts! (<= (+ (get total-claimed today-claims) total-reward) MAX-DAILY-PATIENT-REWARDS) ERR-REWARD-EXPIRED)
    )
    
    ;; Update patient rewards record
    (let (
      (current-patient-data (default-to
        {
          total-earned: u0,
          total-claimed: u0,
          current-streak: u0,
          longest-streak: u0,
          tier-level: "bronze",
          last-reward-date: u0,
          adherence-score: u0,
          bonus-multiplier: u1,
          lifetime-medications: u0,
          achievement-count: u0
        }
        (map-get? patient-rewards { patient: patient })
      ))
    )
      (map-set patient-rewards
        { patient: patient }
        (merge current-patient-data
          {
            total-earned: (+ (get total-earned current-patient-data) total-reward),
            current-streak: streak-days,
            longest-streak: (if (> streak-days (get longest-streak current-patient-data)) streak-days (get longest-streak current-patient-data)),
            tier-level: (get-tier-name adherence-rate),
            last-reward-date: current-date,
            adherence-score: adherence-rate,
            lifetime-medications: (+ (get lifetime-medications current-patient-data) medications-taken)
          }
        )
      )
    )
    
    ;; Record daily claim
    (update-daily-claims patient current-date total-reward "adherence")
    
    ;; Mint and transfer tokens
    (try! (ft-mint? health-token total-reward patient))
    (var-set total-tokens-minted (+ (var-get total-tokens-minted) total-reward))
    (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) total-reward))
    
    ;; Check for milestone achievements
    (check-milestone-achievements patient adherence-rate streak-days)
    
    (ok total-reward)
  )
)

;; Claim provider rewards for supporting patient adherence
(define-public (claim-provider-reward
  (patients-helped uint)
  (average-improvement uint)
  (quality-metrics uint)
  )
  (let (
    (provider tx-sender)
    (current-date (/ stacks-block-height u144))
    (base-provider-reward (calculate-provider-reward patients-helped average-improvement))
    (quality-bonus (calculate-quality-bonus quality-metrics))
    (total-provider-reward (+ base-provider-reward quality-bonus))
  )
    (asserts! (var-get rewards-system-enabled) ERR-UNAUTHORIZED)
    (asserts! (> patients-helped u0) ERR-INVALID-INPUT)
    (asserts! (<= average-improvement u100) ERR-INVALID-INPUT)
    
    ;; Check daily limits
    (let (
      (today-claims (get-daily-claims provider current-date))
    )
      (asserts! (<= (+ (get total-claimed today-claims) total-provider-reward) MAX-DAILY-PROVIDER-REWARDS) ERR-PROVIDER-LIMIT-EXCEEDED)
    )
    
    ;; Update provider rewards
    (let (
      (current-provider-data (default-to
        {
          total-earned: u0,
          total-claimed: u0,
          patients-supported: u0,
          average-patient-improvement: u0,
          quality-bonus: u0,
          last-reward-date: u0,
          provider-tier: "standard",
          specialization-bonus: u0,
          community-contributions: u0,
          performance-rating: u70
        }
        (map-get? provider-rewards { provider: provider })
      ))
    )
      (map-set provider-rewards
        { provider: provider }
        (merge current-provider-data
          {
            total-earned: (+ (get total-earned current-provider-data) total-provider-reward),
            patients-supported: (+ (get patients-supported current-provider-data) patients-helped),
            average-patient-improvement: average-improvement,
            quality-bonus: quality-bonus,
            last-reward-date: current-date,
            performance-rating: quality-metrics
          }
        )
      )
    )
    
    ;; Record daily claim
    (update-daily-claims provider current-date total-provider-reward "provider")
    
    ;; Mint and transfer tokens
    (try! (ft-mint? health-token total-provider-reward provider))
    (var-set total-tokens-minted (+ (var-get total-tokens-minted) total-provider-reward))
    (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) total-provider-reward))
    
    (ok total-provider-reward)
  )
)

;; Claim milestone achievement rewards
(define-public (claim-milestone-reward (milestone-id uint))
  (let (
    (participant tx-sender)
    (milestone-key { patient: participant, milestone-id: milestone-id })
  )
    (asserts! (var-get rewards-system-enabled) ERR-UNAUTHORIZED)
    
    (match (map-get? patient-milestones milestone-key)
      milestone
      (begin
        (asserts! (get achieved milestone) ERR-INVALID-MILESTONE)
        (asserts! (not (get claimed milestone)) ERR-ALREADY-CLAIMED)
        
        ;; Check if milestone hasn't expired
        (asserts! (< stacks-block-height (get expiry-date milestone)) ERR-REWARD-EXPIRED)
        
        ;; Mark as claimed
        (map-set patient-milestones
          milestone-key
          (merge milestone { claimed: true })
        )
        
        ;; Mint and transfer reward tokens
        (let (
          (reward-amount (get reward-amount milestone))
        )
          (try! (ft-mint? health-token reward-amount participant))
          (var-set total-tokens-minted (+ (var-get total-tokens-minted) reward-amount))
          
          ;; Update daily claims
          (let (
            (current-date (/ stacks-block-height u144))
          )
            (update-daily-claims participant current-date reward-amount "milestone")
          )
          
          (ok reward-amount)
        )
      )
      ERR-NOT-FOUND
    )
  )
)

;; Stake tokens for governance and additional rewards
(define-public (stake-tokens 
  (amount uint)
  (duration-days uint)
  )
  (let (
    (staker tx-sender)
    (reward-rate (calculate-staking-rate duration-days))
  )
    (asserts! (var-get rewards-system-enabled) ERR-UNAUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-INPUT)
    (asserts! (>= duration-days u30) ERR-INVALID-INPUT) ;; Minimum 30 days
    (asserts! (<= duration-days u1095) ERR-INVALID-INPUT) ;; Maximum 3 years
    
    ;; Check user has sufficient balance
    (asserts! (>= (ft-get-balance health-token staker) amount) ERR-INSUFFICIENT-BALANCE)
    
    ;; Transfer tokens to contract for staking
    (try! (ft-burn? health-token amount staker))
    
    ;; Record staking details
    (map-set token-staking
      { staker: staker }
      {
        staked-amount: amount,
        staking-start-date: stacks-block-height,
        staking-duration: duration-days,
        reward-rate: reward-rate,
        unclaimed-rewards: u0,
        last-claim-date: stacks-block-height,
        voting-power: (calculate-voting-power amount duration-days),
        early-withdrawal-penalty: (calculate-withdrawal-penalty duration-days)
      }
    )
    
    (ok true)
  )
)

;; Create health challenge for community engagement
(define-public (create-health-challenge
  (challenge-name (string-ascii 60))
  (challenge-description (string-ascii 200))
  (challenge-type (string-ascii 30))
  (duration-days uint)
  (target-metric (string-ascii 40))
  (target-value uint)
  (reward-pool uint)
  )
  (let (
    (organizer tx-sender)
    (challenge-id (+ (var-get total-rewards-distributed) u1))
  )
    (asserts! (var-get rewards-system-enabled) ERR-UNAUTHORIZED)
    (asserts! (> (len challenge-name) u0) ERR-INVALID-INPUT)
    (asserts! (> duration-days u0) ERR-INVALID-INPUT)
    (asserts! (<= duration-days u90) ERR-INVALID-INPUT) ;; Max 90 days
    (asserts! (> reward-pool u0) ERR-INVALID-INPUT)
    
    ;; Check if organizer has sufficient balance for reward pool
    (asserts! (>= (ft-get-balance health-token organizer) reward-pool) ERR-INSUFFICIENT-BALANCE)
    
    ;; Transfer reward pool to contract
    (try! (ft-burn? health-token reward-pool organizer))
    
    ;; Create challenge
    (map-set health-challenges
      { challenge-id: challenge-id }
      {
        challenge-name: challenge-name,
        challenge-description: challenge-description,
        challenge-type: challenge-type,
        start-date: stacks-block-height,
        end-date: (+ stacks-block-height (* duration-days u144)),
        target-metric: target-metric,
        target-value: target-value,
        reward-pool: reward-pool,
        participants: (list),
        current-leaders: (list),
        completion-rate: u0,
        is-active: true
      }
    )
    
    (ok challenge-id)
  )
)

;; read only functions

;; Get patient reward information
(define-read-only (get-patient-rewards (patient principal))
  (map-get? patient-rewards { patient: patient })
)

;; Get provider reward information
(define-read-only (get-provider-rewards (provider principal))
  (map-get? provider-rewards { provider: provider })
)

;; Get milestone information
(define-read-only (get-milestone (patient principal) (milestone-id uint))
  (map-get? patient-milestones { patient: patient, milestone-id: milestone-id })
)

;; Get daily reward claims
(define-read-only (get-daily-claims (participant principal) (date uint))
  (default-to
    {
      adherence-rewards: u0,
      streak-bonuses: u0,
      milestone-rewards: u0,
      provider-bonuses: u0,
      total-claimed: u0,
      claim-transactions: (list)
    }
    (map-get? daily-reward-claims { participant: participant, date: date })
  )
)

;; Get token balance
(define-read-only (get-token-balance (account principal))
  (ft-get-balance health-token account)
)

;; Get reward system statistics
(define-read-only (get-reward-stats)
  {
    total-tokens-minted: (var-get total-tokens-minted),
    total-rewards-distributed: (var-get total-rewards-distributed),
    rewards-system-enabled: (var-get rewards-system-enabled),
    community-pool-balance: (var-get community-pool-balance),
    token-mint-limit: (var-get token-mint-limit)
  }
)

;; Get health challenge information
(define-read-only (get-health-challenge (challenge-id uint))
  (map-get? health-challenges { challenge-id: challenge-id })
)

;; Get staking information
(define-read-only (get-staking-info (staker principal))
  (map-get? token-staking { staker: staker })
)

;; private functions

;; Calculate adherence-based reward
(define-private (calculate-adherence-reward (adherence-rate uint))
  (if (>= adherence-rate TIER-PLATINUM)
    (* BASE-REWARD-AMOUNT u4) ;; 4x for platinum
    (if (>= adherence-rate TIER-GOLD)
      (* BASE-REWARD-AMOUNT u3) ;; 3x for gold
      (if (>= adherence-rate TIER-SILVER)
        (* BASE-REWARD-AMOUNT u2) ;; 2x for silver
        BASE-REWARD-AMOUNT ;; 1x for bronze
      )
    )
  )
)

;; Calculate streak bonus
(define-private (calculate-streak-bonus (streak-days uint))
  (if (>= streak-days u30)
    (* BASE-REWARD-AMOUNT u2) ;; 2x bonus for 30+ day streak
    (if (>= streak-days u14)
      BASE-REWARD-AMOUNT ;; 1x bonus for 14+ day streak
      (if (>= streak-days STREAK-BONUS-THRESHOLD)
        (/ BASE-REWARD-AMOUNT u2) ;; 0.5x bonus for 7+ day streak
        u0 ;; No streak bonus
      )
    )
  )
)

;; Get tier multiplier
(define-private (get-tier-multiplier (adherence-rate uint))
  (if (var-get reward-multiplier-active)
    (if (>= adherence-rate TIER-PLATINUM) u3
      (if (>= adherence-rate TIER-GOLD) u2
        (if (>= adherence-rate TIER-SILVER) u1
          u1
        )
      )
    )
    u1
  )
)

;; Get tier name
(define-private (get-tier-name (adherence-rate uint))
  (if (>= adherence-rate TIER-PLATINUM) "platinum"
    (if (>= adherence-rate TIER-GOLD) "gold"
      (if (>= adherence-rate TIER-SILVER) "silver"
        "bronze"
      )
    )
  )
)

;; Calculate provider reward
(define-private (calculate-provider-reward (patients-helped uint) (improvement uint))
  (let (
    (base-provider-reward (* patients-helped BASE-REWARD-AMOUNT))
    (improvement-bonus (/ (* base-provider-reward improvement) u100))
  )
    (/ (+ base-provider-reward improvement-bonus) u10) ;; 10% of patient equivalent
  )
)

;; Calculate quality bonus for providers
(define-private (calculate-quality-bonus (quality-metrics uint))
  (if (>= quality-metrics u90)
    (* BASE-REWARD-AMOUNT u2)
    (if (>= quality-metrics u80)
      BASE-REWARD-AMOUNT
      (/ BASE-REWARD-AMOUNT u2)
    )
  )
)

;; Update daily claims record
(define-private (update-daily-claims (participant principal) (date uint) (amount uint) (reward-type (string-ascii 20)))
  (let (
    (existing-claims (get-daily-claims participant date))
    (new-total (+ (get total-claimed existing-claims) amount))
    (updated-claims (merge existing-claims { total-claimed: new-total }))
  )
    (map-set daily-reward-claims
      { participant: participant, date: date }
      (if (is-eq reward-type "adherence")
        (merge updated-claims { adherence-rewards: (+ (get adherence-rewards updated-claims) amount) })
        (if (is-eq reward-type "provider")
          (merge updated-claims { provider-bonuses: (+ (get provider-bonuses updated-claims) amount) })
          (merge updated-claims { milestone-rewards: (+ (get milestone-rewards updated-claims) amount) })
        )
      )
    )
  )
)

;; Check milestone achievements
(define-private (check-milestone-achievements (patient principal) (adherence-rate uint) (streak-days uint))
  ;; Simplified milestone checking - would be more comprehensive in production
  (if (>= streak-days u30)
    (create-milestone patient u1 "30-day-streak" "streak" u30 streak-days (* BASE-REWARD-AMOUNT u5))
    (if (>= adherence-rate u95)
      (create-milestone patient u2 "platinum-adherence" "adherence" u95 adherence-rate (* BASE-REWARD-AMOUNT u10))
      true
    )
  )
)

;; Create milestone
(define-private (create-milestone 
  (patient principal) 
  (milestone-id uint) 
  (name (string-ascii 50)) 
  (milestone-type (string-ascii 30))
  (target uint)
  (current uint)
  (reward uint)
  )
  (map-set patient-milestones
    { patient: patient, milestone-id: milestone-id }
    {
      milestone-name: name,
      milestone-type: milestone-type,
      target-value: target,
      current-progress: current,
      reward-amount: reward,
      achieved: (>= current target),
      achieved-date: (if (>= current target) (some u0) none),
      claimed: false,
      expiry-date: (+ stacks-stacks-block-height u4320) ;; 30 days to claim
    }
  )
)

;; Calculate staking reward rate
(define-private (calculate-staking-rate (duration-days uint))
  (if (>= duration-days u1095) u15 ;; 15% APY for 3 years
    (if (>= duration-days u730) u12 ;; 12% APY for 2 years
      (if (>= duration-days u365) u10 ;; 10% APY for 1 year
        (if (>= duration-days u180) u8 ;; 8% APY for 6 months
          u5 ;; 5% APY for minimum duration
        )
      )
    )
  )
)

;; Calculate voting power based on stake and duration
(define-private (calculate-voting-power (amount uint) (duration-days uint))
  (/ (* amount (+ duration-days u30)) u365) ;; Longer stakes get more voting power
)

;; Calculate withdrawal penalty
(define-private (calculate-withdrawal-penalty (duration-days uint))
  (if (>= duration-days u365) u5 ;; 5% penalty for 1+ year stakes
    (if (>= duration-days u180) u10 ;; 10% penalty for 6+ month stakes
      u25 ;; 25% penalty for shorter stakes
    )
  )
)
