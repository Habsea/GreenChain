;; GreenChain: Decentralized Environmental Impact and Sustainability Reward System
;; Version: 1.0.0

;; Constants
(define-constant ECO_FUND_CAPACITY u2000000)
(define-constant BASE_ECO_REWARD u26)
(define-constant SUSTAINABILITY_BONUS u10)
(define-constant MAX_ECO_WARRIOR_LEVEL u14)
(define-constant ERR_INVALID_ECO_ACTIVITY u1)
(define-constant ERR_NO_GREEN_TOKENS u2)
(define-constant ERR_FUND_CAPACITY_EXCEEDED u3)
(define-constant BLOCKS_PER_ECO_CYCLE u1872)
(define-constant CARBON_OFFSET_MULTIPLIER u5)
(define-constant MIN_OFFSET_PERIOD u936)
(define-constant EARLY_CLAIM_PENALTY u16)

;; Data Variables
(define-data-var total-green-tokens-distributed uint u0)
(define-data-var total-eco-actions uint u0)
(define-data-var environmental-coordinator principal tx-sender)

;; Data Maps
(define-map eco-warrior-actions principal uint)
(define-map eco-warrior-green-tokens principal uint)
(define-map eco-action-start-time principal uint)
(define-map eco-warrior-impact-level principal uint)
(define-map eco-warrior-last-action principal uint)
(define-map eco-warrior-carbon-credits principal uint)
(define-map eco-warrior-credits-start-block principal uint)
(define-map environmental-focus-area principal uint)
(define-map eco-warrior-project-count principal uint)
(define-map conservation-expertise principal uint)

;; Public Functions
(define-public (start-environmental-action (action-duration uint) (focus-area uint))
  (let
    (
      (eco-warrior tx-sender)
    )
    (asserts! (and (> action-duration u0) (> focus-area u0) (<= focus-area u15)) (err ERR_INVALID_ECO_ACTIVITY))
    (map-set eco-action-start-time eco-warrior burn-block-height)
    (map-set environmental-focus-area eco-warrior focus-area)
    (ok true)
  ))

(define-public (complete-environmental-action (action-duration uint) (impact-score uint))
  (let
    (
      (eco-warrior tx-sender)
      (start-block (default-to u0 (map-get? eco-action-start-time eco-warrior)))
      (blocks-acting (- burn-block-height start-block))
      (last-action-block (default-to u0 (map-get? eco-warrior-last-action eco-warrior)))
      (impact-level (default-to u0 (map-get? eco-warrior-impact-level eco-warrior)))
      (capped-impact (if (<= impact-level MAX_ECO_WARRIOR_LEVEL) impact-level MAX_ECO_WARRIOR_LEVEL))
      (conservation-bonus (default-to u0 (map-get? conservation-expertise eco-warrior)))
      (impact-bonus (/ (* impact-score u8) u100))
      (eco-reward (+ BASE_ECO_REWARD (* capped-impact SUSTAINABILITY_BONUS) conservation-bonus impact-bonus))
    )
    (asserts! (and (> start-block u0) (>= blocks-acting action-duration) (<= impact-score u100)) (err ERR_INVALID_ECO_ACTIVITY))
    
    (map-set eco-warrior-actions eco-warrior (+ (default-to u0 (map-get? eco-warrior-actions eco-warrior)) u1))
    (map-set eco-warrior-green-tokens eco-warrior (+ (default-to u0 (map-get? eco-warrior-green-tokens eco-warrior)) eco-reward))
    
    (if (< (- burn-block-height last-action-block) BLOCKS_PER_ECO_CYCLE)
      (map-set eco-warrior-impact-level eco-warrior (+ impact-level u1))
      (map-set eco-warrior-impact-level eco-warrior u1)
    )
    
    (if (>= impact-score u80)
      (begin
        (map-set eco-warrior-project-count eco-warrior (+ (default-to u0 (map-get? eco-warrior-project-count eco-warrior)) u1))
        (map-set conservation-expertise eco-warrior (+ conservation-bonus u4))
      )
      true
    )
    
    (map-set eco-warrior-last-action eco-warrior burn-block-height)
    (var-set total-eco-actions (+ (var-get total-eco-actions) u1))
    (var-set total-green-tokens-distributed (+ (var-get total-green-tokens-distributed) eco-reward))
    
    (asserts! (<= (var-get total-green-tokens-distributed) ECO_FUND_CAPACITY) (err ERR_FUND_CAPACITY_EXCEEDED))
    (ok eco-reward)
  ))

(define-public (claim-green-rewards)
  (let
    (
      (eco-warrior tx-sender)
      (token-balance (default-to u0 (map-get? eco-warrior-green-tokens eco-warrior)))
    )
    (asserts! (> token-balance u0) (err ERR_NO_GREEN_TOKENS))
    (map-set eco-warrior-green-tokens eco-warrior u0)
    (ok token-balance)
  ))

(define-public (invest-carbon-credits (amount uint))
  (let
    (
      (eco-warrior tx-sender)
    )
    (asserts! (> amount u0) (err ERR_INVALID_ECO_ACTIVITY))
    (asserts! (>= (var-get total-green-tokens-distributed) amount) (err ERR_FUND_CAPACITY_EXCEEDED))
    
    (map-set eco-warrior-carbon-credits eco-warrior amount)
    (map-set eco-warrior-credits-start-block eco-warrior burn-block-height)
    (var-set total-green-tokens-distributed (- (var-get total-green-tokens-distributed) amount))
    (ok amount)
  ))

(define-public (redeem-carbon-credits)
  (let
    (
      (eco-warrior tx-sender)
      (credits-amount (default-to u0 (map-get? eco-warrior-carbon-credits eco-warrior)))
      (credits-start-block (default-to u0 (map-get? eco-warrior-credits-start-block eco-warrior)))
      (blocks-invested (- burn-block-height credits-start-block))
      (penalty (if (< blocks-invested MIN_OFFSET_PERIOD) (/ (* credits-amount EARLY_CLAIM_PENALTY) u100) u0))
      (offset-bonus (if (>= blocks-invested MIN_OFFSET_PERIOD) (/ (* credits-amount CARBON_OFFSET_MULTIPLIER) u100) u0))
      (final-amount (+ (- credits-amount penalty) offset-bonus))
    )
    (asserts! (> credits-amount u0) (err ERR_NO_GREEN_TOKENS))
    
    (map-set eco-warrior-carbon-credits eco-warrior u0)
    (map-set eco-warrior-credits-start-block eco-warrior u0)
    (var-set total-green-tokens-distributed (+ (var-get total-green-tokens-distributed) final-amount))
    (ok final-amount)
  ))

(define-public (establish-conservation-center (center-name (string-utf8 64)) (initiative-count uint))
  (let
    (
      (eco-warrior tx-sender)
      (impact-level (default-to u0 (map-get? eco-warrior-impact-level eco-warrior)))
      (project-count (default-to u0 (map-get? eco-warrior-project-count eco-warrior)))
      (center-bonus (+ (* initiative-count u20) (* project-count u12) BASE_ECO_REWARD))
    )
    (asserts! (and (> (len center-name) u0) (>= impact-level u8) (> initiative-count u0)) (err ERR_INVALID_ECO_ACTIVITY))
    
    (map-set eco-warrior-green-tokens eco-warrior (+ (default-to u0 (map-get? eco-warrior-green-tokens eco-warrior)) center-bonus))
    (var-set total-green-tokens-distributed (+ (var-get total-green-tokens-distributed) center-bonus))
    
    (ok center-bonus)
  ))

(define-public (conduct-sustainability-workshop (participant-count uint) (workshop-hours uint))
  (let
    (
      (eco-warrior tx-sender)
      (impact-level (default-to u0 (map-get? eco-warrior-impact-level eco-warrior)))
      (conservation-expertise-level (default-to u0 (map-get? conservation-expertise eco-warrior)))
      (workshop-bonus (+ (* participant-count u18) (* workshop-hours u7) (* conservation-expertise-level u2)))
    )
    (asserts! (and (> participant-count u0) (> workshop-hours u0) (>= impact-level u10)) (err ERR_INVALID_ECO_ACTIVITY))
    
    (map-set eco-warrior-green-tokens eco-warrior (+ (default-to u0 (map-get? eco-warrior-green-tokens eco-warrior)) workshop-bonus))
    (var-set total-green-tokens-distributed (+ (var-get total-green-tokens-distributed) workshop-bonus))
    
    (ok workshop-bonus)
  ))

;; Read-Only Functions
(define-read-only (get-eco-action-count (user principal))
  (default-to u0 (map-get? eco-warrior-actions user)))

(define-read-only (get-green-token-balance (user principal))
  (default-to u0 (map-get? eco-warrior-green-tokens user)))

(define-read-only (get-impact-level (user principal))
  (default-to u0 (map-get? eco-warrior-impact-level user)))

(define-read-only (get-project-count (user principal))
  (default-to u0 (map-get? eco-warrior-project-count user)))

(define-read-only (get-carbon-credits (user principal))
  (default-to u0 (map-get? eco-warrior-carbon-credits user)))

(define-read-only (get-conservation-expertise (user principal))
  (default-to u0 (map-get? conservation-expertise user)))

(define-read-only (get-environmental-stats)
  {
    total-eco-actions: (var-get total-eco-actions),
    total-green-tokens-distributed: (var-get total-green-tokens-distributed),
    eco-fund-capacity: ECO_FUND_CAPACITY
  })

(define-read-only (calculate-eco-reward (impact-level uint) (impact-score uint) (conservation-bonus uint))
  (let
    (
      (capped-impact (if (<= impact-level MAX_ECO_WARRIOR_LEVEL) impact-level MAX_ECO_WARRIOR_LEVEL))
      (impact-bonus (/ (* impact-score u8) u100))
    )
    (+ BASE_ECO_REWARD (* capped-impact SUSTAINABILITY_BONUS) conservation-bonus impact-bonus)
  ))

;; Private Functions
(define-private (is-environmental-coordinator)
  (is-eq tx-sender (var-get environmental-coordinator)))

(define-private (validate-eco-parameters (action-duration uint) (impact-score uint))
  (and (> action-duration u0) (<= impact-score u100)))