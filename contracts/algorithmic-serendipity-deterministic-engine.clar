;; title: algorithmic-serendipity-deterministic-engine
;; version: 1.0.0
;; summary: Calculates the exact probability distribution needed for perfectly random discoveries
;; description: This contract manages serendipity algorithms and generates meaningful random discoveries through deterministic probability mapping

;; traits
;;

;; token definitions
;;

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-CALCULATION-ERROR (err u500))
(define-constant ERR-ALREADY-EXISTS (err u409))

;; Serendipity calculation constants
(define-constant MAX-SERENDIPITY-SCORE u1000)
(define-constant MIN-PROBABILITY u1)
(define-constant MAX-PROBABILITY u999)
(define-constant DISCOVERY-THRESHOLD u700)
(define-constant RANDOMNESS-SEED u42)
(define-constant ENTROPY-MULTIPLIER u7)

;; data vars
(define-data-var total-discoveries uint u0)
(define-data-var successful-discoveries uint u0)
(define-data-var entropy-pool uint RANDOMNESS-SEED)
(define-data-var discovery-fee uint u500)
(define-data-var engine-active bool true)
(define-data-var global-serendipity-index uint u500)

;; data maps
(define-map probability-distributions
  { distribution-id: uint }
  {
    discovery-type: (string-ascii 50),
    probability-weights: (list 15 uint),
    serendipity-coefficient: uint,
    created-at: uint,
    usage-count: uint,
    success-rate: uint
  }
)

(define-map discovery-results
  { discovery-hash: (buff 32) }
  {
    serendipity-score: uint,
    probability-used: uint,
    randomness-source: uint,
    discovery-timestamp: uint,
    discoverer: principal,
    is-meaningful: bool,
    coincidence-factor: uint
  }
)

(define-map user-discovery-patterns
  { user: principal }
  {
    total-discoveries: uint,
    meaningful-discoveries: uint,
    serendipity-rating: uint,
    last-discovery: uint,
    pattern-preferences: (list 10 uint)
  }
)

(define-map randomness-generators
  { generator-id: uint }
  {
    entropy-source: uint,
    randomness-pattern: (list 25 uint),
    generation-count: uint,
    quality-score: uint,
    last-updated: uint
  }
)

(define-map serendipity-events
  { event-id: uint }
  {
    event-type: (string-ascii 50),
    probability-threshold: uint,
    occurrence-count: uint,
    impact-score: uint,
    correlation-data: (list 5 uint)
  }
)

;; public functions

;; Create a new probability distribution for discoveries
(define-public (create-probability-distribution (discovery-type (string-ascii 50)) (probability-weights (list 15 uint)))
  (let (
    (distribution-id (+ (var-get total-discoveries) u1))
    (serendipity-coeff (calculate-serendipity-coefficient probability-weights))
  )
    (asserts! (> (len probability-weights) u0) ERR-INVALID-INPUT)
    (asserts! (var-get engine-active) ERR-UNAUTHORIZED)
    (asserts! (> serendipity-coeff u0) ERR-CALCULATION-ERROR)
    
    (map-set probability-distributions
      { distribution-id: distribution-id }
      {
        discovery-type: discovery-type,
        probability-weights: probability-weights,
        serendipity-coefficient: serendipity-coeff,
        created-at: stacks-block-height,
        usage-count: u0,
        success-rate: u0
      }
    )
    (var-set total-discoveries distribution-id)
    (ok distribution-id)
  )
)

;; Generate a serendipitous discovery using probability mapping
(define-public (generate-serendipitous-discovery (distribution-id uint) (user-context (list 10 uint)))
  (let (
    (distribution (unwrap! (map-get? probability-distributions { distribution-id: distribution-id }) ERR-NOT-FOUND))
    (randomness-value (generate-entropy))
    (serendipity-score (calculate-discovery-serendipity distribution-id user-context randomness-value))
    (discovery-hash (hash-discovery distribution-id randomness-value stacks-block-height))
    (is-meaningful (>= serendipity-score DISCOVERY-THRESHOLD))
  )
    (asserts! (var-get engine-active) ERR-UNAUTHORIZED)
    (asserts! (< serendipity-score MAX-SERENDIPITY-SCORE) ERR-CALCULATION-ERROR)
    
    (map-set discovery-results
      { discovery-hash: discovery-hash }
      {
        serendipity-score: serendipity-score,
        probability-used: (get serendipity-coefficient distribution),
        randomness-source: randomness-value,
        discovery-timestamp: stacks-block-height,
        discoverer: tx-sender,
        is-meaningful: is-meaningful,
        coincidence-factor: (calculate-coincidence-factor user-context)
      }
    )
    
    ;; Update distribution usage
    (update-distribution-usage distribution-id is-meaningful)
    
    ;; Update user patterns
    (update-user-discovery-patterns tx-sender is-meaningful)
    
    ;; Update global counters
    (var-set total-discoveries (+ (var-get total-discoveries) u1))
    (if is-meaningful
      (var-set successful-discoveries (+ (var-get successful-discoveries) u1))
      true
    )
    
    (ok { discovery-hash: discovery-hash, serendipity-score: serendipity-score, is-meaningful: is-meaningful })
  )
)

;; Initialize a randomness generator
(define-public (create-randomness-generator (entropy-source uint) (randomness-pattern (list 25 uint)))
  (let (
    (generator-id (+ (var-get total-discoveries) u1))
    (quality-score (calculate-randomness-quality randomness-pattern))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (> entropy-source u0) ERR-INVALID-INPUT)
    (asserts! (> (len randomness-pattern) u10) ERR-INVALID-INPUT)
    
    (map-set randomness-generators
      { generator-id: generator-id }
      {
        entropy-source: entropy-source,
        randomness-pattern: randomness-pattern,
        generation-count: u0,
        quality-score: quality-score,
        last-updated: stacks-block-height
      }
    )
    (ok generator-id)
  )
)

;; Register a serendipity event
(define-public (register-serendipity-event (event-type (string-ascii 50)) (probability-threshold uint) (correlation-data (list 5 uint)))
  (let (
    (event-id (+ (var-get total-discoveries) u1))
    (impact-score (calculate-event-impact correlation-data))
  )
    (asserts! (var-get engine-active) ERR-UNAUTHORIZED)
    (asserts! (<= probability-threshold MAX-PROBABILITY) ERR-INVALID-INPUT)
    
    (map-set serendipity-events
      { event-id: event-id }
      {
        event-type: event-type,
        probability-threshold: probability-threshold,
        occurrence-count: u1,
        impact-score: impact-score,
        correlation-data: correlation-data
      }
    )
    (update-global-serendipity-index impact-score)
    (ok event-id)
  )
)

;; Update global serendipity parameters
(define-public (update-serendipity-parameters (new-index uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (<= new-index MAX-SERENDIPITY-SCORE) ERR-INVALID-INPUT)
    (var-set global-serendipity-index new-index)
    (ok true)
  )
)

;; Set discovery fee
(define-public (set-discovery-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (var-set discovery-fee new-fee)
    (ok true)
  )
)

;; Toggle engine state
(define-public (toggle-engine-state)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (var-set engine-active (not (var-get engine-active)))
    (ok (var-get engine-active))
  )
)

;; read only functions

;; Get probability distribution details
(define-read-only (get-probability-distribution (distribution-id uint))
  (map-get? probability-distributions { distribution-id: distribution-id })
)

;; Get discovery results
(define-read-only (get-discovery-result (discovery-hash (buff 32)))
  (map-get? discovery-results { discovery-hash: discovery-hash })
)

;; Get user discovery patterns
(define-read-only (get-user-patterns (user principal))
  (map-get? user-discovery-patterns { user: user })
)

;; Get randomness generator info
(define-read-only (get-randomness-generator (generator-id uint))
  (map-get? randomness-generators { generator-id: generator-id })
)

;; Get serendipity event details
(define-read-only (get-serendipity-event (event-id uint))
  (map-get? serendipity-events { event-id: event-id })
)

;; Get engine statistics
(define-read-only (get-engine-stats)
  {
    total-discoveries: (var-get total-discoveries),
    successful-discoveries: (var-get successful-discoveries),
    success-rate: (if (> (var-get total-discoveries) u0)
                   (/ (* (var-get successful-discoveries) u100) (var-get total-discoveries))
                   u0),
    global-serendipity-index: (var-get global-serendipity-index),
    discovery-fee: (var-get discovery-fee),
    engine-active: (var-get engine-active)
  }
)

;; Calculate optimal probability for discovery type
(define-read-only (calculate-optimal-probability (discovery-type (string-ascii 50)) (context (list 10 uint)))
  (let (
    (context-sum (fold + context u0))
    (complexity-factor (/ context-sum u10))
    (base-probability (+ MIN-PROBABILITY complexity-factor))
  )
    (get-min MAX-PROBABILITY (+ base-probability (var-get global-serendipity-index)))
  )
)

;; Check if discovery is meaningful
(define-read-only (is-discovery-meaningful (discovery-hash (buff 32)))
  (match (map-get? discovery-results { discovery-hash: discovery-hash })
    result (some (get is-meaningful result))
    none
  )
)

;; private functions

;; Helper function to get minimum of two values
(define-private (get-min (a uint) (b uint))
  (if (<= a b) a b)
)

;; Helper function to get maximum of two values
(define-private (get-max (a uint) (b uint))
  (if (>= a b) a b)
)

;; Calculate serendipity coefficient for probability weights
(define-private (calculate-serendipity-coefficient (weights (list 15 uint)))
  (let (
    (weights-sum (fold + weights u0))
    (base-coefficient (/ weights-sum (len weights)))
    (variance-bonus u20) ;; Simplified variance calculation
  )
    (get-min MAX-SERENDIPITY-SCORE (+ base-coefficient variance-bonus))
  )
)

;; Generate entropy for randomness
(define-private (generate-entropy)
  (let (
    (current-entropy (var-get entropy-pool))
    (block-entropy (mod stacks-block-height u997))
    (new-entropy (mod (* current-entropy ENTROPY-MULTIPLIER) u1000))
  )
    (var-set entropy-pool (+ new-entropy block-entropy))
    new-entropy
  )
)

;; Calculate discovery serendipity score
(define-private (calculate-discovery-serendipity (distribution-id uint) (user-context (list 10 uint)) (randomness uint))
  (let (
    (context-factor (fold + user-context u0))
    (randomness-factor (mod randomness u100))
    (distribution-bonus (mod distribution-id u50))
    (base-score (+ context-factor randomness-factor distribution-bonus))
  )
    (get-min MAX-SERENDIPITY-SCORE (+ base-score (var-get global-serendipity-index)))
  )
)

;; Hash discovery for unique identification
(define-private (hash-discovery (distribution-id uint) (randomness uint) (timestamp uint))
  (keccak256 (concat (concat (unwrap-panic (to-consensus-buff? distribution-id)) (unwrap-panic (to-consensus-buff? randomness))) (unwrap-panic (to-consensus-buff? timestamp))))
)

;; Calculate coincidence factor
(define-private (calculate-coincidence-factor (context (list 10 uint)))
  (let (
    (context-sum (fold + context u0))
    (pattern-strength (/ context-sum (len context)))
    (variance-estimate u50) ;; Simplified variance calculation
  )
    (get-min u1000 (+ variance-estimate pattern-strength))
  )
)


;; Update distribution usage statistics
(define-private (update-distribution-usage (distribution-id uint) (was-successful bool))
  (let (
    (distribution (unwrap-panic (map-get? probability-distributions { distribution-id: distribution-id })))
    (new-usage-count (+ (get usage-count distribution) u1))
    (current-successes (/ (* (get success-rate distribution) (get usage-count distribution)) u100))
    (new-successes (if was-successful (+ current-successes u1) current-successes))
    (new-success-rate (if (> new-usage-count u0) (/ (* new-successes u100) new-usage-count) u0))
  )
    (map-set probability-distributions
      { distribution-id: distribution-id }
      (merge distribution {
        usage-count: new-usage-count,
        success-rate: new-success-rate
      })
    )
  )
)

;; Update user discovery patterns
(define-private (update-user-discovery-patterns (user principal) (was-meaningful bool))
  (let (
    (current-patterns (map-get? user-discovery-patterns { user: user }))
    (default-patterns { total-discoveries: u0, meaningful-discoveries: u0, serendipity-rating: u500, last-discovery: u0, pattern-preferences: (list u50 u50 u50 u50 u50 u50 u50 u50 u50 u50) })
    (patterns (default-to default-patterns current-patterns))
    (new-total (+ (get total-discoveries patterns) u1))
    (new-meaningful (if was-meaningful (+ (get meaningful-discoveries patterns) u1) (get meaningful-discoveries patterns)))
  )
    (map-set user-discovery-patterns
      { user: user }
      (merge patterns {
        total-discoveries: new-total,
        meaningful-discoveries: new-meaningful,
        serendipity-rating: (calculate-user-serendipity-rating new-total new-meaningful),
        last-discovery: stacks-block-height
      })
    )
  )
)

;; Calculate user serendipity rating
(define-private (calculate-user-serendipity-rating (total uint) (meaningful uint))
  (if (> total u0)
    (get-min u1000 (+ (/ (* meaningful u100) total) u400))
    u500
  )
)

;; Calculate randomness quality
(define-private (calculate-randomness-quality (pattern (list 25 uint)))
  (let (
    (pattern-sum (fold + pattern u0))
    (quality-base (/ pattern-sum u100))
    (quality-bonus u25) ;; Simplified quality calculation
  )
    (get-min u100 (+ quality-base quality-bonus))
  )
)

;; Calculate event impact
(define-private (calculate-event-impact (correlation-data (list 5 uint)))
  (let (
    (correlation-sum (fold + correlation-data u0))
    (impact-multiplier (/ correlation-sum u5))
  )
    (get-min u1000 (* impact-multiplier u10))
  )
)

;; Update global serendipity index
(define-private (update-global-serendipity-index (impact-score uint))
  (let (
    (current-index (var-get global-serendipity-index))
    (adjustment (/ impact-score u100))
    (new-index (if (> impact-score u500) 
                  (get-min MAX-SERENDIPITY-SCORE (+ current-index adjustment))
                  (get-max MIN-PROBABILITY (- current-index adjustment))))
  )
    (var-set global-serendipity-index new-index)
  )
)
