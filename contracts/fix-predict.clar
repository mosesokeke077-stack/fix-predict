;; title: fix-predict
;; version: 1.0.0
;; summary: IoT-powered predictive maintenance marketplace with outcome-based payment contracts
;; description: This contract enables equipment owners to register IoT-monitored equipment,
;; receive AI-powered maintenance predictions, allow service providers to bid on maintenance
;; contracts with staked guarantees, and provide insurance coverage for prediction failures.

;; traits
;;

;; token definitions
;;

;; constants
;;
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-insufficient-stake (err u105))
(define-constant err-contract-inactive (err u106))
(define-constant err-invalid-status (err u107))
(define-constant err-prediction-not-ready (err u108))
(define-constant err-insufficient-insurance (err u109))
(define-constant err-claim-denied (err u110))

;; Minimum stake required for service providers (in microSTX)
(define-constant min-stake-amount u1000000)

;; Equipment status codes
(define-constant status-active u1)
(define-constant status-maintenance-needed u2)
(define-constant status-under-maintenance u3)
(define-constant status-decommissioned u4)

;; Contract status codes
(define-constant contract-pending u1)
(define-constant contract-active u2)
(define-constant contract-completed u3)
(define-constant contract-failed u4)
(define-constant contract-disputed u5)

;; data vars
;;
(define-data-var equipment-counter uint u0)
(define-data-var prediction-counter uint u0)
(define-data-var contract-counter uint u0)
(define-data-var insurance-pool uint u0)
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee

;; data maps
;;

;; Equipment registry
(define-map equipment
  { equipment-id: uint }
  {
    owner: principal,
    equipment-type: (string-ascii 50),
    manufacturer: (string-ascii 50),
    installation-date: uint,
    status: uint,
    iot-sensor-id: (string-ascii 100),
    last-maintenance: uint,
    active: bool
  }
)

;; IoT sensor data (simplified - in production would integrate with oracle)
(define-map sensor-data
  { equipment-id: uint, timestamp: uint }
  {
    temperature: uint,
    vibration: uint,
    pressure: uint,
    operational-hours: uint,
    anomaly-score: uint
  }
)

;; Predictive maintenance predictions
(define-map predictions
  { prediction-id: uint }
  {
    equipment-id: uint,
    prediction-timestamp: uint,
    predicted-failure-timestamp: uint,
    confidence-score: uint, ;; 0-100
    failure-type: (string-ascii 100),
    recommended-action: (string-ascii 200),
    predictor: principal,
    verified: bool
  }
)

;; Service provider registry
(define-map service-providers
  { provider: principal }
  {
    company-name: (string-ascii 100),
    registration-date: uint,
    total-stake: uint,
    completed-contracts: uint,
    failed-contracts: uint,
    reputation-score: uint, ;; 0-100
    active: bool
  }
)

;; Maintenance contract bids
(define-map contract-bids
  { contract-id: uint, provider: principal }
  {
    bid-amount: uint,
    estimated-completion-time: uint,
    stake-amount: uint,
    bid-timestamp: uint,
    accepted: bool
  }
)

;; Maintenance contracts
(define-map maintenance-contracts
  { contract-id: uint }
  {
    equipment-id: uint,
    prediction-id: uint,
    owner: principal,
    service-provider: (optional principal),
    contract-amount: uint,
    stake-amount: uint,
    deadline: uint,
    status: uint,
    created-at: uint,
    completed-at: (optional uint),
    accuracy-verified: bool
  }
)

;; Insurance coverage
(define-map insurance-coverage
  { equipment-id: uint }
  {
    owner: principal,
    coverage-amount: uint,
    premium-paid: uint,
    coverage-start: uint,
    coverage-end: uint,
    active: bool
  }
)

;; Insurance claims
(define-map insurance-claims
  { claim-id: uint }
  {
    equipment-id: uint,
    contract-id: uint,
    claimant: principal,
    claim-amount: uint,
    claim-timestamp: uint,
    approved: bool,
    paid: bool
  }
)

;; public functions
;;

;; Register new equipment with IoT monitoring
(define-public (register-equipment 
    (equipment-type (string-ascii 50))
    (manufacturer (string-ascii 50))
    (iot-sensor-id (string-ascii 100)))
  (let
    (
      (equipment-id (+ (var-get equipment-counter) u1))
    )
    (asserts! (> (len equipment-type) u0) err-invalid-amount)
    (map-set equipment
      { equipment-id: equipment-id }
      {
        owner: tx-sender,
        equipment-type: equipment-type,
        manufacturer: manufacturer,
        installation-date: stacks-block-height,
        status: status-active,
        iot-sensor-id: iot-sensor-id,
        last-maintenance: stacks-block-height,
        active: true
      }
    )
    (var-set equipment-counter equipment-id)
    (ok equipment-id)
  )
)

;; Update IoT sensor data (in production, this would be called by an oracle)
(define-public (update-sensor-data
    (equipment-id uint)
    (temperature uint)
    (vibration uint)
    (pressure uint)
    (operational-hours uint)
    (anomaly-score uint))
  (let
    (
      (equipment-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) err-not-found))
    )
    (asserts! (is-eq (get owner equipment-data) tx-sender) err-unauthorized)
    (map-set sensor-data
      { equipment-id: equipment-id, timestamp: stacks-block-height }
      {
        temperature: temperature,
        vibration: vibration,
        pressure: pressure,
        operational-hours: operational-hours,
        anomaly-score: anomaly-score
      }
    )
    (ok true)
  )
)

;; Create maintenance prediction (called by AI/oracle system)
(define-public (create-prediction
    (equipment-id uint)
    (predicted-failure-timestamp uint)
    (confidence-score uint)
    (failure-type (string-ascii 100))
    (recommended-action (string-ascii 200)))
  (let
    (
      (prediction-id (+ (var-get prediction-counter) u1))
      (equipment-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) err-not-found))
    )
    (asserts! (<= confidence-score u100) err-invalid-amount)
    (asserts! (> predicted-failure-timestamp stacks-block-height) err-invalid-amount)
    
    (map-set predictions
      { prediction-id: prediction-id }
      {
        equipment-id: equipment-id,
        prediction-timestamp: stacks-block-height,
        predicted-failure-timestamp: predicted-failure-timestamp,
        confidence-score: confidence-score,
        failure-type: failure-type,
        recommended-action: recommended-action,
        predictor: tx-sender,
        verified: false
      }
    )
    (var-set prediction-counter prediction-id)
    
    ;; Update equipment status if high confidence prediction
    (if (>= confidence-score u80)
      (map-set equipment
        { equipment-id: equipment-id }
        (merge equipment-data { status: status-maintenance-needed })
      )
      true
    )
    (ok prediction-id)
  )
)

;; Register as service provider
(define-public (register-service-provider (company-name (string-ascii 100)))
  (let
    (
      (existing-provider (map-get? service-providers { provider: tx-sender }))
    )
    (asserts! (is-none existing-provider) err-already-exists)
    (map-set service-providers
      { provider: tx-sender }
      {
        company-name: company-name,
        registration-date: stacks-block-height,
        total-stake: u0,
        completed-contracts: u0,
        failed-contracts: u0,
        reputation-score: u50, ;; Start with neutral reputation
        active: true
      }
    )
    (ok true)
  )
)

;; Service provider submits bid with stake
(define-public (submit-bid
    (prediction-id uint)
    (bid-amount uint)
    (estimated-completion-time uint)
    (stake-amount uint))
  (let
    (
      (prediction-data (unwrap! (map-get? predictions { prediction-id: prediction-id }) err-not-found))
      (provider-data (unwrap! (map-get? service-providers { provider: tx-sender }) err-unauthorized))
      (contract-id (+ (var-get contract-counter) u1))
    )
    (asserts! (get active provider-data) err-unauthorized)
    (asserts! (>= stake-amount min-stake-amount) err-insufficient-stake)
    (asserts! (> bid-amount u0) err-invalid-amount)
    
    ;; Transfer stake to contract
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    ;; Create maintenance contract
    (map-set maintenance-contracts
      { contract-id: contract-id }
      {
        equipment-id: (get equipment-id prediction-data),
        prediction-id: prediction-id,
        owner: (get owner (unwrap-panic (map-get? equipment { equipment-id: (get equipment-id prediction-data) }))),
        service-provider: (some tx-sender),
        contract-amount: bid-amount,
        stake-amount: stake-amount,
        deadline: (+ stacks-block-height estimated-completion-time),
        status: contract-pending,
        created-at: stacks-block-height,
        completed-at: none,
        accuracy-verified: false
      }
    )
    
    (map-set contract-bids
      { contract-id: contract-id, provider: tx-sender }
      {
        bid-amount: bid-amount,
        estimated-completion-time: estimated-completion-time,
        stake-amount: stake-amount,
        bid-timestamp: stacks-block-height,
        accepted: false
      }
    )
    
    (var-set contract-counter contract-id)
    (ok contract-id)
  )
)

;; Equipment owner accepts bid
(define-public (accept-bid (contract-id uint))
  (let
    (
      (contract-data (unwrap! (map-get? maintenance-contracts { contract-id: contract-id }) err-not-found))
    )
    (asserts! (is-eq (get owner contract-data) tx-sender) err-unauthorized)
    (asserts! (is-eq (get status contract-data) contract-pending) err-invalid-status)
    
    ;; Transfer payment to contract
    (try! (stx-transfer? (get contract-amount contract-data) tx-sender (as-contract tx-sender)))
    
    ;; Update contract status
    (map-set maintenance-contracts
      { contract-id: contract-id }
      (merge contract-data { status: contract-active })
    )
    
    ;; Update equipment status
    (map-set equipment
      { equipment-id: (get equipment-id contract-data) }
      (merge 
        (unwrap-panic (map-get? equipment { equipment-id: (get equipment-id contract-data) }))
        { status: status-under-maintenance }
      )
    )
    (ok true)
  )
)

;; Complete maintenance contract
(define-public (complete-contract (contract-id uint) (accuracy-verified bool))
  (let
    (
      (contract-data (unwrap! (map-get? maintenance-contracts { contract-id: contract-id }) err-not-found))
      (provider (unwrap! (get service-provider contract-data) err-unauthorized))
      (provider-data (unwrap! (map-get? service-providers { provider: provider }) err-not-found))
      (on-time (< stacks-block-height (get deadline contract-data)))
      (platform-fee (/ (* (get contract-amount contract-data) (var-get platform-fee-percentage)) u100))
      (provider-payment (- (get contract-amount contract-data) platform-fee))
    )
    (asserts! (is-eq tx-sender provider) err-unauthorized)
    (asserts! (is-eq (get status contract-data) contract-active) err-invalid-status)
    
    (if (and on-time accuracy-verified)
      (begin
        ;; Successful completion - return stake + payment
        (try! (as-contract (stx-transfer? (get stake-amount contract-data) tx-sender provider)))
        (try! (as-contract (stx-transfer? provider-payment tx-sender provider)))
        
        ;; Update provider reputation
        (map-set service-providers
          { provider: provider }
          (merge provider-data {
            completed-contracts: (+ (get completed-contracts provider-data) u1),
            reputation-score: (if (< (get reputation-score provider-data) u95) 
                                (+ (get reputation-score provider-data) u5) 
                                u100)
          })
        )
        
        ;; Update contract
        (map-set maintenance-contracts
          { contract-id: contract-id }
          (merge contract-data {
            status: contract-completed,
            completed-at: (some stacks-block-height),
            accuracy-verified: accuracy-verified
          })
        )
      )
      (begin
        ;; Failed or late completion - forfeit stake
        (var-set insurance-pool (+ (var-get insurance-pool) (get stake-amount contract-data)))
        
        ;; Update provider reputation
        (map-set service-providers
          { provider: provider }
          (merge provider-data {
            failed-contracts: (+ (get failed-contracts provider-data) u1),
            reputation-score: (if (> (get reputation-score provider-data) u10) 
                                (- (get reputation-score provider-data) u10) 
                                u0)
          })
        )
        
        ;; Update contract
        (map-set maintenance-contracts
          { contract-id: contract-id }
          (merge contract-data {
            status: contract-failed,
            completed-at: (some stacks-block-height),
            accuracy-verified: accuracy-verified
          })
        )
      )
    )
    
    ;; Update equipment status
    (map-set equipment
      { equipment-id: (get equipment-id contract-data) }
      (merge 
        (unwrap-panic (map-get? equipment { equipment-id: (get equipment-id contract-data) }))
        { 
          status: status-active,
          last-maintenance: stacks-block-height
        }
      )
    )
    (ok true)
  )
)

;; Purchase insurance coverage
(define-public (purchase-insurance
    (equipment-id uint)
    (coverage-amount uint)
    (coverage-duration uint))
  (let
    (
      (equipment-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) err-not-found))
      (premium (/ (* coverage-amount u10) u100)) ;; 10% premium
    )
    (asserts! (is-eq (get owner equipment-data) tx-sender) err-unauthorized)
    
    ;; Transfer premium to insurance pool
    (try! (stx-transfer? premium tx-sender (as-contract tx-sender)))
    (var-set insurance-pool (+ (var-get insurance-pool) premium))
    
    (map-set insurance-coverage
      { equipment-id: equipment-id }
      {
        owner: tx-sender,
        coverage-amount: coverage-amount,
        premium-paid: premium,
        coverage-start: stacks-block-height,
        coverage-end: (+ stacks-block-height coverage-duration),
        active: true
      }
    )
    (ok true)
  )
)

;; File insurance claim for prediction failure
(define-public (file-insurance-claim
    (equipment-id uint)
    (contract-id uint)
    (claim-amount uint))
  (let
    (
      (coverage (unwrap! (map-get? insurance-coverage { equipment-id: equipment-id }) err-not-found))
      (contract-data (unwrap! (map-get? maintenance-contracts { contract-id: contract-id }) err-not-found))
    )
    (asserts! (is-eq (get owner coverage) tx-sender) err-unauthorized)
    (asserts! (get active coverage) err-unauthorized)
    (asserts! (<= stacks-block-height (get coverage-end coverage)) err-unauthorized)
    (asserts! (<= claim-amount (get coverage-amount coverage)) err-invalid-amount)
    (asserts! (is-eq (get status contract-data) contract-failed) err-invalid-status)
    
    ;; Approve claim if insurance pool has sufficient funds
    (if (>= (var-get insurance-pool) claim-amount)
      (begin
        (try! (as-contract (stx-transfer? claim-amount tx-sender (get owner coverage))))
        (var-set insurance-pool (- (var-get insurance-pool) claim-amount))
        (ok true)
      )
      err-insufficient-insurance
    )
  )
)

;; read only functions
;;

;; Get equipment details
(define-read-only (get-equipment (equipment-id uint))
  (ok (map-get? equipment { equipment-id: equipment-id }))
)

;; Get sensor data
(define-read-only (get-sensor-data (equipment-id uint) (timestamp uint))
  (ok (map-get? sensor-data { equipment-id: equipment-id, timestamp: timestamp }))
)

;; Get prediction details
(define-read-only (get-prediction (prediction-id uint))
  (ok (map-get? predictions { prediction-id: prediction-id }))
)

;; Get service provider details
(define-read-only (get-service-provider (provider principal))
  (ok (map-get? service-providers { provider: provider }))
)

;; Get maintenance contract
(define-read-only (get-maintenance-contract (contract-id uint))
  (ok (map-get? maintenance-contracts { contract-id: contract-id }))
)

;; Get insurance coverage
(define-read-only (get-insurance-coverage (equipment-id uint))
  (ok (map-get? insurance-coverage { equipment-id: equipment-id }))
)

;; Get contract bid
(define-read-only (get-contract-bid (contract-id uint) (provider principal))
  (ok (map-get? contract-bids { contract-id: contract-id, provider: provider }))
)

;; Get insurance pool balance
(define-read-only (get-insurance-pool)
  (ok (var-get insurance-pool))
)

;; Get counters
(define-read-only (get-counters)
  (ok {
    equipment-counter: (var-get equipment-counter),
    prediction-counter: (var-get prediction-counter),
    contract-counter: (var-get contract-counter)
  })
)

;; private functions
;;

;; Calculate reputation score adjustment
(define-private (calculate-reputation-adjustment (current-score uint) (success bool))
  (if success
    (if (< current-score u95) (+ current-score u5) u100)
    (if (> current-score u10) (- current-score u10) u0)
  )
)