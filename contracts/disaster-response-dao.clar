;; =============================================================================
;; RescueAI - AI Disaster Response DAO Smart Contract
;; =============================================================================
;; 
;; This contract implements a decentralized autonomous organization (DAO) for
;; predicting and funding rapid disaster response interventions using AI models
;; and community governance.
;;
;; Core Features:
;; - Disaster risk prediction and assessment
;; - Emergency response fund management
;; - Intervention tracking and verification
;; - Community governance and voting
;; - Reputation system for predictors and responders
;; =============================================================================

;; Contract owner (deployer)
(define-constant CONTRACT-OWNER tx-sender)

;; Error codes
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INSUFFICIENT-FUNDS (err u402))
(define-constant ERR-INVALID-AMOUNT (err u400))
(define-constant ERR-INVALID-RISK-LEVEL (err u403))
(define-constant ERR-PREDICTION-CLOSED (err u405))
(define-constant ERR-ALREADY-VOTED (err u406))
(define-constant ERR-INVALID-DURATION (err u407))
(define-constant ERR-INTERVENTION-NOT-ACTIVE (err u408))

;; Constants
(define-constant MAX-RISK-LEVEL u100)
(define-constant MIN-STAKE-AMOUNT u1000)
(define-constant EMERGENCY-THRESHOLD u75)
(define-constant VOTING-DURATION u1440) ;; blocks (~1 day)
(define-constant MAX-INTERVENTION-DURATION u2880) ;; blocks (~2 days)

;; Data structures
(define-map predictions
  { prediction-id: uint }
  {
    predictor: principal,
    disaster-type: (string-ascii 50),
    location: (string-ascii 100),
    risk-level: uint,
    confidence: uint,
    stake-amount: uint,
    timestamp: uint,
    validated: bool,
    outcome: (optional bool)
  }
)

(define-map interventions
  { intervention-id: uint }
  {
    responder: principal,
    prediction-id: uint,
    description: (string-ascii 500),
    requested-amount: uint,
    approved-amount: uint,
    status: (string-ascii 20), ;; "proposed", "approved", "active", "completed", "cancelled"
    start-block: uint,
    end-block: (optional uint),
    success-rating: (optional uint)
  }
)

(define-map user-profiles
  { user: principal }
  {
    role: (string-ascii 20), ;; "predictor", "responder", "voter"
    reputation-score: uint,
    total-predictions: uint,
    successful-predictions: uint,
    total-interventions: uint,
    successful-interventions: uint,
    tokens-staked: uint,
    registration-block: uint
  }
)

(define-map governance-proposals
  { proposal-id: uint }
  {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposal-type: (string-ascii 30), ;; "parameter-change", "fund-allocation", "emergency-protocol"
    votes-for: uint,
    votes-against: uint,
    voting-end-block: uint,
    executed: bool,
    parameter-name: (optional (string-ascii 30)),
    new-value: (optional uint)
  }
)

(define-map user-votes
  { voter: principal, proposal-id: uint }
  { vote: bool, weight: uint }
)

(define-map funding-allocations
  { allocation-id: uint }
  {
    intervention-id: uint,
    amount: uint,
    allocated-block: uint,
    disbursed: bool,
    disbursement-block: (optional uint)
  }
)

;; Global state variables
(define-data-var next-prediction-id uint u1)
(define-data-var next-intervention-id uint u1)
(define-data-var next-proposal-id uint u1)
(define-data-var next-allocation-id uint u1)
(define-data-var emergency-fund-balance uint u0)
(define-data-var total-staked-tokens uint u0)
(define-data-var emergency-active bool false)
(define-data-var min-reputation-for-prediction uint u10)
(define-data-var min-reputation-for-response uint u25)

;; =============================================================================
;; USER REGISTRATION AND PROFILE MANAGEMENT
;; =============================================================================

(define-public (register-user (role (string-ascii 20)))
  (let ((user tx-sender))
    (asserts! (is-none (map-get? user-profiles { user: user })) ERR-ALREADY-EXISTS)
    (asserts! (or (is-eq role "predictor") (is-eq role "responder") (is-eq role "voter")) ERR-UNAUTHORIZED)
    (map-set user-profiles
      { user: user }
      {
        role: role,
        reputation-score: u50, ;; starting reputation
        total-predictions: u0,
        successful-predictions: u0,
        total-interventions: u0,
        successful-interventions: u0,
        tokens-staked: u0,
        registration-block: stacks-block-height
      }
    )
    (ok u1)
  )
)

(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles { user: user })
)

(define-private (update-reputation (user principal) (change int))
  (let ((current-profile (unwrap-panic (map-get? user-profiles { user: user }))))
    (map-set user-profiles
      { user: user }
      (merge current-profile {
        reputation-score: (if (< change 0)
          (let ((abs-change (to-uint (* change -1))))
            (if (>= (get reputation-score current-profile) abs-change)
              (- (get reputation-score current-profile) abs-change)
              u0))
          (+ (get reputation-score current-profile) (to-uint change))
        )
      })
    )
  )
)

;; =============================================================================
;; DISASTER PREDICTION SYSTEM
;; =============================================================================

(define-public (submit-prediction 
  (disaster-type (string-ascii 50))
  (location (string-ascii 100))
  (risk-level uint)
  (confidence uint)
  (stake-amount uint))
  (let (
    (prediction-id (var-get next-prediction-id))
    (user tx-sender)
    (user-profile (unwrap! (map-get? user-profiles { user: user }) ERR-NOT-FOUND))
  )
    ;; Validations
    (asserts! (>= (get reputation-score user-profile) (var-get min-reputation-for-prediction)) ERR-UNAUTHORIZED)
    (asserts! (and (>= risk-level u1) (<= risk-level MAX-RISK-LEVEL)) ERR-INVALID-RISK-LEVEL)
    (asserts! (and (>= confidence u1) (<= confidence u100)) ERR-INVALID-AMOUNT)
    (asserts! (>= stake-amount MIN-STAKE-AMOUNT) ERR-INVALID-AMOUNT)
    
    ;; Store prediction
    (map-set predictions
      { prediction-id: prediction-id }
      {
        predictor: user,
        disaster-type: disaster-type,
        location: location,
        risk-level: risk-level,
        confidence: confidence,
        stake-amount: stake-amount,
        timestamp: stacks-block-height,
        validated: false,
        outcome: none
      }
    )
    
    ;; Update user profile
    (map-set user-profiles
      { user: user }
      (merge user-profile {
        total-predictions: (+ (get total-predictions user-profile) u1),
        tokens-staked: (+ (get tokens-staked user-profile) stake-amount)
      })
    )
    
    ;; Update global state
    (var-set next-prediction-id (+ prediction-id u1))
    (var-set total-staked-tokens (+ (var-get total-staked-tokens) stake-amount))
    
    ;; Check if emergency threshold is reached
    (if (>= risk-level EMERGENCY-THRESHOLD)
      (var-set emergency-active true)
      true
    )
    
    (ok prediction-id)
  )
)

(define-public (validate-prediction (prediction-id uint) (actual-outcome bool))
  (let (
    (prediction (unwrap! (map-get? predictions { prediction-id: prediction-id }) ERR-NOT-FOUND))
    (predictor (get predictor prediction))
    (predictor-profile (unwrap-panic (map-get? user-profiles { user: predictor })))
  )
    ;; Only contract owner can validate for now (in production, this would be oracle-based)
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (not (get validated prediction)) ERR-ALREADY-EXISTS)
    
    ;; Update prediction
    (map-set predictions
      { prediction-id: prediction-id }
      (merge prediction {
        validated: true,
        outcome: (some actual-outcome)
      })
    )
    
    ;; Update predictor reputation based on accuracy
    (let ((risk-level (get risk-level prediction))
          (confidence (get confidence prediction)))
      (if actual-outcome
        (begin
          ;; Successful prediction - increase reputation
          (update-reputation predictor (to-int (/ (* risk-level confidence) u100)))
          ;; Update successful predictions count
          (map-set user-profiles
            { user: predictor }
            (merge predictor-profile {
              successful-predictions: (+ (get successful-predictions predictor-profile) u1)
            })
          )
        )
        ;; Failed prediction - decrease reputation
        (update-reputation predictor (- (to-int (/ (* risk-level confidence) u200))))
      )
    )
    
    (ok u1)
  )
)

(define-read-only (get-prediction (prediction-id uint))
  (map-get? predictions { prediction-id: prediction-id })
)

;; =============================================================================
;; EMERGENCY RESPONSE AND INTERVENTION MANAGEMENT
;; =============================================================================

(define-public (submit-intervention-proposal
  (prediction-id uint)
  (description (string-ascii 500))
  (requested-amount uint))
  (let (
    (intervention-id (var-get next-intervention-id))
    (user tx-sender)
    (user-profile (unwrap! (map-get? user-profiles { user: user }) ERR-NOT-FOUND))
    (prediction (unwrap! (map-get? predictions { prediction-id: prediction-id }) ERR-NOT-FOUND))
  )
    ;; Validations
    (asserts! (>= (get reputation-score user-profile) (var-get min-reputation-for-response)) ERR-UNAUTHORIZED)
    (asserts! (> requested-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= requested-amount (var-get emergency-fund-balance)) ERR-INSUFFICIENT-FUNDS)
    (asserts! (>= (get risk-level prediction) EMERGENCY-THRESHOLD) ERR-INVALID-RISK-LEVEL)
    
    ;; Store intervention proposal
    (map-set interventions
      { intervention-id: intervention-id }
      {
        responder: user,
        prediction-id: prediction-id,
        description: description,
        requested-amount: requested-amount,
        approved-amount: u0,
        status: "proposed",
        start-block: stacks-block-height,
        end-block: none,
        success-rating: none
      }
    )
    
    ;; Update user profile
    (map-set user-profiles
      { user: user }
      (merge user-profile {
        total-interventions: (+ (get total-interventions user-profile) u1)
      })
    )
    
    ;; Update global state
    (var-set next-intervention-id (+ intervention-id u1))
    
    (ok intervention-id)
  )
)

(define-public (approve-intervention (intervention-id uint) (approved-amount uint))
  (let ((intervention (unwrap! (map-get? interventions { intervention-id: intervention-id }) ERR-NOT-FOUND)))
    ;; Only contract owner can approve (in production, this would be DAO governance)
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status intervention) "proposed") ERR-INTERVENTION-NOT-ACTIVE)
    (asserts! (<= approved-amount (get requested-amount intervention)) ERR-INVALID-AMOUNT)
    (asserts! (<= approved-amount (var-get emergency-fund-balance)) ERR-INSUFFICIENT-FUNDS)
    
    ;; Update intervention status
    (map-set interventions
      { intervention-id: intervention-id }
      (merge intervention {
        approved-amount: approved-amount,
        status: "approved"
      })
    )
    
    ;; Reserve funds
    (var-set emergency-fund-balance (- (var-get emergency-fund-balance) approved-amount))
    
    (ok u1)
  )
)

(define-public (start-intervention (intervention-id uint))
  (let (
    (intervention (unwrap! (map-get? interventions { intervention-id: intervention-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get responder intervention)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status intervention) "approved") ERR-INTERVENTION-NOT-ACTIVE)
    
    ;; Update intervention status
    (map-set interventions
      { intervention-id: intervention-id }
      (merge intervention {
        status: "active",
        start-block: stacks-block-height
      })
    )
    
    (ok u1)
  )
)

(define-public (complete-intervention (intervention-id uint) (success-rating uint))
  (let (
    (intervention (unwrap! (map-get? interventions { intervention-id: intervention-id }) ERR-NOT-FOUND))
    (responder (get responder intervention))
    (responder-profile (unwrap-panic (map-get? user-profiles { user: responder })))
  )
    (asserts! (is-eq tx-sender responder) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status intervention) "active") ERR-INTERVENTION-NOT-ACTIVE)
    (asserts! (and (>= success-rating u1) (<= success-rating u100)) ERR-INVALID-AMOUNT)
    
    ;; Update intervention
    (map-set interventions
      { intervention-id: intervention-id }
      (merge intervention {
        status: "completed",
        end-block: (some stacks-block-height),
        success-rating: (some success-rating)
      })
    )
    
    ;; Update responder reputation based on success rating
    (update-reputation responder (to-int (/ success-rating u10)))
    
    ;; Update successful interventions if rating is high
    (if (>= success-rating u70)
      (map-set user-profiles
        { user: responder }
        (merge responder-profile {
          successful-interventions: (+ (get successful-interventions responder-profile) u1)
        })
      )
      true
    )
    
    (ok u1)
  )
)

(define-read-only (get-intervention (intervention-id uint))
  (map-get? interventions { intervention-id: intervention-id })
)

;; =============================================================================
;; FUNDING AND TREASURY MANAGEMENT
;; =============================================================================

(define-public (contribute-to-fund)
  (let ((contribution-amount (stx-get-balance tx-sender)))
    (asserts! (> contribution-amount u0) ERR-INVALID-AMOUNT)
    
    ;; Transfer STX to contract
    (try! (stx-transfer? contribution-amount tx-sender (as-contract tx-sender)))
    
    ;; Update fund balance
    (var-set emergency-fund-balance (+ (var-get emergency-fund-balance) contribution-amount))
    
    (ok contribution-amount)
  )
)

(define-public (disburse-funds (intervention-id uint))
  (let (
    (intervention (unwrap! (map-get? interventions { intervention-id: intervention-id }) ERR-NOT-FOUND))
    (allocation-id (var-get next-allocation-id))
  )
    ;; Only contract owner can disburse (in production, this would be automatic)
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status intervention) "active") ERR-INTERVENTION-NOT-ACTIVE)
    
    ;; Create funding allocation record
    (map-set funding-allocations
      { allocation-id: allocation-id }
      {
        intervention-id: intervention-id,
        amount: (get approved-amount intervention),
        allocated-block: stacks-block-height,
        disbursed: false,
        disbursement-block: none
      }
    )
    
    ;; Transfer funds to responder
    (try! (as-contract (stx-transfer? (get approved-amount intervention) tx-sender (get responder intervention))))
    
    ;; Update allocation record
    (map-set funding-allocations
      { allocation-id: allocation-id }
      {
        intervention-id: intervention-id,
        amount: (get approved-amount intervention),
        allocated-block: stacks-block-height,
        disbursed: true,
        disbursement-block: (some stacks-block-height)
      }
    )
    
    ;; Update global state
    (var-set next-allocation-id (+ allocation-id u1))
    
    (ok allocation-id)
  )
)

;; =============================================================================
;; GOVERNANCE AND VOTING
;; =============================================================================

(define-public (create-governance-proposal
  (title (string-ascii 100))
  (description (string-ascii 500))
  (proposal-type (string-ascii 30))
  (parameter-name (optional (string-ascii 30)))
  (new-value (optional uint)))
  (let (
    (proposal-id (var-get next-proposal-id))
    (user tx-sender)
    (user-profile (unwrap! (map-get? user-profiles { user: user }) ERR-NOT-FOUND))
  )
    ;; Minimum reputation required to create proposals
    (asserts! (>= (get reputation-score user-profile) u100) ERR-UNAUTHORIZED)
    
    ;; Store proposal
    (map-set governance-proposals
      { proposal-id: proposal-id }
      {
        proposer: user,
        title: title,
        description: description,
        proposal-type: proposal-type,
        votes-for: u0,
        votes-against: u0,
        voting-end-block: (+ stacks-block-height VOTING-DURATION),
        executed: false,
        parameter-name: parameter-name,
        new-value: new-value
      }
    )
    
    (var-set next-proposal-id (+ proposal-id u1))
    
    (ok proposal-id)
  )
)

(define-public (vote-on-proposal (proposal-id uint) (vote bool))
  (let (
    (proposal (unwrap! (map-get? governance-proposals { proposal-id: proposal-id }) ERR-NOT-FOUND))
    (user tx-sender)
    (user-profile (unwrap! (map-get? user-profiles { user: user }) ERR-NOT-FOUND))
    (vote-weight (get reputation-score user-profile))
  )
    ;; Check voting period
    (asserts! (<= stacks-block-height (get voting-end-block proposal)) ERR-PREDICTION-CLOSED)
    
    ;; Check if user already voted
    (asserts! (is-none (map-get? user-votes { voter: user, proposal-id: proposal-id })) ERR-ALREADY-VOTED)
    
    ;; Record vote
    (map-set user-votes
      { voter: user, proposal-id: proposal-id }
      { vote: vote, weight: vote-weight }
    )
    
    ;; Update proposal vote counts
    (map-set governance-proposals
      { proposal-id: proposal-id }
      (merge proposal {
        votes-for: (if vote (+ (get votes-for proposal) vote-weight) (get votes-for proposal)),
        votes-against: (if vote (get votes-against proposal) (+ (get votes-against proposal) vote-weight))
      })
    )
    
    (ok u1)
  )
)

;; =============================================================================
;; READ-ONLY FUNCTIONS
;; =============================================================================

(define-read-only (get-contract-stats)
  {
    total-predictions: (- (var-get next-prediction-id) u1),
    total-interventions: (- (var-get next-intervention-id) u1),
    total-proposals: (- (var-get next-proposal-id) u1),
    emergency-fund-balance: (var-get emergency-fund-balance),
    total-staked-tokens: (var-get total-staked-tokens),
    emergency-active: (var-get emergency-active)
  }
)

(define-read-only (get-emergency-status)
  (var-get emergency-active)
)

(define-read-only (get-fund-balance)
  (var-get emergency-fund-balance)
)

