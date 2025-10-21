;; MarketplaceDisputeResolution - Dispute Manager Contract
;; Decentralized dispute resolution system for e-commerce marketplaces with fair arbitration

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u1000))
(define-constant ERR_DISPUTE_NOT_FOUND (err u1001))
(define-constant ERR_INVALID_PARTICIPANT (err u1002))
(define-constant ERR_INVALID_STATUS (err u1003))
(define-constant ERR_ARBITRATOR_NOT_FOUND (err u1004))
(define-constant ERR_INSUFFICIENT_STAKE (err u1005))
(define-constant ERR_CASE_CLOSED (err u1006))
(define-constant ERR_INVALID_DECISION (err u1007))
(define-constant ERR_ALREADY_VOTED (err u1008))
(define-constant ERR_ESCROW_ERROR (err u1009))
(define-constant ERR_INVALID_EVIDENCE (err u1010))

;; Dispute status codes
(define-constant STATUS_OPEN u1)
(define-constant STATUS_IN_REVIEW u2)
(define-constant STATUS_ARBITRATION u3)
(define-constant STATUS_RESOLVED u4)
(define-constant STATUS_CLOSED u5)
(define-constant STATUS_APPEAL u6)

;; Participant roles
(define-constant ROLE_BUYER u1)
(define-constant ROLE_SELLER u2)
(define-constant ROLE_ARBITRATOR u3)
(define-constant ROLE_MARKETPLACE u4)

;; Decision outcomes
(define-constant OUTCOME_BUYER_FAVOR u1)
(define-constant OUTCOME_SELLER_FAVOR u2)
(define-constant OUTCOME_PARTIAL_REFUND u3)
(define-constant OUTCOME_NO_FAULT u4)

;; Data Maps and Variables

;; Participant registry
(define-map participants
  { participant-id: principal }
  {
    role: uint,
    reputation-score: uint,
    total-cases: uint,
    successful-resolutions: uint,
    registration-date: uint,
    active: bool,
    specialization: (string-ascii 100)
  }
)

;; Dispute cases
(define-map dispute-cases
  { case-id: uint }
  {
    buyer: principal,
    seller: principal,
    marketplace: principal,
    transaction-id: (string-ascii 100),
    dispute-amount: uint,
    escrow-amount: uint,
    category: (string-ascii 50),
    description: (string-ascii 500),
    status: uint,
    created-date: uint,
    resolution-deadline: uint,
    assigned-arbitrator: (optional principal),
    final-decision: (optional uint),
    resolution-details: (string-ascii 500)
  }
)

;; Evidence submissions
(define-map evidence-submissions
  { evidence-id: uint }
  {
    case-id: uint,
    submitter: principal,
    evidence-type: (string-ascii 20),
    evidence-hash: (string-ascii 100),
    description: (string-ascii 300),
    submission-date: uint,
    verified: bool
  }
)

;; Arbitrator decisions
(define-map arbitration-decisions
  { decision-id: uint }
  {
    case-id: uint,
    arbitrator: principal,
    decision-outcome: uint,
    reasoning: (string-ascii 500),
    buyer-compensation: uint,
    seller-compensation: uint,
    arbitration-fee: uint,
    decision-date: uint,
    confidence-level: uint
  }
)

;; Escrow accounts
(define-map escrow-accounts
  { escrow-id: uint }
  {
    case-id: uint,
    total-amount: uint,
    buyer-deposit: uint,
    seller-deposit: uint,
    arbitration-fee: uint,
    status: (string-ascii 20),
    release-conditions: (string-ascii 200)
  }
)

;; Arbitrator votes (for multi-arbitrator cases)
(define-map arbitrator-votes
  { vote-id: uint }
  {
    case-id: uint,
    arbitrator: principal,
    vote-outcome: uint,
    vote-weight: uint,
    reasoning: (string-ascii 300),
    vote-date: uint
  }
)

;; Reputation tracking
(define-map reputation-events
  { event-id: uint }
  {
    participant: principal,
    case-id: uint,
    event-type: (string-ascii 30),
    reputation-change: int,
    event-date: uint,
    description: (string-ascii 200)
  }
)

;; Global counters
(define-data-var next-case-id uint u1)
(define-data-var next-evidence-id uint u1)
(define-data-var next-decision-id uint u1)
(define-data-var next-escrow-id uint u1)
(define-data-var next-vote-id uint u1)
(define-data-var next-event-id uint u1)
(define-data-var total-disputes uint u0)
(define-data-var resolved-disputes uint u0)
(define-data-var total-escrow-amount uint u0)

;; Private Functions

;; Calculate arbitration fee based on dispute amount
(define-private (calculate-arbitration-fee (dispute-amount uint))
  (let ((base-fee u100)
        (percentage-fee (/ (* dispute-amount u3) u100)))  ;; 3% of dispute amount
    (+ base-fee percentage-fee)
  )
)

;; Update participant reputation
(define-private (update-reputation (participant principal) (reputation-change int) (case-id uint) (event-type (string-ascii 30)))
  (let ((current-participant (default-to 
                              { role: u0, reputation-score: u1000, total-cases: u0, 
                                successful-resolutions: u0, registration-date: u0, 
                                active: false, specialization: "general" }
                              (map-get? participants { participant-id: participant })))
        (event-id (var-get next-event-id))
        (new-reputation (if (> reputation-change 0)
                           (+ (get reputation-score current-participant) (to-uint reputation-change))
                           (if (>= (get reputation-score current-participant) (to-uint (- 0 reputation-change)))
                               (- (get reputation-score current-participant) (to-uint (- 0 reputation-change)))
                               u0))))
    
    ;; Update participant reputation
    (map-set participants { participant-id: participant }
      {
        role: (get role current-participant),
        reputation-score: new-reputation,
        total-cases: (+ (get total-cases current-participant) u1),
        successful-resolutions: (get successful-resolutions current-participant),
        registration-date: (get registration-date current-participant),
        active: (get active current-participant),
        specialization: (get specialization current-participant)
      }
    )
    
    ;; Record reputation event
    (map-set reputation-events { event-id: event-id }
      {
        participant: participant,
        case-id: case-id,
        event-type: event-type,
        reputation-change: reputation-change,
        event-date: stacks-block-height,
        description: "Reputation updated from case resolution"
      }
    )
    
    (var-set next-event-id (+ event-id u1))
    true
  )
)

;; Select qualified arbitrator based on case category and reputation
(define-private (select-arbitrator (category (string-ascii 50)))
  ;; Simplified arbitrator selection - in production would be more sophisticated
  (some CONTRACT_OWNER)  ;; For demo purposes, owner acts as arbitrator
)

;; Validate evidence submission
(define-private (validate-evidence (evidence-type (string-ascii 20)) (evidence-hash (string-ascii 100)))
  (and (> (len evidence-type) u0)
       (> (len evidence-hash) u10)
       (< (len evidence-hash) u101))
)

;; Process escrow release based on decision
(define-private (release-escrow-funds (case-id uint) (decision-outcome uint) (buyer-compensation uint) (seller-compensation uint))
  (let ((case-data (unwrap! (map-get? dispute-cases { case-id: case-id }) false))
        (escrow-data (unwrap! (map-get? escrow-accounts { escrow-id: case-id }) false)))
    
    ;; Update escrow status
    (map-set escrow-accounts { escrow-id: case-id }
      {
        case-id: case-id,
        total-amount: (get total-amount escrow-data),
        buyer-deposit: (get buyer-deposit escrow-data),
        seller-deposit: (get seller-deposit escrow-data),
        arbitration-fee: (get arbitration-fee escrow-data),
        status: "released",
        release-conditions: "Funds released per arbitration decision"
      }
    )
    
    ;; In production, this would trigger actual fund transfers
    true
  )
)

;; Public Functions

;; Register participant (buyer, seller, or arbitrator)
(define-public (register-participant (role uint) (specialization (string-ascii 100)))
  (begin
    (asserts! (<= role u4) ERR_INVALID_PARTICIPANT)
    (asserts! (> (len specialization) u0) ERR_INVALID_PARTICIPANT)
    
    (map-set participants { participant-id: tx-sender }
      {
        role: role,
        reputation-score: u1000,  ;; Starting reputation
        total-cases: u0,
        successful-resolutions: u0,
        registration-date: stacks-block-height,
        active: true,
        specialization: specialization
      }
    )
    
    (ok true)
  )
)

;; Create new dispute case
(define-public (create-dispute (seller principal) (marketplace principal) (transaction-id (string-ascii 100)) (dispute-amount uint) (category (string-ascii 50)) (description (string-ascii 500)))
  (let ((case-id (var-get next-case-id))
        (escrow-id (var-get next-escrow-id))
        (arbitration-fee (calculate-arbitration-fee dispute-amount)))
    
    (asserts! (> dispute-amount u0) ERR_INVALID_PARTICIPANT)
    (asserts! (> (len description) u10) ERR_INVALID_PARTICIPANT)
    (asserts! (not (is-eq tx-sender seller)) ERR_INVALID_PARTICIPANT)
    
    ;; Create dispute case
    (map-set dispute-cases { case-id: case-id }
      {
        buyer: tx-sender,
        seller: seller,
        marketplace: marketplace,
        transaction-id: transaction-id,
        dispute-amount: dispute-amount,
        escrow-amount: (+ dispute-amount arbitration-fee),
        category: category,
        description: description,
        status: STATUS_OPEN,
        created-date: stacks-block-height,
        resolution-deadline: (+ stacks-block-height u1008),  ;; ~1 week
        assigned-arbitrator: none,
        final-decision: none,
        resolution-details: ""
      }
    )
    
    ;; Create escrow account
    (map-set escrow-accounts { escrow-id: escrow-id }
      {
        case-id: case-id,
        total-amount: (+ dispute-amount arbitration-fee),
        buyer-deposit: dispute-amount,
        seller-deposit: u0,
        arbitration-fee: arbitration-fee,
        status: "active",
        release-conditions: "Funds held pending dispute resolution"
      }
    )
    
    ;; Update counters
    (var-set next-case-id (+ case-id u1))
    (var-set next-escrow-id (+ escrow-id u1))
    (var-set total-disputes (+ (var-get total-disputes) u1))
    (var-set total-escrow-amount (+ (var-get total-escrow-amount) (+ dispute-amount arbitration-fee)))
    
    (ok {
      case-id: case-id,
      status: STATUS_OPEN,
      escrow-amount: (+ dispute-amount arbitration-fee),
      arbitration-fee: arbitration-fee
    })
  )
)

;; Submit evidence for a dispute case
(define-public (submit-evidence (case-id uint) (evidence-type (string-ascii 20)) (evidence-hash (string-ascii 100)) (description (string-ascii 300)))
  (let ((case-data (unwrap! (map-get? dispute-cases { case-id: case-id }) ERR_DISPUTE_NOT_FOUND))
        (evidence-id (var-get next-evidence-id)))
    
    (asserts! (or (is-eq tx-sender (get buyer case-data)) (is-eq tx-sender (get seller case-data))) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq (get status case-data) STATUS_CLOSED)) ERR_CASE_CLOSED)
    (asserts! (validate-evidence evidence-type evidence-hash) ERR_INVALID_EVIDENCE)
    
    (map-set evidence-submissions { evidence-id: evidence-id }
      {
        case-id: case-id,
        submitter: tx-sender,
        evidence-type: evidence-type,
        evidence-hash: evidence-hash,
        description: description,
        submission-date: stacks-block-height,
        verified: false
      }
    )
    
    (var-set next-evidence-id (+ evidence-id u1))
    (ok evidence-id)
  )
)

;; Assign arbitrator to case
(define-public (assign-arbitrator (case-id uint))
  (let ((case-data (unwrap! (map-get? dispute-cases { case-id: case-id }) ERR_DISPUTE_NOT_FOUND))
        (selected-arbitrator (unwrap! (select-arbitrator (get category case-data)) ERR_ARBITRATOR_NOT_FOUND)))
    
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status case-data) STATUS_OPEN) ERR_INVALID_STATUS)
    
    ;; Update case with assigned arbitrator
    (map-set dispute-cases { case-id: case-id }
      {
        buyer: (get buyer case-data),
        seller: (get seller case-data),
        marketplace: (get marketplace case-data),
        transaction-id: (get transaction-id case-data),
        dispute-amount: (get dispute-amount case-data),
        escrow-amount: (get escrow-amount case-data),
        category: (get category case-data),
        description: (get description case-data),
        status: STATUS_ARBITRATION,
        created-date: (get created-date case-data),
        resolution-deadline: (get resolution-deadline case-data),
        assigned-arbitrator: (some selected-arbitrator),
        final-decision: (get final-decision case-data),
        resolution-details: (get resolution-details case-data)
      }
    )
    
    (ok selected-arbitrator)
  )
)

;; Submit arbitration decision
(define-public (submit-decision (case-id uint) (decision-outcome uint) (reasoning (string-ascii 500)) (buyer-compensation uint) (seller-compensation uint))
  (let ((case-data (unwrap! (map-get? dispute-cases { case-id: case-id }) ERR_DISPUTE_NOT_FOUND))
        (decision-id (var-get next-decision-id))
        (arbitration-fee (calculate-arbitration-fee (get dispute-amount case-data))))
    
    (asserts! (is-some (get assigned-arbitrator case-data)) ERR_ARBITRATOR_NOT_FOUND)
    (asserts! (is-eq tx-sender (unwrap-panic (get assigned-arbitrator case-data))) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status case-data) STATUS_ARBITRATION) ERR_INVALID_STATUS)
    (asserts! (<= decision-outcome u4) ERR_INVALID_DECISION)
    (asserts! (<= (+ buyer-compensation seller-compensation) (get dispute-amount case-data)) ERR_INVALID_DECISION)
    
    ;; Record arbitration decision
    (map-set arbitration-decisions { decision-id: decision-id }
      {
        case-id: case-id,
        arbitrator: tx-sender,
        decision-outcome: decision-outcome,
        reasoning: reasoning,
        buyer-compensation: buyer-compensation,
        seller-compensation: seller-compensation,
        arbitration-fee: arbitration-fee,
        decision-date: stacks-block-height,
        confidence-level: u85  ;; Default confidence level
      }
    )
    
    ;; Update case status and decision
    (map-set dispute-cases { case-id: case-id }
      {
        buyer: (get buyer case-data),
        seller: (get seller case-data),
        marketplace: (get marketplace case-data),
        transaction-id: (get transaction-id case-data),
        dispute-amount: (get dispute-amount case-data),
        escrow-amount: (get escrow-amount case-data),
        category: (get category case-data),
        description: (get description case-data),
        status: STATUS_RESOLVED,
        created-date: (get created-date case-data),
        resolution-deadline: (get resolution-deadline case-data),
        assigned-arbitrator: (get assigned-arbitrator case-data),
        final-decision: (some decision-outcome),
        resolution-details: reasoning
      }
    )
    
    ;; Release escrow funds
    (asserts! (release-escrow-funds case-id decision-outcome buyer-compensation seller-compensation) ERR_ESCROW_ERROR)
    
    ;; Update reputation scores
    (update-reputation (get buyer case-data) (if (>= buyer-compensation (/ (get dispute-amount case-data) u2)) 10 -5) case-id "dispute-resolution")
    (update-reputation (get seller case-data) (if (>= seller-compensation (/ (get dispute-amount case-data) u2)) 10 -5) case-id "dispute-resolution")
    (update-reputation tx-sender 20 case-id "arbitration-completed")
    
    ;; Update global counters
    (var-set next-decision-id (+ decision-id u1))
    (var-set resolved-disputes (+ (var-get resolved-disputes) u1))
    
    (ok {
      decision-id: decision-id,
      case-status: STATUS_RESOLVED,
      buyer-compensation: buyer-compensation,
      seller-compensation: seller-compensation
    })
  )
)

;; Close case (final step)
(define-public (close-case (case-id uint))
  (let ((case-data (unwrap! (map-get? dispute-cases { case-id: case-id }) ERR_DISPUTE_NOT_FOUND)))
    
    (asserts! (or (is-eq tx-sender (get buyer case-data)) 
                  (is-eq tx-sender (get seller case-data))
                  (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status case-data) STATUS_RESOLVED) ERR_INVALID_STATUS)
    
    ;; Update case to closed status
    (map-set dispute-cases { case-id: case-id }
      {
        buyer: (get buyer case-data),
        seller: (get seller case-data),
        marketplace: (get marketplace case-data),
        transaction-id: (get transaction-id case-data),
        dispute-amount: (get dispute-amount case-data),
        escrow-amount: (get escrow-amount case-data),
        category: (get category case-data),
        description: (get description case-data),
        status: STATUS_CLOSED,
        created-date: (get created-date case-data),
        resolution-deadline: (get resolution-deadline case-data),
        assigned-arbitrator: (get assigned-arbitrator case-data),
        final-decision: (get final-decision case-data),
        resolution-details: (get resolution-details case-data)
      }
    )
    
    (ok STATUS_CLOSED)
  )
)

;; Read-only functions

;; Get dispute case details
(define-read-only (get-dispute-case (case-id uint))
  (map-get? dispute-cases { case-id: case-id })
)

;; Get participant information
(define-read-only (get-participant (participant-id principal))
  (map-get? participants { participant-id: participant-id })
)

;; Get evidence submission
(define-read-only (get-evidence (evidence-id uint))
  (map-get? evidence-submissions { evidence-id: evidence-id })
)

;; Get arbitration decision
(define-read-only (get-decision (decision-id uint))
  (map-get? arbitration-decisions { decision-id: decision-id })
)

;; Get escrow account
(define-read-only (get-escrow-account (escrow-id uint))
  (map-get? escrow-accounts { escrow-id: escrow-id })
)

;; Get system statistics
(define-read-only (get-system-stats)
  {
    total-disputes: (var-get total-disputes),
    resolved-disputes: (var-get resolved-disputes),
    pending-disputes: (- (var-get total-disputes) (var-get resolved-disputes)),
    total-escrow-amount: (var-get total-escrow-amount),
    resolution-rate: (if (> (var-get total-disputes) u0)
                        (/ (* (var-get resolved-disputes) u100) (var-get total-disputes))
                        u0),
    next-case-id: (var-get next-case-id)
  }
)

;; Get participant reputation summary
(define-read-only (get-reputation-summary (participant-id principal))
  (match (map-get? participants { participant-id: participant-id })
    participant-data
      (some {
        reputation-score: (get reputation-score participant-data),
        total-cases: (get total-cases participant-data),
        successful-resolutions: (get successful-resolutions participant-data),
        success-rate: (if (> (get total-cases participant-data) u0)
                         (/ (* (get successful-resolutions participant-data) u100) (get total-cases participant-data))
                         u0),
        specialization: (get specialization participant-data),
        active: (get active participant-data)
      })
    none
  )
)

