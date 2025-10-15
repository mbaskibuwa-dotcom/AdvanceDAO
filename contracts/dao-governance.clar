;; AdvanceDAO - DAO Governance Contract
;; Handles voting on advance requests and system governance
;; Manages DAO membership and proposal system

;; ========================================
;; CONSTANTS AND ERROR CODES
;; ========================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u201))
(define-constant ERR-VOTING-ENDED (err u202))
(define-constant ERR-ALREADY-VOTED (err u203))
(define-constant ERR-INVALID-PROPOSAL (err u204))
(define-constant ERR-INSUFFICIENT-VOTES (err u205))
(define-constant ERR-PROPOSAL-NOT-PASSED (err u206))
(define-constant ERR-PROPOSAL-ALREADY-EXECUTED (err u207))
(define-constant ERR-NOT-DAO-MEMBER (err u208))
(define-constant ERR-INVALID-AMOUNT (err u209))
(define-constant ERR-ADVANCE-REQUEST-NOT-FOUND (err u210))

;; Governance parameters
(define-constant MIN-DAO-CONTRIBUTION u1000000) ;; 1,000 microSTX minimum
(define-constant VOTING-PERIOD u144) ;; 144 blocks (~24 hours)
(define-constant QUORUM-PERCENTAGE u30) ;; 30% quorum requirement
(define-constant PROPOSAL-THRESHOLD u10) ;; 10% of members can propose
(define-constant MAX-PROPOSAL-VALUE u100000000) ;; 100,000 microSTX max value changes

;; Proposal types
(define-constant PROPOSAL-TYPE-INTEREST-RATE u1)
(define-constant PROPOSAL-TYPE-MAX-ADVANCE u2)
(define-constant PROPOSAL-TYPE-VOTING-PERIOD u3)
(define-constant PROPOSAL-TYPE-QUORUM u4)

;; ========================================
;; DATA VARIABLES
;; ========================================

;; DAO state
(define-data-var total-dao-members uint u0)
(define-data-var total-voting-power uint u0)
(define-data-var next-proposal-id uint u1)
(define-data-var advance-pool-contract (optional principal) none)

;; Governance parameters (can be updated by DAO)
(define-data-var current-interest-rate uint u5) ;; 5%
(define-data-var current-max-advance uint u10000000) ;; 10,000 microSTX
(define-data-var current-voting-period uint u144) ;; 144 blocks
(define-data-var current-quorum-percentage uint u30) ;; 30%

;; ========================================
;; DATA MAPS
;; ========================================

;; DAO members with their contribution and voting power
(define-map dao-members principal {
  contribution: uint,
  voting-power: uint,
  join-block: uint,
  is-active: bool
})

;; Governance proposals
(define-map proposals uint {
  proposer: principal,
  proposal-type: uint,
  target-value: uint,
  new-value: uint,
  description: (string-ascii 256),
  start-block: uint,
  end-block: uint,
  votes-for: uint,
  votes-against: uint,
  total-votes: uint,
  is-executed: bool,
  is-passed: bool
})

;; Proposal votes tracking
(define-map proposal-votes { proposal-id: uint, voter: principal } {
  support: bool,
  voting-power: uint,
  vote-block: uint
})

;; Advance request votes
(define-map advance-votes { request-id: uint, voter: principal } {
  support: bool,
  voting-power: uint,
  vote-block: uint
})

;; Advance request vote summary
(define-map advance-vote-summary uint {
  votes-for: uint,
  votes-against: uint,
  total-votes: uint,
  voting-end-block: uint,
  is-approved: bool
})

;; ========================================
;; PRIVATE FUNCTIONS
;; ========================================

;; Calculate voting power based on contribution (linear for simplicity)
(define-private (calculate-voting-power (contribution uint))
  (/ contribution u100000) ;; 1 voting power per 100 microSTX contributed
)

;; Check if proposal has reached quorum
(define-private (has-quorum (total-votes uint))
  (let (
    (required-votes (/ (* (var-get total-voting-power) (var-get current-quorum-percentage)) u100))
  )
    (>= total-votes required-votes)
  )
)

;; Check if member can propose
(define-private (can-member-propose (member principal))
  (match (map-get? dao-members member)
    member-data
    (let (
      (member-power (get voting-power member-data))
      (threshold-power (/ (* (var-get total-voting-power) PROPOSAL-THRESHOLD) u100))
    )
      (and
        (get is-active member-data)
        (>= member-power threshold-power)
      )
    )
    false
  )
)

;; Execute proposal based on type
(define-private (execute-proposal-action (proposal-type uint) (new-value uint))
  (if (is-eq proposal-type PROPOSAL-TYPE-INTEREST-RATE)
    (begin
      (var-set current-interest-rate new-value)
      (ok true)
    )
    (if (is-eq proposal-type PROPOSAL-TYPE-MAX-ADVANCE)
      (begin
        (var-set current-max-advance new-value)
        (ok true)
      )
      (if (is-eq proposal-type PROPOSAL-TYPE-VOTING-PERIOD)
        (begin
          (var-set current-voting-period new-value)
          (ok true)
        )
        (if (is-eq proposal-type PROPOSAL-TYPE-QUORUM)
          (begin
            (var-set current-quorum-percentage new-value)
            (ok true)
          )
          ERR-INVALID-PROPOSAL
        )
      )
    )
  )
)

;; ========================================
;; PUBLIC FUNCTIONS
;; ========================================

;; Set advance pool contract (can only be set once)
(define-public (set-advance-pool-contract (pool-contract principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (var-get advance-pool-contract)) ERR-NOT-AUTHORIZED)
    (var-set advance-pool-contract (some pool-contract))
    (ok true)
  )
)

;; Join DAO with STX contribution
(define-public (join-dao (contribution uint))
  (let (
    (current-member (map-get? dao-members tx-sender))
    (voting-power (calculate-voting-power contribution))
  )
    (asserts! (>= contribution MIN-DAO-CONTRIBUTION) ERR-INVALID-AMOUNT)
    
    ;; Transfer contribution to contract
    (try! (stx-transfer? contribution tx-sender (as-contract tx-sender)))
    
    ;; Update or create member record
    (match current-member
      existing-member
      (let (
        (new-contribution (+ (get contribution existing-member) contribution))
        (new-voting-power (calculate-voting-power new-contribution))
        (power-increase (- new-voting-power (get voting-power existing-member)))
      )
        (map-set dao-members tx-sender
          (merge existing-member {
            contribution: new-contribution,
            voting-power: new-voting-power,
            is-active: true
          })
        )
        (var-set total-voting-power (+ (var-get total-voting-power) power-increase))
      )
      ;; New member
      (begin
        (map-set dao-members tx-sender {
          contribution: contribution,
          voting-power: voting-power,
          join-block: stacks-block-height,
          is-active: true
        })
        (var-set total-dao-members (+ (var-get total-dao-members) u1))
        (var-set total-voting-power (+ (var-get total-voting-power) voting-power))
      )
    )
    
    (ok voting-power)
  )
)

;; Create governance proposal
(define-public (create-proposal (proposal-type uint) (new-value uint) (description (string-ascii 256)))
  (let (
    (proposal-id (var-get next-proposal-id))
    (current-block stacks-block-height)
    (end-block (+ current-block (var-get current-voting-period)))
  )
    (asserts! (can-member-propose tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= proposal-type PROPOSAL-TYPE-QUORUM) ERR-INVALID-PROPOSAL)
    (asserts! (<= new-value MAX-PROPOSAL-VALUE) ERR-INVALID-PROPOSAL)
    
    ;; Create proposal
    (map-set proposals proposal-id {
      proposer: tx-sender,
      proposal-type: proposal-type,
      target-value: u0, ;; Not used in this simplified version
      new-value: new-value,
      description: description,
      start-block: current-block,
      end-block: end-block,
      votes-for: u0,
      votes-against: u0,
      total-votes: u0,
      is-executed: false,
      is-passed: false
    })
    
    ;; Increment proposal counter
    (var-set next-proposal-id (+ proposal-id u1))
    
    (ok proposal-id)
  )
)

;; Vote on governance proposal
(define-public (vote-on-proposal (proposal-id uint) (support bool))
  (match (map-get? proposals proposal-id)
    proposal-data
    (match (map-get? dao-members tx-sender)
      member-data
      (let (
        (vote-key { proposal-id: proposal-id, voter: tx-sender })
        (existing-vote (map-get? proposal-votes vote-key))
        (member-power (get voting-power member-data))
        (current-block stacks-block-height)
      )
        (asserts! (get is-active member-data) ERR-NOT-AUTHORIZED)
        (asserts! (<= current-block (get end-block proposal-data)) ERR-VOTING-ENDED)
        (asserts! (is-none existing-vote) ERR-ALREADY-VOTED)
        
        ;; Record vote
        (map-set proposal-votes vote-key {
          support: support,
          voting-power: member-power,
          vote-block: current-block
        })
        
        ;; Update proposal vote counts
        (let (
          (new-votes-for (if support 
                          (+ (get votes-for proposal-data) member-power)
                          (get votes-for proposal-data)))
          (new-votes-against (if support
                              (get votes-against proposal-data)
                              (+ (get votes-against proposal-data) member-power)))
          (new-total-votes (+ (get total-votes proposal-data) member-power))
        )
          (map-set proposals proposal-id
            (merge proposal-data {
              votes-for: new-votes-for,
              votes-against: new-votes-against,
              total-votes: new-total-votes
            })
          )
        )
        
        (ok member-power)
      )
      ERR-NOT-DAO-MEMBER
    )
    ERR-PROPOSAL-NOT-FOUND
  )
)

;; Execute approved proposal
(define-public (execute-proposal (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal-data
    (let (
      (current-block stacks-block-height)
      (has-passed (and
                    (> current-block (get end-block proposal-data))
                    (has-quorum (get total-votes proposal-data))
                    (> (get votes-for proposal-data) (get votes-against proposal-data))))
    )
      (asserts! (not (get is-executed proposal-data)) ERR-PROPOSAL-ALREADY-EXECUTED)
      (asserts! has-passed ERR-PROPOSAL-NOT-PASSED)
      
      ;; Execute the proposal
      (try! (execute-proposal-action (get proposal-type proposal-data) (get new-value proposal-data)))
      
      ;; Mark as executed
      (map-set proposals proposal-id
        (merge proposal-data {
          is-executed: true,
          is-passed: true
        })
      )
      
      (ok true)
    )
    ERR-PROPOSAL-NOT-FOUND
  )
)

;; Vote on advance request
(define-public (vote-on-advance (request-id uint) (support bool))
  (match (map-get? dao-members tx-sender)
    member-data
    (let (
      (vote-key { request-id: request-id, voter: tx-sender })
      (existing-vote (map-get? advance-votes vote-key))
      (member-power (get voting-power member-data))
      (current-block stacks-block-height)
      (current-summary (default-to {
        votes-for: u0,
        votes-against: u0,
        total-votes: u0,
        voting-end-block: (+ current-block VOTING-PERIOD),
        is-approved: false
      } (map-get? advance-vote-summary request-id)))
    )
      (asserts! (get is-active member-data) ERR-NOT-AUTHORIZED)
      (asserts! (<= current-block (get voting-end-block current-summary)) ERR-VOTING-ENDED)
      (asserts! (is-none existing-vote) ERR-ALREADY-VOTED)
      
      ;; Record vote
      (map-set advance-votes vote-key {
        support: support,
        voting-power: member-power,
        vote-block: current-block
      })
      
      ;; Update vote summary
      (let (
        (new-votes-for (if support 
                        (+ (get votes-for current-summary) member-power)
                        (get votes-for current-summary)))
        (new-votes-against (if support
                            (get votes-against current-summary)
                            (+ (get votes-against current-summary) member-power)))
        (new-total-votes (+ (get total-votes current-summary) member-power))
        (is-approved (and
                      (has-quorum new-total-votes)
                      (> new-votes-for new-votes-against)))
      )
        (map-set advance-vote-summary request-id {
          votes-for: new-votes-for,
          votes-against: new-votes-against,
          total-votes: new-total-votes,
          voting-end-block: (get voting-end-block current-summary),
          is-approved: is-approved
        })
      )
      
      (ok member-power)
    )
    ERR-NOT-DAO-MEMBER
  )
)

;; Check if advance vote passed (read-only check for external usage)
(define-read-only (is-advance-approved (request-id uint))
  (match (map-get? advance-vote-summary request-id)
    vote-summary
    (let (
      (current-block stacks-block-height)
      (voting-ended (> current-block (get voting-end-block vote-summary)))
      (has-passed (and
                    voting-ended
                    (has-quorum (get total-votes vote-summary))
                    (> (get votes-for vote-summary) (get votes-against vote-summary))))
    )
      has-passed
    )
    false
  )
)

;; ========================================
;; READ-ONLY FUNCTIONS
;; ========================================

;; Get DAO information
(define-read-only (get-dao-info)
  {
    total-members: (var-get total-dao-members),
    total-voting-power: (var-get total-voting-power),
    next-proposal-id: (var-get next-proposal-id),
    current-interest-rate: (var-get current-interest-rate),
    current-max-advance: (var-get current-max-advance),
    current-voting-period: (var-get current-voting-period),
    current-quorum-percentage: (var-get current-quorum-percentage)
  }
)

;; Get member information
(define-read-only (get-member-info (member principal))
  (map-get? dao-members member)
)

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

;; Get proposal vote by voter
(define-read-only (get-proposal-vote (proposal-id uint) (voter principal))
  (map-get? proposal-votes { proposal-id: proposal-id, voter: voter })
)

;; Get advance vote summary
(define-read-only (get-advance-vote-summary (request-id uint))
  (map-get? advance-vote-summary request-id)
)

;; Get advance vote by voter
(define-read-only (get-advance-vote (request-id uint) (voter principal))
  (map-get? advance-votes { request-id: request-id, voter: voter })
)

;; Check if member can vote
(define-read-only (can-vote (member principal))
  (match (map-get? dao-members member)
    member-data
    (get is-active member-data)
    false
  )
)

;; Calculate required quorum for current voting power
(define-read-only (get-required-quorum)
  (/ (* (var-get total-voting-power) (var-get current-quorum-percentage)) u100)
)
