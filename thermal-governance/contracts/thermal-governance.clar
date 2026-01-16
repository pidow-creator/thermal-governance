;; Thermal Governance DAO Contract
;; A dynamic governance system with temperature-based voting weights

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-member (err u101))
(define-constant err-proposal-not-found (err u102))
(define-constant err-already-voted (err u103))
(define-constant err-proposal-expired (err u104))
(define-constant err-invalid-temperature (err u105))

;; Temperature thresholds
(define-constant temp-cold u0)
(define-constant temp-warm u50)
(define-constant temp-hot u100)

;; Data Variables
(define-data-var proposal-count uint u0)
(define-data-var min-quorum uint u1000)

;; Member data structure
(define-map members
  principal
  {
    temperature: uint,
    expertise-score: uint,
    total-votes: uint,
    correct-votes: uint,
    last-activity: uint
  }
)

;; Proposal data structure
(define-map proposals
  uint
  {
    proposer: principal,
    title: (string-ascii 256),
    description: (string-ascii 1024),
    votes-for: uint,
    votes-against: uint,
    end-block: uint,
    executed: bool,
    category: (string-ascii 64)
  }
)

;; Vote tracking
(define-map votes
  { proposal-id: uint, voter: principal }
  { weight: uint, vote: bool }
)

;; Read-only functions

(define-read-only (get-member (member principal))
  (map-get? members member)
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (calculate-voting-weight (member principal))
  (let (
    (member-data (unwrap! (map-get? members member) u0))
    (temp (get temperature member-data))
    (expertise (get expertise-score member-data))
  )
    ;; Weight = base + (temperature multiplier) + (expertise bonus)
    (+ u1 (/ temp u10) (/ expertise u20))
  )
)

(define-read-only (get-proposal-status (proposal-id uint))
  (let (
    (prop (unwrap! (map-get? proposals proposal-id) (err err-proposal-not-found)))
  )
    (ok {
      votes-for: (get votes-for prop),
      votes-against: (get votes-against prop),
      is-active: (< block-height (get end-block prop)),
      executed: (get executed prop)
    })
  )
)

;; Public functions

(define-public (register-member)
  (let (
    (caller tx-sender)
  )
    (ok (map-set members caller {
      temperature: u50,
      expertise-score: u0,
      total-votes: u0,
      correct-votes: u0,
      last-activity: block-height
    }))
  )
)

(define-public (create-proposal 
  (title (string-ascii 256))
  (description (string-ascii 1024))
  (voting-period uint)
  (category (string-ascii 64))
)
  (let (
    (proposal-id (+ (var-get proposal-count) u1))
    (member-data (unwrap! (map-get? members tx-sender) err-not-member))
  )
    (map-set proposals proposal-id {
      proposer: tx-sender,
      title: title,
      description: description,
      votes-for: u0,
      votes-against: u0,
      end-block: (+ block-height voting-period),
      executed: false,
      category: category
    })
    (var-set proposal-count proposal-id)
    ;; Increase proposer temperature for engagement
    (try! (update-temperature tx-sender u5))
    (ok proposal-id)
  )
)

(define-public (vote (proposal-id uint) (vote-for bool))
  (let (
    (voter tx-sender)
    (proposal (unwrap! (map-get? proposals proposal-id) err-proposal-not-found))
    (member-data (unwrap! (map-get? members voter) err-not-member))
    (vote-weight (calculate-voting-weight voter))
  )
    ;; Check proposal is active
    (asserts! (< block-height (get end-block proposal)) err-proposal-expired)
    ;; Check hasn't voted already
    (asserts! (is-none (map-get? votes { proposal-id: proposal-id, voter: voter })) err-already-voted)
    
    ;; Record vote
    (map-set votes 
      { proposal-id: proposal-id, voter: voter }
      { weight: vote-weight, vote: vote-for }
    )
    
    ;; Update proposal vote counts
    (map-set proposals proposal-id
      (merge proposal {
        votes-for: (if vote-for 
          (+ (get votes-for proposal) vote-weight)
          (get votes-for proposal)
        ),
        votes-against: (if (not vote-for)
          (+ (get votes-against proposal) vote-weight)
          (get votes-against proposal)
        )
      })
    )
    
    ;; Update member stats
    (map-set members voter
      (merge member-data {
        total-votes: (+ (get total-votes member-data) u1),
        last-activity: block-height
      })
    )
    
    ;; Increase temperature for voting
    (try! (update-temperature voter u3))
    (ok true)
  )
)

(define-public (update-temperature (member principal) (delta uint))
  (let (
    (member-data (unwrap! (map-get? members member) err-not-member))
    (current-temp (get temperature member-data))
    (new-temp (+ current-temp delta))
  )
    ;; Cap temperature at 100
    (asserts! (<= new-temp u100) err-invalid-temperature)
    (ok (map-set members member
      (merge member-data { temperature: new-temp })
    ))
  )
)

(define-public (cool-down-inactive-members)
  ;; This would be called periodically by governance
  ;; In practice, would iterate through members and reduce temperature
  ;; based on blocks since last-activity
  (ok true)
)

(define-public (update-expertise (member principal) (new-score uint))
  ;; Only contract owner can update expertise (could be oracle or vote-based)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (let (
      (member-data (unwrap! (map-get? members member) err-not-member))
    )
      (ok (map-set members member
        (merge member-data { expertise-score: new-score })
      ))
    )
  )
)

;; Initialize contract
(begin
  (var-set proposal-count u0)
)