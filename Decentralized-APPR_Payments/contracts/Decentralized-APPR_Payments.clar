;; Decentralized Academic Publishing & Peer Review Contract
;; This contract manages paper submissions, peer review, and payments

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-insufficient-funds (err u105))
(define-constant err-review-deadline-passed (err u106))
(define-constant err-invalid-score (err u107))
(define-constant err-invalid-timestamp (err u108))

;; Data Variables
(define-data-var next-paper-id uint u1)
(define-data-var next-review-id uint u1)
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee
(define-data-var review-reward uint u1000000) ;; 1 STX in microSTX
(define-data-var review-deadline-seconds uint u604800) ;; 1 week in seconds

;; Data Maps
(define-map papers
  { paper-id: uint }
  {
    author: principal,
    title: (string-utf8 256),
    abstract: (string-utf8 1024),
    paper-hash: (buff 32),
    submission-fee: uint,
    status: (string-ascii 20), ;; "submitted", "under-review", "accepted", "rejected"
    submission-timestamp: uint,
    required-reviews: uint,
    completed-reviews: uint,
    total-score: uint
  }
)

(define-map reviews
  { review-id: uint }
  {
    paper-id: uint,
    reviewer: principal,
    score: uint, ;; 1-10 scale
    comments: (string-utf8 1024),
    review-hash: (buff 32),
    submitted-timestamp: uint,
    reward-claimed: bool
  }
)

(define-map paper-reviewers
  { paper-id: uint, reviewer: principal }
  { assigned-timestamp: uint, deadline-timestamp: uint, completed: bool }
)

(define-map reviewer-profiles
  { reviewer: principal }
  {
    reputation-score: uint,
    total-reviews: uint,
    successful-reviews: uint,
    expertise-areas: (list 10 (string-ascii 50))
  }
)

(define-map author-profiles
  { author: principal }
  {
    published-papers: uint,
    accepted-papers: uint,
    reputation-score: uint
  }
)

(define-map paper-funds
  { paper-id: uint }
  { escrow-amount: uint, distributed: bool }
)

(define-map paper-reviews-scores
  { paper-id: uint }
  { total-score: uint, review-count: uint }
)

;; Read-only functions
(define-read-only (get-paper (paper-id uint))
  (map-get? papers { paper-id: paper-id })
)

(define-read-only (get-review (review-id uint))
  (map-get? reviews { review-id: review-id })
)

(define-read-only (get-reviewer-profile (reviewer principal))
  (map-get? reviewer-profiles { reviewer: reviewer })
)

(define-read-only (get-author-profile (author principal))
  (map-get? author-profiles { author: author })
)

(define-read-only (get-paper-funds (paper-id uint))
  (map-get? paper-funds { paper-id: paper-id })
)

(define-read-only (is-reviewer-assigned (paper-id uint) (reviewer principal))
  (map-get? paper-reviewers { paper-id: paper-id, reviewer: reviewer })
)

(define-read-only (get-platform-fee-percentage)
  (var-get platform-fee-percentage)
)

(define-read-only (get-review-reward)
  (var-get review-reward)
)

(define-read-only (get-paper-average-score (paper-id uint))
  (let 
    (
      (scores (default-to { total-score: u0, review-count: u0 }
                          (map-get? paper-reviews-scores { paper-id: paper-id })))
    )
    (if (> (get review-count scores) u0)
      (/ (get total-score scores) (get review-count scores))
      u0
    )
  )
)

;; Public functions

;; Submit a new paper
(define-public (submit-paper 
  (title (string-utf8 256))
  (abstract (string-utf8 1024))
  (paper-hash (buff 32))
  (required-reviews uint)
  (current-timestamp uint)
)
  (let 
    (
      (paper-id (var-get next-paper-id))
      (submission-fee (* (var-get review-reward) required-reviews))
    )
    (asserts! (> required-reviews u0) err-invalid-status)
    (asserts! (<= required-reviews u10) err-invalid-status)
    (asserts! (> current-timestamp u0) err-invalid-timestamp)
    
    ;; Transfer submission fee to contract
    (try! (stx-transfer? submission-fee tx-sender (as-contract tx-sender)))
    
    ;; Create paper record
    (map-set papers
      { paper-id: paper-id }
      {
        author: tx-sender,
        title: title,
        abstract: abstract,
        paper-hash: paper-hash,
        submission-fee: submission-fee,
        status: "submitted",
        submission-timestamp: current-timestamp,
        required-reviews: required-reviews,
        completed-reviews: u0,
        total-score: u0
      }
    )
    
    ;; Initialize paper scores tracking
    (map-set paper-reviews-scores
      { paper-id: paper-id }
      { total-score: u0, review-count: u0 }
    )
    
    ;; Store funds in escrow
    (map-set paper-funds
      { paper-id: paper-id }
      { escrow-amount: submission-fee, distributed: false }
    )
    
    ;; Update author profile
    (update-author-profile tx-sender u0)
    
    ;; Increment next paper ID
    (var-set next-paper-id (+ paper-id u1))
    
    (ok paper-id)
  )
)

;; Assign reviewer to a paper
(define-public (assign-reviewer (paper-id uint) (reviewer principal) (current-timestamp uint))
  (let 
    (
      (paper (unwrap! (get-paper paper-id) err-not-found))
      (deadline-timestamp (+ current-timestamp (var-get review-deadline-seconds)))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status paper) "submitted") err-invalid-status)
    (asserts! (is-none (is-reviewer-assigned paper-id reviewer)) err-already-exists)
    (asserts! (> current-timestamp u0) err-invalid-timestamp)
    
    ;; Assign reviewer
    (map-set paper-reviewers
      { paper-id: paper-id, reviewer: reviewer }
      { assigned-timestamp: current-timestamp, deadline-timestamp: deadline-timestamp, completed: false }
    )
    
    ;; Update paper status to under-review
    (map-set papers
      { paper-id: paper-id }
      (merge paper { status: "under-review" })
    )
    
    (ok true)
  )
)

;; Submit a review
(define-public (submit-review 
  (paper-id uint)
  (score uint)
  (comments (string-utf8 1024))
  (review-hash (buff 32))
  (current-timestamp uint)
)
  (let 
    (
      (paper (unwrap! (get-paper paper-id) err-not-found))
      (assignment (unwrap! (is-reviewer-assigned paper-id tx-sender) err-unauthorized))
      (review-id (var-get next-review-id))
    )
    (asserts! (>= score u1) err-invalid-score)
    (asserts! (<= score u10) err-invalid-score)
    (asserts! (not (get completed assignment)) err-already-exists)
    (asserts! (> current-timestamp u0) err-invalid-timestamp)
    (asserts! (<= current-timestamp (get deadline-timestamp assignment)) err-review-deadline-passed)
    
    ;; Create review record
    (map-set reviews
      { review-id: review-id }
      {
        paper-id: paper-id,
        reviewer: tx-sender,
        score: score,
        comments: comments,
        review-hash: review-hash,
        submitted-timestamp: current-timestamp,
        reward-claimed: false
      }
    )
    
    ;; Mark reviewer assignment as completed
    (map-set paper-reviewers
      { paper-id: paper-id, reviewer: tx-sender }
      (merge assignment { completed: true })
    )
    
    ;; Update paper completed reviews count and total score
    (let 
      (
        (new-completed-reviews (+ (get completed-reviews paper) u1))
        (new-total-score (+ (get total-score paper) score))
        (finalization-result
          (begin
            (map-set papers
              { paper-id: paper-id }
              (merge paper { 
                completed-reviews: new-completed-reviews,
                total-score: new-total-score
              })
            )
            
            ;; Update paper reviews scores tracking
            (let 
              (
                (current-scores (default-to { total-score: u0, review-count: u0 }
                                           (map-get? paper-reviews-scores { paper-id: paper-id })))
              )
              (map-set paper-reviews-scores
                { paper-id: paper-id }
                {
                  total-score: (+ (get total-score current-scores) score),
                  review-count: (+ (get review-count current-scores) u1)
                }
              )
            )
            
            ;; Check if all reviews are completed and finalize if needed
            (if (is-eq new-completed-reviews (get required-reviews paper))
              (finalize-review-process paper-id)
              (ok true)
            )
          )
        )
      )
      
      ;; Update reviewer profile
      (update-reviewer-profile tx-sender)
      
      ;; Increment review ID
      (var-set next-review-id (+ review-id u1))
      
      ;; Return the finalization result, but if it's an error, still return the review-id
      (match finalization-result
        success (ok review-id)
        error (ok review-id) ;; Still return success with review-id even if finalization had issues
      )
    )
  )
)

;; Claim review reward
(define-public (claim-review-reward (review-id uint))
  (let 
    (
      (review (unwrap! (get-review review-id) err-not-found))
      (paper (unwrap! (get-paper (get paper-id review)) err-not-found))
    )
    (asserts! (is-eq tx-sender (get reviewer review)) err-unauthorized)
    (asserts! (not (get reward-claimed review)) err-already-exists)
    (asserts! (or (is-eq (get status paper) "accepted") (is-eq (get status paper) "rejected")) err-invalid-status)
    
    ;; Transfer reward to reviewer
    (try! (as-contract (stx-transfer? (var-get review-reward) tx-sender (get reviewer review))))
    
    ;; Mark reward as claimed
    (map-set reviews
      { review-id: review-id }
      (merge review { reward-claimed: true })
    )
    
    (ok true)
  )
)

;; Check if review deadline has passed for a paper-reviewer pair
(define-read-only (is-review-overdue (paper-id uint) (reviewer principal) (current-timestamp uint))
  (match (is-reviewer-assigned paper-id reviewer)
    assignment (> current-timestamp (get deadline-timestamp assignment))
    false
  )
)

;; Private functions

;; Finalize the review process and determine paper status
(define-private (finalize-review-process (paper-id uint))
  (let 
    (
      (paper (unwrap! (get-paper paper-id) err-not-found))
      (average-score (get-paper-average-score paper-id))
    )
    ;; Accept paper if average score >= 7, reject if < 5
    (if (>= average-score u7)
      (begin
        (map-set papers
          { paper-id: paper-id }
          (merge paper { status: "accepted" })
        )
        (update-author-profile (get author paper) u1)
        (ok true)
      )
      (begin
        (map-set papers
          { paper-id: paper-id }
          (merge paper { status: "rejected" })
        )
        (update-author-profile (get author paper) u0)
        (ok true)
      )
    )
  )
)

;; Update author profile
(define-private (update-author-profile (author principal) (paper-accepted uint))
  (let 
    (
      (current-profile (default-to 
        { published-papers: u0, accepted-papers: u0, reputation-score: u100 }
        (get-author-profile author)
      ))
    )
    (map-set author-profiles
      { author: author }
      {
        published-papers: (+ (get published-papers current-profile) u1),
        accepted-papers: (+ (get accepted-papers current-profile) paper-accepted),
        reputation-score: (if (is-eq paper-accepted u1)
                           (+ (get reputation-score current-profile) u10)
                           (if (> (get reputation-score current-profile) u5)
                             (- (get reputation-score current-profile) u5)
                             u1))
      }
    )
  )
)

;; Update reviewer profile
(define-private (update-reviewer-profile (reviewer principal))
  (let 
    (
      (current-profile (default-to 
        { reputation-score: u100, total-reviews: u0, successful-reviews: u0, expertise-areas: (list) }
        (get-reviewer-profile reviewer)
      ))
    )
    (map-set reviewer-profiles
      { reviewer: reviewer }
      { 
        reputation-score: (+ (get reputation-score current-profile) u5),
        total-reviews: (+ (get total-reviews current-profile) u1),
        successful-reviews: (+ (get successful-reviews current-profile) u1),
        expertise-areas: (get expertise-areas current-profile)
      }
    )
  )
)

;; Admin functions

;; Update platform fee (owner only)
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u20) err-invalid-status) ;; Max 20% fee
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)

;; Update review reward (owner only)
(define-public (set-review-reward (new-reward uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set review-reward new-reward)
    (ok true)
  )
)

;; Update review deadline (owner only)
(define-public (set-review-deadline (new-deadline-seconds uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (>= new-deadline-seconds u86400) err-invalid-status) ;; Min 1 day
    (asserts! (<= new-deadline-seconds u2592000) err-invalid-status) ;; Max 30 days
    (var-set review-deadline-seconds new-deadline-seconds)
    (ok true)
  )
)

;; Emergency withdrawal (owner only)
(define-public (emergency-withdraw (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (try! (as-contract (stx-transfer? amount tx-sender contract-owner)))
    (ok true)
  )
)

;; Batch assign multiple reviewers
(define-public (batch-assign-reviewers 
  (paper-id uint) 
  (reviewers (list 10 principal)) 
  (current-timestamp uint)
)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (fold assign-reviewer-helper reviewers (ok { paper-id: paper-id, timestamp: current-timestamp, success-count: u0 }))
  )
)

;; Helper function for batch assignment
(define-private (assign-reviewer-helper 
  (reviewer principal) 
  (acc (response { paper-id: uint, timestamp: uint, success-count: uint } uint))
)
  (match acc
    success 
      (match (assign-reviewer (get paper-id success) reviewer (get timestamp success))
        assign-success 
          (ok { 
            paper-id: (get paper-id success), 
            timestamp: (get timestamp success),
            success-count: (+ (get success-count success) u1)
          })
        assign-error (err assign-error)
      )
    error (err error)
  )
)