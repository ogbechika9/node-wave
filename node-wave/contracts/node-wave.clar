;; NodeWave - Decentralized Governance Platform
;; Simple implementation focusing on core reputation and voting mechanics

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-voted (err u102))
(define-constant err-proposal-ended (err u103))
(define-constant err-insufficient-reputation (err u104))
(define-constant err-unauthorized (err u105))

;; Data Variables
(define-data-var proposal-counter uint u0)
(define-data-var min-reputation-to-vote uint u10)
(define-data-var min-reputation-to-propose uint u50)

;; Data Maps
(define-map user-reputation principal uint)
(define-map user-domain-expertise principal {domain: (string-ascii 50), expertise-score: uint})
(define-map user-voting-history principal {total-votes: uint, accurate-predictions: uint})

(define-map proposals uint {
    id: uint,
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    domain: (string-ascii 50),
    votes-for: uint,
    votes-against: uint,
    start-block: uint,
    end-block: uint,
    status: (string-ascii 20),
    required-reputation: uint
})

(define-map proposal-votes {proposal-id: uint, voter: principal} {
    vote: bool,
    reputation-weight: uint,
    block-height: uint
})

(define-map domain-weights (string-ascii 50) uint)

;; Private Functions
(define-private (get-user-reputation (user principal))
    (default-to u0 (map-get? user-reputation user))
)

(define-private (calculate-vote-weight (voter principal) (domain (string-ascii 50)))
    (let (
        (base-reputation (get-user-reputation voter))
        (expertise-data (map-get? user-domain-expertise voter))
        (domain-expertise (match expertise-data
            some-data (get expertise-score some-data)
            u1))
        (domain-multiplier (default-to u1 (map-get? domain-weights domain)))
    )
    (* base-reputation (/ (* domain-expertise domain-multiplier) u100))
    )
)

(define-private (is-proposal-active (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal-data (and 
            (>= block-height (get start-block proposal-data))
            (<= block-height (get end-block proposal-data))
            (is-eq (get status proposal-data) "active")
        )
        false
    )
)

;; Public Functions

;; Initialize user reputation
(define-public (initialize-reputation (initial-score uint))
    (begin
        (map-set user-reputation tx-sender initial-score)
        (map-set user-voting-history tx-sender {total-votes: u0, accurate-predictions: u0})
        (ok true)
    )
)

;; Set domain expertise for a user
(define-public (set-domain-expertise (domain (string-ascii 50)) (expertise uint))
    (begin
        (asserts! (<= expertise u100) (err u106)) ;; Max expertise is 100
        (map-set user-domain-expertise tx-sender {domain: domain, expertise-score: expertise})
        (ok true)
    )
)

;; Create a new proposal
(define-public (create-proposal 
    (title (string-ascii 100)) 
    (description (string-ascii 500))
    (domain (string-ascii 50))
    (duration uint)
    (required-reputation uint))
    (let (
        (proposal-id (+ (var-get proposal-counter) u1))
        (proposer-reputation (get-user-reputation tx-sender))
    )
    (asserts! (>= proposer-reputation (var-get min-reputation-to-propose)) err-insufficient-reputation)
    
    (var-set proposal-counter proposal-id)
    (map-set proposals proposal-id {
        id: proposal-id,
        proposer: tx-sender,
        title: title,
        description: description,
        domain: domain,
        votes-for: u0,
        votes-against: u0,
        start-block: block-height,
        end-block: (+ block-height duration),
        status: "active",
        required-reputation: required-reputation
    })
    (ok proposal-id)
    )
)

;; Cast a vote on a proposal
(define-public (vote (proposal-id uint) (vote-for bool))
    (let (
        (voter tx-sender)
        (voter-reputation (get-user-reputation voter))
        (proposal-data (unwrap! (map-get? proposals proposal-id) err-not-found))
        (vote-weight (calculate-vote-weight voter (get domain proposal-data)))
    )
    ;; Check conditions
    (asserts! (>= voter-reputation (var-get min-reputation-to-vote)) err-insufficient-reputation)
    (asserts! (>= voter-reputation (get required-reputation proposal-data)) err-insufficient-reputation)
    (asserts! (is-proposal-active proposal-id) err-proposal-ended)
    (asserts! (is-none (map-get? proposal-votes {proposal-id: proposal-id, voter: voter})) err-already-voted)
    
    ;; Record the vote
    (map-set proposal-votes 
        {proposal-id: proposal-id, voter: voter}
        {vote: vote-for, reputation-weight: vote-weight, block-height: block-height}
    )
    
    ;; Update proposal vote counts
    (map-set proposals proposal-id 
        (merge proposal-data {
            votes-for: (if vote-for 
                (+ (get votes-for proposal-data) vote-weight)
                (get votes-for proposal-data)
            ),
            votes-against: (if vote-for
                (get votes-against proposal-data)
                (+ (get votes-against proposal-data) vote-weight)
            )
        })
    )
    
    ;; Update user voting history
    (let ((current-history (default-to {total-votes: u0, accurate-predictions: u0} 
                                    (map-get? user-voting-history voter))))
        (map-set user-voting-history voter 
            (merge current-history {total-votes: (+ (get total-votes current-history) u1)})
        )
    )
    
    (ok true)
    )
)

;; Finalize a proposal (can be called by anyone after end block)
(define-public (finalize-proposal (proposal-id uint))
    (let (
        (proposal-data (unwrap! (map-get? proposals proposal-id) err-not-found))
    )
    (asserts! (> block-height (get end-block proposal-data)) err-proposal-ended)
    (asserts! (is-eq (get status proposal-data) "active") (err u107))
    
    (let (
        (votes-for (get votes-for proposal-data))
        (votes-against (get votes-against proposal-data))
        (final-status (if (> votes-for votes-against) "passed" "rejected"))
    )
    (map-set proposals proposal-id (merge proposal-data {status: final-status}))
    (ok final-status)
    )
    )
)

;; Update user reputation (only contract owner for simplicity)
(define-public (update-reputation (user principal) (new-reputation uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set user-reputation user new-reputation)
        (ok true)
    )
)

;; Set domain weight for expertise calculation
(define-public (set-domain-weight (domain (string-ascii 50)) (weight uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set domain-weights domain weight)
        (ok true)
    )
)

;; Read-only functions

(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

(define-read-only (get-user-rep (user principal))
    (get-user-reputation user)
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
    (map-get? proposal-votes {proposal-id: proposal-id, voter: voter})
)

(define-read-only (get-proposal-count)
    (var-get proposal-counter)
)

(define-read-only (get-voting-history (user principal))
    (map-get? user-voting-history user)
)

(define-read-only (calculate-user-vote-weight (user principal) (domain (string-ascii 50)))
    (calculate-vote-weight user domain)
)

;; Initialize some default domain weights
(map-set domain-weights "technology" u150)
(map-set domain-weights "finance" u120)
(map-set domain-weights "governance" u100)
(map-set domain-weights "community" u80)
(map-set domain-weights "general" u100)