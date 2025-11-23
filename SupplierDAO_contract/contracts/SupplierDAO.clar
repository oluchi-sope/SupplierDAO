;; title: SupplierDAO
;; version: 1.0.0
;; summary: Vendor voting contract for supplier and contractor selection
;; description: Multi-criteria evaluation oracles and reputation-weighted decision mechanisms

;; traits
;;

;; token definitions
;;

;; constants
;;

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-VOTED (err u101))
(define-constant ERR-VOTING-CLOSED (err u102))
(define-constant ERR-VOTING-ACTIVE (err u103))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u104))
(define-constant ERR-INVALID-SCORE (err u105))
(define-constant ERR-SUPPLIER-NOT-FOUND (err u106))
(define-constant ERR-ALREADY-REGISTERED (err u107))
(define-constant ERR-INVALID-WEIGHT (err u108))
(define-constant ERR-NOT-ORACLE (err u109))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Voting parameters
(define-constant VOTING-PERIOD u1440) ;; blocks (~10 days at 10 min/block)
(define-constant MIN-SCORE u0)
(define-constant MAX-SCORE u100)
(define-constant REPUTATION-MULTIPLIER u100) ;; For precision in calculations

;; data vars
;;

;; Global proposal counter
(define-data-var proposal-nonce uint u0)

;; data maps
;;

;; Supplier registry with reputation scores
(define-map suppliers
    principal
    {
        name: (string-ascii 100),
        reputation: uint,
        total-votes-received: uint,
        proposals-won: uint,
        registered-at: uint
    }
)

;; Voter registry with voting power
(define-map voters
    principal
    {
        reputation: uint,
        total-votes-cast: uint,
        is-oracle: bool
    }
)

;; Proposal structure
(define-map proposals
    uint
    {
        title: (string-ascii 200),
        description: (string-ascii 500),
        created-by: principal,
        created-at: uint,
        end-block: uint,
        is-active: bool,
        total-votes: uint,
        winner: (optional principal)
    }
)

;; Supplier submissions for proposals
(define-map proposal-submissions
    { proposal-id: uint, supplier: principal }
    {
        submitted-at: uint,
        total-score: uint,
        vote-count: uint
    }
)

;; Individual votes with multi-criteria scores
(define-map votes
    { proposal-id: uint, voter: principal, supplier: principal }
    {
        quality-score: uint,
        price-score: uint,
        delivery-score: uint,
        reliability-score: uint,
        weighted-total: uint,
        voted-at: uint
    }
)

;; Evaluation criteria weights (can be customized per proposal)
(define-map proposal-weights
    uint
    {
        quality-weight: uint,
        price-weight: uint,
        delivery-weight: uint,
        reliability-weight: uint
    }
)

;; Oracle submissions for external data
(define-map oracle-evaluations
    { proposal-id: uint, oracle: principal, supplier: principal }
    {
        evaluation-data: (string-ascii 500),
        overall-score: uint,
        submitted-at: uint
    }
)

;; public functions
;;

;; Register a new supplier
(define-public (register-supplier (name (string-ascii 100)))
    (let
        (
            (caller tx-sender)
        )
        (asserts! (is-none (map-get? suppliers caller)) ERR-ALREADY-REGISTERED)
        (ok (map-set suppliers caller {
            name: name,
            reputation: u50, ;; Start with base reputation
            total-votes-received: u0,
            proposals-won: u0,
            registered-at: stacks-block-height
        }))
    )
)

;; Register a new voter
(define-public (register-voter)
    (let
        (
            (caller tx-sender)
        )
        (asserts! (is-none (map-get? voters caller)) ERR-ALREADY-REGISTERED)
        (ok (map-set voters caller {
            reputation: u10, ;; Start with base voting power
            total-votes-cast: u0,
            is-oracle: false
        }))
    )
)

;; Set oracle status (only contract owner)
(define-public (set-oracle-status (voter principal) (is-oracle bool))
    (let
        (
            (voter-data (unwrap! (map-get? voters voter) ERR-NOT-AUTHORIZED))
        )
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (ok (map-set voters voter
            (merge voter-data { is-oracle: is-oracle })
        ))
    )
)

;; Create a new proposal
(define-public (create-proposal
    (title (string-ascii 200))
    (description (string-ascii 500))
    (quality-weight uint)
    (price-weight uint)
    (delivery-weight uint)
    (reliability-weight uint)
)
    (let
        (
            (proposal-id (+ (var-get proposal-nonce) u1))
            (total-weight (+ (+ quality-weight price-weight) (+ delivery-weight reliability-weight)))
        )
        ;; Validate weights sum to 100
        (asserts! (is-eq total-weight u100) ERR-INVALID-WEIGHT)

        ;; Create proposal
        (map-set proposals proposal-id {
            title: title,
            description: description,
            created-by: tx-sender,
            created-at: stacks-block-height,
            end-block: (+ stacks-block-height VOTING-PERIOD),
            is-active: true,
            total-votes: u0,
            winner: none
        })

        ;; Set evaluation weights
        (map-set proposal-weights proposal-id {
            quality-weight: quality-weight,
            price-weight: price-weight,
            delivery-weight: delivery-weight,
            reliability-weight: reliability-weight
        })

        ;; Increment nonce
        (var-set proposal-nonce proposal-id)
        (ok proposal-id)
    )
)

;; Submit a supplier bid for a proposal
(define-public (submit-bid (proposal-id uint))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
            (supplier-data (unwrap! (map-get? suppliers tx-sender) ERR-SUPPLIER-NOT-FOUND))
        )
        (asserts! (get is-active proposal) ERR-VOTING-CLOSED)
        (asserts! (< stacks-block-height (get end-block proposal)) ERR-VOTING-CLOSED)

        (ok (map-set proposal-submissions
            { proposal-id: proposal-id, supplier: tx-sender }
            {
                submitted-at: stacks-block-height,
                total-score: u0,
                vote-count: u0
            }
        ))
    )
)

;; Cast a vote on a supplier submission
(define-public (vote-on-supplier
    (proposal-id uint)
    (supplier principal)
    (quality-score uint)
    (price-score uint)
    (delivery-score uint)
    (reliability-score uint)
)
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
            (voter-data (unwrap! (map-get? voters tx-sender) ERR-NOT-AUTHORIZED))
            (submission (unwrap! (map-get? proposal-submissions { proposal-id: proposal-id, supplier: supplier }) ERR-SUPPLIER-NOT-FOUND))
            (weights (unwrap! (map-get? proposal-weights proposal-id) ERR-PROPOSAL-NOT-FOUND))
            (supplier-data (unwrap! (map-get? suppliers supplier) ERR-SUPPLIER-NOT-FOUND))
        )
        ;; Validate voting conditions
        (asserts! (get is-active proposal) ERR-VOTING-CLOSED)
        (asserts! (< stacks-block-height (get end-block proposal)) ERR-VOTING-CLOSED)
        (asserts! (is-none (map-get? votes { proposal-id: proposal-id, voter: tx-sender, supplier: supplier })) ERR-ALREADY-VOTED)

        ;; Validate scores
        (asserts! (and (>= quality-score MIN-SCORE) (<= quality-score MAX-SCORE)) ERR-INVALID-SCORE)
        (asserts! (and (>= price-score MIN-SCORE) (<= price-score MAX-SCORE)) ERR-INVALID-SCORE)
        (asserts! (and (>= delivery-score MIN-SCORE) (<= delivery-score MAX-SCORE)) ERR-INVALID-SCORE)
        (asserts! (and (>= reliability-score MIN-SCORE) (<= reliability-score MAX-SCORE)) ERR-INVALID-SCORE)

        ;; Calculate weighted score
        (let
            (
                (weighted-total (calculate-weighted-score
                    quality-score price-score delivery-score reliability-score
                    (get quality-weight weights)
                    (get price-weight weights)
                    (get delivery-weight weights)
                    (get reliability-weight weights)
                    (get reputation voter-data)
                ))
            )
            ;; Record vote
            (map-set votes
                { proposal-id: proposal-id, voter: tx-sender, supplier: supplier }
                {
                    quality-score: quality-score,
                    price-score: price-score,
                    delivery-score: delivery-score,
                    reliability-score: reliability-score,
                    weighted-total: weighted-total,
                    voted-at: stacks-block-height
                }
            )

            ;; Update submission totals
            (map-set proposal-submissions
                { proposal-id: proposal-id, supplier: supplier }
                {
                    submitted-at: (get submitted-at submission),
                    total-score: (+ (get total-score submission) weighted-total),
                    vote-count: (+ (get vote-count submission) u1)
                }
            )

            ;; Update voter stats
            (map-set voters tx-sender
                (merge voter-data { total-votes-cast: (+ (get total-votes-cast voter-data) u1) })
            )

            ;; Update supplier stats
            (map-set suppliers supplier
                (merge supplier-data { total-votes-received: (+ (get total-votes-received supplier-data) u1) })
            )

            (ok weighted-total)
        )
    )
)

;; Submit oracle evaluation
(define-public (submit-oracle-evaluation
    (proposal-id uint)
    (supplier principal)
    (evaluation-data (string-ascii 500))
    (overall-score uint)
)
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
            (voter-data (unwrap! (map-get? voters tx-sender) ERR-NOT-AUTHORIZED))
        )
        (asserts! (get is-oracle voter-data) ERR-NOT-ORACLE)
        (asserts! (get is-active proposal) ERR-VOTING-CLOSED)
        (asserts! (and (>= overall-score MIN-SCORE) (<= overall-score MAX-SCORE)) ERR-INVALID-SCORE)

        (ok (map-set oracle-evaluations
            { proposal-id: proposal-id, oracle: tx-sender, supplier: supplier }
            {
                evaluation-data: evaluation-data,
                overall-score: overall-score,
                submitted-at: stacks-block-height
            }
        ))
    )
)

;; Close voting and determine winner
(define-public (finalize-proposal (proposal-id uint))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
        )
        (asserts! (get is-active proposal) ERR-VOTING-CLOSED)
        (asserts! (>= stacks-block-height (get end-block proposal)) ERR-VOTING-ACTIVE)

        ;; Mark proposal as closed
        (map-set proposals proposal-id
            (merge proposal { is-active: false })
        )

        (ok true)
    )
)

;; Update supplier reputation after proposal completion (only contract owner)
(define-public (update-supplier-reputation (supplier principal) (new-reputation uint))
    (let
        (
            (supplier-data (unwrap! (map-get? suppliers supplier) ERR-SUPPLIER-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (ok (map-set suppliers supplier
            (merge supplier-data { reputation: new-reputation })
        ))
    )
)

;; read only functions
;;

;; Get supplier details
(define-read-only (get-supplier (supplier principal))
    (ok (map-get? suppliers supplier))
)

;; Get voter details
(define-read-only (get-voter (voter principal))
    (ok (map-get? voters voter))
)

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
    (ok (map-get? proposals proposal-id))
)

;; Get proposal weights
(define-read-only (get-proposal-weights (proposal-id uint))
    (ok (map-get? proposal-weights proposal-id))
)

;; Get submission details
(define-read-only (get-submission (proposal-id uint) (supplier principal))
    (ok (map-get? proposal-submissions { proposal-id: proposal-id, supplier: supplier }))
)

;; Get vote details
(define-read-only (get-vote (proposal-id uint) (voter principal) (supplier principal))
    (ok (map-get? votes { proposal-id: proposal-id, voter: voter, supplier: supplier }))
)

;; Get oracle evaluation
(define-read-only (get-oracle-evaluation (proposal-id uint) (oracle principal) (supplier principal))
    (ok (map-get? oracle-evaluations { proposal-id: proposal-id, oracle: oracle, supplier: supplier }))
)

;; Get current proposal count
(define-read-only (get-proposal-count)
    (ok (var-get proposal-nonce))
)

;; Calculate average score for a submission
(define-read-only (get-average-score (proposal-id uint) (supplier principal))
    (let
        (
            (submission (map-get? proposal-submissions { proposal-id: proposal-id, supplier: supplier }))
        )
        (match submission
            sub-data
                (if (> (get vote-count sub-data) u0)
                    (ok (/ (get total-score sub-data) (get vote-count sub-data)))
                    (ok u0)
                )
            (ok u0)
        )
    )
)

;; Check if proposal is active
(define-read-only (is-proposal-active (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal (ok (and (get is-active proposal) (< stacks-block-height (get end-block proposal))))
        (ok false)
    )
)

;; private functions
;;

;; Calculate weighted score with reputation multiplier
(define-private (calculate-weighted-score
    (quality uint)
    (price uint)
    (delivery uint)
    (reliability uint)
    (quality-weight uint)
    (price-weight uint)
    (delivery-weight uint)
    (reliability-weight uint)
    (voter-reputation uint)
)
    (let
        (
            (base-score (+
                (+ (* quality quality-weight) (* price price-weight))
                (+ (* delivery delivery-weight) (* reliability reliability-weight))
            ))
            ;; Apply reputation multiplier (reputation/100 * base-score)
            (reputation-adjusted (/ (* base-score voter-reputation) REPUTATION-MULTIPLIER))
        )
        reputation-adjusted
    )
)
