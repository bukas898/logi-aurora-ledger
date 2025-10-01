;; FluxRise - Reputation-Weighted DAO Governance Platform
;; A dynamic governance system with expertise-based voting

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-params (err u104))
(define-constant err-proposal-closed (err u105))
(define-constant err-already-voted (err u106))
(define-constant err-insufficient-reputation (err u107))

;; Data Variables
(define-data-var proposal-counter uint u0)
(define-data-var min-reputation-to-propose uint u100)
(define-data-var min-reputation-to-vote uint u10)

;; Data Maps
(define-map members 
    principal 
    {
        reputation: uint,
        total-votes: uint,
        correct-predictions: uint,
        domain-expertise: (string-ascii 64),
        joined-at: uint
    }
)

(define-map proposals
    uint
    {
        proposer: principal,
        title: (string-ascii 256),
        description: (string-ascii 1024),
        domain: (string-ascii 64),
        votes-for: uint,
        votes-against: uint,
        weighted-votes-for: uint,
        weighted-votes-against: uint,
        start-block: uint,
        end-block: uint,
        executed: bool,
        status: (string-ascii 20)
    }
)

(define-map votes
    {proposal-id: uint, voter: principal}
    {
        vote-type: bool,
        weight: uint,
        block-height: uint
    }
)

(define-map delegations
    principal
    {
        delegate-to: principal,
        active: bool,
        domain: (string-ascii 64)
    }
)

(define-map domain-experts
    (string-ascii 64)
    (list 20 principal)
)

;; Public Functions

;; Register as a DAO member
(define-public (register-member (domain (string-ascii 64)))
    (let
        (
            (caller tx-sender)
        )
        (asserts! (is-none (map-get? members caller)) err-already-exists)
        (ok (map-set members caller {
            reputation: u50,
            total-votes: u0,
            correct-predictions: u0,
            domain-expertise: domain,
            joined-at: block-height
        }))
    )
)

;; Create a new proposal
(define-public (create-proposal 
    (title (string-ascii 256))
    (description (string-ascii 1024))
    (domain (string-ascii 64))
    (voting-period uint))
    (let
        (
            (caller tx-sender)
            (member-data (unwrap! (map-get? members caller) err-not-found))
            (new-proposal-id (+ (var-get proposal-counter) u1))
        )
        (asserts! (>= (get reputation member-data) (var-get min-reputation-to-propose)) err-insufficient-reputation)
        (asserts! (> voting-period u0) err-invalid-params)
        
        (map-set proposals new-proposal-id {
            proposer: caller,
            title: title,
            description: description,
            domain: domain,
            votes-for: u0,
            votes-against: u0,
            weighted-votes-for: u0,
            weighted-votes-against: u0,
            start-block: block-height,
            end-block: (+ block-height voting-period),
            executed: false,
            status: "active"
        })
        
        (var-set proposal-counter new-proposal-id)
        (ok new-proposal-id)
    )
)

;; Cast a vote on a proposal
(define-public (cast-vote (proposal-id uint) (vote-for bool))
    (let
        (
            (caller tx-sender)
            (member-data (unwrap! (map-get? members caller) err-not-found))
            (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
            (vote-weight (calculate-vote-weight (get reputation member-data) (get domain-expertise member-data) (get domain proposal)))
        )
        (asserts! (>= (get reputation member-data) (var-get min-reputation-to-vote)) err-insufficient-reputation)
        (asserts! (< block-height (get end-block proposal)) err-proposal-closed)
        (asserts! (is-none (map-get? votes {proposal-id: proposal-id, voter: caller})) err-already-voted)
        
        ;; Record vote
        (map-set votes {proposal-id: proposal-id, voter: caller} {
            vote-type: vote-for,
            weight: vote-weight,
            block-height: block-height
        })
        
        ;; Update proposal vote counts
        (if vote-for
            (map-set proposals proposal-id (merge proposal {
                votes-for: (+ (get votes-for proposal) u1),
                weighted-votes-for: (+ (get weighted-votes-for proposal) vote-weight)
            }))
            (map-set proposals proposal-id (merge proposal {
                votes-against: (+ (get votes-against proposal) u1),
                weighted-votes-against: (+ (get weighted-votes-against proposal) vote-weight)
            }))
        )
        
        ;; Update member stats
        (map-set members caller (merge member-data {
            total-votes: (+ (get total-votes member-data) u1)
        }))
        
        (ok true)
    )
)

;; Delegate voting power to another member
(define-public (delegate-votes (delegate-to principal) (domain (string-ascii 64)))
    (let
        (
            (caller tx-sender)
        )
        (asserts! (is-some (map-get? members caller)) err-not-found)
        (asserts! (is-some (map-get? members delegate-to)) err-not-found)
        (asserts! (not (is-eq caller delegate-to)) err-invalid-params)
        
        (ok (map-set delegations caller {
            delegate-to: delegate-to,
            active: true,
            domain: domain
        }))
    )
)

;; Revoke delegation
(define-public (revoke-delegation)
    (let
        (
            (caller tx-sender)
            (delegation (unwrap! (map-get? delegations caller) err-not-found))
        )
        (ok (map-set delegations caller (merge delegation {
            active: false
        })))
    )
)

;; Update member reputation (owner only - in practice would be automated)
(define-public (update-reputation (member principal) (new-reputation uint))
    (let
        (
            (member-data (unwrap! (map-get? members member) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (ok (map-set members member (merge member-data {
            reputation: new-reputation
        })))
    )
)

;; Close and finalize a proposal
(define-public (finalize-proposal (proposal-id uint))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
        )
        (asserts! (>= block-height (get end-block proposal)) err-invalid-params)
        (asserts! (not (get executed proposal)) err-invalid-params)
        
        (let
            (
                (passed (> (get weighted-votes-for proposal) (get weighted-votes-against proposal)))
                (new-status (if passed "passed" "rejected"))
            )
            (ok (map-set proposals proposal-id (merge proposal {
                executed: true,
                status: new-status
            })))
        )
    )
)

;; Read-only functions

(define-read-only (get-member (member principal))
    (map-get? members member)
)

(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
    (map-get? votes {proposal-id: proposal-id, voter: voter})
)

(define-read-only (get-delegation (delegator principal))
    (map-get? delegations delegator)
)

(define-read-only (get-proposal-count)
    (ok (var-get proposal-counter))
)

;; Private functions

(define-private (calculate-vote-weight (reputation uint) (member-domain (string-ascii 64)) (proposal-domain (string-ascii 64)))
    (if (is-eq member-domain proposal-domain)
        ;; Domain expert gets 1.5x weight
        (+ reputation (/ reputation u2))
        ;; Standard weight
        reputation
    )
)

;; Initialize contract
(begin
    (map-set members contract-owner {
        reputation: u1000,
        total-votes: u0,
        correct-predictions: u0,
        domain-expertise: "governance",
        joined-at: block-height
    })
)