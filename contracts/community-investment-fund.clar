;; Community Investment Fund Contract
;; Manages community investment pool and democratic project funding allocation

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-already-voted (err u105))

;; Project status
(define-constant status-proposed u1)
(define-constant status-approved u2)
(define-constant status-funded u3)
(define-constant status-active u4)
(define-constant status-completed u5)

;; Data Variables
(define-data-var project-nonce uint u0)
(define-data-var member-nonce uint u0)
(define-data-var total-pool uint u0)
(define-data-var allocated-funds uint u0)

;; Data Maps

;; Investment projects
(define-map investment-projects
    uint
    {
        proposer: principal,
        title: (string-ascii 100),
        description: (string-ascii 400),
        funding-goal: uint,
        funds-raised: uint,
        impact-category: (string-ascii 50),
        status: uint,
        votes-for: uint,
        votes-against: uint,
        created-at: uint
    }
)

;; Project votes
(define-map project-votes
    { project-id: uint, voter: principal }
    { vote: bool, voted-at: uint, investment-amount: uint }
)

;; Community members
(define-map community-members
    uint
    {
        wallet: principal,
        invested-amount: uint,
        projects-supported: uint,
        joined-at: uint,
        verified: bool
    }
)

;; Member investments
(define-map member-investments
    { member-id: uint, project-id: uint }
    { amount: uint, invested-at: uint }
)

;; Impact tracking
(define-map project-impact
    uint
    {
        jobs-created: uint,
        people-served: uint,
        revenue-generated: uint,
        sustainability-score: uint,
        last-updated: uint
    }
)

;; Wealth building programs
(define-map wealth-programs
    uint
    {
        coordinator: principal,
        program-type: (string-ascii 50),
        participants: uint,
        funds-allocated: uint,
        active: bool
    }
)

;; Financial literacy sessions
(define-map literacy-sessions
    uint
    {
        educator: principal,
        topic: (string-ascii 100),
        scheduled-at: uint,
        attendees: uint
    }
)

;; Read-only functions

(define-read-only (get-project (project-id uint))
    (map-get? investment-projects project-id)
)

(define-read-only (get-vote (project-id uint) (voter principal))
    (map-get? project-votes { project-id: project-id, voter: voter })
)

(define-read-only (get-member (member-id uint))
    (map-get? community-members member-id)
)

(define-read-only (get-investment (member-id uint) (project-id uint))
    (map-get? member-investments { member-id: member-id, project-id: project-id })
)

(define-read-only (get-impact (project-id uint))
    (map-get? project-impact project-id)
)

(define-read-only (get-total-pool)
    (var-get total-pool)
)

(define-read-only (get-available-funds)
    (- (var-get total-pool) (var-get allocated-funds))
)

;; Public functions

;; Join as community member
(define-public (join-community)
    (let
        ((member-id (+ (var-get member-nonce) u1)))
        (map-set community-members member-id
            {
                wallet: tx-sender,
                invested-amount: u0,
                projects-supported: u0,
                joined-at: stacks-block-height,
                verified: false
            }
        )
        (var-set member-nonce member-id)
        (ok member-id)
    )
)

;; Contribute to investment pool
(define-public (contribute-to-pool (member-id uint) (amount uint))
    (let
        ((member (unwrap! (map-get? community-members member-id) err-not-found)))
        (asserts! (is-eq tx-sender (get wallet member)) err-unauthorized)
        (asserts! (> amount u0) err-invalid-amount)
        (map-set community-members member-id
            (merge member { invested-amount: (+ (get invested-amount member) amount) })
        )
        (var-set total-pool (+ (var-get total-pool) amount))
        (ok true)
    )
)

;; Propose investment project
(define-public (propose-project (title (string-ascii 100)) (description (string-ascii 400))
                                (funding-goal uint) (impact-category (string-ascii 50)))
    (let
        ((project-id (+ (var-get project-nonce) u1)))
        (asserts! (> funding-goal u0) err-invalid-amount)
        (map-set investment-projects project-id
            {
                proposer: tx-sender,
                title: title,
                description: description,
                funding-goal: funding-goal,
                funds-raised: u0,
                impact-category: impact-category,
                status: status-proposed,
                votes-for: u0,
                votes-against: u0,
                created-at: stacks-block-height
            }
        )
        (var-set project-nonce project-id)
        (ok project-id)
    )
)

;; Vote on project
(define-public (vote-on-project (project-id uint) (member-id uint) (vote-for bool) (investment-amount uint))
    (let
        (
            (project (unwrap! (map-get? investment-projects project-id) err-not-found))
            (member (unwrap! (map-get? community-members member-id) err-not-found))
            (existing-vote (map-get? project-votes { project-id: project-id, voter: tx-sender }))
        )
        (asserts! (is-eq tx-sender (get wallet member)) err-unauthorized)
        (asserts! (is-none existing-vote) err-already-voted)
        (asserts! (is-eq (get status project) status-proposed) err-unauthorized)
        (map-set project-votes { project-id: project-id, voter: tx-sender }
            { vote: vote-for, voted-at: stacks-block-height, investment-amount: investment-amount }
        )
        (if vote-for
            (map-set investment-projects project-id
                (merge project { votes-for: (+ (get votes-for project) u1) }))
            (map-set investment-projects project-id
                (merge project { votes-against: (+ (get votes-against project) u1) }))
        )
        (ok true)
    )
)

;; Approve project (owner only)
(define-public (approve-project (project-id uint))
    (let
        ((project (unwrap! (map-get? investment-projects project-id) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-eq (get status project) status-proposed) err-unauthorized)
        (map-set investment-projects project-id
            (merge project { status: status-approved })
        )
        (ok true)
    )
)

;; Fund project
(define-public (fund-project (project-id uint) (member-id uint) (amount uint))
    (let
        (
            (project (unwrap! (map-get? investment-projects project-id) err-not-found))
            (member (unwrap! (map-get? community-members member-id) err-not-found))
            (available (get-available-funds))
        )
        (asserts! (is-eq tx-sender (get wallet member)) err-unauthorized)
        (asserts! (is-eq (get status project) status-approved) err-unauthorized)
        (asserts! (>= available amount) err-insufficient-funds)
        (asserts! (> amount u0) err-invalid-amount)
        (map-set member-investments { member-id: member-id, project-id: project-id }
            { amount: amount, invested-at: stacks-block-height }
        )
        (map-set investment-projects project-id
            (merge project { 
                funds-raised: (+ (get funds-raised project) amount),
                status: (if (>= (+ (get funds-raised project) amount) (get funding-goal project))
                           status-funded
                           status-approved)
            })
        )
        (map-set community-members member-id
            (merge member { projects-supported: (+ (get projects-supported member) u1) })
        )
        (var-set allocated-funds (+ (var-get allocated-funds) amount))
        (ok true)
    )
)

;; Activate project
(define-public (activate-project (project-id uint))
    (let
        ((project (unwrap! (map-get? investment-projects project-id) err-not-found)))
        (asserts! (is-eq tx-sender (get proposer project)) err-unauthorized)
        (asserts! (is-eq (get status project) status-funded) err-unauthorized)
        (map-set investment-projects project-id
            (merge project { status: status-active })
        )
        (ok true)
    )
)

;; Update project impact
(define-public (update-impact (project-id uint) (jobs-created uint) (people-served uint)
                              (revenue-generated uint) (sustainability-score uint))
    (let
        (
            (project (unwrap! (map-get? investment-projects project-id) err-not-found))
            (existing (map-get? project-impact project-id))
        )
        (asserts! (is-eq tx-sender (get proposer project)) err-unauthorized)
        (match existing
            impact
            (map-set project-impact project-id
                {
                    jobs-created: (+ (get jobs-created impact) jobs-created),
                    people-served: (+ (get people-served impact) people-served),
                    revenue-generated: (+ (get revenue-generated impact) revenue-generated),
                    sustainability-score: sustainability-score,
                    last-updated: stacks-block-height
                }
            )
            (map-set project-impact project-id
                {
                    jobs-created: jobs-created,
                    people-served: people-served,
                    revenue-generated: revenue-generated,
                    sustainability-score: sustainability-score,
                    last-updated: stacks-block-height
                }
            )
        )
        (ok true)
    )
)

;; Complete project
(define-public (complete-project (project-id uint))
    (let
        ((project (unwrap! (map-get? investment-projects project-id) err-not-found)))
        (asserts! (is-eq tx-sender (get proposer project)) err-unauthorized)
        (asserts! (is-eq (get status project) status-active) err-unauthorized)
        (map-set investment-projects project-id
            (merge project { status: status-completed })
        )
        (ok true)
    )
)

;; Create wealth building program
(define-public (create-wealth-program (program-type (string-ascii 50)) (funds-allocated uint))
    (let
        ((program-id (+ (var-get project-nonce) u1)))
        (asserts! (>= (get-available-funds) funds-allocated) err-insufficient-funds)
        (map-set wealth-programs program-id
            {
                coordinator: tx-sender,
                program-type: program-type,
                participants: u0,
                funds-allocated: funds-allocated,
                active: true
            }
        )
        (var-set allocated-funds (+ (var-get allocated-funds) funds-allocated))
        (ok program-id)
    )
)

;; Create literacy session
(define-public (create-literacy-session (topic (string-ascii 100)) (scheduled-at uint))
    (let
        ((session-id (+ (var-get project-nonce) u1)))
        (map-set literacy-sessions session-id
            {
                educator: tx-sender,
                topic: topic,
                scheduled-at: scheduled-at,
                attendees: u0
            }
        )
        (ok session-id)
    )
)

;; Verify member (owner only)
(define-public (verify-member (member-id uint))
    (let
        ((member (unwrap! (map-get? community-members member-id) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set community-members member-id (merge member { verified: true }))
        (ok true)
    )
)
