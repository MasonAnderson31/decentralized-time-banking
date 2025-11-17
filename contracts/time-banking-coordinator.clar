;; Time Banking Coordinator
;; Manages hour-for-hour service exchange and time credit tracking

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-insufficient-credits (err u105))

(define-data-var platform-active bool true)
(define-data-var total-members uint u0)
(define-data-var total-transactions uint u0)

(define-map members principal {
    name: (string-ascii 100),
    skills: (string-ascii 200),
    time-credits: int,
    services-offered: uint,
    services-received: uint,
    active: bool,
    joined-at: uint
})

(define-map service-listings uint {
    provider: principal,
    service-type: (string-ascii 100),
    description: (string-ascii 300),
    hours-estimated: uint,
    available: bool,
    posted-at: uint
})

(define-map transactions uint {
    provider: principal,
    recipient: principal,
    service-type: (string-ascii 100),
    hours: uint,
    completed-at: uint,
    rating: uint
})

(define-map skill-matches { member: principal, skill: (string-ascii 100) } {
    proficiency: uint,
    verified: bool
})

(define-read-only (get-member (member principal))
    (ok (map-get? members member))
)

(define-read-only (get-service-listing (listing-id uint))
    (ok (map-get? service-listings listing-id))
)

(define-read-only (get-transaction (tx-id uint))
    (ok (map-get? transactions tx-id))
)

(define-read-only (get-platform-stats)
    (ok {
        active: (var-get platform-active),
        total-members: (var-get total-members),
        total-transactions: (var-get total-transactions)
    })
)

(define-public (register-member (name (string-ascii 100)) (skills (string-ascii 200)))
    (begin
        (asserts! (var-get platform-active) err-invalid-input)
        (asserts! (is-none (map-get? members tx-sender)) err-already-exists)
        (map-set members tx-sender {
            name: name,
            skills: skills,
            time-credits: 0,
            services-offered: u0,
            services-received: u0,
            active: true,
            joined-at: stacks-block-height
        })
        (var-set total-members (+ (var-get total-members) u1))
        (ok true)
    )
)

(define-public (post-service (service-type (string-ascii 100)) (description (string-ascii 300)) (hours-estimated uint))
    (let ((listing-id (+ (var-get total-transactions) u1)))
        (asserts! (is-some (map-get? members tx-sender)) err-not-found)
        (asserts! (> hours-estimated u0) err-invalid-input)
        (map-set service-listings listing-id {
            provider: tx-sender,
            service-type: service-type,
            description: description,
            hours-estimated: hours-estimated,
            available: true,
            posted-at: stacks-block-height
        })
        (ok listing-id)
    )
)

(define-public (complete-service-exchange (provider principal) (service-type (string-ascii 100)) (hours uint))
    (let (
        (tx-id (+ (var-get total-transactions) u1))
        (provider-data (unwrap! (map-get? members provider) err-not-found))
        (recipient-data (unwrap! (map-get? members tx-sender) err-not-found))
    )
        (asserts! (> hours u0) err-invalid-input)
        (map-set members provider
            (merge provider-data {
                time-credits: (+ (get time-credits provider-data) (to-int hours)),
                services-offered: (+ (get services-offered provider-data) u1)
            })
        )
        (map-set members tx-sender
            (merge recipient-data {
                time-credits: (- (get time-credits recipient-data) (to-int hours)),
                services-received: (+ (get services-received recipient-data) u1)
            })
        )
        (map-set transactions tx-id {
            provider: provider,
            recipient: tx-sender,
            service-type: service-type,
            hours: hours,
            completed-at: stacks-block-height,
            rating: u0
        })
        (var-set total-transactions tx-id)
        (ok tx-id)
    )
)

(define-public (rate-transaction (tx-id uint) (rating uint))
    (let ((tx-data (unwrap! (map-get? transactions tx-id) err-not-found)))
        (asserts! (is-eq tx-sender (get recipient tx-data)) err-unauthorized)
        (asserts! (<= rating u5) err-invalid-input)
        (map-set transactions tx-id (merge tx-data { rating: rating }))
        (ok true)
    )
)

(define-public (add-skill-match (member principal) (skill (string-ascii 100)) (proficiency uint))
    (begin
        (asserts! (is-some (map-get? members member)) err-not-found)
        (asserts! (<= proficiency u5) err-invalid-input)
        (map-set skill-matches { member: member, skill: skill } {
            proficiency: proficiency,
            verified: false
        })
        (ok true)
    )
)

(define-public (adjust-credits (member principal) (amount int))
    (let ((member-data (unwrap! (map-get? members member) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set members member
            (merge member-data { time-credits: (+ (get time-credits member-data) amount) })
        )
        (ok true)
    )
)

(define-public (toggle-platform)
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set platform-active (not (var-get platform-active)))
        (ok (var-get platform-active))
    )
)
