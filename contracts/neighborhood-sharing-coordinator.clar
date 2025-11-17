;; Neighborhood Sharing Coordinator
;; Platform for resource sharing, skill exchange, and mutual aid

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_DATA (err u102))
(define-constant ERR_ALREADY_EXISTS (err u103))
(define-constant ERR_UNAVAILABLE (err u104))

;; Data Variables
(define-data-var total-resources uint u0)
(define-data-var total-members uint u0)
(define-data-var total-exchanges uint u0)
(define-data-var next-service-id uint u1)

;; Data Maps
(define-map shared-resources uint {
    title: (string-ascii 100),
    description: (string-ascii 300),
    owner: principal,
    category: (string-ascii 50),
    available: bool,
    listed-at: uint,
    times-shared: uint
})

(define-map community-members principal {
    name: (string-ascii 50),
    joined-at: uint,
    resources-shared: uint,
    resources-borrowed: uint,
    skills-offered: (string-ascii 200),
    reputation-score: uint,
    active: bool
})

(define-map skill-offerings uint {
    skill-name: (string-ascii 100),
    provider: principal,
    description: (string-ascii 300),
    availability: (string-ascii 50),
    hourly-rate: uint,
    active: bool
})

(define-map resource-borrowing {resource-id: uint, borrower: principal} {
    borrowed-at: uint,
    return-by: uint,
    returned: bool,
    returned-at: (optional uint)
})

(define-map mutual-aid-requests uint {
    requester: principal,
    request-type: (string-ascii 50),
    description: (string-ascii 300),
    urgency: uint,
    created-at: uint,
    fulfilled: bool,
    responder: (optional principal)
})

(define-map service-exchanges uint {
    provider: principal,
    receiver: principal,
    service-type: (string-ascii 100),
    completed: bool,
    completed-at: (optional uint)
})

;; Read-only functions
(define-read-only (get-resource (resource-id uint))
    (map-get? shared-resources resource-id)
)

(define-read-only (get-member (member principal))
    (map-get? community-members member)
)

(define-read-only (get-skill-offering (skill-id uint))
    (map-get? skill-offerings skill-id)
)

(define-read-only (get-borrowing-record (resource-id uint) (borrower principal))
    (map-get? resource-borrowing {resource-id: resource-id, borrower: borrower})
)

(define-read-only (get-aid-request (request-id uint))
    (map-get? mutual-aid-requests request-id)
)

(define-read-only (get-total-resources)
    (var-get total-resources)
)

(define-read-only (get-total-members)
    (var-get total-members)
)

;; Public functions

;; Register as community member
(define-public (register-member (name (string-ascii 50)) (skills (string-ascii 200)))
    (begin
        (asserts! (is-none (map-get? community-members tx-sender)) ERR_ALREADY_EXISTS)
        (map-set community-members tx-sender {
            name: name,
            joined-at: stacks-block-height,
            resources-shared: u0,
            resources-borrowed: u0,
            skills-offered: skills,
            reputation-score: u50,
            active: true
        })
        (var-set total-members (+ (var-get total-members) u1))
        (ok true)
    )
)

;; List resource for sharing
(define-public (list-resource
    (title (string-ascii 100))
    (description (string-ascii 300))
    (category (string-ascii 50)))
    (let ((resource-id (+ (var-get total-resources) u1)))
        (map-set shared-resources resource-id {
            title: title,
            description: description,
            owner: tx-sender,
            category: category,
            available: true,
            listed-at: stacks-block-height,
            times-shared: u0
        })
        (var-set total-resources resource-id)
        (ok resource-id)
    )
)

;; Borrow resource
(define-public (borrow-resource (resource-id uint) (return-by uint))
    (let ((resource (unwrap! (map-get? shared-resources resource-id) ERR_NOT_FOUND)))
        (asserts! (get available resource) ERR_UNAVAILABLE)
        (asserts! (not (is-eq tx-sender (get owner resource))) ERR_UNAUTHORIZED)
        
        (map-set resource-borrowing {resource-id: resource-id, borrower: tx-sender} {
            borrowed-at: stacks-block-height,
            return-by: return-by,
            returned: false,
            returned-at: none
        })
        
        (map-set shared-resources resource-id (merge resource {
            available: false,
            times-shared: (+ (get times-shared resource) u1)
        }))
        (ok true)
    )
)

;; Return borrowed resource
(define-public (return-resource (resource-id uint))
    (let (
        (resource (unwrap! (map-get? shared-resources resource-id) ERR_NOT_FOUND))
        (borrowing (unwrap! (map-get? resource-borrowing {resource-id: resource-id, borrower: tx-sender}) ERR_NOT_FOUND))
    )
        (asserts! (not (get returned borrowing)) ERR_INVALID_DATA)
        
        (map-set resource-borrowing {resource-id: resource-id, borrower: tx-sender} (merge borrowing {
            returned: true,
            returned-at: (some stacks-block-height)
        }))
        
        (map-set shared-resources resource-id (merge resource {
            available: true
        }))
        (ok true)
    )
)

;; Offer skill
(define-public (offer-skill
    (skill-name (string-ascii 100))
    (description (string-ascii 300))
    (availability (string-ascii 50))
    (hourly-rate uint))
    (begin
        (let ((skill-id (var-get next-service-id)))
            (map-set skill-offerings skill-id {
                skill-name: skill-name,
                provider: tx-sender,
                description: description,
                availability: availability,
                hourly-rate: hourly-rate,
                active: true
            })
            (var-set next-service-id (+ skill-id u1))
            (ok skill-id)
        )
    )
)

;; Request mutual aid
(define-public (request-aid
    (request-type (string-ascii 50))
    (description (string-ascii 300))
    (urgency uint))
    (begin
        (asserts! (<= urgency u10) ERR_INVALID_DATA)
        (let ((request-id (var-get next-service-id)))
            (map-set mutual-aid-requests request-id {
                requester: tx-sender,
                request-type: request-type,
                description: description,
                urgency: urgency,
                created-at: stacks-block-height,
                fulfilled: false,
                responder: none
            })
            (var-set next-service-id (+ request-id u1))
            (ok request-id)
        )
    )
)

;; Respond to aid request
(define-public (respond-to-aid (request-id uint))
    (let ((request (unwrap! (map-get? mutual-aid-requests request-id) ERR_NOT_FOUND)))
        (asserts! (not (get fulfilled request)) ERR_INVALID_DATA)
        
        (map-set mutual-aid-requests request-id (merge request {
            fulfilled: true,
            responder: (some tx-sender)
        }))
        (ok true)
    )
)

;; Record service exchange
(define-public (record-exchange (receiver principal) (service-type (string-ascii 100)))
    (begin
        (let ((exchange-id (var-get total-exchanges)))
            (map-set service-exchanges exchange-id {
                provider: tx-sender,
                receiver: receiver,
                service-type: service-type,
                completed: true,
                completed-at: (some stacks-block-height)
            })
            (var-set total-exchanges (+ exchange-id u1))
            (ok exchange-id)
        )
    )
)

;; Update member reputation
(define-public (update-reputation (member principal) (score-change int))
    (let ((member-data (unwrap! (map-get? community-members member) ERR_NOT_FOUND)))
        (let ((new-score (if (> score-change 0)
            (+ (get reputation-score member-data) (to-uint score-change))
            (if (>= (get reputation-score member-data) (to-uint (* score-change -1)))
                (- (get reputation-score member-data) (to-uint (* score-change -1)))
                u0
            )
        )))
            (map-set community-members member (merge member-data {
                reputation-score: new-score
            }))
            (ok true)
        )
    )
)

;; Toggle resource availability
(define-public (toggle-resource-availability (resource-id uint))
    (let ((resource (unwrap! (map-get? shared-resources resource-id) ERR_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get owner resource)) ERR_UNAUTHORIZED)
        
        (map-set shared-resources resource-id (merge resource {
            available: (not (get available resource))
        }))
        (ok true)
    )
)
