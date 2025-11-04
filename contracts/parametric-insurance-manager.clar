;; Parametric Insurance Manager
;; Automatic payouts based on verified weather parameters

;; Error constants
(define-constant ERR-UNAUTHORIZED (err u4000))
(define-constant ERR-NOT-FOUND (err u4001))
(define-constant ERR-INVALID-INPUT (err u4002))
(define-constant ERR-ALREADY-TRIGGERED (err u4003))
(define-constant ERR-NOT-ACTIVE (err u4004))
(define-constant ERR-INSUFFICIENT-FUNDS (err u4005))
(define-constant ERR-TRIGGER-NOT-MET (err u4006))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Data maps
(define-map policies
    { policy-id: uint }
    {
        policyholder: principal,
        location: (string-ascii 100),
        disaster-type: (string-ascii 30),
        trigger-parameter: uint,
        payout-amount: uint,
        premium: uint,
        start-block: uint,
        end-block: uint,
        active: bool,
        triggered: bool
    }
)

(define-map weather-data
    { location: (string-ascii 100), timestamp: uint }
    {
        parameter-type: (string-ascii 30),
        parameter-value: uint,
        verified: bool,
        oracle: principal
    }
)

(define-map claims
    { claim-id: uint }
    {
        policy-id: uint,
        trigger-value: uint,
        payout-amount: uint,
        claim-block: uint,
        processed: bool,
        approved: bool
    }
)

(define-map policy-balances
    { policy-id: uint }
    { balance: uint }
)

;; Counters
(define-data-var policy-counter uint u0)
(define-data-var claim-counter uint u0)

;; Helper functions
(define-private (is-valid-disaster-type (disaster-type (string-ascii 30)))
    (or 
        (is-eq disaster-type "flood")
        (or (is-eq disaster-type "hurricane")
            (or (is-eq disaster-type "earthquake")
                (is-eq disaster-type "drought")
            )
        )
    )
)

;; Public functions

;; Create insurance policy
(define-public (create-policy (location (string-ascii 100)) (disaster-type (string-ascii 30)) (trigger-param uint) (payout uint) (premium uint) (duration uint))
    (let ((policy-id (+ (var-get policy-counter) u1)))
        (asserts! (> (len location) u0) ERR-INVALID-INPUT)
        (asserts! (is-valid-disaster-type disaster-type) ERR-INVALID-INPUT)
        (asserts! (> trigger-param u0) ERR-INVALID-INPUT)
        (asserts! (> payout u0) ERR-INVALID-INPUT)
        (asserts! (> duration u0) ERR-INVALID-INPUT)
        
        (map-set policies
            { policy-id: policy-id }
            {
                policyholder: tx-sender,
                location: location,
                disaster-type: disaster-type,
                trigger-parameter: trigger-param,
                payout-amount: payout,
                premium: premium,
                start-block: block-height,
                end-block: (+ block-height duration),
                active: true,
                triggered: false
            }
        )
        
        (map-set policy-balances
            { policy-id: policy-id }
            { balance: premium }
        )
        
        (var-set policy-counter policy-id)
        (ok policy-id)
    )
)

;; Submit weather data (oracle function)
(define-public (submit-weather-data (location (string-ascii 100)) (parameter-type (string-ascii 30)) (value uint))
    (let ((timestamp block-height))
        (map-set weather-data
            { location: location, timestamp: timestamp }
            {
                parameter-type: parameter-type,
                parameter-value: value,
                verified: true,
                oracle: tx-sender
            }
        )
        (ok true)
    )
)

;; Check trigger and create claim
(define-public (check-trigger (policy-id uint) (weather-timestamp uint))
    (let (
        (policy-info (unwrap! (map-get? policies { policy-id: policy-id }) ERR-NOT-FOUND))
        (weather-info (unwrap! (map-get? weather-data { location: (get location policy-info), timestamp: weather-timestamp }) ERR-NOT-FOUND))
        (claim-id (+ (var-get claim-counter) u1))
    )
        (asserts! (is-eq tx-sender (get policyholder policy-info)) ERR-UNAUTHORIZED)
        (asserts! (get active policy-info) ERR-NOT-ACTIVE)
        (asserts! (not (get triggered policy-info)) ERR-ALREADY-TRIGGERED)
        (asserts! (<= block-height (get end-block policy-info)) ERR-NOT-ACTIVE)
        (asserts! (get verified weather-info) ERR-INVALID-INPUT)
        (asserts! (>= (get parameter-value weather-info) (get trigger-parameter policy-info)) ERR-TRIGGER-NOT-MET)
        
        ;; Create claim
        (map-set claims
            { claim-id: claim-id }
            {
                policy-id: policy-id,
                trigger-value: (get parameter-value weather-info),
                payout-amount: (get payout-amount policy-info),
                claim-block: block-height,
                processed: false,
                approved: true
            }
        )
        
        ;; Mark policy as triggered
        (map-set policies
            { policy-id: policy-id }
            (merge policy-info { triggered: true })
        )
        
        (var-set claim-counter claim-id)
        (ok claim-id)
    )
)

;; Process payout
(define-public (process-payout (claim-id uint))
    (let (
        (claim-info (unwrap! (map-get? claims { claim-id: claim-id }) ERR-NOT-FOUND))
        (policy-info (unwrap! (map-get? policies { policy-id: (get policy-id claim-info) }) ERR-NOT-FOUND))
        (balance-info (unwrap! (map-get? policy-balances { policy-id: (get policy-id claim-info) }) ERR-NOT-FOUND))
    )
        (asserts! (get approved claim-info) ERR-UNAUTHORIZED)
        (asserts! (not (get processed claim-info)) ERR-ALREADY-TRIGGERED)
        (asserts! (>= (get balance balance-info) (get payout-amount claim-info)) ERR-INSUFFICIENT-FUNDS)
        
        ;; Mark claim as processed
        (map-set claims
            { claim-id: claim-id }
            (merge claim-info { processed: true })
        )
        
        ;; Update balance
        (map-set policy-balances
            { policy-id: (get policy-id claim-info) }
            { balance: (- (get balance balance-info) (get payout-amount claim-info)) }
        )
        
        (ok true)
    )
)

;; Read-only functions

(define-read-only (get-policy (policy-id uint))
    (ok (map-get? policies { policy-id: policy-id }))
)

(define-read-only (get-weather-data (location (string-ascii 100)) (timestamp uint))
    (ok (map-get? weather-data { location: location, timestamp: timestamp }))
)

(define-read-only (get-claim (claim-id uint))
    (ok (map-get? claims { claim-id: claim-id }))
)

(define-read-only (get-policy-balance (policy-id uint))
    (ok (map-get? policy-balances { policy-id: policy-id }))
)

(define-read-only (get-counters)
    (ok {
        policies: (var-get policy-counter),
        claims: (var-get claim-counter)
    })
)

;; Cancel policy (before trigger)
(define-public (cancel-policy (policy-id uint))
    (let ((policy-info (unwrap! (map-get? policies { policy-id: policy-id }) ERR-NOT-FOUND)))
        (asserts! (is-eq tx-sender (get policyholder policy-info)) ERR-UNAUTHORIZED)
        (asserts! (not (get triggered policy-info)) ERR-ALREADY-TRIGGERED)
        
        (map-set policies
            { policy-id: policy-id }
            (merge policy-info { active: false })
        )
        
        (ok true)
    )
)

;; Renew policy
(define-public (renew-policy (policy-id uint) (additional-duration uint))
    (let ((policy-info (unwrap! (map-get? policies { policy-id: policy-id }) ERR-NOT-FOUND)))
        (asserts! (is-eq tx-sender (get policyholder policy-info)) ERR-UNAUTHORIZED)
        (asserts! (get active policy-info) ERR-NOT-ACTIVE)
        (asserts! (> additional-duration u0) ERR-INVALID-INPUT)
        
        (map-set policies
            { policy-id: policy-id }
            (merge policy-info { end-block: (+ (get end-block policy-info) additional-duration) })
        )
        
        (ok true)
    )
)
