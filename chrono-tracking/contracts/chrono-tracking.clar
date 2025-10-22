;; ChronoTracking - Blockchain Supply Chain Tracking
;; A smart contract for tracking supply chain events with compliance monitoring

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-status (err u104))

;; Data Variables
(define-data-var next-product-id uint u1)
(define-data-var next-checkpoint-id uint u1)

;; Product Status
(define-constant status-manufactured u1)
(define-constant status-in-transit u2)
(define-constant status-warehouse u3)
(define-constant status-delivered u4)
(define-constant status-compliance-violation u5)

;; Data Maps
(define-map products
    { product-id: uint }
    {
        manufacturer: principal,
        product-name: (string-ascii 64),
        batch-number: (string-ascii 32),
        manufacture-date: uint,
        current-status: uint,
        current-location: (string-ascii 64),
        compliance-score: uint,
        is-active: bool
    }
)

(define-map checkpoints
    { checkpoint-id: uint }
    {
        product-id: uint,
        timestamp: uint,
        location: (string-ascii 64),
        status: uint,
        handler: principal,
        temperature: int,
        humidity: uint,
        compliance-verified: bool,
        notes: (string-ascii 256)
    }
)

(define-map authorized-handlers
    { handler: principal }
    { 
        name: (string-ascii 64),
        handler-type: (string-ascii 32),
        is-authorized: bool 
    }
)

(define-map product-checkpoints
    { product-id: uint }
    { checkpoint-ids: (list 100 uint) }
)

;; Authorization Functions
(define-public (add-authorized-handler (handler principal) (name (string-ascii 64)) (handler-type (string-ascii 32)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set authorized-handlers
            { handler: handler }
            { 
                name: name,
                handler-type: handler-type,
                is-authorized: true 
            }
        ))
    )
)

(define-public (revoke-handler (handler principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set authorized-handlers
            { handler: handler }
            { 
                name: "",
                handler-type: "",
                is-authorized: false 
            }
        ))
    )
)

(define-read-only (is-authorized-handler (handler principal))
    (default-to false 
        (get is-authorized (map-get? authorized-handlers { handler: handler }))
    )
)

;; Product Registration
(define-public (register-product 
    (product-name (string-ascii 64))
    (batch-number (string-ascii 32))
    (initial-location (string-ascii 64)))
    (let
        (
            (product-id (var-get next-product-id))
            (current-time block-height)
        )
        (asserts! (is-authorized-handler tx-sender) err-unauthorized)
        
        (map-set products
            { product-id: product-id }
            {
                manufacturer: tx-sender,
                product-name: product-name,
                batch-number: batch-number,
                manufacture-date: current-time,
                current-status: status-manufactured,
                current-location: initial-location,
                compliance-score: u100,
                is-active: true
            }
        )
        
        (map-set product-checkpoints
            { product-id: product-id }
            { checkpoint-ids: (list) }
        )
        
        (var-set next-product-id (+ product-id u1))
        (ok product-id)
    )
)

;; Add Checkpoint
(define-public (add-checkpoint
    (product-id uint)
    (location (string-ascii 64))
    (new-status uint)
    (temperature int)
    (humidity uint)
    (notes (string-ascii 256)))
    (let
        (
            (checkpoint-id (var-get next-checkpoint-id))
            (product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
            (current-checkpoints (default-to 
                { checkpoint-ids: (list) }
                (map-get? product-checkpoints { product-id: product-id })
            ))
            (compliance-check (and 
                (>= temperature -20)
                (<= temperature 40)
                (<= humidity u100)
            ))
            (new-compliance-score (if compliance-check 
                (get compliance-score product)
                (if (> (get compliance-score product) u10)
                    (- (get compliance-score product) u10)
                    u0
                )
            ))
        )
        (asserts! (is-authorized-handler tx-sender) err-unauthorized)
        (asserts! (get is-active product) err-invalid-status)
        (asserts! (<= new-status status-compliance-violation) err-invalid-status)
        
        ;; Create checkpoint
        (map-set checkpoints
            { checkpoint-id: checkpoint-id }
            {
                product-id: product-id,
                timestamp: block-height,
                location: location,
                status: new-status,
                handler: tx-sender,
                temperature: temperature,
                humidity: humidity,
                compliance-verified: compliance-check,
                notes: notes
            }
        )
        
        ;; Update product
        (map-set products
            { product-id: product-id }
            (merge product {
                current-status: new-status,
                current-location: location,
                compliance-score: new-compliance-score
            })
        )
        
        ;; Add checkpoint to product history
        (map-set product-checkpoints
            { product-id: product-id }
            { checkpoint-ids: (unwrap-panic (as-max-len? 
                (append (get checkpoint-ids current-checkpoints) checkpoint-id) 
                u100)) 
            }
        )
        
        (var-set next-checkpoint-id (+ checkpoint-id u1))
        (ok checkpoint-id)
    )
)

;; Read-only functions
(define-read-only (get-product (product-id uint))
    (ok (map-get? products { product-id: product-id }))
)

(define-read-only (get-checkpoint (checkpoint-id uint))
    (ok (map-get? checkpoints { checkpoint-id: checkpoint-id }))
)

(define-read-only (get-product-checkpoints (product-id uint))
    (ok (map-get? product-checkpoints { product-id: product-id }))
)

(define-read-only (get-compliance-score (product-id uint))
    (ok (get compliance-score 
        (unwrap! (map-get? products { product-id: product-id }) err-not-found)
    ))
)

(define-read-only (get-current-status (product-id uint))
    (ok (get current-status 
        (unwrap! (map-get? products { product-id: product-id }) err-not-found)
    ))
)

;; Initialize contract owner as authorized handler
(map-set authorized-handlers
    { handler: contract-owner }
    { 
        name: "Contract Owner",
        handler-type: "Administrator",
        is-authorized: true 
    }
)