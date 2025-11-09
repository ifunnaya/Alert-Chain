;; Product Recall Tracking Contract
;; A smart contract for managing product recalls with manufacturer and regulatory oversight

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-invalid-severity (err u105))
(define-constant err-already-acknowledged (err u106))
(define-constant err-invalid-input (err u107))

;; Data Variables
(define-data-var recall-nonce uint u0)

;; Data Maps
(define-map recalls
    uint
    {
        product-id: (string-ascii 50),
        manufacturer: principal,
        description: (string-utf8 500),
        severity: (string-ascii 20),
        affected-batches: (string-ascii 200),
        recall-date: uint,
        status: (string-ascii 20),
        reported-by: principal
    }
)

(define-map manufacturers
    principal
    {
        name: (string-utf8 100),
        registered: bool,
        total-recalls: uint
    }
)

(define-map affected-users
    {recall-id: uint, user: principal}
    {
        acknowledged: bool,
        acknowledgment-date: uint,
        product-returned: bool
    }
)

(define-map regulatory-approvers
    principal
    bool
)

;; Read-Only Functions
(define-read-only (get-recall (recall-id uint))
    (ok (map-get? recalls recall-id))
)

(define-read-only (get-manufacturer (manufacturer principal))
    (ok (map-get? manufacturers manufacturer))
)

(define-read-only (get-user-acknowledgment (recall-id uint) (user principal))
    (ok (map-get? affected-users {recall-id: recall-id, user: user}))
)

(define-read-only (is-regulatory-approver (approver principal))
    (default-to false (map-get? regulatory-approvers approver))
)

(define-read-only (get-current-recall-nonce)
    (ok (var-get recall-nonce))
)

(define-read-only (is-manufacturer-registered (manufacturer principal))
    (match (map-get? manufacturers manufacturer)
        manufacturer-data (ok (get registered manufacturer-data))
        (ok false)
    )
)

;; Private Functions
(define-private (is-valid-severity (severity (string-ascii 20)))
    (or 
        (is-eq severity "critical")
        (or 
            (is-eq severity "high")
            (or 
                (is-eq severity "medium")
                (is-eq severity "low")
            )
        )
    )
)

(define-private (is-valid-status (status (string-ascii 20)))
    (or 
        (is-eq status "active")
        (or 
            (is-eq status "resolved")
            (is-eq status "investigating")
        )
    )
)

(define-private (is-valid-string-ascii (input (string-ascii 200)))
    (> (len input) u0)
)

(define-private (is-valid-string-utf8 (input (string-utf8 500)))
    (> (len input) u0)
)

(define-private (is-valid-product-id (product-id (string-ascii 50)))
    (and 
        (> (len product-id) u0)
        (<= (len product-id) u50)
    )
)

(define-private (is-valid-description (description (string-utf8 500)))
    (and 
        (> (len description) u0)
        (<= (len description) u500)
    )
)

(define-private (is-valid-affected-batches (batches (string-ascii 200)))
    (and 
        (> (len batches) u0)
        (<= (len batches) u200)
    )
)

(define-private (is-valid-name (name (string-utf8 100)))
    (and 
        (> (len name) u0)
        (<= (len name) u100)
    )
)

(define-private (is-valid-principal (p principal))
    (not (is-eq p contract-owner))
)

;; Public Functions

;; Register a manufacturer
(define-public (register-manufacturer (name (string-utf8 100)))
    (let
        (
            (existing-manufacturer (map-get? manufacturers tx-sender))
        )
        (asserts! (is-valid-name name) err-invalid-input)
        (asserts! (is-none existing-manufacturer) err-already-exists)
        (ok (map-set manufacturers tx-sender {
            name: name,
            registered: true,
            total-recalls: u0
        }))
    )
)

;; Add regulatory approver (only contract owner)
(define-public (add-regulatory-approver (approver principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (not (is-eq approver contract-owner)) err-invalid-input)
        (ok (map-set regulatory-approvers approver true))
    )
)

;; Remove regulatory approver (only contract owner)
(define-public (remove-regulatory-approver (approver principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (not (is-eq approver contract-owner)) err-invalid-input)
        (ok (map-delete regulatory-approvers approver))
    )
)

;; Create a product recall
(define-public (create-recall 
    (product-id (string-ascii 50))
    (description (string-utf8 500))
    (severity (string-ascii 20))
    (affected-batches (string-ascii 200))
)
    (let
        (
            (recall-id (+ (var-get recall-nonce) u1))
            (manufacturer-data (unwrap! (map-get? manufacturers tx-sender) err-unauthorized))
        )
        (asserts! (get registered manufacturer-data) err-unauthorized)
        (asserts! (is-valid-product-id product-id) err-invalid-input)
        (asserts! (is-valid-description description) err-invalid-input)
        (asserts! (is-valid-severity severity) err-invalid-severity)
        (asserts! (is-valid-affected-batches affected-batches) err-invalid-input)
        
        (map-set recalls recall-id {
            product-id: product-id,
            manufacturer: tx-sender,
            description: description,
            severity: severity,
            affected-batches: affected-batches,
            recall-date: stacks-block-height,
            status: "active",
            reported-by: tx-sender
        })
        
        (map-set manufacturers tx-sender 
            (merge manufacturer-data {total-recalls: (+ (get total-recalls manufacturer-data) u1)})
        )
        
        (var-set recall-nonce recall-id)
        (ok recall-id)
    )
)

;; Update recall status (manufacturer or regulatory approver)
(define-public (update-recall-status (recall-id uint) (new-status (string-ascii 20)))
    (let
        (
            (recall-data (unwrap! (map-get? recalls recall-id) err-not-found))
            (is-manufacturer (is-eq tx-sender (get manufacturer recall-data)))
            (is-approver (is-regulatory-approver tx-sender))
        )
        (asserts! (> recall-id u0) err-invalid-input)
        (asserts! (<= recall-id (var-get recall-nonce)) err-not-found)
        (asserts! (or is-manufacturer is-approver) err-unauthorized)
        (asserts! (is-valid-status new-status) err-invalid-status)
        
        (ok (map-set recalls recall-id 
            (merge recall-data {status: new-status})
        ))
    )
)

;; User acknowledges affected by recall
(define-public (acknowledge-recall (recall-id uint))
    (let
        (
            (recall-data (unwrap! (map-get? recalls recall-id) err-not-found))
            (existing-ack (map-get? affected-users {recall-id: recall-id, user: tx-sender}))
        )
        (asserts! (> recall-id u0) err-invalid-input)
        (asserts! (is-none existing-ack) err-already-acknowledged)
        
        (ok (map-set affected-users 
            {recall-id: recall-id, user: tx-sender}
            {
                acknowledged: true,
                acknowledgment-date: stacks-block-height,
                product-returned: false
            }
        ))
    )
)

;; Mark product as returned
(define-public (mark-product-returned (recall-id uint) (user principal))
    (let
        (
            (recall-data (unwrap! (map-get? recalls recall-id) err-not-found))
            (user-ack (unwrap! (map-get? affected-users {recall-id: recall-id, user: user}) err-not-found))
        )
        (asserts! (is-eq tx-sender (get manufacturer recall-data)) err-unauthorized)
        (asserts! (not (is-eq user contract-owner)) err-invalid-input)
        
        (ok (map-set affected-users 
            {recall-id: recall-id, user: user}
            (merge user-ack {product-returned: true})
        ))
    )
)

;; Report recall by regulatory body
(define-public (report-recall-by-regulator
    (manufacturer principal)
    (product-id (string-ascii 50))
    (description (string-utf8 500))
    (severity (string-ascii 20))
    (affected-batches (string-ascii 200))
)
    (let
        (
            (recall-id (+ (var-get recall-nonce) u1))
            (manufacturer-data (unwrap! (map-get? manufacturers manufacturer) err-not-found))
        )
        (asserts! (is-regulatory-approver tx-sender) err-unauthorized)
        (asserts! (not (is-eq manufacturer contract-owner)) err-invalid-input)
        (asserts! (is-valid-product-id product-id) err-invalid-input)
        (asserts! (is-valid-description description) err-invalid-input)
        (asserts! (is-valid-severity severity) err-invalid-severity)
        (asserts! (is-valid-affected-batches affected-batches) err-invalid-input)
        
        (map-set recalls recall-id {
            product-id: product-id,
            manufacturer: manufacturer,
            description: description,
            severity: severity,
            affected-batches: affected-batches,
            recall-date: stacks-block-height,
            status: "active",
            reported-by: tx-sender
        })
        
        (map-set manufacturers manufacturer 
            (merge manufacturer-data {total-recalls: (+ (get total-recalls manufacturer-data) u1)})
        )
        
        (var-set recall-nonce recall-id)
        (ok recall-id)
    )
)