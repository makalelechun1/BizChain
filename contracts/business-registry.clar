;; ==========================================
;; BizChain Business Registry Contract
;; ==========================================
;; A comprehensive on-chain business licensing registry system
;; that manages business registrations, licenses, and ownership transfers

;; ==========================================
;; CONSTANTS AND ERROR CODES
;; ==========================================

;; Contract constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant REGISTRATION_FEE u100000) ;; 0.1 STX in microSTX
(define-constant LICENSE_FEE u50000)       ;; 0.05 STX in microSTX
(define-constant RENEWAL_FEE u30000)       ;; 0.03 STX in microSTX

;; Error codes
(define-constant ERR_UNAUTHORIZED u100)
(define-constant ERR_BUSINESS_EXISTS u101)
(define-constant ERR_BUSINESS_NOT_FOUND u102)
(define-constant ERR_LICENSE_NOT_FOUND u103)
(define-constant ERR_LICENSE_EXPIRED u104)
(define-constant ERR_LICENSE_REVOKED u105)
(define-constant ERR_INSUFFICIENT_PAYMENT u106)
(define-constant ERR_INVALID_BUSINESS_TYPE u107)
(define-constant ERR_INVALID_LICENSE_TYPE u108)
(define-constant ERR_NOT_OWNER u109)
(define-constant ERR_INVALID_DURATION u110)

;; Business status constants
(define-constant STATUS_ACTIVE u1)
(define-constant STATUS_SUSPENDED u2)
(define-constant STATUS_REVOKED u3)
(define-constant STATUS_EXPIRED u4)

;; Business types
(define-constant BUSINESS_CORPORATION u1)
(define-constant BUSINESS_LLC u2)
(define-constant BUSINESS_PARTNERSHIP u3)
(define-constant BUSINESS_SOLE_PROPRIETORSHIP u4)
(define-constant BUSINESS_NONPROFIT u5)

;; License types
(define-constant LICENSE_GENERAL u1)
(define-constant LICENSE_PROFESSIONAL u2)
(define-constant LICENSE_RETAIL u3)
(define-constant LICENSE_MANUFACTURING u4)
(define-constant LICENSE_FOOD_SERVICE u5)
(define-constant LICENSE_CONSTRUCTION u6)

;; ==========================================
;; DATA STRUCTURES
;; ==========================================

;; Business information structure
(define-map businesses
    { business-id: uint }
    {
        owner: principal,
        business-type: uint,
        name: (string-ascii 100),
        description: (string-ascii 500),
        contact-email: (string-ascii 100),
        address: (string-ascii 200),
        registration-date: uint,
        status: uint
    }
)

;; License information structure
(define-map licenses
    { business-id: uint }
    {
        license-type: uint,
        issue-date: uint,
        expiration-date: uint,
        status: uint,
        issued-by: principal,
        renewal-count: uint
    }
)

;; Business ID counter
(define-data-var next-business-id uint u1)

;; Contract revenue tracking
(define-data-var total-revenue uint u0)

;; Administrator management
(define-map administrators { admin: principal } { authorized: bool })

;; Fee structure (can be updated by admin)
(define-data-var registration-fee uint REGISTRATION_FEE)
(define-data-var license-fee uint LICENSE_FEE)
(define-data-var renewal-fee uint RENEWAL_FEE)

;; Business name to ID mapping for uniqueness
(define-map business-names { name: (string-ascii 100) } { business-id: uint })

;; ==========================================
;; AUTHORIZATION FUNCTIONS
;; ==========================================

;; Check if caller is contract owner
(define-private (is-contract-owner)
    (is-eq tx-sender CONTRACT_OWNER)
)

;; Check if caller is an administrator
(define-private (is-administrator)
    (or (is-contract-owner)
        (default-to false (get authorized (map-get? administrators { admin: tx-sender })))
    )
)

;; Check if caller is business owner
(define-private (is-business-owner (business-id uint))
    (match (map-get? businesses { business-id: business-id })
        business-info (is-eq tx-sender (get owner business-info))
        false
    )
)

;; ==========================================
;; VALIDATION FUNCTIONS
;; ==========================================

;; Validate business type
(define-private (is-valid-business-type (business-type uint))
    (and (>= business-type BUSINESS_CORPORATION)
         (<= business-type BUSINESS_NONPROFIT)
    )
)

;; Validate license type
(define-private (is-valid-license-type (license-type uint))
    (and (>= license-type LICENSE_GENERAL)
         (<= license-type LICENSE_CONSTRUCTION)
    )
)

;; Check if business exists
(define-private (business-exists (business-id uint))
    (is-some (map-get? businesses { business-id: business-id }))
)

;; Check if business name is already taken
(define-private (is-name-available (name (string-ascii 100)))
    (is-none (map-get? business-names { name: name }))
)

;; ==========================================
;; ADMIN FUNCTIONS
;; ==========================================

;; Add administrator
(define-public (add-administrator (admin principal))
    (begin
        (asserts! (is-contract-owner) (err ERR_UNAUTHORIZED))
        (ok (map-set administrators { admin: admin } { authorized: true }))
    )
)

;; Remove administrator
(define-public (remove-administrator (admin principal))
    (begin
        (asserts! (is-contract-owner) (err ERR_UNAUTHORIZED))
        (ok (map-delete administrators { admin: admin }))
    )
)

;; Update fee structure
(define-public (update-fees (reg-fee uint) (lic-fee uint) (ren-fee uint))
    (begin
        (asserts! (is-contract-owner) (err ERR_UNAUTHORIZED))
        (var-set registration-fee reg-fee)
        (var-set license-fee lic-fee)
        (var-set renewal-fee ren-fee)
        (ok true)
    )
)

;; ==========================================
;; CORE BUSINESS FUNCTIONS
;; ==========================================

;; Register a new business
(define-public (register-business 
    (business-type uint)
    (name (string-ascii 100))
    (description (string-ascii 500))
    (contact-email (string-ascii 100))
    (address (string-ascii 200))
)
    (let 
        (
            (business-id (var-get next-business-id))
            (current-fee (var-get registration-fee))
        )
        ;; Validation checks
        (asserts! (is-valid-business-type business-type) (err ERR_INVALID_BUSINESS_TYPE))
        (asserts! (is-name-available name) (err ERR_BUSINESS_EXISTS))
        (asserts! (>= (stx-get-balance tx-sender) current-fee) (err ERR_INSUFFICIENT_PAYMENT))
        
        ;; Process payment
        (try! (stx-transfer? current-fee tx-sender (as-contract tx-sender)))
        
        ;; Register business
        (map-set businesses
            { business-id: business-id }
            {
                owner: tx-sender,
                business-type: business-type,
                name: name,
                description: description,
                contact-email: contact-email,
                address: address,
                registration-date: stacks-block-height,
                status: STATUS_ACTIVE
            }
        )
        
        ;; Reserve business name
        (map-set business-names { name: name } { business-id: business-id })
        
        ;; Update counter and revenue
        (var-set next-business-id (+ business-id u1))
        (var-set total-revenue (+ (var-get total-revenue) current-fee))
        
        (ok business-id)
    )
)

;; Issue a license to a registered business
(define-public (issue-license (business-id uint) (license-type uint) (duration uint))
    (let
        (
            (current-fee (var-get license-fee))
            (expiration-date (+ stacks-block-height duration))
        )
        ;; Validation checks
        (asserts! (is-administrator) (err ERR_UNAUTHORIZED))
        (asserts! (business-exists business-id) (err ERR_BUSINESS_NOT_FOUND))
        (asserts! (is-valid-license-type license-type) (err ERR_INVALID_LICENSE_TYPE))
        (asserts! (> duration u0) (err ERR_INVALID_DURATION))
        
        ;; Issue license
        (map-set licenses
            { business-id: business-id }
            {
                license-type: license-type,
                issue-date: stacks-block-height,
                expiration-date: expiration-date,
                status: STATUS_ACTIVE,
                issued-by: tx-sender,
                renewal-count: u0
            }
        )
        
        (ok true)
    )
)

;; Renew an existing license
(define-public (renew-license (business-id uint) (duration uint))
    (let
        (
            (current-fee (var-get renewal-fee))
        )
        (match (map-get? licenses { business-id: business-id })
            license-info
            (begin
                ;; Validation checks
                (asserts! (or (is-administrator) (is-business-owner business-id)) (err ERR_UNAUTHORIZED))
                (asserts! (> duration u0) (err ERR_INVALID_DURATION))
                (asserts! (>= (stx-get-balance tx-sender) current-fee) (err ERR_INSUFFICIENT_PAYMENT))
                
                ;; Process payment
                (try! (stx-transfer? current-fee tx-sender (as-contract tx-sender)))
                
                ;; Renew license
                (map-set licenses
                    { business-id: business-id }
                    (merge license-info
                        {
                            expiration-date: (+ stacks-block-height duration),
                            status: STATUS_ACTIVE,
                            renewal-count: (+ (get renewal-count license-info) u1)
                        }
                    )
                )
                
                ;; Update revenue
                (var-set total-revenue (+ (var-get total-revenue) current-fee))
                
                (ok true)
            )
            (err ERR_LICENSE_NOT_FOUND)
        )
    )
)

;; Revoke a business license
(define-public (revoke-license (business-id uint))
    (begin
        (asserts! (is-administrator) (err ERR_UNAUTHORIZED))
        (asserts! (is-some (map-get? licenses { business-id: business-id })) (err ERR_LICENSE_NOT_FOUND))
        
        (match (map-get? licenses { business-id: business-id })
            license-info
            (begin
                (map-set licenses
                    { business-id: business-id }
                    (merge license-info { status: STATUS_REVOKED })
                )
                (ok true)
            )
            (err ERR_LICENSE_NOT_FOUND)
        )
    )
)

;; Transfer business ownership
(define-public (transfer-ownership (business-id uint) (new-owner principal))
    (begin
        (asserts! (is-business-owner business-id) (err ERR_NOT_OWNER))
        
        (match (map-get? businesses { business-id: business-id })
            business-info
            (begin
                (map-set businesses
                    { business-id: business-id }
                    (merge business-info { owner: new-owner })
                )
                (ok true)
            )
            (err ERR_BUSINESS_NOT_FOUND)
        )
    )
)

;; Update business information
(define-public (update-business-info 
    (business-id uint)
    (description (string-ascii 500))
    (contact-email (string-ascii 100))
    (address (string-ascii 200))
)
    (begin
        (asserts! (is-business-owner business-id) (err ERR_NOT_OWNER))
        
        (match (map-get? businesses { business-id: business-id })
            business-info
            (begin
                (map-set businesses
                    { business-id: business-id }
                    (merge business-info 
                        {
                            description: description,
                            contact-email: contact-email,
                            address: address
                        }
                    )
                )
                (ok true)
            )
            (err ERR_BUSINESS_NOT_FOUND)
        )
    )
)

;; ==========================================
;; READ-ONLY FUNCTIONS
;; ==========================================

;; Get business information
(define-read-only (get-business-info (business-id uint))
    (map-get? businesses { business-id: business-id })
)

;; Get license information
(define-read-only (get-license-info (business-id uint))
    (map-get? licenses { business-id: business-id })
)

;; Check license status
(define-read-only (check-license-status (business-id uint))
    (match (map-get? licenses { business-id: business-id })
        license-info
        (let
            (
                (current-status (get status license-info))
                (expiration-date (get expiration-date license-info))
            )
            (if (and (is-eq current-status STATUS_ACTIVE) (> stacks-block-height expiration-date))
                STATUS_EXPIRED
                current-status
            )
        )
        u0 ;; No license found
    )
)

;; Get business ID by name
(define-read-only (get-business-by-name (name (string-ascii 100)))
    (map-get? business-names { name: name })
)

;; Get total registered businesses count
(define-read-only (get-total-businesses)
    (- (var-get next-business-id) u1)
)

;; Get current fee structure
(define-read-only (get-fee-structure)
    {
        registration-fee: (var-get registration-fee),
        license-fee: (var-get license-fee),
        renewal-fee: (var-get renewal-fee)
    }
)

;; Get total contract revenue
(define-read-only (get-total-revenue)
    (var-get total-revenue)
)

;; Check if address is administrator
(define-read-only (is-admin (address principal))
    (or (is-eq address CONTRACT_OWNER)
        (default-to false (get authorized (map-get? administrators { admin: address })))
    )
)

;; title: business-registry
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

