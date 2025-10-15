;; ==========================================
;; BizChain License Verifier Contract
;; ==========================================
;; A comprehensive license verification and compliance tracking system
;; that works in conjunction with the business registry contract

;; ==========================================
;; CONSTANTS AND ERROR CODES
;; ==========================================

;; Contract constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant VERIFICATION_FEE u5000)    ;; 0.005 STX in microSTX
(define-constant VIOLATION_REPORT_FEE u10000) ;; 0.01 STX in microSTX

;; Error codes
(define-constant ERR_UNAUTHORIZED u200)
(define-constant ERR_BUSINESS_NOT_FOUND u201)
(define-constant ERR_LICENSE_NOT_FOUND u202)
(define-constant ERR_LICENSE_EXPIRED u203)
(define-constant ERR_LICENSE_REVOKED u204)
(define-constant ERR_INSUFFICIENT_PAYMENT u205)
(define-constant ERR_VIOLATION_NOT_FOUND u206)
(define-constant ERR_INVALID_SEVERITY u207)
(define-constant ERR_ALREADY_VERIFIED u208)
(define-constant ERR_VERIFICATION_FAILED u209)
(define-constant ERR_INVALID_PARAMETERS u210)

;; Verification status constants
(define-constant VERIFICATION_PENDING u1)
(define-constant VERIFICATION_VERIFIED u2)
(define-constant VERIFICATION_FAILED u3)
(define-constant VERIFICATION_EXPIRED u4)

;; Violation severity levels
(define-constant SEVERITY_LOW u1)
(define-constant SEVERITY_MEDIUM u2)
(define-constant SEVERITY_HIGH u3)
(define-constant SEVERITY_CRITICAL u4)

;; License status constants (matching business registry)
(define-constant STATUS_ACTIVE u1)
(define-constant STATUS_SUSPENDED u2)
(define-constant STATUS_REVOKED u3)
(define-constant STATUS_EXPIRED u4)

;; ==========================================
;; DATA STRUCTURES
;; ==========================================

;; Verification records
(define-map verification-records
    { verification-id: uint }
    {
        business-id: uint,
        verifier: principal,
        verification-date: uint,
        status: uint,
        notes: (string-ascii 500),
        expiration-date: uint
    }
)

;; Business compliance tracking
(define-map compliance-records
    { business-id: uint }
    {
        compliance-score: uint,
        last-check-date: uint,
        total-violations: uint,
        active-violations: uint,
        compliance-status: uint
    }
)

;; Violation reports
(define-map violations
    { violation-id: uint }
    {
        business-id: uint,
        reporter: principal,
        violation-type: (string-ascii 100),
        description: (string-ascii 500),
        severity: uint,
        report-date: uint,
        status: uint,
        resolution-date: (optional uint),
        resolution-notes: (optional (string-ascii 500))
    }
)

;; Verification history for audit trail
(define-map verification-history
    { business-id: uint, sequence: uint }
    {
        verification-id: uint,
        timestamp: uint,
        verifier: principal,
        result: uint
    }
)

;; Counter variables
(define-data-var next-verification-id uint u1)
(define-data-var next-violation-id uint u1)

;; Revenue tracking
(define-data-var total-verification-revenue uint u0)

;; Authorized verifiers
(define-map authorized-verifiers { verifier: principal } { authorized: bool })

;; Fee structure
(define-data-var verification-fee uint VERIFICATION_FEE)
(define-data-var violation-report-fee uint VIOLATION_REPORT_FEE)

;; Business verification sequence counters
(define-map business-verification-sequence { business-id: uint } { next-sequence: uint })

;; ==========================================
;; AUTHORIZATION FUNCTIONS
;; ==========================================

;; Check if caller is contract owner
(define-private (is-contract-owner)
    (is-eq tx-sender CONTRACT_OWNER)
)

;; Check if caller is an authorized verifier
(define-private (is-authorized-verifier)
    (or (is-contract-owner)
        (default-to false (get authorized (map-get? authorized-verifiers { verifier: tx-sender })))
    )
)

;; ==========================================
;; VALIDATION FUNCTIONS
;; ==========================================

;; Validate severity level
(define-private (is-valid-severity (severity uint))
    (and (>= severity SEVERITY_LOW)
         (<= severity SEVERITY_CRITICAL)
    )
)

;; Get business license status from business registry (mock function)
;; In a real implementation, this would call the business-registry contract
(define-private (get-business-license-status (business-id uint))
    ;; This is a simplified mock - in reality would call business-registry contract
    (if (> business-id u0) 
        (some STATUS_ACTIVE)
        none
    )
)

;; ==========================================
;; ADMIN FUNCTIONS
;; ==========================================

;; Add authorized verifier
(define-public (add-verifier (verifier principal))
    (begin
        (asserts! (is-contract-owner) (err ERR_UNAUTHORIZED))
        (ok (map-set authorized-verifiers { verifier: verifier } { authorized: true }))
    )
)

;; Remove authorized verifier
(define-public (remove-verifier (verifier principal))
    (begin
        (asserts! (is-contract-owner) (err ERR_UNAUTHORIZED))
        (ok (map-delete authorized-verifiers { verifier: verifier }))
    )
)

;; Update fee structure
(define-public (update-verification-fees (verify-fee uint) (report-fee uint))
    (begin
        (asserts! (is-contract-owner) (err ERR_UNAUTHORIZED))
        (var-set verification-fee verify-fee)
        (var-set violation-report-fee report-fee)
        (ok true)
    )
)

;; ==========================================
;; CORE VERIFICATION FUNCTIONS
;; ==========================================

;; Verify a business license
(define-public (verify-license (business-id uint) (notes (string-ascii 500)))
    (let
        (
            (verification-id (var-get next-verification-id))
            (current-fee (var-get verification-fee))
            (license-status (get-business-license-status business-id))
        )
        ;; Validation checks
        (asserts! (is-authorized-verifier) (err ERR_UNAUTHORIZED))
        (asserts! (is-some license-status) (err ERR_BUSINESS_NOT_FOUND))
        (asserts! (>= (stx-get-balance tx-sender) current-fee) (err ERR_INSUFFICIENT_PAYMENT))
        
        ;; Process payment
        (try! (stx-transfer? current-fee tx-sender (as-contract tx-sender)))
        
        ;; Determine verification status based on license status
        (let
            (
                (verification-status 
                    (match license-status
                        status
                        (if (is-eq status STATUS_ACTIVE)
                            VERIFICATION_VERIFIED
                            VERIFICATION_FAILED
                        )
                        VERIFICATION_FAILED
                    )
                )
            )
            
            ;; Create verification record
            (map-set verification-records
                { verification-id: verification-id }
                {
                    business-id: business-id,
                    verifier: tx-sender,
                    verification-date: stacks-block-height,
                    status: verification-status,
                    notes: notes,
                    expiration-date: (+ stacks-block-height u52560) ;; Valid for ~1 year
                }
            )
            
            ;; Update verification history
            (let
                (
                    (current-sequence (default-to u0 (get next-sequence (map-get? business-verification-sequence { business-id: business-id }))))
                )
                (map-set verification-history
                    { business-id: business-id, sequence: current-sequence }
                    {
                        verification-id: verification-id,
                        timestamp: stacks-block-height,
                        verifier: tx-sender,
                        result: verification-status
                    }
                )
                
                ;; Update sequence counter
                (map-set business-verification-sequence
                    { business-id: business-id }
                    { next-sequence: (+ current-sequence u1) }
                )
            )
            
            ;; Update counters and revenue
            (var-set next-verification-id (+ verification-id u1))
            (var-set total-verification-revenue (+ (var-get total-verification-revenue) current-fee))
            
            (ok verification-id)
        )
    )
)

;; Check compliance status of a business
(define-public (check-compliance (business-id uint))
    (let
        (
            (license-status (get-business-license-status business-id))
        )
        (asserts! (is-some license-status) (err ERR_BUSINESS_NOT_FOUND))
        
        (match (map-get? compliance-records { business-id: business-id })
            compliance-info
            (begin
                ;; Update last check date
                (map-set compliance-records
                    { business-id: business-id }
                    (merge compliance-info { last-check-date: stacks-block-height })
                )
                (ok compliance-info)
            )
            ;; Initialize compliance record if doesn't exist
            (let
                (
                    (initial-compliance
                        {
                            compliance-score: u100,
                            last-check-date: stacks-block-height,
                            total-violations: u0,
                            active-violations: u0,
                            compliance-status: STATUS_ACTIVE
                        }
                    )
                )
                (map-set compliance-records { business-id: business-id } initial-compliance)
                (ok initial-compliance)
            )
        )
    )
)

;; Report a violation
(define-public (report-violation 
    (business-id uint)
    (violation-type (string-ascii 100))
    (description (string-ascii 500))
    (severity uint)
)
    (let
        (
            (violation-id (var-get next-violation-id))
            (report-fee (var-get violation-report-fee))
        )
        ;; Validation checks
        (asserts! (is-some (get-business-license-status business-id)) (err ERR_BUSINESS_NOT_FOUND))
        (asserts! (is-valid-severity severity) (err ERR_INVALID_SEVERITY))
        (asserts! (>= (stx-get-balance tx-sender) report-fee) (err ERR_INSUFFICIENT_PAYMENT))
        
        ;; Process payment
        (try! (stx-transfer? report-fee tx-sender (as-contract tx-sender)))
        
        ;; Create violation record
        (map-set violations
            { violation-id: violation-id }
            {
                business-id: business-id,
                reporter: tx-sender,
                violation-type: violation-type,
                description: description,
                severity: severity,
                report-date: stacks-block-height,
                status: STATUS_ACTIVE,
                resolution-date: none,
                resolution-notes: none
            }
        )
        
        ;; Update compliance record
        (match (map-get? compliance-records { business-id: business-id })
            compliance-info
            (let
                (
                    (new-total-violations (+ (get total-violations compliance-info) u1))
                    (new-active-violations (+ (get active-violations compliance-info) u1))
                    (score-reduction (* severity u5)) ;; Reduce score based on severity
                    (new-score (if (>= (get compliance-score compliance-info) score-reduction)
                                  (- (get compliance-score compliance-info) score-reduction)
                                  u0))
                )
                (map-set compliance-records
                    { business-id: business-id }
                    (merge compliance-info
                        {
                            compliance-score: new-score,
                            total-violations: new-total-violations,
                            active-violations: new-active-violations,
                            compliance-status: (if (< new-score u50) STATUS_SUSPENDED STATUS_ACTIVE)
                        }
                    )
                )
            )
            ;; Initialize if not exists
            (map-set compliance-records
                { business-id: business-id }
                {
                    compliance-score: (- u100 (* severity u5)),
                    last-check-date: stacks-block-height,
                    total-violations: u1,
                    active-violations: u1,
                    compliance-status: STATUS_ACTIVE
                }
            )
        )
        
        ;; Update counter and revenue
        (var-set next-violation-id (+ violation-id u1))
        (var-set total-verification-revenue (+ (var-get total-verification-revenue) report-fee))
        
        (ok violation-id)
    )
)

;; Resolve a violation (admin only)
(define-public (resolve-violation (violation-id uint) (resolution-notes (string-ascii 500)))
    (begin
        (asserts! (is-authorized-verifier) (err ERR_UNAUTHORIZED))
        
        (match (map-get? violations { violation-id: violation-id })
            violation-info
            (let
                (
                    (business-id (get business-id violation-info))
                )
                ;; Update violation record
                (map-set violations
                    { violation-id: violation-id }
                    (merge violation-info
                        {
                            status: STATUS_EXPIRED,
                            resolution-date: (some stacks-block-height),
                            resolution-notes: (some resolution-notes)
                        }
                    )
                )
                
                ;; Update compliance record
                (match (map-get? compliance-records { business-id: business-id })
                    compliance-info
                    (let
                        (
                            (new-active-violations (if (> (get active-violations compliance-info) u0)
                                                      (- (get active-violations compliance-info) u1)
                                                      u0))
                        )
                        (map-set compliance-records
                            { business-id: business-id }
                            (merge compliance-info
                                {
                                    active-violations: new-active-violations,
                                    compliance-status: (if (is-eq new-active-violations u0) STATUS_ACTIVE (get compliance-status compliance-info))
                                }
                            )
                        )
                    )
                    false ;; No compliance record found
                )
                
                (ok true)
            )
            (err ERR_VIOLATION_NOT_FOUND)
        )
    )
)

;; ==========================================
;; READ-ONLY FUNCTIONS
;; ==========================================

;; Simple license validity check
(define-read-only (is-license-valid (business-id uint))
    (match (get-business-license-status business-id)
        status (is-eq status STATUS_ACTIVE)
        false
    )
)

;; Get verification record
(define-read-only (get-verification-record (verification-id uint))
    (map-get? verification-records { verification-id: verification-id })
)

;; Get compliance record
(define-read-only (get-compliance-record (business-id uint))
    (map-get? compliance-records { business-id: business-id })
)

;; Get violation record
(define-read-only (get-violation-record (violation-id uint))
    (map-get? violations { violation-id: violation-id })
)

;; Get verification history for a business
(define-read-only (get-verification-history (business-id uint) (sequence uint))
    (map-get? verification-history { business-id: business-id, sequence: sequence })
)

;; Get current verification fee
(define-read-only (get-verification-fees)
    {
        verification-fee: (var-get verification-fee),
        violation-report-fee: (var-get violation-report-fee)
    }
)

;; Get total verification counts
(define-read-only (get-verification-stats)
    {
        total-verifications: (- (var-get next-verification-id) u1),
        total-violations: (- (var-get next-violation-id) u1),
        total-revenue: (var-get total-verification-revenue)
    }
)

;; Check if address is authorized verifier
(define-read-only (is-verifier (address principal))
    (or (is-eq address CONTRACT_OWNER)
        (default-to false (get authorized (map-get? authorized-verifiers { verifier: address })))
    )
)

;; Get business verification sequence count
(define-read-only (get-verification-count (business-id uint))
    (default-to u0 (get next-sequence (map-get? business-verification-sequence { business-id: business-id })))
)

;; Calculate compliance score based on violations
(define-read-only (calculate-compliance-score (business-id uint))
    (match (map-get? compliance-records { business-id: business-id })
        compliance-info (get compliance-score compliance-info)
        u100 ;; Default score for businesses without records
    )
)

;; title: license-verifier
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

