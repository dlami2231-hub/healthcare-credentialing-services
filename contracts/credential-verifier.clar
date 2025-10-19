;; Healthcare Credentialing Verification Platform
;; Manages application processing, background checking, reference verification, and database maintenance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-application-not-found (err u101))
(define-constant err-unauthorized-access (err u102))
(define-constant err-provider-not-found (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-background-check-failed (err u105))
(define-constant err-references-incomplete (err u106))

;; Data Variables
(define-data-var application-counter uint u0)
(define-data-var provider-counter uint u0)
(define-data-var verification-counter uint u0)

;; Data Maps
(define-map credential-applications
    { application-id: uint }
    {
        provider-name: (string-ascii 100),
        applicant: principal,
        specialty: (string-ascii 50),
        license-number: (string-ascii 30),
        license-state: (string-ascii 20),
        education-verified: bool,
        experience-years: uint,
        application-date: uint,
        status: (string-ascii 20),
        reviewer: principal
    }
)

(define-map background-checks
    { application-id: uint }
    {
        criminal-background: (string-ascii 10),
        malpractice-history: uint,
        disciplinary-actions: uint,
        verification-date: uint,
        check-status: (string-ascii 20),
        cleared-by: principal,
        expiry-date: uint
    }
)

(define-map reference-verifications
    { application-id: uint, reference-id: uint }
    {
        reference-name: (string-ascii 100),
        reference-role: (string-ascii 50),
        contact-verified: bool,
        recommendation-score: uint,
        verification-date: uint,
        notes: (string-ascii 200)
    }
)

(define-map verified-providers
    { provider-id: uint }
    {
        name: (string-ascii 100),
        principal-address: principal,
        specialty: (string-ascii 50),
        license-number: (string-ascii 30),
        credential-status: (string-ascii 20),
        approval-date: uint,
        expiry-date: uint,
        network-status: (string-ascii 20)
    }
)

(define-map provider-database
    { provider-id: uint }
    {
        last-updated: uint,
        continuing-education: uint,
        peer-reviews: uint,
        patient-satisfaction: uint,
        quality-metrics: uint,
        active-privileges: uint,
        sanctions-count: uint
    }
)

(define-map verification-audits
    { audit-id: uint }
    {
        provider-id: uint,
        audit-type: (string-ascii 30),
        audit-date: uint,
        findings: (string-ascii 300),
        compliance-score: uint,
        remediation-required: bool,
        auditor: principal
    }
)

;; Public Functions
(define-public (submit-application (provider-name (string-ascii 100)) (specialty (string-ascii 50)) 
                                  (license-number (string-ascii 30)) (license-state (string-ascii 20)) 
                                  (experience-years uint))
    (let
        (
            (application-id (+ (var-get application-counter) u1))
        )
        (map-set credential-applications
            { application-id: application-id }
            {
                provider-name: provider-name,
                applicant: tx-sender,
                specialty: specialty,
                license-number: license-number,
                license-state: license-state,
                education-verified: false,
                experience-years: experience-years,
                application-date: stacks-block-height,
                status: "submitted",
                reviewer: contract-owner
            }
        )
        
        (var-set application-counter application-id)
        (ok application-id)
    )
)

(define-public (process-background-check (application-id uint) (criminal-background (string-ascii 10)) 
                                        (malpractice-history uint) (disciplinary-actions uint))
    (let
        (
            (application (unwrap! (map-get? credential-applications { application-id: application-id }) err-application-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (let
            (
                (check-passed (and (is-eq criminal-background "clear") 
                                 (<= malpractice-history u1) 
                                 (<= disciplinary-actions u0)))
                (check-status (if check-passed "passed" "failed"))
            )
            
            (map-set background-checks
                { application-id: application-id }
                {
                    criminal-background: criminal-background,
                    malpractice-history: malpractice-history,
                    disciplinary-actions: disciplinary-actions,
                    verification-date: stacks-block-height,
                    check-status: check-status,
                    cleared-by: tx-sender,
                    expiry-date: (+ stacks-block-height u26280) ;; ~6 months
                }
            )
            
            ;; Update application status
            (map-set credential-applications
                { application-id: application-id }
                (merge application { status: (if check-passed "background-cleared" "background-failed") })
            )
            
            (ok check-passed)
        )
    )
)

(define-public (verify-reference (application-id uint) (reference-id uint) (reference-name (string-ascii 100)) 
                                (reference-role (string-ascii 50)) (contact-verified bool) 
                                (recommendation-score uint) (notes (string-ascii 200)))
    (let
        (
            (application (unwrap! (map-get? credential-applications { application-id: application-id }) err-application-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set reference-verifications
            { application-id: application-id, reference-id: reference-id }
            {
                reference-name: reference-name,
                reference-role: reference-role,
                contact-verified: contact-verified,
                recommendation-score: recommendation-score,
                verification-date: stacks-block-height,
                notes: notes
            }
        )
        
        (ok reference-id)
    )
)

(define-public (approve-provider (application-id uint))
    (let
        (
            (application (unwrap! (map-get? credential-applications { application-id: application-id }) err-application-not-found))
            (background-check (unwrap! (map-get? background-checks { application-id: application-id }) err-background-check-failed))
            (provider-id (+ (var-get provider-counter) u1))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-eq (get check-status background-check) "passed") err-background-check-failed)
        (asserts! (is-eq (get status application) "background-cleared") err-invalid-status)
        
        ;; Create verified provider record
        (map-set verified-providers
            { provider-id: provider-id }
            {
                name: (get provider-name application),
                principal-address: (get applicant application),
                specialty: (get specialty application),
                license-number: (get license-number application),
                credential-status: "approved",
                approval-date: stacks-block-height,
                expiry-date: (+ stacks-block-height u131400), ;; ~2.5 years
                network-status: "active"
            }
        )
        
        ;; Initialize provider database record
        (map-set provider-database
            { provider-id: provider-id }
            {
                last-updated: stacks-block-height,
                continuing-education: u0,
                peer-reviews: u0,
                patient-satisfaction: u0,
                quality-metrics: u0,
                active-privileges: u1,
                sanctions-count: u0
            }
        )
        
        ;; Update application status
        (map-set credential-applications
            { application-id: application-id }
            (merge application { status: "approved" })
        )
        
        (var-set provider-counter provider-id)
        (ok provider-id)
    )
)

(define-public (update-provider-database (provider-id uint) (continuing-education uint) 
                                        (peer-reviews uint) (patient-satisfaction uint) 
                                        (quality-metrics uint))
    (let
        (
            (provider (unwrap! (map-get? verified-providers { provider-id: provider-id }) err-provider-not-found))
            (database-record (unwrap! (map-get? provider-database { provider-id: provider-id }) err-provider-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set provider-database
            { provider-id: provider-id }
            (merge database-record {
                last-updated: stacks-block-height,
                continuing-education: continuing-education,
                peer-reviews: peer-reviews,
                patient-satisfaction: patient-satisfaction,
                quality-metrics: quality-metrics
            })
        )
        
        (ok true)
    )
)

(define-public (conduct-verification-audit (provider-id uint) (audit-type (string-ascii 30)) 
                                          (findings (string-ascii 300)) (compliance-score uint) 
                                          (remediation-required bool))
    (let
        (
            (provider (unwrap! (map-get? verified-providers { provider-id: provider-id }) err-provider-not-found))
            (audit-id (+ (var-get verification-counter) u1))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set verification-audits
            { audit-id: audit-id }
            {
                provider-id: provider-id,
                audit-type: audit-type,
                audit-date: stacks-block-height,
                findings: findings,
                compliance-score: compliance-score,
                remediation-required: remediation-required,
                auditor: tx-sender
            }
        )
        
        (var-set verification-counter audit-id)
        (ok audit-id)
    )
)

(define-public (suspend-provider (provider-id uint) (reason (string-ascii 100)))
    (let
        (
            (provider (unwrap! (map-get? verified-providers { provider-id: provider-id }) err-provider-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set verified-providers
            { provider-id: provider-id }
            (merge provider { 
                credential-status: "suspended",
                network-status: "inactive"
            })
        )
        
        (ok true)
    )
)

;; Read-only Functions
(define-read-only (get-application (application-id uint))
    (map-get? credential-applications { application-id: application-id })
)

(define-read-only (get-background-check (application-id uint))
    (map-get? background-checks { application-id: application-id })
)

(define-read-only (get-reference-verification (application-id uint) (reference-id uint))
    (map-get? reference-verifications { application-id: application-id, reference-id: reference-id })
)

(define-read-only (get-verified-provider (provider-id uint))
    (map-get? verified-providers { provider-id: provider-id })
)

(define-read-only (get-provider-database (provider-id uint))
    (map-get? provider-database { provider-id: provider-id })
)

(define-read-only (get-verification-audit (audit-id uint))
    (map-get? verification-audits { audit-id: audit-id })
)

(define-read-only (get-application-counter)
    (var-get application-counter)
)

(define-read-only (get-provider-counter)
    (var-get provider-counter)
)
