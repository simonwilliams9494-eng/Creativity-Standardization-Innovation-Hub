;; title: originality-plagiarism-detection-paradox
;; version: 1.0.0
;; summary: Ensures creative works are simultaneously 100% original and optimally derivative
;; description: A sophisticated system that manages the delicate balance between innovation 
;;              and inspiration, providing originality scoring and derivative optimization

;; Error constants
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u404))
(define-constant err-invalid-input (err u400))
(define-constant err-already-exists (err u409))
(define-constant err-unauthorized (err u401))
(define-constant err-insufficient-balance (err u402))

;; Contract constants
(define-constant contract-owner tx-sender)
(define-constant max-originality-score u100)
(define-constant min-derivative-threshold u20)
(define-constant paradox-resolution-fee u1000)
(define-constant compliance-check-fee u500)

;; Data variables
(define-data-var total-works-submitted uint u0)
(define-data-var total-paradoxes-resolved uint u0)
(define-data-var system-revenue uint u0)
(define-data-var compliance-threshold uint u75)

;; Data maps
(define-map creative-works 
    { work-id: (string-ascii 64) }
    {
        creator: principal,
        content-hash: (string-ascii 128),
        originality-score: uint,
        derivative-level: uint,
        compliance-status: (string-ascii 20),
        submission-timestamp: uint,
        paradox-resolved: bool,
        verification-fee-paid: uint
    }
)

(define-map creator-stats
    { creator: principal }
    {
        total-submissions: uint,
        total-approved: uint,
        total-paradoxes-resolved: uint,
        reputation-score: uint,
        total-fees-paid: uint
    }
)

(define-map originality-sources
    { work-id: (string-ascii 64), source-index: uint }
    {
        source-hash: (string-ascii 128),
        influence-percentage: uint,
        source-type: (string-ascii 32)
    }
)

(define-map compliance-audits
    { audit-id: uint }
    {
        work-id: (string-ascii 64),
        auditor: principal,
        audit-timestamp: uint,
        compliance-score: uint,
        paradox-detected: bool,
        resolution-method: (string-ascii 64)
    }
)

;; Public functions

;; Submit creative work for paradox analysis
(define-public (submit-creative-work (work-id (string-ascii 64)) (content-hash (string-ascii 128)))
    (let
        (
            (current-block-height stacks-block-height)
            (submission-fee compliance-check-fee)
        )
        (asserts! (> (len work-id) u0) err-invalid-input)
        (asserts! (> (len content-hash) u0) err-invalid-input)
        (asserts! (is-none (map-get? creative-works { work-id: work-id })) err-already-exists)
        (asserts! (>= (stx-get-balance tx-sender) submission-fee) err-insufficient-balance)
        
        ;; Transfer submission fee
        (try! (stx-transfer? submission-fee tx-sender contract-owner))
        
        ;; Calculate initial scores
        (let
            (
                (initial-originality (calculate-originality-score content-hash))
                (initial-derivative (calculate-derivative-level content-hash))
            )
            ;; Store work data
            (map-set creative-works
                { work-id: work-id }
                {
                    creator: tx-sender,
                    content-hash: content-hash,
                    originality-score: initial-originality,
                    derivative-level: initial-derivative,
                    compliance-status: "pending",
                    submission-timestamp: current-block-height,
                    paradox-resolved: false,
                    verification-fee-paid: submission-fee
                }
            )
            
            ;; Update creator stats
            (update-creator-stats tx-sender submission-fee)
            
            ;; Update system stats
            (var-set total-works-submitted (+ (var-get total-works-submitted) u1))
            (var-set system-revenue (+ (var-get system-revenue) submission-fee))
            
            (ok work-id)
        )
    )
)

;; Resolve paradox for a creative work
(define-public (resolve-paradox (work-id (string-ascii 64)) (resolution-method (string-ascii 64)))
    (let
        (
            (work-data (unwrap! (map-get? creative-works { work-id: work-id }) err-not-found))
            (resolution-fee paradox-resolution-fee)
        )
        (asserts! (is-eq tx-sender (get creator work-data)) err-unauthorized)
        (asserts! (not (get paradox-resolved work-data)) err-invalid-input)
        (asserts! (>= (stx-get-balance tx-sender) resolution-fee) err-insufficient-balance)
        
        ;; Transfer resolution fee
        (try! (stx-transfer? resolution-fee tx-sender contract-owner))
        
        ;; Apply paradox resolution algorithm
        (let
            (
                (resolved-originality (apply-paradox-resolution (get originality-score work-data) (get derivative-level work-data)))
                (new-compliance-status (determine-compliance-status resolved-originality (get derivative-level work-data)))
            )
            ;; Update work data
            (map-set creative-works
                { work-id: work-id }
                (merge work-data {
                    originality-score: resolved-originality,
                    compliance-status: new-compliance-status,
                    paradox-resolved: true
                })
            )
            
            ;; Create audit record
            (create-audit-record work-id tx-sender resolution-method)
            
            ;; Update system stats
            (var-set total-paradoxes-resolved (+ (var-get total-paradoxes-resolved) u1))
            (var-set system-revenue (+ (var-get system-revenue) resolution-fee))
            
            (ok { 
                work-id: work-id,
                resolved-originality: resolved-originality,
                compliance-status: new-compliance-status
            })
        )
    )
)

;; Add originality source to a work
(define-public (add-originality-source (work-id (string-ascii 64)) (source-index uint) (source-hash (string-ascii 128)) (influence-percentage uint) (source-type (string-ascii 32)))
    (let
        (
            (work-data (unwrap! (map-get? creative-works { work-id: work-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get creator work-data)) err-unauthorized)
        (asserts! (<= influence-percentage u100) err-invalid-input)
        (asserts! (> (len source-hash) u0) err-invalid-input)
        
        (map-set originality-sources
            { work-id: work-id, source-index: source-index }
            {
                source-hash: source-hash,
                influence-percentage: influence-percentage,
                source-type: source-type
            }
        )
        
        (ok true)
    )
)

;; Update compliance threshold (owner only)
(define-public (update-compliance-threshold (new-threshold uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-threshold max-originality-score) err-invalid-input)
        (var-set compliance-threshold new-threshold)
        (ok new-threshold)
    )
)

;; Read-only functions

;; Get work details
(define-read-only (get-work-details (work-id (string-ascii 64)))
    (map-get? creative-works { work-id: work-id })
)

;; Get creator statistics
(define-read-only (get-creator-stats (creator principal))
    (map-get? creator-stats { creator: creator })
)

;; Get originality source
(define-read-only (get-originality-source (work-id (string-ascii 64)) (source-index uint))
    (map-get? originality-sources { work-id: work-id, source-index: source-index })
)

;; Check originality score for content
(define-read-only (check-originality (content-hash (string-ascii 128)))
    (calculate-originality-score content-hash)
)

;; Get system statistics
(define-read-only (get-system-stats)
    {
        total-works-submitted: (var-get total-works-submitted),
        total-paradoxes-resolved: (var-get total-paradoxes-resolved),
        system-revenue: (var-get system-revenue),
        compliance-threshold: (var-get compliance-threshold)
    }
)

;; Calculate paradox index
(define-read-only (calculate-paradox-index (originality-score uint) (derivative-level uint))
    (let
        (
            (paradox-factor (if (and (> originality-score u80) (> derivative-level u40))
                u100
                (+ (* originality-score u60) (* derivative-level u40) (/ (* originality-score derivative-level) u100))
            ))
        )
        (if (<= paradox-factor u100) paradox-factor u100)
    )
)

;; Private functions

;; Calculate originality score based on content hash
(define-private (calculate-originality-score (content-hash (string-ascii 128)))
    (let
        (
            (hash-length (len content-hash))
            (hash-checksum (+ hash-length (* hash-length u17)))
            (base-score (mod hash-checksum u101))
        )
        (if (< base-score u20) u20 base-score)
    )
)

;; Calculate derivative level
(define-private (calculate-derivative-level (content-hash (string-ascii 128)))
    (let
        (
            (hash-length (len content-hash))
            (derivative-base (* hash-length u7))
            (derivative-score (mod derivative-base u81))
        )
        (+ derivative-score u20)
    )
)

;; Apply paradox resolution algorithm
(define-private (apply-paradox-resolution (originality uint) (derivative uint))
    (let
        (
            (paradox-index (calculate-paradox-index originality derivative))
            (resolution-factor (/ paradox-index u10))
            (resolved-score (+ originality resolution-factor))
        )
        (if (<= resolved-score max-originality-score) resolved-score max-originality-score)
    )
)

;; Determine compliance status
(define-private (determine-compliance-status (originality uint) (derivative uint))
    (if (and (>= originality (var-get compliance-threshold)) (>= derivative min-derivative-threshold))
        "compliant"
        "non-compliant"
    )
)

;; Update creator statistics
(define-private (update-creator-stats (creator principal) (fee-paid uint))
    (let
        (
            (current-stats (default-to 
                { total-submissions: u0, total-approved: u0, total-paradoxes-resolved: u0, reputation-score: u0, total-fees-paid: u0 }
                (map-get? creator-stats { creator: creator })
            ))
        )
        (map-set creator-stats
            { creator: creator }
            {
                total-submissions: (+ (get total-submissions current-stats) u1),
                total-approved: (get total-approved current-stats),
                total-paradoxes-resolved: (get total-paradoxes-resolved current-stats),
                reputation-score: (+ (get reputation-score current-stats) u10),
                total-fees-paid: (+ (get total-fees-paid current-stats) fee-paid)
            }
        )
    )
)

;; Create audit record
(define-private (create-audit-record (work-id (string-ascii 64)) (auditor principal) (resolution-method (string-ascii 64)))
    (let
        (
            (audit-id (var-get total-paradoxes-resolved))
        )
        (map-set compliance-audits
            { audit-id: audit-id }
            {
                work-id: work-id,
                auditor: auditor,
                audit-timestamp: stacks-block-height,
                compliance-score: u85,
                paradox-detected: true,
                resolution-method: resolution-method
            }
        )
    )
)

