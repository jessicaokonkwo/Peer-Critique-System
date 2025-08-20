;; Academic Review Incentive Protocol
;; A decentralized smart contract that creates a transparent peer review ecosystem
;; for academic publications with automated incentive distribution based on review quality

;; ERROR CONSTANTS
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-RESOURCE-NOT-FOUND (err u101))
(define-constant ERR-DUPLICATE-ENTRY-EXISTS (err u102))
(define-constant ERR-INVALID-PARAMETERS (err u103))
(define-constant ERR-INSUFFICIENT-CONTRACT-BALANCE (err u104))
(define-constant ERR-REVIEW-ALREADY-COMPLETED (err u105))
(define-constant ERR-SUBMISSION-DEADLINE-EXPIRED (err u106))
(define-constant ERR-MANUSCRIPT-STATUS-INVALID (err u107))
(define-constant ERR-REVIEWER-NOT-ASSIGNED (err u108))
(define-constant ERR-RATING-OUT-OF-BOUNDS (err u109))
(define-constant ERR-REWARD-ALREADY-DISTRIBUTED (err u110))
(define-constant ERR-INVALID-PRINCIPAL (err u111))
(define-constant ERR-INVALID-HASH (err u112))

;; PROTOCOL CONFIGURATION
(define-constant protocol-administrator tx-sender)

;; Manuscript status enumeration
(define-constant manuscript-status-awaiting-assignment u0)
(define-constant manuscript-status-under-peer-review u1)
(define-constant manuscript-status-review-complete u2)
(define-constant manuscript-status-rejected-by-admin u3)

;; Review quality scoring bounds
(define-constant minimum-quality-rating u1)
(define-constant maximum-quality-rating u5)
(define-constant high-quality-threshold u4)

;; Economic incentive structure (in microSTX)
(define-constant base-reviewer-compensation u1000000) ;; 1 STX base reward
(define-constant excellence-bonus-amount u500000)     ;; 0.5 STX quality bonus
(define-constant reputation-points-per-review u10)
(define-constant reputation-points-bonus u5)

;; Time constraints (blocks, approximately 1 week at 10min/block)
(define-constant standard-review-period-blocks u1008)
(define-constant minimum-required-peer-reviews u2)
(define-constant maximum-allowed-peer-reviews u10)

;; DATA STORAGE STRUCTURES
;; Academic reviewer profiles and credentials
(define-map peer-reviewer-registry
    { reviewer-address: principal }
    {
        academic-reputation-score: uint,
        total-completed-reviews: uint,
        registration-block-height: uint,
        account-status-active: bool,
        specialization-field: (string-ascii 50)
    }
)

;; Academic manuscript submissions and metadata
(define-map manuscript-submissions
    { manuscript-identifier: uint }
    {
        submitting-author: principal,
        manuscript-title: (string-ascii 150),
        content-hash-digest: (buff 32),
        submission-block-height: uint,
        peer-review-deadline: uint,
        current-manuscript-status: uint,
        target-reviewer-count: uint,
        completed-review-count: uint,
        aggregated-quality-score: uint,
        cumulative-rating-total: uint,
        research-field: (string-ascii 50)
    }
)

;; Reviewer assignment tracking and management
(define-map peer-review-assignments
    { manuscript-identifier: uint, assigned-reviewer: principal }
    {
        assignment-block-height: uint,
        review-completion-status: bool,
        assignment-expiry-block: uint
    }
)

;; Individual review submissions and evaluations
(define-map submitted-peer-reviews
    { manuscript-identifier: uint, reviewing-scholar: principal }
    {
        quality-rating-score: uint,
        review-content-hash: (buff 32),
        review-submission-block: uint,
        compensation-claim-status: bool,
        review-thoroughness-score: uint
    }
)

;; PROTOCOL STATE VARIABLES
(define-data-var next-manuscript-id-counter uint u1)
(define-data-var total-protocol-balance uint u0)
(define-data-var cumulative-manuscript-count uint u0)
(define-data-var registered-reviewer-count uint u0)
(define-data-var total-rewards-distributed uint u0)

;; VALIDATION HELPER FUNCTIONS
;; Validate that a principal is not the zero address and is properly formed
(define-private (is-valid-principal (address principal))
    (not (is-eq address 'SP000000000000000000002Q6VF78))
)

;; Validate that a buffer hash is not empty and has proper length
(define-private (is-valid-hash (hash (buff 32)))
    (and 
        (> (len hash) u0)
        (is-eq (len hash) u32)
    )
)

;; Validate string parameters are not empty and within bounds
(define-private (is-valid-string (text (string-ascii 250)))
    (and 
        (> (len text) u0)
        (<= (len text) u250)
    )
)

;; Validate manuscript identifier is within valid range
(define-private (is-valid-manuscript-id (manuscript-id uint))
    (and 
        (> manuscript-id u0)
        (< manuscript-id (var-get next-manuscript-id-counter))
    )
)

;; EVENT LOGGING SYSTEM
(define-private (emit-protocol-event 
    (event-category (string-ascii 60)) 
    (event-details (string-ascii 250))
    (involved-principal principal))
    (print { 
        event-type: event-category, 
        description: event-details, 
        participant: involved-principal,
        block-timestamp: stacks-block-height,
        contract-version: "v1.0"
    })
)

;; ADMINISTRATIVE PROTOCOL FUNCTIONS
;; Initialize protocol treasury with operational funds
(define-public (deposit-protocol-funds (funding-amount uint))
    (begin
        (asserts! (is-eq tx-sender protocol-administrator) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (> funding-amount u0) ERR-INVALID-PARAMETERS)
        
        (try! (stx-transfer? funding-amount tx-sender (as-contract tx-sender)))
        (var-set total-protocol-balance 
            (+ (var-get total-protocol-balance) funding-amount))
        
        (emit-protocol-event 
            "protocol-treasury-funded" 
            "Administrative funding deposited successfully" 
            tx-sender)
        (ok true)
    )
)

;; Administrative function to deactivate problematic reviewers
(define-public (deactivate-reviewer-account (target-reviewer principal))
    (begin
        ;; Validate the input principal
        (asserts! (is-valid-principal target-reviewer) ERR-INVALID-PRINCIPAL)
        (asserts! (is-eq tx-sender protocol-administrator) ERR-UNAUTHORIZED-ACCESS)
        
        (let ((reviewer-profile (unwrap! 
                (map-get? peer-reviewer-registry { reviewer-address: target-reviewer }) 
                ERR-RESOURCE-NOT-FOUND)))
            (asserts! (get account-status-active reviewer-profile) ERR-INVALID-PARAMETERS)
            
            (map-set peer-reviewer-registry
                { reviewer-address: target-reviewer }
                (merge reviewer-profile { account-status-active: false }))
            
            (emit-protocol-event 
                "reviewer-account-deactivated" 
                "Administrator deactivated reviewer account" 
                target-reviewer)
            (ok true)
        )
    )
)

;; =============================================================================
;; REVIEWER REGISTRATION AND MANAGEMENT
;; =============================================================================

;; Register as an academic peer reviewer in the protocol
(define-public (register-as-peer-reviewer (academic-specialization (string-ascii 50)))
    (let ((registering-scholar tx-sender))
        (asserts! (is-none (map-get? peer-reviewer-registry 
            { reviewer-address: registering-scholar })) ERR-DUPLICATE-ENTRY-EXISTS)
        (asserts! (> (len academic-specialization) u0) ERR-INVALID-PARAMETERS)
        (asserts! (<= (len academic-specialization) u50) ERR-INVALID-PARAMETERS)
        
        (map-set peer-reviewer-registry
            { reviewer-address: registering-scholar }
            {
                academic-reputation-score: u0,
                total-completed-reviews: u0,
                registration-block-height: stacks-block-height,
                account-status-active: true,
                specialization-field: academic-specialization
            }
        )
        
        (var-set registered-reviewer-count 
            (+ (var-get registered-reviewer-count) u1))
        
        (emit-protocol-event 
            "new-peer-reviewer-registered" 
            "Scholar registered for peer review participation" 
            registering-scholar)
        (ok true)
    )
)

;; Update reviewer specialization field
(define-public (update-specialization-field (new-specialization (string-ascii 50)))
    (let ((updating-reviewer tx-sender)
          (current-profile (unwrap! 
            (map-get? peer-reviewer-registry { reviewer-address: updating-reviewer }) 
            ERR-RESOURCE-NOT-FOUND)))
        (asserts! (> (len new-specialization) u0) ERR-INVALID-PARAMETERS)
        (asserts! (<= (len new-specialization) u50) ERR-INVALID-PARAMETERS)
        (asserts! (get account-status-active current-profile) ERR-UNAUTHORIZED-ACCESS)
        
        (map-set peer-reviewer-registry
            { reviewer-address: updating-reviewer }
            (merge current-profile { specialization-field: new-specialization }))
        
        (emit-protocol-event 
            "specialization-updated" 
            "Reviewer updated academic specialization" 
            updating-reviewer)
        (ok true)
    )
)

;; MANUSCRIPT SUBMISSION AND MANAGEMENT
;; Submit academic manuscript for peer review process
(define-public (submit-manuscript-for-review 
    (manuscript-title (string-ascii 150)) 
    (content-hash-digest (buff 32))
    (requested-reviewer-count uint)
    (research-discipline (string-ascii 50)))
    (let (
        (new-manuscript-id (var-get next-manuscript-id-counter))
        (manuscript-author tx-sender)
        (review-deadline (+ stacks-block-height standard-review-period-blocks))
    )
        ;; Validate all input parameters
        (asserts! (> (len manuscript-title) u0) ERR-INVALID-PARAMETERS)
        (asserts! (<= (len manuscript-title) u150) ERR-INVALID-PARAMETERS)
        (asserts! (is-valid-hash content-hash-digest) ERR-INVALID-HASH)
        (asserts! (> (len research-discipline) u0) ERR-INVALID-PARAMETERS)
        (asserts! (<= (len research-discipline) u50) ERR-INVALID-PARAMETERS)
        (asserts! (and (>= requested-reviewer-count minimum-required-peer-reviews) 
                       (<= requested-reviewer-count maximum-allowed-peer-reviews)) 
                  ERR-INVALID-PARAMETERS)
        
        (map-set manuscript-submissions
            { manuscript-identifier: new-manuscript-id }
            {
                submitting-author: manuscript-author,
                manuscript-title: manuscript-title,
                content-hash-digest: content-hash-digest,
                submission-block-height: stacks-block-height,
                peer-review-deadline: review-deadline,
                current-manuscript-status: manuscript-status-awaiting-assignment,
                target-reviewer-count: requested-reviewer-count,
                completed-review-count: u0,
                aggregated-quality-score: u0,
                cumulative-rating-total: u0,
                research-field: research-discipline
            }
        )
        
        (var-set next-manuscript-id-counter (+ new-manuscript-id u1))
        (var-set cumulative-manuscript-count (+ (var-get cumulative-manuscript-count) u1))
        
        (emit-protocol-event 
            "manuscript-submitted-for-review" 
            "New academic manuscript submitted to protocol" 
            manuscript-author)
        (ok new-manuscript-id)
    )
)

;; PEER REVIEW ASSIGNMENT SYSTEM
;; Assign qualified reviewer to specific manuscript
(define-public (assign-reviewer-to-manuscript 
    (manuscript-identifier uint) 
    (designated-reviewer principal))
    (begin
        ;; Validate inputs first
        (asserts! (is-valid-manuscript-id manuscript-identifier) ERR-INVALID-PARAMETERS)
        (asserts! (is-valid-principal designated-reviewer) ERR-INVALID-PRINCIPAL)
        (asserts! (is-eq tx-sender protocol-administrator) ERR-UNAUTHORIZED-ACCESS)
        
        (let ((target-manuscript (unwrap! 
                (map-get? manuscript-submissions { manuscript-identifier: manuscript-identifier }) 
                ERR-RESOURCE-NOT-FOUND))
              (reviewer-profile (unwrap! 
                (map-get? peer-reviewer-registry { reviewer-address: designated-reviewer }) 
                ERR-RESOURCE-NOT-FOUND))
              ;; Create safe variables to avoid using unchecked parameters
              (safe-manuscript-id manuscript-identifier)
              (safe-reviewer-addr designated-reviewer))
            
            (asserts! (get account-status-active reviewer-profile) ERR-INVALID-PARAMETERS)
            (asserts! (< stacks-block-height (get peer-review-deadline target-manuscript)) 
                      ERR-SUBMISSION-DEADLINE-EXPIRED)
            (asserts! (not (is-eq (get submitting-author target-manuscript) safe-reviewer-addr)) 
                      ERR-INVALID-PARAMETERS)
            (asserts! (is-none (map-get? peer-review-assignments 
                { manuscript-identifier: safe-manuscript-id, assigned-reviewer: safe-reviewer-addr })) 
                ERR-DUPLICATE-ENTRY-EXISTS)
            
            (map-set peer-review-assignments
                { manuscript-identifier: safe-manuscript-id, assigned-reviewer: safe-reviewer-addr }
                {
                    assignment-block-height: stacks-block-height,
                    review-completion-status: false,
                    assignment-expiry-block: (get peer-review-deadline target-manuscript)
                }
            )
            
            ;; Update manuscript status if this is first assignment
            (if (is-eq (get current-manuscript-status target-manuscript) 
                       manuscript-status-awaiting-assignment)
                (map-set manuscript-submissions
                    { manuscript-identifier: safe-manuscript-id }
                    (merge target-manuscript 
                        { current-manuscript-status: manuscript-status-under-peer-review }))
                true
            )
            
            (emit-protocol-event 
                "reviewer-assigned-to-manuscript" 
                "Peer reviewer assigned to academic manuscript" 
                safe-reviewer-addr)
            (ok true)
        )
    )
)

;; PEER REVIEW SUBMISSION SYSTEM
;; Submit comprehensive peer review evaluation
(define-public (submit-peer-review-evaluation 
    (manuscript-identifier uint) 
    (quality-rating-score uint) 
    (review-content-hash (buff 32))
    (thoroughness-rating uint))
    (let (
        (evaluating-reviewer tx-sender)
        ;; Validate manuscript ID first
        (safe-manuscript-id (begin 
            (asserts! (is-valid-manuscript-id manuscript-identifier) ERR-INVALID-PARAMETERS)
            manuscript-identifier))
        (target-manuscript (unwrap! 
            (map-get? manuscript-submissions { manuscript-identifier: safe-manuscript-id }) 
            ERR-RESOURCE-NOT-FOUND))
        (reviewer-assignment (unwrap! 
            (map-get? peer-review-assignments 
                { manuscript-identifier: safe-manuscript-id, assigned-reviewer: evaluating-reviewer }) 
            ERR-REVIEWER-NOT-ASSIGNED))
        (reviewer-credentials (unwrap! 
            (map-get? peer-reviewer-registry { reviewer-address: evaluating-reviewer }) 
            ERR-RESOURCE-NOT-FOUND))
    )
        ;; Validate all inputs
        (asserts! (and (>= quality-rating-score minimum-quality-rating) 
                       (<= quality-rating-score maximum-quality-rating)) 
                  ERR-RATING-OUT-OF-BOUNDS)
        (asserts! (and (>= thoroughness-rating u1) (<= thoroughness-rating u5)) 
                  ERR-RATING-OUT-OF-BOUNDS)
        (asserts! (is-valid-hash review-content-hash) ERR-INVALID-HASH)
        (asserts! (< stacks-block-height (get peer-review-deadline target-manuscript)) 
                  ERR-SUBMISSION-DEADLINE-EXPIRED)
        (asserts! (not (get review-completion-status reviewer-assignment)) 
                  ERR-REVIEW-ALREADY-COMPLETED)
        (asserts! (get account-status-active reviewer-credentials) ERR-UNAUTHORIZED-ACCESS)
        
        ;; Record the comprehensive review
        (map-set submitted-peer-reviews
            { manuscript-identifier: safe-manuscript-id, reviewing-scholar: evaluating-reviewer }
            {
                quality-rating-score: quality-rating-score,
                review-content-hash: review-content-hash,
                review-submission-block: stacks-block-height,
                compensation-claim-status: false,
                review-thoroughness-score: thoroughness-rating
            }
        )
        
        ;; Mark assignment as completed
        (map-set peer-review-assignments
            { manuscript-identifier: safe-manuscript-id, assigned-reviewer: evaluating-reviewer }
            (merge reviewer-assignment { review-completion-status: true })
        )
        
        ;; Update manuscript statistics and status
        (let (
            (updated-review-count (+ (get completed-review-count target-manuscript) u1))
            (updated-cumulative-rating (+ (get cumulative-rating-total target-manuscript) quality-rating-score))
            (updated-average-score (/ updated-cumulative-rating updated-review-count))
            (new-manuscript-status (if (>= updated-review-count (get target-reviewer-count target-manuscript)) 
                                     manuscript-status-review-complete 
                                     (get current-manuscript-status target-manuscript)))
        )
            (map-set manuscript-submissions
                { manuscript-identifier: safe-manuscript-id }
                (merge target-manuscript {
                    completed-review-count: updated-review-count,
                    cumulative-rating-total: updated-cumulative-rating,
                    aggregated-quality-score: updated-average-score,
                    current-manuscript-status: new-manuscript-status
                })
            )
        )
        
        ;; Enhance reviewer reputation and statistics
        (map-set peer-reviewer-registry
            { reviewer-address: evaluating-reviewer }
            (merge reviewer-credentials {
                total-completed-reviews: (+ (get total-completed-reviews reviewer-credentials) u1),
                academic-reputation-score: (+ (get academic-reputation-score reviewer-credentials) 
                                              reputation-points-per-review)
            })
        )
        
        (emit-protocol-event 
            "peer-review-evaluation-submitted" 
            "Comprehensive peer review submitted successfully" 
            evaluating-reviewer)
        (ok true)
    )
)

;; INCENTIVE DISTRIBUTION SYSTEM
;; Claim earned compensation for quality peer review
(define-public (claim-review-compensation (manuscript-identifier uint))
    (let (
        (claiming-reviewer tx-sender)
        ;; Validate manuscript ID first
        (safe-manuscript-id (begin 
            (asserts! (is-valid-manuscript-id manuscript-identifier) ERR-INVALID-PARAMETERS)
            manuscript-identifier))
        (submitted-review (unwrap! 
            (map-get? submitted-peer-reviews 
                { manuscript-identifier: safe-manuscript-id, reviewing-scholar: claiming-reviewer }) 
            ERR-RESOURCE-NOT-FOUND))
        (target-manuscript (unwrap! 
            (map-get? manuscript-submissions { manuscript-identifier: safe-manuscript-id }) 
            ERR-RESOURCE-NOT-FOUND))
        (reviewer-profile (unwrap! 
            (map-get? peer-reviewer-registry { reviewer-address: claiming-reviewer }) 
            ERR-RESOURCE-NOT-FOUND))
    )
        (asserts! (not (get compensation-claim-status submitted-review)) ERR-REWARD-ALREADY-DISTRIBUTED)
        (asserts! (is-eq (get current-manuscript-status target-manuscript) 
                          manuscript-status-review-complete) ERR-MANUSCRIPT-STATUS-INVALID)
        
        (let (
            (base-compensation base-reviewer-compensation)
            (quality-excellence-bonus (if (>= (get quality-rating-score submitted-review) 
                                              high-quality-threshold) 
                                        excellence-bonus-amount u0))
            (thoroughness-bonus (if (>= (get review-thoroughness-score submitted-review) u4) 
                                  (/ excellence-bonus-amount u2) u0))
            (total-compensation (+ base-compensation quality-excellence-bonus thoroughness-bonus))
        )
            (asserts! (>= (var-get total-protocol-balance) total-compensation) 
                      ERR-INSUFFICIENT-CONTRACT-BALANCE)
            
            ;; Transfer earned compensation
            (try! (as-contract (stx-transfer? total-compensation tx-sender claiming-reviewer)))
            (var-set total-protocol-balance (- (var-get total-protocol-balance) total-compensation))
            (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) total-compensation))
            
            ;; Mark compensation as distributed
            (map-set submitted-peer-reviews
                { manuscript-identifier: safe-manuscript-id, reviewing-scholar: claiming-reviewer }
                (merge submitted-review { compensation-claim-status: true })
            )
            
            ;; Award additional reputation points for claiming
            (map-set peer-reviewer-registry
                { reviewer-address: claiming-reviewer }
                (merge reviewer-profile {
                    academic-reputation-score: (+ (get academic-reputation-score reviewer-profile) 
                                                  reputation-points-bonus)
                })
            )
            
            (emit-protocol-event 
                "review-compensation-distributed" 
                "Peer review compensation claimed successfully" 
                claiming-reviewer)
            (ok total-compensation)
        )
    )
)

;; PROTOCOL QUERY INTERFACE
;; Retrieve comprehensive reviewer profile information
(define-read-only (get-reviewer-profile (reviewer-address principal))
    (map-get? peer-reviewer-registry { reviewer-address: reviewer-address })
)

;; Retrieve detailed manuscript submission information
(define-read-only (get-manuscript-details (manuscript-identifier uint))
    (map-get? manuscript-submissions { manuscript-identifier: manuscript-identifier })
)

;; Retrieve specific peer review evaluation details
(define-read-only (get-review-evaluation-details (manuscript-identifier uint) (reviewer-address principal))
    (map-get? submitted-peer-reviews 
        { manuscript-identifier: manuscript-identifier, reviewing-scholar: reviewer-address })
)

;; Check reviewer assignment status for manuscript
(define-read-only (get-assignment-details (manuscript-identifier uint) (reviewer-address principal))
    (map-get? peer-review-assignments 
        { manuscript-identifier: manuscript-identifier, assigned-reviewer: reviewer-address })
)

;; Verify if reviewer is properly assigned to manuscript
(define-read-only (verify-reviewer-assignment (manuscript-identifier uint) (reviewer-address principal))
    (is-some (map-get? peer-review-assignments 
        { manuscript-identifier: manuscript-identifier, assigned-reviewer: reviewer-address }))
)

;; Retrieve comprehensive protocol statistics
(define-read-only (get-protocol-statistics)
    {
        total-manuscripts-submitted: (var-get cumulative-manuscript-count),
        registered-peer-reviewers: (var-get registered-reviewer-count),
        current-treasury-balance: (var-get total-protocol-balance),
        next-manuscript-identifier: (var-get next-manuscript-id-counter),
        total-compensation-distributed: (var-get total-rewards-distributed)
    }
)

;; Calculate potential compensation for review quality
(define-read-only (calculate-potential-compensation 
    (quality-rating uint) 
    (thoroughness-rating uint))
    (let (
        (base-amount base-reviewer-compensation)
        (quality-bonus (if (>= quality-rating high-quality-threshold) excellence-bonus-amount u0))
        (thoroughness-bonus (if (>= thoroughness-rating u4) (/ excellence-bonus-amount u2) u0))
    )
        (+ base-amount quality-bonus thoroughness-bonus)
    )
)

;; Check current manuscript review status
(define-read-only (get-manuscript-status (manuscript-identifier uint))
    (match (map-get? manuscript-submissions { manuscript-identifier: manuscript-identifier })
        manuscript-data (get current-manuscript-status manuscript-data)
        u999 ;; Status indicator for non-existent manuscript
    )
)

;; Verify if review submission period is still active
(define-read-only (is-review-period-active (manuscript-identifier uint))
    (match (map-get? manuscript-submissions { manuscript-identifier: manuscript-identifier })
        manuscript-data (< stacks-block-height (get peer-review-deadline manuscript-data))
        false
    )
)

;; Check if reviewer has pending review obligations
(define-read-only (has-pending-review-assignment (manuscript-identifier uint) (reviewer-address principal))
    (match (map-get? peer-review-assignments 
            { manuscript-identifier: manuscript-identifier, assigned-reviewer: reviewer-address })
        assignment-data (not (get review-completion-status assignment-data))
        false
    )
)

;; Verify administrative privileges
(define-read-only (verify-administrator-privileges (caller-address principal))
    (is-eq caller-address protocol-administrator)
)

;; Get manuscript author information
(define-read-only (get-manuscript-author (manuscript-identifier uint))
    (match (map-get? manuscript-submissions { manuscript-identifier: manuscript-identifier })
        manuscript-data (some (get submitting-author manuscript-data))
        none
    )
)