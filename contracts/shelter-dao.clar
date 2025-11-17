;; ShelterDAO - Blockchain Social Housing Allocation System
;; A transparent, fair, and decentralized system for allocating social housing
;; based on priority scoring, waiting time, and democratic governance

;; ====================
;; CONSTANTS
;; ====================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-PRIORITY (err u103))
(define-constant ERR-HOUSE-NOT-AVAILABLE (err u104))
(define-constant ERR-APPLICANT-NOT-ELIGIBLE (err u105))
(define-constant ERR-INVALID-VOTE (err u106))
(define-constant ERR-VOTING-PERIOD-ENDED (err u107))
(define-constant ERR-ALREADY-VOTED (err u108))
(define-constant ERR-INSUFFICIENT-BALANCE (err u109))
(define-constant ERR-ALLOCATION-EXISTS (err u110))

;; Priority levels
(define-constant PRIORITY-EMERGENCY u5)
(define-constant PRIORITY-HIGH u4)
(define-constant PRIORITY-MEDIUM u3)
(define-constant PRIORITY-LOW u2)
(define-constant PRIORITY-STANDARD u1)

;; House types
(define-constant HOUSE-TYPE-STUDIO u1)
(define-constant HOUSE-TYPE-ONE-BED u2)
(define-constant HOUSE-TYPE-TWO-BED u3)
(define-constant HOUSE-TYPE-THREE-BED u4)
(define-constant HOUSE-TYPE-FAMILY u5)

;; Voting duration (blocks)
(define-constant VOTING-DURATION u2016) ;; ~2 weeks in blocks

;; ====================
;; DATA VARIABLES
;; ====================

(define-data-var next-application-id uint u1)
(define-data-var next-house-id uint u1)
(define-data-var next-allocation-id uint u1)
(define-data-var total-houses uint u0)
(define-data-var available-houses uint u0)
(define-data-var governance-fee uint u1000000) ;; 1 STX in microSTX

;; ====================
;; DATA MAPS
;; ====================

;; Housing applications
(define-map applications
    { application-id: uint }
    {
        applicant: principal,
        priority-score: uint,
        household-size: uint,
        income-verified: bool,
        application-date: uint,
        status: (string-ascii 20),
        special-needs: bool,
        local-connection: bool,
        emergency-status: bool
    }
)

;; Housing inventory
(define-map houses
    { house-id: uint }
    {
        property-address: (string-ascii 200),
        house-type: uint,
        bedrooms: uint,
        rent-amount: uint,
        available: bool,
        accessibility-features: bool,
        location-score: uint,
        created-date: uint
    }
)

;; Housing allocations
(define-map allocations
    { allocation-id: uint }
    {
        house-id: uint,
        application-id: uint,
        allocation-date: uint,
        lease-start-date: uint,
        lease-duration: uint,
        monthly-rent: uint,
        deposit-amount: uint,
        status: (string-ascii 20)
    }
)

;; Waiting list with priority queue
(define-map waiting-list
    { position: uint }
    {
        application-id: uint,
        priority-score: uint,
        wait-time: uint,
        last-updated: uint
    }
)

;; Governance proposals for disputed allocations
(define-map governance-proposals
    { proposal-id: uint }
    {
        proposer: principal,
        allocation-id: uint,
        reason: (string-ascii 500),
        votes-for: uint,
        votes-against: uint,
        voting-end: uint,
        executed: bool,
        proposal-fee: uint
    }
)

;; Voter tracking
(define-map votes
    { proposal-id: uint, voter: principal }
    { vote: bool, vote-weight: uint }
)

;; Application history for transparency
(define-map application-history
    { application-id: uint, event-id: uint }
    {
        event-type: (string-ascii 50),
        event-date: uint,
        details: (string-ascii 200),
        updated-by: principal
    }
)

;; Community validators (for income/status verification)
(define-map validators
    { validator: principal }
    {
        active: bool,
        verifications-completed: uint,
        reputation-score: uint,
        stake-amount: uint
    }
)

;; ====================
;; PRIVATE FUNCTIONS
;; ====================

(define-private (calculate-priority-score (household-size uint) (income-verified bool) 
                                        (special-needs bool) (local-connection bool) 
                                        (emergency-status bool) (wait-time uint))
    (let (
        (base-score u10)
        (household-bonus (* household-size u5))
        (income-bonus (if income-verified u20 u0))
        (special-needs-bonus (if special-needs u30 u0))
        (local-bonus (if local-connection u15 u0))
        (emergency-bonus (if emergency-status u50 u0))
        (wait-bonus (/ wait-time u100)) ;; 1 point per ~100 blocks waited
    )
        (+ base-score household-bonus income-bonus special-needs-bonus 
           local-bonus emergency-bonus wait-bonus)
    )
)

(define-private (update-waiting-list-positions)
    ;; This is a simplified version - in practice would need more complex sorting
    (ok true)
)

(define-private (get-next-application-id)
    (let (
        (current-id (var-get next-application-id))
    )
        (var-set next-application-id (+ current-id u1))
        current-id
    )
)

(define-private (get-next-house-id)
    (let (
        (current-id (var-get next-house-id))
    )
        (var-set next-house-id (+ current-id u1))
        current-id
    )
)

(define-private (get-next-allocation-id)
    (let (
        (current-id (var-get next-allocation-id))
    )
        (var-set next-allocation-id (+ current-id u1))
        current-id
    )
)

;; ====================
;; PUBLIC FUNCTIONS - APPLICATION MANAGEMENT
;; ====================

(define-public (submit-housing-application 
                (household-size uint)
                (special-needs bool)
                (local-connection bool)
                (emergency-status bool))
    (let (
        (application-id (get-next-application-id))
        (current-block stacks-block-height)
        (priority-score (calculate-priority-score household-size false special-needs 
                                                local-connection emergency-status u0))
    )
        (asserts! (> household-size u0) ERR-INVALID-PRIORITY)
        (asserts! (<= household-size u10) ERR-INVALID-PRIORITY)
        
        (map-set applications
            { application-id: application-id }
            {
                applicant: tx-sender,
                priority-score: priority-score,
                household-size: household-size,
                income-verified: false,
                application-date: current-block,
                status: "pending",
                special-needs: special-needs,
                local-connection: local-connection,
                emergency-status: emergency-status
            }
        )
        
        ;; Add to application history
        (map-set application-history
            { application-id: application-id, event-id: u1 }
            {
                event-type: "application-submitted",
                event-date: current-block,
                details: "Initial housing application submitted",
                updated-by: tx-sender
            }
        )
        
        (ok application-id)
    )
)

(define-public (verify-income (application-id uint) (verified bool))
    (let (
        (application (unwrap! (map-get? applications { application-id: application-id }) 
                              ERR-NOT-FOUND))
        (validator-info (map-get? validators { validator: tx-sender }))
    )
        ;; Only active validators can verify income
        (asserts! (and (is-some validator-info) 
                      (get active (unwrap-panic validator-info))) 
                  ERR-OWNER-ONLY)
        
        (let (
            (updated-application (merge application { income-verified: verified }))
            (new-priority-score (calculate-priority-score 
                                (get household-size application)
                                verified
                                (get special-needs application)
                                (get local-connection application)
                                (get emergency-status application)
                                (- stacks-block-height (get application-date application))))
        )
            (map-set applications
                { application-id: application-id }
                (merge updated-application { priority-score: new-priority-score })
            )
            
            ;; Update validator stats
            (map-set validators
                { validator: tx-sender }
                (merge (unwrap-panic validator-info) 
                       { verifications-completed: (+ (get verifications-completed 
                                                      (unwrap-panic validator-info)) u1) })
            )
            
            (ok true)
        )
    )
)

;; ====================
;; PUBLIC FUNCTIONS - HOUSE MANAGEMENT
;; ====================

(define-public (register-house 
                (property-address (string-ascii 200))
                (house-type uint)
                (bedrooms uint)
                (rent-amount uint)
                (accessibility-features bool)
                (location-score uint))
    (let (
        (house-id (get-next-house-id))
        (current-block stacks-block-height)
    )
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        (asserts! (and (>= house-type HOUSE-TYPE-STUDIO) 
                      (<= house-type HOUSE-TYPE-FAMILY)) ERR-INVALID-PRIORITY)
        (asserts! (> bedrooms u0) ERR-INVALID-PRIORITY)
        (asserts! (> rent-amount u0) ERR-INVALID-PRIORITY)
        
        (map-set houses
            { house-id: house-id }
            {
                property-address: property-address,
                house-type: house-type,
                bedrooms: bedrooms,
                rent-amount: rent-amount,
                available: true,
                accessibility-features: accessibility-features,
                location-score: location-score,
                created-date: current-block
            }
        )
        
        (var-set total-houses (+ (var-get total-houses) u1))
        (var-set available-houses (+ (var-get available-houses) u1))
        
        (ok house-id)
    )
)

(define-public (update-house-availability (house-id uint) (available bool))
    (let (
        (house (unwrap! (map-get? houses { house-id: house-id }) ERR-NOT-FOUND))
        (current-availability (get available house))
    )
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        
        (map-set houses
            { house-id: house-id }
            (merge house { available: available })
        )
        
        ;; Update available houses counter
        (if (and (not current-availability) available)
            (begin
                (var-set available-houses (+ (var-get available-houses) u1))
                (ok true)
            )
            (if (and current-availability (not available))
                (begin
                    (var-set available-houses (- (var-get available-houses) u1))
                    (ok true)
                )
                (ok true)
            )
        )
    )
)

;; ====================
;; PUBLIC FUNCTIONS - ALLOCATION SYSTEM
;; ====================

(define-public (allocate-house (application-id uint) (house-id uint) 
                              (lease-start-date uint) (lease-duration uint)
                              (deposit-amount uint))
    (let (
        (application (unwrap! (map-get? applications { application-id: application-id }) 
                              ERR-NOT-FOUND))
        (house (unwrap! (map-get? houses { house-id: house-id }) ERR-NOT-FOUND))
        (allocation-id (get-next-allocation-id))
    )
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        (asserts! (get available house) ERR-HOUSE-NOT-AVAILABLE)
        (asserts! (get income-verified application) ERR-APPLICANT-NOT-ELIGIBLE)
        
        ;; Create allocation record
        (map-set allocations
            { allocation-id: allocation-id }
            {
                house-id: house-id,
                application-id: application-id,
                allocation-date: stacks-block-height,
                lease-start-date: lease-start-date,
                lease-duration: lease-duration,
                monthly-rent: (get rent-amount house),
                deposit-amount: deposit-amount,
                status: "allocated"
            }
        )
        
        ;; Update house availability
        (map-set houses
            { house-id: house-id }
            (merge house { available: false })
        )
        
        ;; Update application status
        (map-set applications
            { application-id: application-id }
            (merge application { status: "allocated" })
        )
        
        ;; Update counters
        (var-set available-houses (- (var-get available-houses) u1))
        
        ;; Add to history
        (map-set application-history
            { application-id: application-id, event-id: u2 }
            {
                event-type: "house-allocated",
                event-date: stacks-block-height,
                details: "House successfully allocated to applicant",
                updated-by: tx-sender
            }
        )
        
        (ok allocation-id)
    )
)

;; ====================
;; PUBLIC FUNCTIONS - GOVERNANCE
;; ====================

(define-public (create-governance-proposal (allocation-id uint) 
                                         (reason (string-ascii 500)))
    (let (
        (allocation (unwrap! (map-get? allocations { allocation-id: allocation-id }) 
                             ERR-NOT-FOUND))
        (proposal-id (var-get next-allocation-id)) ;; Reusing counter for simplicity
        (fee-amount (var-get governance-fee))
    )
        ;; Charge governance fee to prevent spam
        (try! (stx-transfer? fee-amount tx-sender CONTRACT-OWNER))
        
        (map-set governance-proposals
            { proposal-id: proposal-id }
            {
                proposer: tx-sender,
                allocation-id: allocation-id,
                reason: reason,
                votes-for: u0,
                votes-against: u0,
                voting-end: (+ stacks-block-height VOTING-DURATION),
                executed: false,
                proposal-fee: fee-amount
            }
        )
        
        (var-set next-allocation-id (+ proposal-id u1))
        (ok proposal-id)
    )
)

(define-public (vote-on-proposal (proposal-id uint) (vote-for bool) (vote-weight uint))
    (let (
        (proposal (unwrap! (map-get? governance-proposals { proposal-id: proposal-id }) 
                           ERR-NOT-FOUND))
        (existing-vote (map-get? votes { proposal-id: proposal-id, voter: tx-sender }))
    )
        (asserts! (is-none existing-vote) ERR-ALREADY-VOTED)
        (asserts! (<= stacks-block-height (get voting-end proposal)) ERR-VOTING-PERIOD-ENDED)
        (asserts! (> vote-weight u0) ERR-INVALID-VOTE)
        
        ;; Record vote
        (map-set votes
            { proposal-id: proposal-id, voter: tx-sender }
            { vote: vote-for, vote-weight: vote-weight }
        )
        
        ;; Update proposal vote counts
        (if vote-for
            (map-set governance-proposals
                { proposal-id: proposal-id }
                (merge proposal { votes-for: (+ (get votes-for proposal) vote-weight) })
            )
            (map-set governance-proposals
                { proposal-id: proposal-id }
                (merge proposal { votes-against: (+ (get votes-against proposal) vote-weight) })
            )
        )
        
        (ok true)
    )
)

;; ====================
;; READ-ONLY FUNCTIONS
;; ====================

(define-read-only (get-application (application-id uint))
    (map-get? applications { application-id: application-id })
)

(define-read-only (get-house (house-id uint))
    (map-get? houses { house-id: house-id })
)

(define-read-only (get-allocation (allocation-id uint))
    (map-get? allocations { allocation-id: allocation-id })
)

(define-read-only (get-housing-stats)
    {
        total-houses: (var-get total-houses),
        available-houses: (var-get available-houses),
        total-applications: (- (var-get next-application-id) u1),
        total-allocations: (- (var-get next-allocation-id) u1)
    }
)

(define-read-only (get-governance-proposal (proposal-id uint))
    (map-get? governance-proposals { proposal-id: proposal-id })
)

(define-read-only (get-validator-info (validator principal))
    (map-get? validators { validator: validator })
)

(define-read-only (calculate-waiting-position (application-id uint))
    ;; Simplified calculation - would need more complex logic in production
    (let (
        (application (unwrap! (map-get? applications { application-id: application-id }) 
                              (err u0)))
        (priority (get priority-score application))
        (wait-time (- stacks-block-height (get application-date application)))
    )
        (ok (+ priority wait-time))
    )
)

(define-read-only (is-eligible-for-house-type (application-id uint) (house-type uint))
    (let (
        (application (unwrap! (map-get? applications { application-id: application-id }) 
                              (err false)))
        (household-size (get household-size application))
        (special-needs (get special-needs application))
    )
        (if (and (is-eq house-type HOUSE-TYPE-STUDIO) (<= household-size u1))
            (ok true)
            (if (and (is-eq house-type HOUSE-TYPE-ONE-BED) (<= household-size u2))
                (ok true)
                (if (and (is-eq house-type HOUSE-TYPE-TWO-BED) (<= household-size u3))
                    (ok true)
                    (if (and (is-eq house-type HOUSE-TYPE-THREE-BED) (<= household-size u4))
                        (ok true)
                        (if (and (is-eq house-type HOUSE-TYPE-FAMILY) (>= household-size u3))
                            (ok true)
                            (ok false)
                        )
                    )
                )
            )
        )
    )
)

;; ====================
;; VALIDATOR MANAGEMENT
;; ====================

(define-public (register-validator (stake-amount uint))
    (begin
        (asserts! (> stake-amount u10000000) ERR-INSUFFICIENT-BALANCE) ;; Minimum 10 STX stake
        (try! (stx-transfer? stake-amount tx-sender CONTRACT-OWNER))
        
        (map-set validators
            { validator: tx-sender }
            {
                active: true,
                verifications-completed: u0,
                reputation-score: u100,
                stake-amount: stake-amount
            }
        )
        
        (ok true)
    )
)
