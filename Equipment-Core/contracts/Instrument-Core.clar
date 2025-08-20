;; LabGear Rental Protocol
;; A decentralized marketplace for laboratory equipment rentals with tokenized payments
;; Enables researchers and institutions to rent/lease scientific equipment securely

;; CONTRACT GOVERNANCE & ACCESS CONTROL
(define-constant contract-deployer tx-sender)

;; Error definitions - standardized error handling
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-INVALID-EQUIPMENT-OWNER (err u101))
(define-constant ERR-EQUIPMENT-NOT-EXISTS (err u102))
(define-constant ERR-EQUIPMENT-UNAVAILABLE (err u103))
(define-constant ERR-RENTAL-RECORD-NOT-FOUND (err u104))
(define-constant ERR-RENTAL-STATUS-INACTIVE (err u105))
(define-constant ERR-PAYMENT-AMOUNT-INSUFFICIENT (err u106))
(define-constant ERR-RENTAL-PERIOD-EXPIRED (err u107))
(define-constant ERR-EQUIPMENT-ALREADY-REGISTERED (err u108))
(define-constant ERR-INVALID-RENTAL-DURATION (err u109))
(define-constant ERR-TOKEN-TRANSFER-FAILED (err u110))
(define-constant ERR-SELF-RENTAL-PROHIBITED (err u111))
(define-constant ERR-COLLECTION-CAPACITY-EXCEEDED (err u112))
(define-constant ERR-INVALID-INPUT-PARAMETERS (err u113))

;; Equipment operational states
(define-constant equipment-status-available u1)
(define-constant equipment-status-currently-rented u2)
(define-constant equipment-status-under-maintenance u3)
(define-constant equipment-status-decommissioned u4)

;; Rental lifecycle states
(define-constant rental-state-active u1)
(define-constant rental-state-completed u2)
(define-constant rental-state-cancelled u3)
(define-constant rental-state-overdue u4)

;; Platform configuration
(define-constant platform-fee-percentage u5) ;; 5% platform fee
(define-constant maximum-equipment-per-owner u50)
(define-constant maximum-rentals-per-user u100)
(define-constant blocks-per-day-estimate u144) ;; Approximate blocks per day

;; INPUT VALIDATION HELPERS
;; Validate string inputs are not empty and contain only valid characters
(define-private (validate-string-input (input (string-ascii 256)))
    (and 
        (> (len input) u0)
        (<= (len input) u256)
    )
)

;; Validate category string
(define-private (validate-category-input (input (string-ascii 32)))
    (and 
        (> (len input) u0)
        (<= (len input) u32)
    )
)

;; Validate equipment identifier exists and is valid
(define-private (validate-equipment-exists (equipment-id uint))
    (and 
        (> equipment-id u0)
        (is-some (map-get? laboratory-equipment-registry { equipment-identifier: equipment-id }))
    )
)

;; STATE MANAGEMENT
;; Global counters for unique identification
(define-data-var total-equipment-registered uint u0)
(define-data-var total-rental-transactions uint u0)
(define-data-var accumulated-platform-fees uint u0)

;; CORE DATA STRUCTURES
;; Primary equipment registry
(define-map laboratory-equipment-registry
    { equipment-identifier: uint }
    {
        equipment-name: (string-ascii 64),
        detailed-description: (string-ascii 256),
        equipment-owner-principal: principal,
        daily-rental-rate-microSTX: uint,
        current-operational-status: uint,
        equipment-category-type: (string-ascii 32),
        registration-block-height: uint,
        total-rental-sessions: uint
    }
)

;; Rental transaction ledger
(define-map rental-transaction-ledger
    { rental-transaction-id: uint }
    {
        rented-equipment-id: uint,
        renter-principal: principal,
        rental-start-block: uint,
        rental-end-block: uint,
        total-payment-amount: uint,
        current-rental-status: uint,
        security-deposit-amount: uint,
        late-fee-accumulated: uint
    }
)

;; Equipment availability tracking system
(define-map equipment-availability-tracker
    { equipment-identifier: uint }
    { 
        is-currently-available: bool,
        next-available-block: uint,
        maintenance-scheduled: bool
    }
)

;; User activity and history tracking
(define-map user-rental-activity-log
    { user-principal: principal }
    { 
        user-rental-history: (list 100 uint),
        total-rentals-completed: uint,
        total-amount-spent: uint,
        user-reputation-score: uint
    }
)

;; Equipment owner portfolio management
(define-map equipment-owner-portfolio
    { owner-principal: principal }
    { 
        owned-equipment-collection: (list 50 uint),
        total-earnings-accumulated: uint,
        equipment-count: uint,
        owner-reputation-score: uint
    }
)

;; Equipment performance analytics
(define-map equipment-performance-metrics
    { equipment-identifier: uint }
    {
        total-revenue-generated: uint,
        utilization-rate-percentage: uint,
        average-rental-duration: uint,
        last-maintenance-block: uint
    }
)

;; EQUIPMENT REGISTRATION & MANAGEMENT
;; Register new laboratory equipment on the platform
(define-public (register-laboratory-equipment 
    (equipment-name (string-ascii 64))
    (detailed-description (string-ascii 256))
    (daily-rental-rate-microSTX uint)
    (equipment-category-type (string-ascii 32))
)
    (let 
        (
            (new-equipment-id (+ (var-get total-equipment-registered) u1))
            (current-owner-portfolio (default-to 
                { 
                    owned-equipment-collection: (list),
                    total-earnings-accumulated: u0,
                    equipment-count: u0,
                    owner-reputation-score: u100
                } 
                (map-get? equipment-owner-portfolio { owner-principal: tx-sender })
            ))
            (updated-equipment-list (unwrap! 
                (as-max-len? 
                    (append (get owned-equipment-collection current-owner-portfolio) new-equipment-id) 
                    u50
                ) 
                ERR-COLLECTION-CAPACITY-EXCEEDED
            ))
        )
        
        ;; Validate input parameters
        (asserts! (> daily-rental-rate-microSTX u0) ERR-INVALID-RENTAL-DURATION)
        (asserts! (> (len equipment-name) u0) ERR-INVALID-INPUT-PARAMETERS)
        (asserts! (validate-string-input detailed-description) ERR-INVALID-INPUT-PARAMETERS)
        (asserts! (validate-category-input equipment-category-type) ERR-INVALID-INPUT-PARAMETERS)
        
        ;; Increment global equipment counter
        (var-set total-equipment-registered new-equipment-id)
        
        ;; Register equipment in main registry
        (map-set laboratory-equipment-registry
            { equipment-identifier: new-equipment-id }
            {
                equipment-name: equipment-name,
                detailed-description: detailed-description,
                equipment-owner-principal: tx-sender,
                daily-rental-rate-microSTX: daily-rental-rate-microSTX,
                current-operational-status: equipment-status-available,
                equipment-category-type: equipment-category-type,
                registration-block-height: stacks-block-height,
                total-rental-sessions: u0
            }
        )
        
        ;; Initialize equipment availability
        (map-set equipment-availability-tracker
            { equipment-identifier: new-equipment-id }
            { 
                is-currently-available: true,
                next-available-block: stacks-block-height,
                maintenance-scheduled: false
            }
        )
        
        ;; Initialize performance metrics
        (map-set equipment-performance-metrics
            { equipment-identifier: new-equipment-id }
            {
                total-revenue-generated: u0,
                utilization-rate-percentage: u0,
                average-rental-duration: u0,
                last-maintenance-block: stacks-block-height
            }
        )
        
        ;; Update owner's portfolio
        (map-set equipment-owner-portfolio
            { owner-principal: tx-sender }
            (merge current-owner-portfolio {
                owned-equipment-collection: updated-equipment-list,
                equipment-count: (+ (get equipment-count current-owner-portfolio) u1)
            })
        )
        
        (ok new-equipment-id)
    )
)

;; Update equipment rental pricing
(define-public (modify-equipment-rental-rate 
    (equipment-identifier uint) 
    (new-daily-rate-microSTX uint)
)
    (let 
        (
            (equipment-details (unwrap! 
                (map-get? laboratory-equipment-registry { equipment-identifier: equipment-identifier }) 
                ERR-EQUIPMENT-NOT-EXISTS
            ))
        )
        
        ;; Validate input parameters
        (asserts! (validate-equipment-exists equipment-identifier) ERR-EQUIPMENT-NOT-EXISTS)
        (asserts! (> new-daily-rate-microSTX u0) ERR-INVALID-RENTAL-DURATION)
        
        ;; Verify equipment ownership
        (asserts! (is-eq tx-sender (get equipment-owner-principal equipment-details)) ERR-INVALID-EQUIPMENT-OWNER)
        
        ;; Update rental rate
        (map-set laboratory-equipment-registry
            { equipment-identifier: equipment-identifier }
            (merge equipment-details { daily-rental-rate-microSTX: new-daily-rate-microSTX })
        )
        
        (ok true)
    )
)

;; Toggle equipment maintenance status
(define-public (toggle-equipment-maintenance-mode 
    (equipment-identifier uint) 
    (enable-maintenance-mode bool)
)
    (let 
        (
            (equipment-details (unwrap! 
                (map-get? laboratory-equipment-registry { equipment-identifier: equipment-identifier }) 
                ERR-EQUIPMENT-NOT-EXISTS
            ))
            (availability-info (unwrap! 
                (map-get? equipment-availability-tracker { equipment-identifier: equipment-identifier }) 
                ERR-EQUIPMENT-NOT-EXISTS
            ))
        )
        
        ;; Validate input parameters
        (asserts! (validate-equipment-exists equipment-identifier) ERR-EQUIPMENT-NOT-EXISTS)
        
        ;; Verify ownership authorization
        (asserts! (is-eq tx-sender (get equipment-owner-principal equipment-details)) ERR-INVALID-EQUIPMENT-OWNER)
        
        ;; Update operational status
        (map-set laboratory-equipment-registry
            { equipment-identifier: equipment-identifier }
            (merge equipment-details { 
                current-operational-status: (if enable-maintenance-mode 
                    equipment-status-under-maintenance 
                    equipment-status-available
                ) 
            })
        )
        
        ;; Update availability tracking
        (map-set equipment-availability-tracker
            { equipment-identifier: equipment-identifier }
            (merge availability-info { 
                is-currently-available: (not enable-maintenance-mode),
                maintenance-scheduled: enable-maintenance-mode
            })
        )
        
        ;; Update maintenance timestamp
        (if enable-maintenance-mode
            (map-set equipment-performance-metrics
                { equipment-identifier: equipment-identifier }
                (merge 
                    (default-to 
                        {
                            total-revenue-generated: u0,
                            utilization-rate-percentage: u0,
                            average-rental-duration: u0,
                            last-maintenance-block: stacks-block-height
                        }
                        (map-get? equipment-performance-metrics { equipment-identifier: equipment-identifier })
                    )
                    { last-maintenance-block: stacks-block-height }
                )
            )
            true
        )
        
        (ok true)
    )
)

;; RENTAL TRANSACTION PROCESSING
;; Process equipment rental request
(define-public (initiate-equipment-rental 
    (equipment-identifier uint) 
    (rental-duration-days uint)
)
    (let 
        (
            (equipment-details (unwrap! 
                (map-get? laboratory-equipment-registry { equipment-identifier: equipment-identifier }) 
                ERR-EQUIPMENT-NOT-EXISTS
            ))
            (availability-status (unwrap! 
                (map-get? equipment-availability-tracker { equipment-identifier: equipment-identifier }) 
                ERR-EQUIPMENT-NOT-EXISTS
            ))
            (new-rental-id (+ (var-get total-rental-transactions) u1))
            (daily-rate (get daily-rental-rate-microSTX equipment-details))
            (total-rental-cost (* daily-rate rental-duration-days))
            (security-deposit (/ total-rental-cost u10)) ;; 10% security deposit
            (total-payment (+ total-rental-cost security-deposit))
            (rental-end-block (+ stacks-block-height (* rental-duration-days blocks-per-day-estimate)))
            (current-user-activity (default-to 
                { 
                    user-rental-history: (list),
                    total-rentals-completed: u0,
                    total-amount-spent: u0,
                    user-reputation-score: u100
                } 
                (map-get? user-rental-activity-log { user-principal: tx-sender })
            ))
            (updated-rental-history (unwrap! 
                (as-max-len? 
                    (append (get user-rental-history current-user-activity) new-rental-id) 
                    u100
                ) 
                ERR-COLLECTION-CAPACITY-EXCEEDED
            ))
        )
        
        ;; Validate input parameters
        (asserts! (validate-equipment-exists equipment-identifier) ERR-EQUIPMENT-NOT-EXISTS)
        (asserts! (> rental-duration-days u0) ERR-INVALID-RENTAL-DURATION)
        (asserts! (<= rental-duration-days u365) ERR-INVALID-RENTAL-DURATION) ;; Max 1 year rental
        
        ;; Validate rental prerequisites
        (asserts! (get is-currently-available availability-status) ERR-EQUIPMENT-UNAVAILABLE)
        (asserts! (not (is-eq tx-sender (get equipment-owner-principal equipment-details))) ERR-SELF-RENTAL-PROHIBITED)
        
        ;; Process payment transaction
        (try! (stx-transfer? total-payment tx-sender (as-contract tx-sender)))
        
        ;; Increment rental transaction counter
        (var-set total-rental-transactions new-rental-id)
        
        ;; Create rental transaction record
        (map-set rental-transaction-ledger
            { rental-transaction-id: new-rental-id }
            {
                rented-equipment-id: equipment-identifier,
                renter-principal: tx-sender,
                rental-start-block: stacks-block-height,
                rental-end-block: rental-end-block,
                total-payment-amount: total-payment,
                current-rental-status: rental-state-active,
                security-deposit-amount: security-deposit,
                late-fee-accumulated: u0
            }
        )
        
        ;; Update equipment availability and status
        (map-set equipment-availability-tracker
            { equipment-identifier: equipment-identifier }
            (merge availability-status { 
                is-currently-available: false,
                next-available-block: rental-end-block
            })
        )
        
        (map-set laboratory-equipment-registry
            { equipment-identifier: equipment-identifier }
            (merge equipment-details { 
                current-operational-status: equipment-status-currently-rented,
                total-rental-sessions: (+ (get total-rental-sessions equipment-details) u1)
            })
        )
        
        ;; Update user activity log
        (map-set user-rental-activity-log
            { user-principal: tx-sender }
            (merge current-user-activity {
                user-rental-history: updated-rental-history,
                total-amount-spent: (+ (get total-amount-spent current-user-activity) total-payment)
            })
        )
        
        ;; Update platform fee accumulation
        (var-set accumulated-platform-fees 
            (+ (var-get accumulated-platform-fees) 
               (/ (* total-rental-cost platform-fee-percentage) u100)
            )
        )
        
        (ok new-rental-id)
    )
)

;; Process equipment return and payment distribution
(define-public (complete-equipment-return (rental-transaction-id uint))
    (let 
        (
            (rental-details (unwrap! 
                (map-get? rental-transaction-ledger { rental-transaction-id: rental-transaction-id }) 
                ERR-RENTAL-RECORD-NOT-FOUND
            ))
            (equipment-id (get rented-equipment-id rental-details))
            (equipment-details (unwrap! 
                (map-get? laboratory-equipment-registry { equipment-identifier: equipment-id }) 
                ERR-EQUIPMENT-NOT-EXISTS
            ))
            (equipment-owner (get equipment-owner-principal equipment-details))
            (rental-cost (- (get total-payment-amount rental-details) (get security-deposit-amount rental-details)))
            (platform-fee (/ (* rental-cost platform-fee-percentage) u100))
            (owner-earnings (- rental-cost platform-fee))
            (security-deposit-return (get security-deposit-amount rental-details))
            (current-owner-portfolio (default-to 
                { 
                    owned-equipment-collection: (list),
                    total-earnings-accumulated: u0,
                    equipment-count: u0,
                    owner-reputation-score: u100
                } 
                (map-get? equipment-owner-portfolio { owner-principal: equipment-owner })
            ))
            (performance-metrics (default-to 
                {
                    total-revenue-generated: u0,
                    utilization-rate-percentage: u0,
                    average-rental-duration: u0,
                    last-maintenance-block: stacks-block-height
                }
                (map-get? equipment-performance-metrics { equipment-identifier: equipment-id })
            ))
        )
        
        ;; Validate input parameters
        (asserts! (> rental-transaction-id u0) ERR-RENTAL-RECORD-NOT-FOUND)
        
        ;; Validate return authorization
        (asserts! (is-eq tx-sender (get renter-principal rental-details)) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (is-eq (get current-rental-status rental-details) rental-state-active) ERR-RENTAL-STATUS-INACTIVE)
        
        ;; Process payment distributions
        (try! (as-contract (stx-transfer? owner-earnings tx-sender equipment-owner)))
        (try! (as-contract (stx-transfer? security-deposit-return tx-sender (get renter-principal rental-details))))
        
        ;; Update rental transaction status
        (map-set rental-transaction-ledger
            { rental-transaction-id: rental-transaction-id }
            (merge rental-details { current-rental-status: rental-state-completed })
        )
        
        ;; Restore equipment availability
        (map-set equipment-availability-tracker
            { equipment-identifier: equipment-id }
            (merge 
                (unwrap! (map-get? equipment-availability-tracker { equipment-identifier: equipment-id }) ERR-EQUIPMENT-NOT-EXISTS)
                { 
                    is-currently-available: true,
                    next-available-block: stacks-block-height
                }
            )
        )
        
        (map-set laboratory-equipment-registry
            { equipment-identifier: equipment-id }
            (merge equipment-details { current-operational-status: equipment-status-available })
        )
        
        ;; Update owner portfolio earnings
        (map-set equipment-owner-portfolio
            { owner-principal: equipment-owner }
            (merge current-owner-portfolio {
                total-earnings-accumulated: (+ (get total-earnings-accumulated current-owner-portfolio) owner-earnings)
            })
        )
        
        ;; Update equipment performance metrics
        (map-set equipment-performance-metrics
            { equipment-identifier: equipment-id }
            (merge performance-metrics {
                total-revenue-generated: (+ (get total-revenue-generated performance-metrics) rental-cost)
            })
        )
        
        ;; Update user rental completion count
        (map-set user-rental-activity-log
            { user-principal: tx-sender }
            (merge 
                (default-to 
                    { 
                        user-rental-history: (list),
                        total-rentals-completed: u0,
                        total-amount-spent: u0,
                        user-reputation-score: u100
                    } 
                    (map-get? user-rental-activity-log { user-principal: tx-sender })
                )
                { total-rentals-completed: (+ 
                    (default-to u0 (get total-rentals-completed (map-get? user-rental-activity-log { user-principal: tx-sender }))) 
                    u1
                )}
            )
        )
        
        (ok true)
    )
)

;; PLATFORM ADMINISTRATION
;; Platform fee withdrawal (deployer only)
(define-public (withdraw-accumulated-platform-fees (withdrawal-amount uint))
    (begin
        (asserts! (is-eq tx-sender contract-deployer) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (> withdrawal-amount u0) ERR-INVALID-INPUT-PARAMETERS)
        (asserts! (<= withdrawal-amount (var-get accumulated-platform-fees)) ERR-PAYMENT-AMOUNT-INSUFFICIENT)
        
        (try! (as-contract (stx-transfer? withdrawal-amount tx-sender contract-deployer)))
        (var-set accumulated-platform-fees (- (var-get accumulated-platform-fees) withdrawal-amount))
        
        (ok true)
    )
)

;; QUERY INTERFACE & READ-ONLY FUNCTIONS
;; Equipment information queries
(define-read-only (get-equipment-full-details (equipment-identifier uint))
    (if (validate-equipment-exists equipment-identifier)
        (map-get? laboratory-equipment-registry { equipment-identifier: equipment-identifier })
        none
    )
)

(define-read-only (get-equipment-availability-info (equipment-identifier uint))
    (if (validate-equipment-exists equipment-identifier)
        (map-get? equipment-availability-tracker { equipment-identifier: equipment-identifier })
        none
    )
)

(define-read-only (get-equipment-performance-data (equipment-identifier uint))
    (if (validate-equipment-exists equipment-identifier)
        (map-get? equipment-performance-metrics { equipment-identifier: equipment-identifier })
        none
    )
)

;; Rental transaction queries
(define-read-only (get-rental-transaction-details (rental-transaction-id uint))
    (if (> rental-transaction-id u0)
        (map-get? rental-transaction-ledger { rental-transaction-id: rental-transaction-id })
        none
    )
)

(define-read-only (check-rental-active-status (rental-transaction-id uint))
    (if (> rental-transaction-id u0)
        (match (map-get? rental-transaction-ledger { rental-transaction-id: rental-transaction-id })
            rental-info (and 
                (is-eq (get current-rental-status rental-info) rental-state-active)
                (<= stacks-block-height (get rental-end-block rental-info))
            )
            false
        )
        false
    )
)

(define-read-only (check-rental-overdue-status (rental-transaction-id uint))
    (if (> rental-transaction-id u0)
        (match (map-get? rental-transaction-ledger { rental-transaction-id: rental-transaction-id })
            rental-info (and 
                (is-eq (get current-rental-status rental-info) rental-state-active)
                (> stacks-block-height (get rental-end-block rental-info))
            )
            false
        )
        false
    )
)

;; User activity and portfolio queries
(define-read-only (get-user-rental-activity-summary (user-principal principal))
    (map-get? user-rental-activity-log { user-principal: user-principal })
)

(define-read-only (get-equipment-owner-portfolio-summary (owner-principal principal))
    (map-get? equipment-owner-portfolio { owner-principal: owner-principal })
)

;; Platform statistics
(define-read-only (get-platform-statistics)
    {
        total-equipment-registered: (var-get total-equipment-registered),
        total-rental-transactions: (var-get total-rental-transactions),
        accumulated-platform-fees: (var-get accumulated-platform-fees),
        contract-deployer: contract-deployer
    }
)

;; Equipment availability checker
(define-read-only (verify-equipment-rental-eligibility (equipment-identifier uint))
    (if (validate-equipment-exists equipment-identifier)
        (match (map-get? equipment-availability-tracker { equipment-identifier: equipment-identifier })
            availability-info (get is-currently-available availability-info)
            false
        )
        false
    )
)

;; Contract governance information
(define-read-only (get-contract-governance-info)
    {
        contract-deployer: contract-deployer,
        platform-fee-percentage: platform-fee-percentage,
        maximum-equipment-per-owner: maximum-equipment-per-owner,
        maximum-rentals-per-user: maximum-rentals-per-user
    }
)