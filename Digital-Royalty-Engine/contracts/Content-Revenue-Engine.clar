;; AI Content Royalty Distribution System
;; A decentralized platform for managing intellectual property rights and royalty distribution 
;; for AI-generated digital content including art, music, text, and multimedia assets.
;; Provides transparent tracking, automated payments, and fair compensation for creators.

;; ERROR CONSTANTS
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-OWNER-PRIVILEGES-REQUIRED (err u101)) 
(define-constant ERR-CONTENT-NOT-REGISTERED (err u102))
(define-constant ERR-INVALID-ROYALTY-PERCENTAGE (err u103))
(define-constant ERR-INSUFFICIENT-PAYMENT-BALANCE (err u104))
(define-constant ERR-DUPLICATE-CONTENT-REGISTRATION (err u105))
(define-constant ERR-NO-WITHDRAWABLE-EARNINGS (err u106))
(define-constant ERR-INVALID-RECIPIENT-ADDRESS (err u107))
(define-constant ERR-CONTENT-DEACTIVATED-STATUS (err u108))
(define-constant ERR-PAYMENT-PROCESSING-FAILED (err u109))
(define-constant ERR-BENEFICIARY-LIMIT-EXCEEDED (err u110))
(define-constant ERR-INVALID-INPUT-DATA (err u111))
(define-constant ERR-INVALID-CONTENT-ID (err u112))

;; SYSTEM CONFIGURATION CONSTANTS
(define-constant contract-administrator tx-sender)
(define-constant maximum-royalty-percentage u10000) ;; 100% in basis points
(define-constant default-platform-fee-rate u250)   ;; 2.5% in basis points  
(define-constant minimum-access-payment u1000000)  ;; 1 STX in microSTX
(define-constant maximum-beneficiaries-per-content u10)
(define-constant revenue-tracking-period u2016)     ;; ~1 week in blocks
(define-constant zero-address 'SP000000000000000000002Q6VF78)
(define-constant maximum-content-id u999999999)

;; ========================================
;; SYSTEM STATE VARIABLES  
;; ========================================

(define-data-var total-registered-content uint u0)
(define-data-var current-platform-fee-rate uint default-platform-fee-rate)
(define-data-var minimum-payment-threshold uint minimum-access-payment)
(define-data-var system-total-revenue uint u0)

;; ========================================
;; CORE DATA STRUCTURES
;; ========================================

;; Primary content registry with comprehensive metadata
(define-map digital-content-registry
  { content-identifier: uint }
  {
    original-creator: principal,
    ai-generation-model: (string-ascii 64),
    content-fingerprint: (buff 32),
    content-title: (string-utf8 128),
    content-description: (string-utf8 512),
    registration-timestamp: uint,
    cumulative-earnings: uint,
    active-status: bool,
    media-category: (string-ascii 32),
    access-price: uint
  }
)

;; Royalty distribution configuration for each content piece
(define-map beneficiary-allocation-table
  { content-identifier: uint, beneficiary-address: principal }
  {
    allocation-percentage: uint,
    individual-total-earnings: uint,
    registration-block-height: uint
  }
)

;; User interaction and payment history tracking
(define-map user-content-interactions
  { content-identifier: uint, user-address: principal }
  {
    total-access-sessions: uint,
    cumulative-payments-made: uint,
    most-recent-access-block: uint,
    first-access-timestamp: uint
  }
)

;; Temporal revenue analytics for platform insights
(define-map platform-revenue-analytics
  { reporting-period: uint }
  { 
    period-total-revenue: uint,
    unique-content-accessed: uint,
    total-transactions-processed: uint
  }
)

;; Secure earnings queue awaiting withdrawal
(define-map withdrawable-earnings-queue
  { account-holder: principal }
  { 
    available-balance: uint,
    last-earnings-update: uint
  }
)

;; Content beneficiary counting for validation
(define-map content-beneficiary-count
  { content-identifier: uint }
  { active-beneficiary-total: uint }
)

;; INPUT VALIDATION FUNCTIONS
;; Validate string inputs are not empty and within bounds
(define-private (validate-string-ascii-input (input (string-ascii 64)))
  (and (> (len input) u0) (<= (len input) u64))
)

(define-private (validate-string-ascii-32-input (input (string-ascii 32)))
  (and (> (len input) u0) (<= (len input) u32))
)

(define-private (validate-string-utf8-128-input (input (string-utf8 128)))
  (and (> (len input) u0) (<= (len input) u128))
)

(define-private (validate-string-utf8-512-input (input (string-utf8 512)))
  (and (> (len input) u0) (<= (len input) u512))
)

;; Validate buffer inputs
(define-private (validate-buffer-32-input (input (buff 32)))
  (is-eq (len input) u32)
)

;; Validate content identifier bounds
(define-private (validate-content-identifier (content-id uint))
  (and (> content-id u0) (<= content-id maximum-content-id))
)

;; Validate content identifier exists
(define-private (validate-content-exists (content-id uint))
  (is-some (map-get? digital-content-registry { content-identifier: content-id }))
)

;; Combined validation for content ID
(define-private (validate-content-id-safe (content-id uint))
  (and 
    (validate-content-identifier content-id)
    (validate-content-exists content-id)
  )
)

;; SYSTEM INFORMATION QUERIES
;; Retrieve complete content registration details
(define-read-only (get-content-registration-details (content-identifier uint))
  (if (validate-content-identifier content-identifier)
    (map-get? digital-content-registry { content-identifier: content-identifier })
    none
  )
)

;; Get specific beneficiary allocation information  
(define-read-only (get-beneficiary-allocation-details 
  (content-identifier uint) 
  (beneficiary-address principal))
  (if (validate-content-identifier content-identifier)
    (map-get? beneficiary-allocation-table 
      { content-identifier: content-identifier, beneficiary-address: beneficiary-address })
    none
  )
)

;; Retrieve user interaction history with content
(define-read-only (get-user-interaction-history 
  (content-identifier uint) 
  (user-address principal))
  (if (validate-content-identifier content-identifier)
    (map-get? user-content-interactions 
      { content-identifier: content-identifier, user-address: user-address })
    none
  )
)

;; Get current system configuration values
(define-read-only (get-current-platform-fee-rate)
  (var-get current-platform-fee-rate)
)

(define-read-only (get-minimum-payment-threshold)
  (var-get minimum-payment-threshold)
)

(define-read-only (get-total-system-revenue)
  (var-get system-total-revenue)
)

;; Check available withdrawal balance for account
(define-read-only (get-withdrawable-balance (account-holder principal))
  (default-to u0 
    (get available-balance 
      (map-get? withdrawable-earnings-queue { account-holder: account-holder })))
)

;; Get total number of registered content pieces
(define-read-only (get-total-content-count)
  (var-get total-registered-content)
)

;; Get revenue analytics for specific period
(define-read-only (get-period-revenue-analytics (reporting-period uint))
  (map-get? platform-revenue-analytics { reporting-period: reporting-period })
)

;; CALCULATION UTILITIES
;; Calculate platform fee from payment amount
(define-read-only (calculate-platform-service-fee (payment-amount uint))
  (/ (* payment-amount (var-get current-platform-fee-rate)) maximum-royalty-percentage)
)

;; Calculate net earnings after platform fee deduction
(define-read-only (calculate-net-creator-earnings (gross-payment uint))
  (- gross-payment (calculate-platform-service-fee gross-payment))
)

;; Validate royalty percentage within acceptable bounds
(define-private (validate-percentage-bounds (percentage-value uint))
  (<= percentage-value maximum-royalty-percentage)
)

;; Verify content exists and maintains active status
(define-private (verify-content-active-status (content-identifier uint))
  (match (map-get? digital-content-registry { content-identifier: content-identifier })
    content-details (get active-status content-details)
    false
  )
)

;; Check if beneficiary limit would be exceeded
(define-private (check-beneficiary-limit (content-identifier uint))
  (let 
    (
      (current-count (default-to u0 
        (get active-beneficiary-total 
          (map-get? content-beneficiary-count { content-identifier: content-identifier }))))
    )
    (< current-count maximum-beneficiaries-per-content)
  )
)

;; CONTENT MANAGEMENT OPERATIONS
;; Register new AI-generated digital content
(define-public (register-ai-generated-content
  (ai-generation-model (string-ascii 64))
  (content-fingerprint (buff 32))
  (content-title (string-utf8 128))
  (content-description (string-utf8 512))
  (media-category (string-ascii 32))
  (access-price uint))
  
  (let 
    (
      (new-content-identifier (+ (var-get total-registered-content) u1))
      (validated-model ai-generation-model)
      (validated-fingerprint content-fingerprint)
      (validated-title content-title)
      (validated-description content-description)
      (validated-category media-category)
    )
    
    ;; Validate all input parameters
    (asserts! (validate-string-ascii-input validated-model) ERR-INVALID-INPUT-DATA)
    (asserts! (validate-buffer-32-input validated-fingerprint) ERR-INVALID-INPUT-DATA)
    (asserts! (validate-string-utf8-128-input validated-title) ERR-INVALID-INPUT-DATA)
    (asserts! (validate-string-utf8-512-input validated-description) ERR-INVALID-INPUT-DATA)
    (asserts! (validate-string-ascii-32-input validated-category) ERR-INVALID-INPUT-DATA)
    
    ;; Validate access price meets minimum threshold
    (asserts! (>= access-price (var-get minimum-payment-threshold)) ERR-INSUFFICIENT-PAYMENT-BALANCE)
    
    ;; Register content with comprehensive metadata
    (map-set digital-content-registry
      { content-identifier: new-content-identifier }
      {
        original-creator: tx-sender,
        ai-generation-model: validated-model,
        content-fingerprint: validated-fingerprint,
        content-title: validated-title,
        content-description: validated-description,
        registration-timestamp: stacks-block-height,
        cumulative-earnings: u0,
        active-status: true,
        media-category: validated-category,
        access-price: access-price
      }
    )
    
    ;; Establish creator as primary beneficiary with full allocation
    (map-set beneficiary-allocation-table
      { content-identifier: new-content-identifier, beneficiary-address: tx-sender }
      {
        allocation-percentage: maximum-royalty-percentage,
        individual-total-earnings: u0,
        registration-block-height: stacks-block-height
      }
    )
    
    ;; Initialize beneficiary counter
    (map-set content-beneficiary-count
      { content-identifier: new-content-identifier }
      { active-beneficiary-total: u1 }
    )
    
    ;; Update system content counter
    (var-set total-registered-content new-content-identifier)
    
    (ok new-content-identifier)
  )
)

;; Configure royalty beneficiary with percentage allocation
(define-public (configure-royalty-beneficiary
  (content-identifier uint)
  (beneficiary-address principal)
  (allocation-percentage uint))
  
  (let 
    (
      (validated-content-id content-identifier)
      (content-details (unwrap! (map-get? digital-content-registry { content-identifier: validated-content-id }) 
                                ERR-CONTENT-NOT-REGISTERED))
    )
    
    ;; Validate content identifier
    (asserts! (validate-content-identifier validated-content-id) ERR-INVALID-CONTENT-ID)
    
    ;; Verify creator authorization
    (asserts! (is-eq tx-sender (get original-creator content-details)) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Validate percentage bounds
    (asserts! (validate-percentage-bounds allocation-percentage) ERR-INVALID-ROYALTY-PERCENTAGE)
    
    ;; Validate beneficiary address
    (asserts! (not (is-eq beneficiary-address zero-address)) ERR-INVALID-RECIPIENT-ADDRESS)
    
    ;; Check if adding new beneficiary or updating existing
    (let 
      (
        (existing-beneficiary (map-get? beneficiary-allocation-table 
          { content-identifier: validated-content-id, beneficiary-address: beneficiary-address }))
        (is-new-beneficiary (is-none existing-beneficiary))
      )
      
      ;; If new beneficiary, check limit
      (if is-new-beneficiary
        (begin
          (asserts! (check-beneficiary-limit validated-content-id) ERR-BENEFICIARY-LIMIT-EXCEEDED)
          ;; Increment beneficiary count
          (let 
            (
              (current-count (default-to u0 
                (get active-beneficiary-total 
                  (map-get? content-beneficiary-count { content-identifier: validated-content-id }))))
            )
            (map-set content-beneficiary-count
              { content-identifier: validated-content-id }
              { active-beneficiary-total: (+ current-count u1) }
            )
          )
        )
        true ;; Existing beneficiary update
      )
      
      ;; Set or update beneficiary allocation
      (map-set beneficiary-allocation-table
        { content-identifier: validated-content-id, beneficiary-address: beneficiary-address }
        {
          allocation-percentage: allocation-percentage,
          individual-total-earnings: (default-to u0 
            (get individual-total-earnings existing-beneficiary)),
          registration-block-height: stacks-block-height
        }
      )
      
      (ok true)
    )
  )
)

;; PAYMENT AND ACCESS SYSTEM
;; Process content access payment and distribute earnings
(define-public (process-content-access-payment (content-identifier uint))
  (let 
    (
      (validated-content-id content-identifier)
      (content-details (unwrap! (map-get? digital-content-registry { content-identifier: validated-content-id }) 
                               ERR-CONTENT-NOT-REGISTERED))
      (access-payment-amount (get access-price content-details))
      (platform-service-fee (calculate-platform-service-fee access-payment-amount))
      (net-creator-earnings (calculate-net-creator-earnings access-payment-amount))
      (current-reporting-period (/ stacks-block-height revenue-tracking-period))
    )
    
    ;; Validate content identifier
    (asserts! (validate-content-id-safe validated-content-id) ERR-INVALID-CONTENT-ID)
    
    ;; Verify content active status
    (asserts! (verify-content-active-status validated-content-id) ERR-CONTENT-DEACTIVATED-STATUS)
    
    ;; Verify user has sufficient balance
    (asserts! (>= (stx-get-balance tx-sender) access-payment-amount) ERR-INSUFFICIENT-PAYMENT-BALANCE)
    
    ;; Process payment to contract
    (try! (stx-transfer? access-payment-amount tx-sender (as-contract tx-sender)))
    
    ;; Update content cumulative earnings
    (map-set digital-content-registry
      { content-identifier: validated-content-id }
      (merge content-details { cumulative-earnings: (+ (get cumulative-earnings content-details) net-creator-earnings) })
    )
    
    ;; Update user interaction tracking
    (let 
      (
        (current-interactions (default-to 
          { total-access-sessions: u0, cumulative-payments-made: u0, most-recent-access-block: u0, first-access-timestamp: stacks-block-height }
          (map-get? user-content-interactions { content-identifier: validated-content-id, user-address: tx-sender })
        ))
      )
      (map-set user-content-interactions
        { content-identifier: validated-content-id, user-address: tx-sender }
        {
          total-access-sessions: (+ (get total-access-sessions current-interactions) u1),
          cumulative-payments-made: (+ (get cumulative-payments-made current-interactions) access-payment-amount),
          most-recent-access-block: stacks-block-height,
          first-access-timestamp: (get first-access-timestamp current-interactions)
        }
      )
    )
    
    ;; Distribute earnings to content creator (simplified single beneficiary)
    (let 
      (
        (creator-current-balance (get-withdrawable-balance (get original-creator content-details)))
      )
      (map-set withdrawable-earnings-queue
        { account-holder: (get original-creator content-details) }
        { 
          available-balance: (+ creator-current-balance net-creator-earnings),
          last-earnings-update: stacks-block-height
        }
      )
    )
    
    ;; Update platform revenue analytics
    (let 
      (
        (current-period-data (default-to 
          { period-total-revenue: u0, unique-content-accessed: u0, total-transactions-processed: u0 }
          (map-get? platform-revenue-analytics { reporting-period: current-reporting-period })))
      )
      (map-set platform-revenue-analytics
        { reporting-period: current-reporting-period }
        {
          period-total-revenue: (+ (get period-total-revenue current-period-data) platform-service-fee),
          unique-content-accessed: (+ (get unique-content-accessed current-period-data) u1),
          total-transactions-processed: (+ (get total-transactions-processed current-period-data) u1)
        }
      )
    )
    
    ;; Update system total revenue
    (var-set system-total-revenue (+ (var-get system-total-revenue) platform-service-fee))
    
    (ok net-creator-earnings)
  )
)

;; EARNINGS WITHDRAWAL SYSTEM
;; Execute withdrawal of accumulated earnings
(define-public (execute-earnings-withdrawal)
  (let 
    (
      (withdrawable-amount (get-withdrawable-balance tx-sender))
    )
    
    ;; Verify earnings available for withdrawal
    (asserts! (> withdrawable-amount u0) ERR-NO-WITHDRAWABLE-EARNINGS)
    
    ;; Clear withdrawal queue entry
    (map-delete withdrawable-earnings-queue { account-holder: tx-sender })
    
    ;; Transfer earnings to user
    (try! (as-contract (stx-transfer? withdrawable-amount tx-sender tx-sender)))
    
    (ok withdrawable-amount)
  )
)

;; CONTENT LIFECYCLE MANAGEMENT
;; Modify content active status (creator only)
(define-public (modify-content-active-status (content-identifier uint) (new-status bool))
  (let 
    (
      (validated-content-id content-identifier)
      (content-details (unwrap! (map-get? digital-content-registry { content-identifier: validated-content-id }) 
                               ERR-CONTENT-NOT-REGISTERED))
    )
    
    ;; Validate content identifier
    (asserts! (validate-content-id-safe validated-content-id) ERR-INVALID-CONTENT-ID)
    
    ;; Verify creator authorization
    (asserts! (is-eq tx-sender (get original-creator content-details)) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Update content status
    (map-set digital-content-registry
      { content-identifier: validated-content-id }
      (merge content-details { active-status: new-status })
    )
    
    (ok true)
  )
)

;; Update content pricing (creator only)
(define-public (update-content-access-pricing (content-identifier uint) (new-access-price uint))
  (let 
    (
      (validated-content-id content-identifier)
      (content-details (unwrap! (map-get? digital-content-registry { content-identifier: validated-content-id }) 
                               ERR-CONTENT-NOT-REGISTERED))
    )
    
    ;; Validate content identifier
    (asserts! (validate-content-id-safe validated-content-id) ERR-INVALID-CONTENT-ID)
    
    ;; Verify creator authorization
    (asserts! (is-eq tx-sender (get original-creator content-details)) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Validate minimum pricing threshold
    (asserts! (>= new-access-price (var-get minimum-payment-threshold)) ERR-INSUFFICIENT-PAYMENT-BALANCE)
    
    ;; Update content pricing
    (map-set digital-content-registry
      { content-identifier: validated-content-id }
      (merge content-details { access-price: new-access-price })
    )
    
    (ok true)
  )
)

;; ADMINISTRATIVE INPUT VALIDATION
;; Validate threshold amount is reasonable
(define-private (validate-threshold-amount (amount uint))
  (and (> amount u0) (<= amount u100000000000)) ;; Max 100,000 STX
)

;; Validate withdrawal amount against contract balance
(define-private (validate-withdrawal-amount (amount uint))
  (and 
    (> amount u0) 
    (<= amount (stx-get-balance (as-contract tx-sender)))
  )
)

;; ADMINISTRATIVE SYSTEM CONTROLS
;; Update platform fee rate (administrator only)
(define-public (update-platform-fee-configuration (new-fee-rate uint))
  (let 
    (
      (validated-fee-rate new-fee-rate)
    )
    (asserts! (is-eq tx-sender contract-administrator) ERR-OWNER-PRIVILEGES-REQUIRED)
    (asserts! (<= validated-fee-rate u1000) ERR-INVALID-ROYALTY-PERCENTAGE) ;; Maximum 10%
    (var-set current-platform-fee-rate validated-fee-rate)
    (ok true)
  )
)

;; Adjust minimum payment threshold (administrator only)
(define-public (adjust-minimum-payment-threshold (new-threshold-amount uint))
  (let 
    (
      (validated-threshold new-threshold-amount)
    )
    (asserts! (is-eq tx-sender contract-administrator) ERR-OWNER-PRIVILEGES-REQUIRED)
    (asserts! (validate-threshold-amount validated-threshold) ERR-INVALID-INPUT-DATA)
    (var-set minimum-payment-threshold validated-threshold)
    (ok true)
  )
)

;; Execute platform revenue withdrawal (administrator only)
(define-public (execute-platform-revenue-withdrawal (withdrawal-amount uint))
  (let 
    (
      (validated-amount withdrawal-amount)
    )
    (asserts! (is-eq tx-sender contract-administrator) ERR-OWNER-PRIVILEGES-REQUIRED)
    (asserts! (validate-withdrawal-amount validated-amount) ERR-INSUFFICIENT-PAYMENT-BALANCE)
    (try! (as-contract (stx-transfer? validated-amount tx-sender contract-administrator)))
    (ok true)
  )
)