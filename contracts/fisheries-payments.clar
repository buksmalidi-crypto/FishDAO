;; fisheries-payments.clar
;; Blockchain Smart Fisheries DAO - Payment Management Contract
;; Handles quota payments, penalties, and revenue distribution

;; ======================================================
;; CONSTANTS AND ERROR CODES
;; ======================================================

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-already-exists (err u202))
(define-constant err-insufficient-funds (err u203))
(define-constant err-invalid-amount (err u204))
(define-constant err-unauthorized (err u205))
(define-constant err-invalid-input (err u206))
(define-constant err-payment-failed (err u207))
(define-constant err-invalid-recipient (err u208))
(define-constant err-transfer-failed (err u209))
(define-constant err-quota-not-found (err u210))

;; Revenue distribution percentages (out of 10000 for precision)
(define-constant conservation-percentage u6000)    ;; 60%
(define-constant maintenance-percentage u2500)     ;; 25%
(define-constant enforcement-percentage u1500)     ;; 15%

;; Payment types
(define-constant payment-type-quota u1)
(define-constant payment-type-penalty u2)
(define-constant payment-type-fine u3)
(define-constant payment-type-trading-fee u4)

;; Penalty multipliers
(define-constant minor-violation-multiplier u2)
(define-constant major-violation-multiplier u5)
(define-constant severe-violation-multiplier u10)

;; System limits
(define-constant max-payment-amount u1000000000) ;; 1 billion micro-STX
(define-constant min-payment-amount u1000)       ;; 1000 micro-STX (0.001 STX)

;; ======================================================
;; DATA VARIABLES
;; ======================================================

(define-data-var payment-id-nonce uint u0)
(define-data-var penalty-id-nonce uint u0)
(define-data-var total-revenue uint u0)
(define-data-var conservation-fund uint u0)
(define-data-var maintenance-fund uint u0)
(define-data-var enforcement-fund uint u0)
(define-data-var payment-processing-active bool true)

;; Treasury addresses
(define-data-var conservation-address (optional principal) none)
(define-data-var maintenance-address (optional principal) none)
(define-data-var enforcement-address (optional principal) none)

;; ======================================================
;; DATA MAPS
;; ======================================================

;; Payment records
(define-map payments
    { payment-id: uint }
    {
        payer: principal,
        amount: uint,
        payment-type: uint,
        reference-id: uint, ;; quota-id, penalty-id, etc.
        payment-block: uint,
        processed: bool,
        description: (string-ascii 100)
    }
)

;; Fisher payment history
(define-map fisher-payments
    { fisher: principal }
    {
        total-paid: uint,
        quota-payments: uint,
        penalty-payments: uint,
        last-payment-block: uint,
        payment-count: uint
    }
)

;; Penalty records
(define-map penalties
    { penalty-id: uint }
    {
        fisher: principal,
        violation-type: (string-ascii 50),
        base-amount: uint,
        multiplier: uint,
        total-amount: uint,
        issue-block: uint,
        paid: bool,
        payment-due-block: uint,
        description: (string-ascii 200)
    }
)

;; Quota payment requirements
(define-map quota-payments
    { quota-id: uint }
    {
        fisher: principal,
        total-amount-due: uint,
        amount-paid: uint,
        payment-complete: bool,
        due-block: uint,
        species: (string-ascii 30),
        zone: (string-ascii 20)
    }
)

;; Revenue distribution history
(define-map revenue-distributions
    { distribution-id: uint }
    {
        total-amount: uint,
        conservation-amount: uint,
        maintenance-amount: uint,
        enforcement-amount: uint,
        distribution-block: uint,
        processed: bool
    }
)

;; Trading fees for quota transfers
(define-map trading-fees
    { trade-id: uint }
    {
        from-fisher: principal,
        to-fisher: principal,
        quota-amount: uint,
        fee-percentage: uint,
        fee-amount: uint,
        trade-block: uint,
        paid: bool
    }
)

;; ======================================================
;; PRIVATE FUNCTIONS
;; ======================================================

;; Generate next payment ID
(define-private (get-next-payment-id)
    (let ((current-id (var-get payment-id-nonce)))
        (var-set payment-id-nonce (+ current-id u1))
        (+ current-id u1)
    )
)

;; Generate next penalty ID
(define-private (get-next-penalty-id)
    (let ((current-id (var-get penalty-id-nonce)))
        (var-set penalty-id-nonce (+ current-id u1))
        (+ current-id u1)
    )
)

;; Calculate revenue distribution amounts
(define-private (calculate-distribution (total-amount uint))
    {
        conservation: (/ (* total-amount conservation-percentage) u10000),
        maintenance: (/ (* total-amount maintenance-percentage) u10000),
        enforcement: (/ (* total-amount enforcement-percentage) u10000)
    }
)

;; Update fisher payment history
(define-private (update-fisher-payment-history 
    (fisher principal) 
    (amount uint) 
    (payment-type uint)
)
    (let (
        (current-history (default-to 
            { total-paid: u0, quota-payments: u0, penalty-payments: u0, last-payment-block: u0, payment-count: u0 }
            (map-get? fisher-payments { fisher: fisher })
        ))
    )
        (map-set fisher-payments
            { fisher: fisher }
            {
                total-paid: (+ (get total-paid current-history) amount),
                quota-payments: (if (is-eq payment-type payment-type-quota)
                    (+ (get quota-payments current-history) amount)
                    (get quota-payments current-history)
                ),
                penalty-payments: (if (is-eq payment-type payment-type-penalty)
                    (+ (get penalty-payments current-history) amount)
                    (get penalty-payments current-history)
                ),
                last-payment-block: stacks-block-height,
                payment-count: (+ (get payment-count current-history) u1)
            }
        )
    )
)

;; Distribute revenue to funds
(define-private (distribute-revenue (amount uint))
    (let (
        (distribution (calculate-distribution amount))
    )
        ;; Update fund balances
        (var-set conservation-fund (+ (var-get conservation-fund) (get conservation distribution)))
        (var-set maintenance-fund (+ (var-get maintenance-fund) (get maintenance distribution)))
        (var-set enforcement-fund (+ (var-get enforcement-fund) (get enforcement distribution)))
        
        ;; Update total revenue
        (var-set total-revenue (+ (var-get total-revenue) amount))
        
        true
    )
)

;; ======================================================
;; PUBLIC FUNCTIONS - QUOTA PAYMENTS
;; ======================================================

;; Set quota payment requirements (admin only)
(define-public (set-quota-payment-requirement
    (quota-id uint)
    (fisher principal)
    (amount uint)
    (due-blocks uint)
    (species (string-ascii 30))
    (zone (string-ascii 20))
)
    (begin
        ;; Check admin privileges
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        ;; Validate inputs
        (asserts! (> amount u0) err-invalid-amount)
        (asserts! (> due-blocks u0) err-invalid-input)
        
        ;; Set payment requirement
        (map-set quota-payments
            { quota-id: quota-id }
            {
                fisher: fisher,
                total-amount-due: amount,
                amount-paid: u0,
                payment-complete: false,
                due-block: (+ stacks-block-height due-blocks),
                species: species,
                zone: zone
            }
        )
        
        (ok quota-id)
    )
)

;; Process quota payment
(define-public (pay-quota (quota-id uint))
    (let (
        (payment-id (get-next-payment-id))
        (caller tx-sender)
    )
        ;; Check if payment processing is active
        (asserts! (var-get payment-processing-active) err-payment-failed)
        
        ;; Get quota payment info
        (match (map-get? quota-payments { quota-id: quota-id })
            quota-payment
                (let (
                    (amount-due (- (get total-amount-due quota-payment) (get amount-paid quota-payment)))
                )
                    ;; Check if fisher matches
                    (asserts! (is-eq caller (get fisher quota-payment)) err-unauthorized)
                    
                    ;; Check if payment is not already complete
                    (asserts! (not (get payment-complete quota-payment)) err-already-exists)
                    
                    ;; Check if there's amount due
                    (asserts! (> amount-due u0) err-invalid-amount)
                    
                    ;; Process STX transfer to contract
                    (try! (stx-transfer? amount-due caller (as-contract tx-sender)))
                    
                    ;; Record payment
                    (map-set payments
                        { payment-id: payment-id }
                        {
                            payer: caller,
                            amount: amount-due,
                            payment-type: payment-type-quota,
                            reference-id: quota-id,
                            payment-block: stacks-block-height,
                            processed: true,
                            description: "Quota payment"
                        }
                    )
                    
                    ;; Update quota payment status
                    (map-set quota-payments
                        { quota-id: quota-id }
                        (merge quota-payment 
                            {
                                amount-paid: (get total-amount-due quota-payment),
                                payment-complete: true
                            }
                        )
                    )
                    
                    ;; Update fisher payment history
                    (update-fisher-payment-history caller amount-due payment-type-quota)
                    
                    ;; Distribute revenue to funds
                    (distribute-revenue amount-due)
                    
                    (ok payment-id)
                )
            err-quota-not-found
        )
    )
)

;; ======================================================
;; PUBLIC FUNCTIONS - PENALTY MANAGEMENT
;; ======================================================

;; Issue penalty (admin only)
(define-public (issue-penalty
    (fisher principal)
    (violation-type (string-ascii 50))
    (base-amount uint)
    (multiplier uint)
    (due-blocks uint)
    (description (string-ascii 200))
)
    (let (
        (penalty-id (get-next-penalty-id))
        (total-amount (* base-amount multiplier))
    )
        ;; Check admin privileges
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        ;; Validate inputs
        (asserts! (> base-amount u0) err-invalid-amount)
        (asserts! (> multiplier u0) err-invalid-input)
        (asserts! (<= total-amount max-payment-amount) err-invalid-amount)
        
        ;; Create penalty record
        (map-set penalties
            { penalty-id: penalty-id }
            {
                fisher: fisher,
                violation-type: violation-type,
                base-amount: base-amount,
                multiplier: multiplier,
                total-amount: total-amount,
                issue-block: stacks-block-height,
                paid: false,
                payment-due-block: (+ stacks-block-height due-blocks),
                description: description
            }
        )
        
        (ok penalty-id)
    )
)

;; Pay penalty
(define-public (pay-penalty (penalty-id uint))
    (let (
        (payment-id (get-next-payment-id))
        (caller tx-sender)
    )
        ;; Check if payment processing is active
        (asserts! (var-get payment-processing-active) err-payment-failed)
        
        ;; Get penalty info
        (match (map-get? penalties { penalty-id: penalty-id })
            penalty-info
                (begin
                    ;; Check if fisher matches
                    (asserts! (is-eq caller (get fisher penalty-info)) err-unauthorized)
                    
                    ;; Check if penalty is not already paid
                    (asserts! (not (get paid penalty-info)) err-already-exists)
                    
                    ;; Process STX transfer to contract
                    (try! (stx-transfer? (get total-amount penalty-info) caller (as-contract tx-sender)))
                    
                    ;; Record payment
                    (map-set payments
                        { payment-id: payment-id }
                        {
                            payer: caller,
                            amount: (get total-amount penalty-info),
                            payment-type: payment-type-penalty,
                            reference-id: penalty-id,
                            payment-block: stacks-block-height,
                            processed: true,
                            description: "Penalty payment"
                        }
                    )
                    
                    ;; Update penalty status
                    (map-set penalties
                        { penalty-id: penalty-id }
                        (merge penalty-info { paid: true })
                    )
                    
                    ;; Update fisher payment history
                    (update-fisher-payment-history caller (get total-amount penalty-info) payment-type-penalty)
                    
                    ;; Distribute revenue to funds
                    (distribute-revenue (get total-amount penalty-info))
                    
                    (ok payment-id)
                )
            err-not-found
        )
    )
)

;; ======================================================
;; PUBLIC FUNCTIONS - FUND MANAGEMENT
;; ======================================================

;; Set treasury addresses (admin only)
(define-public (set-treasury-addresses 
    (conservation principal)
    (maintenance principal)
    (enforcement principal)
)
    (begin
        ;; Check admin privileges
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        ;; Set addresses
        (var-set conservation-address (some conservation))
        (var-set maintenance-address (some maintenance))
        (var-set enforcement-address (some enforcement))
        
        (ok true)
    )
)

;; Withdraw from conservation fund (admin only)
(define-public (withdraw-conservation-fund (amount uint) (recipient principal))
    (begin
        ;; Check admin privileges
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        ;; Check sufficient funds
        (asserts! (<= amount (var-get conservation-fund)) err-insufficient-funds)
        
        ;; Transfer funds
        (try! (as-contract (stx-transfer? amount tx-sender recipient)))
        
        ;; Update fund balance
        (var-set conservation-fund (- (var-get conservation-fund) amount))
        
        (ok amount)
    )
)

;; Withdraw from maintenance fund (admin only)
(define-public (withdraw-maintenance-fund (amount uint) (recipient principal))
    (begin
        ;; Check admin privileges
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        ;; Check sufficient funds
        (asserts! (<= amount (var-get maintenance-fund)) err-insufficient-funds)
        
        ;; Transfer funds
        (try! (as-contract (stx-transfer? amount tx-sender recipient)))
        
        ;; Update fund balance
        (var-set maintenance-fund (- (var-get maintenance-fund) amount))
        
        (ok amount)
    )
)

;; Withdraw from enforcement fund (admin only)
(define-public (withdraw-enforcement-fund (amount uint) (recipient principal))
    (begin
        ;; Check admin privileges
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        ;; Check sufficient funds
        (asserts! (<= amount (var-get enforcement-fund)) err-insufficient-funds)
        
        ;; Transfer funds
        (try! (as-contract (stx-transfer? amount tx-sender recipient)))
        
        ;; Update fund balance
        (var-set enforcement-fund (- (var-get enforcement-fund) amount))
        
        (ok amount)
    )
)

;; ======================================================
;; READ-ONLY FUNCTIONS
;; ======================================================

;; Get payment information
(define-read-only (get-payment (payment-id uint))
    (map-get? payments { payment-id: payment-id })
)

;; Get fisher payment history
(define-read-only (get-fisher-payment-history (fisher principal))
    (map-get? fisher-payments { fisher: fisher })
)

;; Get penalty information
(define-read-only (get-penalty (penalty-id uint))
    (map-get? penalties { penalty-id: penalty-id })
)

;; Get quota payment information
(define-read-only (get-quota-payment (quota-id uint))
    (map-get? quota-payments { quota-id: quota-id })
)

;; Get fund balances
(define-read-only (get-fund-balances)
    {
        conservation-fund: (var-get conservation-fund),
        maintenance-fund: (var-get maintenance-fund),
        enforcement-fund: (var-get enforcement-fund),
        total-revenue: (var-get total-revenue),
        contract-balance: (stx-get-balance (as-contract tx-sender))
    }
)

;; Get treasury addresses
(define-read-only (get-treasury-addresses)
    {
        conservation-address: (var-get conservation-address),
        maintenance-address: (var-get maintenance-address),
        enforcement-address: (var-get enforcement-address)
    }
)

;; Get system statistics
(define-read-only (get-payment-stats)
    {
        total-revenue: (var-get total-revenue),
        payment-processing-active: (var-get payment-processing-active),
        current-payment-id: (var-get payment-id-nonce),
        current-penalty-id: (var-get penalty-id-nonce),
        contract-owner: contract-owner,
        current-block: stacks-block-height
    }
)

;; ======================================================
;; ADMIN FUNCTIONS
;; ======================================================

;; Toggle payment processing (admin only)
(define-public (toggle-payment-processing)
    (begin
        ;; Check admin privileges
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        ;; Toggle status
        (var-set payment-processing-active (not (var-get payment-processing-active)))
        
        (ok (var-get payment-processing-active))
    )
)

;; Emergency fund withdrawal (admin only)
(define-public (emergency-withdraw (amount uint) (recipient principal))
    (begin
        ;; Check admin privileges
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        ;; Check sufficient contract balance
        (asserts! (<= amount (stx-get-balance (as-contract tx-sender))) err-insufficient-funds)
        
        ;; Transfer funds
        (try! (as-contract (stx-transfer? amount tx-sender recipient)))
        
        (ok amount)
    )
)
