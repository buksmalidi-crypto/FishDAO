;; fisheries-quota.clar
;; Blockchain Smart Fisheries DAO - Quota Management Contract
;; Manages fishing quotas, fisher registration, and catch reporting

;; ======================================================
;; CONSTANTS AND ERROR CODES
;; ======================================================

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-quota (err u103))
(define-constant err-quota-expired (err u104))
(define-constant err-not-registered (err u105))
(define-constant err-invalid-input (err u106))
(define-constant err-quota-exceeded (err u107))
(define-constant err-unauthorized (err u108))
(define-constant err-invalid-amount (err u109))
(define-constant err-already-reported (err u110))

;; System constants
(define-constant max-reputation u1000)
(define-constant min-reputation u0)
(define-constant blocks-per-year u525600) ;; Approximate blocks in a year
(define-constant penalty-multiplier u2)

;; ======================================================
;; DATA VARIABLES
;; ======================================================

(define-data-var fisher-id-nonce uint u0)
(define-data-var quota-id-nonce uint u0)
(define-data-var report-id-nonce uint u0)
(define-data-var total-fishers uint u0)
(define-data-var total-quotas uint u0)
(define-data-var system-active bool true)

;; ======================================================
;; DATA MAPS
;; ======================================================

;; Fisher registration and profile data
(define-map fishers
    { fisher-id: uint }
    {
        principal: principal,
        name: (string-ascii 50),
        license-number: (string-ascii 20),
        registration-date: uint,
        reputation-score: uint,
        total-quotas: uint,
        active: bool,
        violations: uint
    }
)

;; Principal to fisher ID mapping
(define-map fisher-principals
    { principal: principal }
    { fisher-id: uint }
)

;; Quota allocations by species and zone
(define-map quotas
    { quota-id: uint }
    {
        fisher-id: uint,
        species: (string-ascii 30),
        zone: (string-ascii 20),
        total-amount: uint,
        used-amount: uint,
        price-per-unit: uint,
        start-block: uint,
        end-block: uint,
        active: bool
    }
)

;; Fisher quota mapping for easy lookup
(define-map fisher-quotas
    { fisher-id: uint, species: (string-ascii 30), zone: (string-ascii 20) }
    { quota-id: uint }
)

;; Catch reports
(define-map catch-reports
    { report-id: uint }
    {
        fisher-id: uint,
        quota-id: uint,
        species: (string-ascii 30),
        zone: (string-ascii 20),
        amount: uint,
        report-block: uint,
        verified: bool,
        location-data: (string-ascii 100)
    }
)

;; Species information and limits
(define-map species-info
    { species: (string-ascii 30) }
    {
        base-price: uint,
        sustainability-factor: uint,
        max-individual-quota: uint,
        active: bool
    }
)

;; Zone information
(define-map zone-info
    { zone: (string-ascii 20) }
    {
        total-quota-limit: uint,
        allocated-quota: uint,
        zone-multiplier: uint,
        active: bool
    }
)

;; ======================================================
;; PRIVATE FUNCTIONS
;; ======================================================

;; Generate next fisher ID
(define-private (get-next-fisher-id)
    (let ((current-id (var-get fisher-id-nonce)))
        (var-set fisher-id-nonce (+ current-id u1))
        (+ current-id u1)
    )
)

;; Generate next quota ID
(define-private (get-next-quota-id)
    (let ((current-id (var-get quota-id-nonce)))
        (var-set quota-id-nonce (+ current-id u1))
        (+ current-id u1)
    )
)

;; Generate next report ID
(define-private (get-next-report-id)
    (let ((current-id (var-get report-id-nonce)))
        (var-set report-id-nonce (+ current-id u1))
        (+ current-id u1)
    )
)

;; Check if fisher exists
(define-private (fisher-exists (fisher-id uint))
    (is-some (map-get? fishers { fisher-id: fisher-id }))
)

;; Check if quota is valid and active
(define-private (quota-valid (quota-id uint))
    (match (map-get? quotas { quota-id: quota-id })
        quota-data
            (and 
                (get active quota-data)
                (<= stacks-block-height (get end-block quota-data))
            )
        false
    )
)

;; Calculate reputation adjustment based on compliance
(define-private (calculate-reputation-adjustment (accurate bool) (current-reputation uint))
    (if accurate
        (if (< current-reputation max-reputation)
            (if (<= (+ current-reputation u10) max-reputation)
                (+ current-reputation u10)
                max-reputation
            )
            current-reputation
        )
        (if (> current-reputation min-reputation)
            (if (>= current-reputation u20)
                (- current-reputation u20)
                min-reputation
            )
            current-reputation
        )
    )
)

;; ======================================================
;; PUBLIC FUNCTIONS - FISHER MANAGEMENT
;; ======================================================

;; Register a new fisher
(define-public (register-fisher (name (string-ascii 50)) (license-number (string-ascii 20)))
    (let (
        (fisher-id (get-next-fisher-id))
        (caller tx-sender)
    )
        ;; Check if fisher is already registered
        (asserts! (is-none (map-get? fisher-principals { principal: caller })) err-already-exists)
        
        ;; Validate inputs
        (asserts! (> (len name) u0) err-invalid-input)
        (asserts! (> (len license-number) u0) err-invalid-input)
        
        ;; Register fisher
        (map-set fishers
            { fisher-id: fisher-id }
            {
                principal: caller,
                name: name,
                license-number: license-number,
                registration-date: stacks-block-height,
                reputation-score: u500, ;; Start with neutral reputation
                total-quotas: u0,
                active: true,
                violations: u0
            }
        )
        
        ;; Map principal to fisher ID
        (map-set fisher-principals
            { principal: caller }
            { fisher-id: fisher-id }
        )
        
        ;; Update total fishers count
        (var-set total-fishers (+ (var-get total-fishers) u1))
        
        (ok fisher-id)
    )
)

;; Get fisher information
(define-read-only (get-fisher (fisher-id uint))
    (map-get? fishers { fisher-id: fisher-id })
)

;; Get fisher ID by principal
(define-read-only (get-fisher-id (principal principal))
    (map-get? fisher-principals { principal: principal })
)

;; Update fisher reputation (admin only)
(define-public (update-fisher-reputation (fisher-id uint) (new-reputation uint))
    (begin
        ;; Check admin privileges
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        ;; Check if fisher exists
        (asserts! (fisher-exists fisher-id) err-not-found)
        
        ;; Validate reputation range
        (asserts! (<= new-reputation max-reputation) err-invalid-input)
        
        ;; Update fisher data
        (match (map-get? fishers { fisher-id: fisher-id })
            fisher-data
                (begin
                    (map-set fishers
                        { fisher-id: fisher-id }
                        (merge fisher-data { reputation-score: new-reputation })
                    )
                    (ok true)
                )
            err-not-found
        )
    )
)

;; ======================================================
;; PUBLIC FUNCTIONS - QUOTA MANAGEMENT
;; ======================================================

;; Allocate quota to a fisher (admin only)
(define-public (allocate-quota 
    (fisher-id uint) 
    (species (string-ascii 30)) 
    (zone (string-ascii 20)) 
    (amount uint) 
    (price-per-unit uint)
    (duration-blocks uint)
)
    (let (
        (quota-id (get-next-quota-id))
        (end-block (+ stacks-block-height duration-blocks))
    )
        ;; Check admin privileges
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        ;; Validate inputs
        (asserts! (fisher-exists fisher-id) err-not-found)
        (asserts! (> amount u0) err-invalid-amount)
        (asserts! (> price-per-unit u0) err-invalid-amount)
        (asserts! (> duration-blocks u0) err-invalid-input)
        
        ;; Check if quota already exists for this fisher/species/zone combination
        (asserts! 
            (is-none (map-get? fisher-quotas { fisher-id: fisher-id, species: species, zone: zone }))
            err-already-exists
        )
        
        ;; Create quota
        (map-set quotas
            { quota-id: quota-id }
            {
                fisher-id: fisher-id,
                species: species,
                zone: zone,
                total-amount: amount,
                used-amount: u0,
                price-per-unit: price-per-unit,
                start-block: stacks-block-height,
                end-block: end-block,
                active: true
            }
        )
        
        ;; Map fisher quota for quick lookup
        (map-set fisher-quotas
            { fisher-id: fisher-id, species: species, zone: zone }
            { quota-id: quota-id }
        )
        
        ;; Update fisher's total quotas
        (match (map-get? fishers { fisher-id: fisher-id })
            fisher-data
                (map-set fishers
                    { fisher-id: fisher-id }
                    (merge fisher-data { total-quotas: (+ (get total-quotas fisher-data) u1) })
                )
            false ;; Should not happen as we checked fisher exists
        )
        
        ;; Update total quotas count
        (var-set total-quotas (+ (var-get total-quotas) u1))
        
        (ok quota-id)
    )
)

;; Get quota information
(define-read-only (get-quota (quota-id uint))
    (map-get? quotas { quota-id: quota-id })
)

;; Get quota by fisher, species, and zone
(define-read-only (get-fisher-quota (fisher-id uint) (species (string-ascii 30)) (zone (string-ascii 20)))
    (match (map-get? fisher-quotas { fisher-id: fisher-id, species: species, zone: zone })
        quota-ref
            (map-get? quotas { quota-id: (get quota-id quota-ref) })
        none
    )
)

;; ======================================================
;; PUBLIC FUNCTIONS - CATCH REPORTING
;; ======================================================

;; Report a catch
(define-public (report-catch 
    (quota-id uint) 
    (amount uint) 
    (location-data (string-ascii 100))
)
    (let (
        (report-id (get-next-report-id))
        (caller-fisher-id (get-fisher-id tx-sender))
    )
        ;; Check if caller is registered fisher
        (asserts! (is-some caller-fisher-id) err-not-registered)
        
        ;; Get fisher ID from option
        (match caller-fisher-id
            fisher-id-data
                (let ((fisher-id (get fisher-id fisher-id-data)))
                    ;; Validate quota exists and belongs to fisher
                    (match (map-get? quotas { quota-id: quota-id })
                        quota-data
                            (begin
                                ;; Check quota belongs to reporting fisher
                                (asserts! (is-eq (get fisher-id quota-data) fisher-id) err-unauthorized)
                                
                                ;; Check quota is still active
                                (asserts! (get active quota-data) err-quota-expired)
                                (asserts! (<= stacks-block-height (get end-block quota-data)) err-quota-expired)
                                
                                ;; Check sufficient quota available
                                (asserts! 
                                    (<= (+ (get used-amount quota-data) amount) (get total-amount quota-data))
                                    err-quota-exceeded
                                )
                                
                                ;; Create catch report
                                (map-set catch-reports
                                    { report-id: report-id }
                                    {
                                        fisher-id: fisher-id,
                                        quota-id: quota-id,
                                        species: (get species quota-data),
                                        zone: (get zone quota-data),
                                        amount: amount,
                                        report-block: stacks-block-height,
                                        verified: false, ;; Requires verification
                                        location-data: location-data
                                    }
                                )
                                
                                ;; Update quota usage
                                (map-set quotas
                                    { quota-id: quota-id }
                                    (merge quota-data { used-amount: (+ (get used-amount quota-data) amount) })
                                )
                                
                                (ok report-id)
                            )
                        err-not-found
                    )
                )
            err-not-registered
        )
    )
)

;; Verify a catch report (admin only)
(define-public (verify-catch-report (report-id uint) (verified bool))
    (begin
        ;; Check admin privileges
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        ;; Update report verification status
        (match (map-get? catch-reports { report-id: report-id })
            report-data
                (let (
                    (fisher-id (get fisher-id report-data))
                )
                    ;; Update report
                    (map-set catch-reports
                        { report-id: report-id }
                        (merge report-data { verified: verified })
                    )
                    
                    ;; Update fisher reputation based on verification
                    (match (map-get? fishers { fisher-id: fisher-id })
                        fisher-data
                            (let (
                                (new-reputation (calculate-reputation-adjustment verified (get reputation-score fisher-data)))
                            )
                                (map-set fishers
                                    { fisher-id: fisher-id }
                                    (merge fisher-data { reputation-score: new-reputation })
                                )
                            )
                        false
                    )
                    
                    (ok verified)
                )
            err-not-found
        )
    )
)

;; Get catch report
(define-read-only (get-catch-report (report-id uint))
    (map-get? catch-reports { report-id: report-id })
)

;; ======================================================
;; PUBLIC FUNCTIONS - SYSTEM MANAGEMENT
;; ======================================================

;; Add or update species information (admin only)
(define-public (set-species-info 
    (species (string-ascii 30)) 
    (base-price uint) 
    (sustainability-factor uint)
    (max-individual-quota uint)
)
    (begin
        ;; Check admin privileges
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        ;; Validate inputs
        (asserts! (> base-price u0) err-invalid-amount)
        (asserts! (> max-individual-quota u0) err-invalid-amount)
        
        ;; Set species information
        (map-set species-info
            { species: species }
            {
                base-price: base-price,
                sustainability-factor: sustainability-factor,
                max-individual-quota: max-individual-quota,
                active: true
            }
        )
        
        (ok true)
    )
)

;; Get species information
(define-read-only (get-species-info (species (string-ascii 30)))
    (map-get? species-info { species: species })
)

;; Add or update zone information (admin only)
(define-public (set-zone-info 
    (zone (string-ascii 20)) 
    (total-quota-limit uint) 
    (zone-multiplier uint)
)
    (begin
        ;; Check admin privileges
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        ;; Validate inputs
        (asserts! (> total-quota-limit u0) err-invalid-amount)
        (asserts! (> zone-multiplier u0) err-invalid-amount)
        
        ;; Set zone information
        (map-set zone-info
            { zone: zone }
            {
                total-quota-limit: total-quota-limit,
                allocated-quota: u0,
                zone-multiplier: zone-multiplier,
                active: true
            }
        )
        
        (ok true)
    )
)

;; Get zone information
(define-read-only (get-zone-info (zone (string-ascii 20)))
    (map-get? zone-info { zone: zone })
)

;; Get system statistics
(define-read-only (get-system-stats)
    {
        total-fishers: (var-get total-fishers),
        total-quotas: (var-get total-quotas),
        system-active: (var-get system-active),
        contract-owner: contract-owner,
        current-block: stacks-block-height
    }
)

;; Emergency system shutdown (admin only)
(define-public (toggle-system-active)
    (begin
        ;; Check admin privileges
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        ;; Toggle system status
        (var-set system-active (not (var-get system-active)))
        
        (ok (var-get system-active))
    )
)
