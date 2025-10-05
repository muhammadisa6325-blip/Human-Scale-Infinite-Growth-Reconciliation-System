;; Small Business Unicorn Transformation Pipeline
;; Scales artisanal coffee shops to billion-dollar valuations while maintaining corner-store charm

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-value (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-insufficient-funds (err u104))

;; Data Variables
(define-data-var next-business-id uint u1)
(define-data-var platform-fee uint u50) ;; 0.5% fee in basis points
(define-data-var min-charm-score uint u70) ;; Minimum charm score out of 100

;; Data Maps
(define-map businesses
    uint
    {
        owner: principal,
        name: (string-ascii 64),
        business-type: (string-ascii 32),
        current-valuation: uint,
        target-valuation: uint,
        charm-score: uint,
        community-engagement: uint,
        revenue-monthly: uint,
        scaling-stage: uint,
        authenticity-index: uint,
        created-at: uint
    }
)

(define-map business-milestones
    uint
    {
        milestone-1: bool, ;; Local favorite status
        milestone-2: bool, ;; Regional recognition
        milestone-3: bool, ;; Multi-location expansion
        milestone-4: bool, ;; National presence
        milestone-5: bool, ;; Unicorn valuation achieved
        last-updated: uint
    }
)

(define-map charm-metrics
    uint
    {
        customer-loyalty: uint,
        local-community-ties: uint,
        authentic-atmosphere: uint,
        personal-service: uint,
        tradition-preservation: uint
    }
)

(define-map revenue-history
    { business-id: uint, month: uint }
    {
        revenue: uint,
        growth-rate: int,
        authenticity-maintained: bool
    }
)

;; Public Functions

;; Register a new business for transformation
(define-public (register-business 
    (name (string-ascii 64))
    (business-type (string-ascii 32))
    (initial-valuation uint)
    (target-valuation uint)
    (monthly-revenue uint))
    (let
        (
            (business-id (var-get next-business-id))
            (charm-score u80) ;; Starting charm score for artisanal businesses
        )
        ;; Validate inputs
        (asserts! (> (len name) u0) err-invalid-value)
        (asserts! (>= target-valuation initial-valuation) err-invalid-value)
        (asserts! (>= target-valuation u1000000000) err-invalid-value) ;; Must target at least $1B
        
        ;; Create business record
        (map-set businesses business-id
            {
                owner: tx-sender,
                name: name,
                business-type: business-type,
                current-valuation: initial-valuation,
                target-valuation: target-valuation,
                charm-score: charm-score,
                community-engagement: u50,
                revenue-monthly: monthly-revenue,
                scaling-stage: u1,
                authenticity-index: u100,
                created-at: stacks-block-height
            }
        )
        
        ;; Initialize milestones
        (map-set business-milestones business-id
            {
                milestone-1: false,
                milestone-2: false,
                milestone-3: false,
                milestone-4: false,
                milestone-5: false,
                last-updated: stacks-block-height
            }
        )
        
        ;; Initialize charm metrics
        (map-set charm-metrics business-id
            {
                customer-loyalty: u75,
                local-community-ties: u85,
                authentic-atmosphere: u90,
                personal-service: u80,
                tradition-preservation: u85
            }
        )
        
        ;; Increment counter
        (var-set next-business-id (+ business-id u1))
        
        (ok business-id)
    )
)

;; Update business valuation and metrics
(define-public (update-business-metrics
    (business-id uint)
    (new-valuation uint)
    (new-monthly-revenue uint)
    (community-engagement uint)
    (charm-adjustment int))
    (let
        (
            (business (unwrap! (map-get? businesses business-id) err-not-found))
        )
        ;; Check ownership
        (asserts! (is-eq (get owner business) tx-sender) err-owner-only)
        
        ;; Validate inputs
        (asserts! (>= new-valuation (get current-valuation business)) err-invalid-value)
        (asserts! (<= community-engagement u100) err-invalid-value)
        
        ;; Calculate new charm score
        (let
            (
                (current-charm (get charm-score business))
                (new-charm-score (if (>= charm-adjustment 0)
                    (if (<= (+ current-charm (to-uint charm-adjustment)) u100)
                        (+ current-charm (to-uint charm-adjustment))
                        u100
                    )
                    (if (>= current-charm (to-uint (- charm-adjustment)))
                        (- current-charm (to-uint (- charm-adjustment)))
                        u0
                    )
                ))
            )
            ;; Ensure minimum charm score is maintained
            (asserts! (>= new-charm-score (var-get min-charm-score)) err-invalid-value)
            
            ;; Update business data
            (map-set businesses business-id
                (merge business
                    {
                        current-valuation: new-valuation,
                        revenue-monthly: new-monthly-revenue,
                        community-engagement: community-engagement,
                        charm-score: new-charm-score
                    }
                )
            )
            
            (ok true)
        )
    )
)

;; Advance to next scaling stage
(define-public (advance-scaling-stage (business-id uint))
    (let
        (
            (business (unwrap! (map-get? businesses business-id) err-not-found))
            (milestones (unwrap! (map-get? business-milestones business-id) err-not-found))
        )
        ;; Check ownership
        (asserts! (is-eq (get owner business) tx-sender) err-owner-only)
        
        (let
            (
                (current-stage (get scaling-stage business))
                (new-stage (+ current-stage u1))
            )
            ;; Validate progression requirements
            (asserts! (<= new-stage u5) err-invalid-value)
            (asserts! (>= (get charm-score business) (var-get min-charm-score)) err-invalid-value)
            
            ;; Update scaling stage
            (map-set businesses business-id
                (merge business { scaling-stage: (if (<= new-stage u5) new-stage u5) })
            )
            
            ;; Update corresponding milestone
            (map-set business-milestones business-id
                (merge milestones { last-updated: stacks-block-height })
            )
            
            (ok new-stage)
        )
    )
)

;; Record monthly revenue with growth tracking
(define-public (record-monthly-revenue
    (business-id uint)
    (month uint)
    (revenue uint)
    (authenticity-maintained bool))
    (let
        (
            (business (unwrap! (map-get? businesses business-id) err-not-found))
        )
        ;; Check ownership
        (asserts! (is-eq (get owner business) tx-sender) err-owner-only)
        
        ;; Calculate growth rate
        (let
            (
                (previous-revenue (get revenue-monthly business))
                (growth-rate (if (> previous-revenue u0)
                    (to-int (/ (* (- revenue previous-revenue) u100) previous-revenue))
                    0
                ))
            )
            ;; Record revenue history
            (map-set revenue-history { business-id: business-id, month: month }
                {
                    revenue: revenue,
                    growth-rate: growth-rate,
                    authenticity-maintained: authenticity-maintained
                }
            )
            
            ;; Update business monthly revenue
            (map-set businesses business-id
                (merge business { revenue-monthly: revenue })
            )
            
            (ok growth-rate)
        )
    )
)

;; Update charm metrics individually
(define-public (update-charm-metrics
    (business-id uint)
    (customer-loyalty uint)
    (community-ties uint)
    (atmosphere uint)
    (service uint)
    (tradition uint))
    (let
        (
            (business (unwrap! (map-get? businesses business-id) err-not-found))
        )
        ;; Check ownership
        (asserts! (is-eq (get owner business) tx-sender) err-owner-only)
        
        ;; Validate all metrics are within range
        (asserts! (<= customer-loyalty u100) err-invalid-value)
        (asserts! (<= community-ties u100) err-invalid-value)
        (asserts! (<= atmosphere u100) err-invalid-value)
        (asserts! (<= service u100) err-invalid-value)
        (asserts! (<= tradition u100) err-invalid-value)
        
        ;; Update charm metrics
        (map-set charm-metrics business-id
            {
                customer-loyalty: customer-loyalty,
                local-community-ties: community-ties,
                authentic-atmosphere: atmosphere,
                personal-service: service,
                tradition-preservation: tradition
            }
        )
        
        ;; Calculate and update overall charm score
        (let
            (
                (overall-charm (/ (+ customer-loyalty community-ties atmosphere service tradition) u5))
            )
            (map-set businesses business-id
                (merge business { charm-score: overall-charm })
            )
            
            (ok overall-charm)
        )
    )
)

;; Read-only functions

(define-read-only (get-business (business-id uint))
    (map-get? businesses business-id)
)

(define-read-only (get-business-milestones (business-id uint))
    (map-get? business-milestones business-id)
)

(define-read-only (get-charm-metrics (business-id uint))
    (map-get? charm-metrics business-id)
)

(define-read-only (get-revenue-history (business-id uint) (month uint))
    (map-get? revenue-history { business-id: business-id, month: month })
)

(define-read-only (calculate-transformation-score (business-id uint))
    (match (map-get? businesses business-id)
        business
        (let
            (
                (valuation-growth (/ (* (- (get current-valuation business) u1000000) u100) u1000000))
                (charm-factor (get charm-score business))
                (engagement-factor (get community-engagement business))
            )
            (some (/ (+ valuation-growth charm-factor engagement-factor) u3))
        )
        none
    )
)

(define-read-only (get-next-business-id)
    (var-get next-business-id)
)

(define-read-only (get-platform-fee)
    (var-get platform-fee)
)

;; Admin functions
(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-fee u1000) err-invalid-value) ;; Max 10% fee
        (var-set platform-fee new-fee)
        (ok true)
    )
)

(define-public (set-min-charm-score (new-min uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-min u100) err-invalid-value)
        (var-set min-charm-score new-min)
        (ok true)
    )
)
