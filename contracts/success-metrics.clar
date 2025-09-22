;; title: success-metrics
;; version: 1.0.0
;; summary: Track business success and community economic impact
;; description: Smart contract for measuring business performance and community development

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u800))
(define-constant ERR_NOT_FOUND (err u801))
(define-constant ERR_INVALID_INPUT (err u802))
(define-constant ERR_ALREADY_EXISTS (err u803))

;; data vars
(define-data-var next-metric-id uint u1)
(define-data-var total-businesses-tracked uint u0)
(define-data-var total-economic-impact uint u0)
(define-data-var community-success-score uint u0)

;; data maps
;; Business performance tracking
(define-map business-metrics
    principal ;; business-owner
    {
        business-name: (string-ascii 100),
        start-date: uint,
        current-stage: (string-ascii 30), ;; "pre-revenue", "early-revenue", "growth", "established"
        monthly-revenue: uint,
        monthly-expenses: uint,
        employee-count: uint,
        customer-count: uint,
        funding-raised: uint,
        funding-sources: (list 5 (string-ascii 50)),
        sustainability-score: uint, ;; 0-100
        growth-rate: uint ;; percentage
    }
)

;; Community economic indicators
(define-map economic-indicators
    {period: uint, indicator-type: (string-ascii 50)} ;; monthly tracking
    {
        total-businesses: uint,
        new-businesses: uint,
        failed-businesses: uint,
        total-employment: uint,
        total-revenue: uint,
        local-spending: uint,
        investment-attracted: uint,
        economic-diversity-index: uint
    }
)

;; Success milestones
(define-map business-milestones
    {business: principal, milestone-id: uint}
    {
        milestone-type: (string-ascii 50), ;; "first-sale", "break-even", "first-hire", "expansion"
        achievement-date: uint,
        milestone-value: uint,
        description: (string-ascii 200),
        impact-score: uint, ;; 1-100
        verified: bool
    }
)

;; Investment returns tracking
(define-map investment-returns
    {investor: principal, business: principal}
    {
        initial-investment: uint,
        investment-date: uint,
        current-value: uint,
        dividends-received: uint,
        roi-percentage: uint,
        investment-status: (string-ascii 20), ;; "active", "exited", "failed"
        exit-date: uint
    }
)

;; Job creation tracking
(define-map job-creation
    principal ;; business
    {
        initial-jobs: uint,
        current-jobs: uint,
        jobs-created: uint,
        job-types: (list 5 (string-ascii 50)),
        average-wage: uint,
        local-hires: uint,
        skill-development-programs: uint
    }
)

;; Local spending impact
(define-map local-spending-impact
    principal ;; business
    {
        local-suppliers: uint,
        local-spending-percentage: uint,
        community-partnerships: uint,
        local-procurement: uint,
        supply-chain-local-value: uint
    }
)

;; Innovation and growth metrics
(define-map innovation-metrics
    principal ;; business
    {
        product-innovations: uint,
        process-improvements: uint,
        technology-adoption: uint,
        market-expansion: uint,
        intellectual-property: uint,
        research-development-investment: uint
    }
)

;; Community development indicators
(define-map community-development
    uint ;; period
    {
        infrastructure-improvements: uint,
        social-programs-funded: uint,
        education-initiatives: uint,
        environmental-projects: uint,
        community-events: uint,
        civic-engagement-score: uint
    }
)

;; Sustainability tracking
(define-map sustainability-metrics
    principal ;; business
    {
        environmental-impact-score: uint, ;; 0-100 (higher is better)
        waste-reduction: uint,
        energy-efficiency: uint,
        carbon-footprint: uint,
        sustainable-practices: uint,
        green-certifications: uint
    }
)

;; Failure analysis
(define-map business-failures
    principal ;; failed-business
    {
        closure-date: uint,
        closure-reason: (string-ascii 200),
        lessons-learned: (string-ascii 500),
        resources-recovered: uint,
        impact-on-community: uint,
        failure-category: (string-ascii 50)
    }
)

;; private functions
(define-private (calculate-roi (initial-investment uint) (current-value uint))
    (if (> initial-investment u0)
        (/ (* (- current-value initial-investment) u100) initial-investment)
        u0)
)

(define-private (calculate-growth-rate (previous-value uint) (current-value uint))
    (if (> previous-value u0)
        (/ (* (- current-value previous-value) u100) previous-value)
        u0)
)

(define-private (update-community-success-score)
    (let (
        (total-businesses (var-get total-businesses-tracked))
        (economic-impact (var-get total-economic-impact))
        (base-score (if (> total-businesses u0) (/ economic-impact total-businesses) u0))
    )
    (var-set community-success-score (if (> base-score u1000) u1000 base-score))
    )
)

;; public functions

;; Record business metrics
(define-public (record-business-metrics
    (business-name (string-ascii 100))
    (current-stage (string-ascii 30))
    (monthly-revenue uint)
    (monthly-expenses uint)
    (employee-count uint)
    (customer-count uint)
    (funding-raised uint)
    (funding-sources (list 5 (string-ascii 50)))
)
    (begin
        (asserts! (> (len business-name) u0) ERR_INVALID_INPUT)
        
        (let (
            (current-metrics (map-get? business-metrics tx-sender))
            (growth-rate (if (is-some current-metrics)
                           (calculate-growth-rate (get monthly-revenue (unwrap-panic current-metrics)) monthly-revenue)
                           u0))
            (sustainability-score (if (> monthly-expenses u0)
                                   (/ (* monthly-revenue u100) monthly-expenses)
                                   u0))
        )
        
        (map-set business-metrics tx-sender {
            business-name: business-name,
            start-date: (if (is-some current-metrics) (get start-date (unwrap-panic current-metrics)) block-height),
            current-stage: current-stage,
            monthly-revenue: monthly-revenue,
            monthly-expenses: monthly-expenses,
            employee-count: employee-count,
            customer-count: customer-count,
            funding-raised: funding-raised,
            funding-sources: funding-sources,
            sustainability-score: (if (> sustainability-score u200) u200 sustainability-score),
            growth-rate: growth-rate
        })
        
        ;; Update totals if new business
        (if (is-none current-metrics)
            (var-set total-businesses-tracked (+ (var-get total-businesses-tracked) u1))
            false)
        
        ;; Update community impact
        (var-set total-economic-impact (+ (var-get total-economic-impact) monthly-revenue))
        (update-community-success-score)
        
        (ok true))
    )
)

;; Record milestone achievement
(define-public (record-milestone
    (milestone-type (string-ascii 50))
    (milestone-value uint)
    (description (string-ascii 200))
    (impact-score uint)
)
    (let (
        (milestone-id (var-get next-metric-id))
        (milestone-key {business: tx-sender, milestone-id: milestone-id})
    )
        (asserts! (> (len milestone-type) u0) ERR_INVALID_INPUT)
        (asserts! (and (>= impact-score u1) (<= impact-score u100)) ERR_INVALID_INPUT)
        
        (map-set business-milestones milestone-key {
            milestone-type: milestone-type,
            achievement-date: block-height,
            milestone-value: milestone-value,
            description: description,
            impact-score: impact-score,
            verified: false
        })
        
        (var-set next-metric-id (+ milestone-id u1))
        (ok milestone-id)
    )
)

;; Track investment returns
(define-public (record-investment-return
    (business principal)
    (initial-investment uint)
    (current-value uint)
    (dividends-received uint)
    (investment-status (string-ascii 20))
)
    (let (
        (roi (calculate-roi initial-investment current-value))
        (return-key {investor: tx-sender, business: business})
    )
        (asserts! (> initial-investment u0) ERR_INVALID_INPUT)
        
        (map-set investment-returns return-key {
            initial-investment: initial-investment,
            investment-date: (match (map-get? investment-returns return-key)
                                existing-data (get investment-date existing-data)
                                block-height),
            current-value: current-value,
            dividends-received: dividends-received,
            roi-percentage: roi,
            investment-status: investment-status,
            exit-date: (if (is-eq investment-status "exited") block-height u0)
        })
        
        (ok roi)
    )
)

;; Record job creation
(define-public (record-job-creation
    (current-jobs uint)
    (job-types (list 5 (string-ascii 50)))
    (average-wage uint)
    (local-hires uint)
    (skill-programs uint)
)
    (let (
        (existing-data (map-get? job-creation tx-sender))
        (initial-jobs (if (is-some existing-data) (get initial-jobs (unwrap-panic existing-data)) current-jobs))
        (jobs-created (if (> current-jobs initial-jobs) (- current-jobs initial-jobs) u0))
    )
        (map-set job-creation tx-sender {
            initial-jobs: initial-jobs,
            current-jobs: current-jobs,
            jobs-created: jobs-created,
            job-types: job-types,
            average-wage: average-wage,
            local-hires: local-hires,
            skill-development-programs: skill-programs
        })
        
        (ok jobs-created)
    )
)

;; Record economic indicators for period
(define-public (record-economic-indicators
    (period uint)
    (indicator-type (string-ascii 50))
    (total-businesses uint)
    (new-businesses uint)
    (failed-businesses uint)
    (total-employment uint)
    (total-revenue uint)
    (investment-attracted uint)
)
    (let (
        (indicator-key {period: period, indicator-type: indicator-type})
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        
        (map-set economic-indicators indicator-key {
            total-businesses: total-businesses,
            new-businesses: new-businesses,
            failed-businesses: failed-businesses,
            total-employment: total-employment,
            total-revenue: total-revenue,
            local-spending: u0,
            investment-attracted: investment-attracted,
            economic-diversity-index: u0
        })
        
        (ok true)
    )
)

;; Record business failure
(define-public (record-business-failure
    (business principal)
    (closure-reason (string-ascii 200))
    (lessons-learned (string-ascii 500))
    (resources-recovered uint)
    (failure-category (string-ascii 50))
)
    (begin
        (asserts! (or (is-eq tx-sender business) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
        
        (map-set business-failures business {
            closure-date: block-height,
            closure-reason: closure-reason,
            lessons-learned: lessons-learned,
            resources-recovered: resources-recovered,
            impact-on-community: u0,
            failure-category: failure-category
        })
        
        (ok true)
    )
)

;; Update sustainability metrics
(define-public (update-sustainability-metrics
    (environmental-score uint)
    (waste-reduction uint)
    (energy-efficiency uint)
    (carbon-footprint uint)
    (sustainable-practices uint)
)
    (begin
        (asserts! (and (>= environmental-score u0) (<= environmental-score u100)) ERR_INVALID_INPUT)
        
        (map-set sustainability-metrics tx-sender {
            environmental-impact-score: environmental-score,
            waste-reduction: waste-reduction,
            energy-efficiency: energy-efficiency,
            carbon-footprint: carbon-footprint,
            sustainable-practices: sustainable-practices,
            green-certifications: u0
        })
        
        (ok true)
    )
)

;; Verify milestone achievement
(define-public (verify-milestone (business principal) (milestone-id uint))
    (let (
        (milestone-key {business: business, milestone-id: milestone-id})
        (milestone-data (unwrap! (map-get? business-milestones milestone-key) ERR_NOT_FOUND))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        
        (map-set business-milestones milestone-key (merge milestone-data {verified: true}))
        (ok true)
    )
)

;; read only functions

(define-read-only (get-business-metrics (business principal))
    (map-get? business-metrics business)
)

(define-read-only (get-economic-indicators (period uint) (indicator-type (string-ascii 50)))
    (map-get? economic-indicators {period: period, indicator-type: indicator-type})
)

(define-read-only (get-business-milestone (business principal) (milestone-id uint))
    (map-get? business-milestones {business: business, milestone-id: milestone-id})
)

(define-read-only (get-investment-returns (investor principal) (business principal))
    (map-get? investment-returns {investor: investor, business: business})
)

(define-read-only (get-job-creation (business principal))
    (map-get? job-creation business)
)

(define-read-only (get-sustainability-metrics (business principal))
    (map-get? sustainability-metrics business)
)

(define-read-only (get-total-businesses-tracked)
    (var-get total-businesses-tracked)
)

(define-read-only (get-total-economic-impact)
    (var-get total-economic-impact)
)

(define-read-only (get-community-success-score)
    (var-get community-success-score)
)
