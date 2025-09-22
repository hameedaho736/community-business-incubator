;; title: resource-sharing
;; version: 1.0.0
;; summary: Share business resources including space, equipment, and expertise
;; description: Smart contract for community-supported resource sharing and business incubation

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u700))
(define-constant ERR_NOT_FOUND (err u701))
(define-constant ERR_INVALID_INPUT (err u702))
(define-constant ERR_ALREADY_EXISTS (err u703))
(define-constant ERR_RESOURCE_UNAVAILABLE (err u704))
(define-constant ERR_INSUFFICIENT_FUNDS (err u705))

;; data vars
(define-data-var next-resource-id uint u1)
(define-data-var next-booking-id uint u1)
(define-data-var total-resources uint u0)
(define-data-var total-entrepreneurs uint u0)

;; data maps
;; Business resources available for sharing
(define-map shared-resources
    uint ;; resource-id
    {
        resource-name: (string-ascii 100),
        resource-type: (string-ascii 50), ;; "space", "equipment", "expertise", "funding"
        description: (string-ascii 500),
        owner: principal,
        location: (string-ascii 100),
        availability-schedule: (string-ascii 200),
        cost-per-hour: uint, ;; in microSTX
        capacity: uint,
        requirements: (string-ascii 300),
        status: (string-ascii 20), ;; "available", "booked", "maintenance"
        rating: uint, ;; 0-100
        total-bookings: uint
    }
)

;; Resource bookings and reservations
(define-map resource-bookings
    uint ;; booking-id
    {
        resource-id: uint,
        entrepreneur: principal,
        start-time: uint,
        end-time: uint,
        total-cost: uint,
        purpose: (string-ascii 200),
        status: (string-ascii 20), ;; "pending", "confirmed", "completed", "cancelled"
        payment-status: (string-ascii 20),
        feedback-score: uint,
        feedback-comments: (string-ascii 300)
    }
)

;; Entrepreneur profiles
(define-map entrepreneurs
    principal
    {
        business-name: (string-ascii 100),
        business-type: (string-ascii 50),
        stage: (string-ascii 30), ;; "idea", "startup", "growth", "mature"
        description: (string-ascii 500),
        resources-needed: (list 10 (string-ascii 50)),
        expertise-offered: (list 5 (string-ascii 50)),
        funding-needed: uint,
        funding-raised: uint,
        join-date: uint,
        reputation-score: uint,
        successful-bookings: uint
    }
)

;; Mentorship and expertise sharing
(define-map mentorship-offers
    {mentor: principal, expertise-area: (string-ascii 50)}
    {
        mentor-name: (string-ascii 100),
        experience-years: uint,
        specialization: (string-ascii 200),
        availability: (string-ascii 100),
        hourly-rate: uint,
        rating: uint,
        total-sessions: uint,
        bio: (string-ascii 400)
    }
)

;; Community investment and funding
(define-map funding-opportunities
    uint ;; opportunity-id
    {
        entrepreneur: principal,
        business-plan: (string-ascii 500),
        funding-goal: uint,
        current-funding: uint,
        investors: (list 10 principal),
        investment-terms: (string-ascii 300),
        deadline: uint,
        status: (string-ascii 20),
        roi-projection: uint,
        risk-level: uint ;; 1-5 scale
    }
)

;; Equipment sharing network
(define-map shared-equipment
    uint ;; equipment-id
    {
        equipment-name: (string-ascii 100),
        category: (string-ascii 50),
        owner: principal,
        condition: (string-ascii 20), ;; "excellent", "good", "fair", "needs-repair"
        value: uint,
        rental-rate: uint,
        maintenance-schedule: (string-ascii 100),
        current-user: (optional principal),
        usage-history: uint,
        insurance-covered: bool
    }
)

;; Workspace sharing
(define-map shared-workspaces
    uint ;; workspace-id
    {
        workspace-name: (string-ascii 100),
        address: (string-ascii 200),
        owner: principal,
        capacity: uint,
        amenities: (list 10 (string-ascii 30)),
        available-hours: (string-ascii 100),
        monthly-rate: uint,
        current-occupants: uint,
        workspace-type: (string-ascii 30), ;; "private-office", "coworking", "meeting-room"
        utilities-included: bool
    }
)

;; Resource usage analytics
(define-map usage-analytics
    {resource-id: uint, period: uint} ;; period = month/year
    {
        total-bookings: uint,
        total-revenue: uint,
        average-rating: uint,
        utilization-rate: uint, ;; percentage
        peak-hours: (string-ascii 50),
        most-common-use: (string-ascii 100)
    }
)

;; Community investment pool
(define-map investment-pool
    principal ;; investor
    {
        total-invested: uint,
        active-investments: uint,
        roi-earned: uint,
        investment-history: (list 5 uint), ;; opportunity-ids
        risk-preference: uint, ;; 1-5 scale
        investment-focus: (list 5 (string-ascii 50))
    }
)

;; private functions
(define-private (is-resource-available (resource-id uint) (start-time uint) (end-time uint))
    (let (
        (resource-data (map-get? shared-resources resource-id))
    )
    (match resource-data
        resource (is-eq (get status resource) "available")
        false))
)

(define-private (calculate-booking-cost (resource-id uint) (hours uint))
    (let (
        (resource-data (unwrap! (map-get? shared-resources resource-id) u0))
        (hourly-rate (get cost-per-hour resource-data))
    )
    (* hourly-rate hours))
)

(define-private (update-entrepreneur-reputation (entrepreneur principal) (points uint))
    (let (
        (current-profile (default-to {business-name: "", business-type: "", stage: "idea", description: "", resources-needed: (list), expertise-offered: (list), funding-needed: u0, funding-raised: u0, join-date: u0, reputation-score: u0, successful-bookings: u0}
                                    (map-get? entrepreneurs entrepreneur)))
        (new-reputation (+ (get reputation-score current-profile) points))
    )
    (map-set entrepreneurs entrepreneur 
            (merge current-profile {reputation-score: new-reputation}))
    )
)

;; public functions

;; Register as entrepreneur
(define-public (register-entrepreneur
    (business-name (string-ascii 100))
    (business-type (string-ascii 50))
    (stage (string-ascii 30))
    (description (string-ascii 500))
    (resources-needed (list 10 (string-ascii 50)))
    (expertise-offered (list 5 (string-ascii 50)))
    (funding-needed uint)
)
    (begin
        (asserts! (> (len business-name) u0) ERR_INVALID_INPUT)
        (asserts! (is-none (map-get? entrepreneurs tx-sender)) ERR_ALREADY_EXISTS)
        
        (map-set entrepreneurs tx-sender {
            business-name: business-name,
            business-type: business-type,
            stage: stage,
            description: description,
            resources-needed: resources-needed,
            expertise-offered: expertise-offered,
            funding-needed: funding-needed,
            funding-raised: u0,
            join-date: block-height,
            reputation-score: u100, ;; Starting reputation
            successful-bookings: u0
        })
        
        (var-set total-entrepreneurs (+ (var-get total-entrepreneurs) u1))
        (ok true)
    )
)

;; Add shared resource
(define-public (add-shared-resource
    (resource-name (string-ascii 100))
    (resource-type (string-ascii 50))
    (description (string-ascii 500))
    (location (string-ascii 100))
    (cost-per-hour uint)
    (capacity uint)
    (requirements (string-ascii 300))
)
    (let (
        (resource-id (var-get next-resource-id))
    )
        (asserts! (> (len resource-name) u0) ERR_INVALID_INPUT)
        (asserts! (> capacity u0) ERR_INVALID_INPUT)
        
        (map-set shared-resources resource-id {
            resource-name: resource-name,
            resource-type: resource-type,
            description: description,
            owner: tx-sender,
            location: location,
            availability-schedule: "9AM-5PM Mon-Fri",
            cost-per-hour: cost-per-hour,
            capacity: capacity,
            requirements: requirements,
            status: "available",
            rating: u100,
            total-bookings: u0
        })
        
        (var-set next-resource-id (+ resource-id u1))
        (var-set total-resources (+ (var-get total-resources) u1))
        
        (ok resource-id)
    )
)

;; Book a resource
(define-public (book-resource
    (resource-id uint)
    (start-time uint)
    (end-time uint)
    (purpose (string-ascii 200))
)
    (let (
        (booking-id (var-get next-booking-id))
        (resource-data (unwrap! (map-get? shared-resources resource-id) ERR_NOT_FOUND))
        (hours (/ (- end-time start-time) u60)) ;; Assuming block-based time
        (total-cost (calculate-booking-cost resource-id hours))
    )
        (asserts! (is-resource-available resource-id start-time end-time) ERR_RESOURCE_UNAVAILABLE)
        (asserts! (> end-time start-time) ERR_INVALID_INPUT)
        (asserts! (is-some (map-get? entrepreneurs tx-sender)) ERR_UNAUTHORIZED)
        
        ;; Create booking
        (map-set resource-bookings booking-id {
            resource-id: resource-id,
            entrepreneur: tx-sender,
            start-time: start-time,
            end-time: end-time,
            total-cost: total-cost,
            purpose: purpose,
            status: "pending",
            payment-status: "pending",
            feedback-score: u0,
            feedback-comments: ""
        })
        
        ;; Update resource status
        (map-set shared-resources resource-id 
                (merge resource-data {
                    status: "booked",
                    total-bookings: (+ (get total-bookings resource-data) u1)
                }))
        
        (var-set next-booking-id (+ booking-id u1))
        (ok booking-id)
    )
)

;; Offer mentorship
(define-public (offer-mentorship
    (expertise-area (string-ascii 50))
    (mentor-name (string-ascii 100))
    (experience-years uint)
    (specialization (string-ascii 200))
    (hourly-rate uint)
    (bio (string-ascii 400))
)
    (let (
        (mentorship-key {mentor: tx-sender, expertise-area: expertise-area})
    )
        (asserts! (> (len mentor-name) u0) ERR_INVALID_INPUT)
        (asserts! (is-none (map-get? mentorship-offers mentorship-key)) ERR_ALREADY_EXISTS)
        
        (map-set mentorship-offers mentorship-key {
            mentor-name: mentor-name,
            experience-years: experience-years,
            specialization: specialization,
            availability: "Weekdays 2-6PM",
            hourly-rate: hourly-rate,
            rating: u100,
            total-sessions: u0,
            bio: bio
        })
        
        (ok true)
    )
)

;; Create funding opportunity
(define-public (create-funding-opportunity
    (business-plan (string-ascii 500))
    (funding-goal uint)
    (investment-terms (string-ascii 300))
    (deadline uint)
    (roi-projection uint)
    (risk-level uint)
)
    (let (
        (opportunity-id (var-get next-resource-id))
    )
        (asserts! (> funding-goal u0) ERR_INVALID_INPUT)
        (asserts! (and (>= risk-level u1) (<= risk-level u5)) ERR_INVALID_INPUT)
        (asserts! (is-some (map-get? entrepreneurs tx-sender)) ERR_UNAUTHORIZED)
        
        (map-set funding-opportunities opportunity-id {
            entrepreneur: tx-sender,
            business-plan: business-plan,
            funding-goal: funding-goal,
            current-funding: u0,
            investors: (list),
            investment-terms: investment-terms,
            deadline: deadline,
            status: "open",
            roi-projection: roi-projection,
            risk-level: risk-level
        })
        
        (var-set next-resource-id (+ opportunity-id u1))
        (ok opportunity-id)
    )
)

;; Complete booking with feedback
(define-public (complete-booking
    (booking-id uint)
    (feedback-score uint)
    (feedback-comments (string-ascii 300))
)
    (let (
        (booking-data (unwrap! (map-get? resource-bookings booking-id) ERR_NOT_FOUND))
        (resource-data (unwrap! (map-get? shared-resources (get resource-id booking-data)) ERR_NOT_FOUND))
    )
        (asserts! (is-eq (get entrepreneur booking-data) tx-sender) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status booking-data) "confirmed") ERR_INVALID_INPUT)
        (asserts! (and (>= feedback-score u1) (<= feedback-score u5)) ERR_INVALID_INPUT)
        
        ;; Update booking
        (map-set resource-bookings booking-id 
                (merge booking-data {
                    status: "completed",
                    feedback-score: feedback-score,
                    feedback-comments: feedback-comments
                }))
        
        ;; Update resource availability
        (map-set shared-resources (get resource-id booking-data)
                (merge resource-data {status: "available"}))
        
        ;; Update entrepreneur reputation
        (update-entrepreneur-reputation tx-sender u10)
        
        ;; Update entrepreneur successful bookings
        (let (
            (entrepreneur-data (unwrap! (map-get? entrepreneurs tx-sender) ERR_NOT_FOUND))
        )
        (map-set entrepreneurs tx-sender 
                (merge entrepreneur-data {successful-bookings: (+ (get successful-bookings entrepreneur-data) u1)}))
        )
        
        (ok true)
    )
)

;; read only functions

(define-read-only (get-shared-resource (resource-id uint))
    (map-get? shared-resources resource-id)
)

(define-read-only (get-resource-booking (booking-id uint))
    (map-get? resource-bookings booking-id)
)

(define-read-only (get-entrepreneur (entrepreneur principal))
    (map-get? entrepreneurs entrepreneur)
)

(define-read-only (get-mentorship-offer (mentor principal) (expertise-area (string-ascii 50)))
    (map-get? mentorship-offers {mentor: mentor, expertise-area: expertise-area})
)

(define-read-only (get-funding-opportunity (opportunity-id uint))
    (map-get? funding-opportunities opportunity-id)
)

(define-read-only (get-total-resources)
    (var-get total-resources)
)

(define-read-only (get-total-entrepreneurs)
    (var-get total-entrepreneurs)
)
