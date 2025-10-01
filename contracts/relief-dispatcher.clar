;; relief-dispatcher
;; Disaster Relief Coordination Smart Contract
;; Coordinate emergency response teams, track aid distribution to affected areas,
;; manage volunteer scheduling, verify resource needs through trusted oracles,
;; and ensure transparent fund allocation

;; constants
(define-constant contract-owner tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED (err u102))
(define-constant ERR-INVALID-STATUS (err u103))
(define-constant ERR-INSUFFICIENT-RESOURCES (err u104))
(define-constant ERR-INVALID-DATA (err u105))
(define-constant ERR-ALREADY-ALLOCATED (err u106))
(define-constant ERR-DEADLINE-PASSED (err u107))

;; Emergency status constants
(define-constant STATUS-DECLARED u0)
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-RESOLVING u2)
(define-constant STATUS-RESOLVED u3)

;; Resource types
(define-constant RESOURCE-FOOD u0)
(define-constant RESOURCE-WATER u1)
(define-constant RESOURCE-MEDICAL u2)
(define-constant RESOURCE-SHELTER u3)
(define-constant RESOURCE-TRANSPORT u4)

;; Priority levels
(define-constant PRIORITY-CRITICAL u0)
(define-constant PRIORITY-HIGH u1)
(define-constant PRIORITY-MEDIUM u2)
(define-constant PRIORITY-LOW u3)

;; data vars
(define-data-var next-emergency-id uint u1)
(define-data-var next-team-id uint u1)
(define-data-var next-volunteer-id uint u1)
(define-data-var next-allocation-id uint u1)
(define-data-var total-relief-funds uint u0)
(define-data-var total-distributed uint u0)

;; data maps
;; Emergency declarations and management
(define-map emergencies uint {
    coordinator: principal,
    location: (string-ascii 100),
    disaster-type: (string-ascii 50),
    severity-level: uint, ;; 1-10 scale
    affected-population: uint,
    status: uint,
    declared-at: uint,
    estimated-duration: uint,
    total-funds-needed: uint,
    funds-allocated: uint,
    resources-delivered: uint,
    teams-deployed: uint
})

;; Response teams and deployment
(define-map response-teams uint {
    team-leader: principal,
    team-name: (string-ascii 100),
    specialization: (string-ascii 50),
    team-size: uint,
    current-location: (string-ascii 100),
    deployment-status: uint,
    assigned-emergency: uint,
    deployed-at: uint,
    equipment-level: uint, ;; 1-10 scale
    experience-score: uint ;; 1-100 scale
})

;; Volunteer management and scheduling
(define-map volunteers uint {
    volunteer-address: principal,
    name: (string-ascii 100),
    skills: (list 5 (string-ascii 30)),
    availability-status: uint,
    assigned-emergency: uint,
    hours-contributed: uint,
    reliability-score: uint, ;; 1-100 scale
    last-active: uint,
    emergency-contacts: (string-ascii 200)
})

;; Resource allocation and tracking
(define-map resource-allocations uint {
    emergency-id: uint,
    resource-type: uint,
    quantity-needed: uint,
    quantity-allocated: uint,
    quantity-delivered: uint,
    priority-level: uint,
    requested-by: principal,
    allocated-at: uint,
    delivery-deadline: uint,
    supplier-info: (string-ascii 100)
})

;; Aid distribution tracking
(define-map aid-distributions {emergency-id: uint, distribution-id: uint} {
    recipient-area: (string-ascii 100),
    aid-type: uint,
    quantity-distributed: uint,
    beneficiaries-served: uint,
    distribution-date: uint,
    verified-by: principal,
    impact-assessment: uint, ;; 1-10 scale
    follow-up-needed: bool
})

;; Fund allocation and transparency
(define-map fund-allocations uint {
    emergency-id: uint,
    allocated-amount: uint,
    purpose: (string-ascii 200),
    allocated-by: principal,
    allocated-at: uint,
    spent-amount: uint,
    remaining-amount: uint,
    transparency-report: (string-ascii 300)
})

;; Needs verification from trusted oracles
(define-map verified-needs {emergency-id: uint, assessment-id: uint} {
    assessor: principal,
    needs-category: uint,
    severity-rating: uint,
    population-affected: uint,
    verification-method: (string-ascii 100),
    verified-at: uint,
    confidence-level: uint, ;; 1-100 scale
    supporting-evidence: (string-ascii 200)
})

;; public functions

;; Declare new emergency
(define-public (declare-emergency
    (location (string-ascii 100))
    (disaster-type (string-ascii 50))
    (severity-level uint)
    (affected-population uint)
    (estimated-duration uint)
    (funds-needed uint))
    (let (
        (emergency-id (var-get next-emergency-id))
    )
        ;; Validate inputs
        (asserts! (and (> severity-level u0) (<= severity-level u10)) ERR-INVALID-DATA)
        (asserts! (> affected-population u0) ERR-INVALID-DATA)
        (asserts! (> funds-needed u0) ERR-INVALID-DATA)
        
        ;; Create emergency record
        (map-set emergencies emergency-id {
            coordinator: tx-sender,
            location: location,
            disaster-type: disaster-type,
            severity-level: severity-level,
            affected-population: affected-population,
            status: STATUS-DECLARED,
            declared-at: stacks-block-height,
            estimated-duration: estimated-duration,
            total-funds-needed: funds-needed,
            funds-allocated: u0,
            resources-delivered: u0,
            teams-deployed: u0
        })
        
        ;; Update counter
        (var-set next-emergency-id (+ emergency-id u1))
        
        (ok emergency-id)
    )
)

;; Deploy response team
(define-public (deploy-response-team
    (team-leader principal)
    (team-name (string-ascii 100))
    (specialization (string-ascii 50))
    (team-size uint)
    (equipment-level uint)
    (emergency-id uint))
    (let (
        (team-id (var-get next-team-id))
        (emergency (unwrap! (map-get? emergencies emergency-id) ERR-NOT-FOUND))
    )
        ;; Only emergency coordinator or contract owner can deploy teams
        (asserts! (or (is-eq tx-sender (get coordinator emergency))
                     (is-eq tx-sender contract-owner)) ERR-UNAUTHORIZED)
        
        ;; Validate team data
        (asserts! (> team-size u0) ERR-INVALID-DATA)
        (asserts! (and (> equipment-level u0) (<= equipment-level u10)) ERR-INVALID-DATA)
        
        ;; Create team record
        (map-set response-teams team-id {
            team-leader: team-leader,
            team-name: team-name,
            specialization: specialization,
            team-size: team-size,
            current-location: (get location emergency),
            deployment-status: STATUS-ACTIVE,
            assigned-emergency: emergency-id,
            deployed-at: stacks-block-height,
            equipment-level: equipment-level,
            experience-score: u75 ;; Default score
        })
        
        ;; Update emergency teams count
        (map-set emergencies emergency-id 
            (merge emergency {
                teams-deployed: (+ (get teams-deployed emergency) u1)
            })
        )
        
        ;; Update counter
        (var-set next-team-id (+ team-id u1))
        
        (ok team-id)
    )
)

;; Register volunteer
(define-public (register-volunteer
    (name (string-ascii 100))
    (skills (list 5 (string-ascii 30)))
    (emergency-contacts (string-ascii 200)))
    (let (
        (volunteer-id (var-get next-volunteer-id))
    )
        ;; Create volunteer record
        (map-set volunteers volunteer-id {
            volunteer-address: tx-sender,
            name: name,
            skills: skills,
            availability-status: STATUS-DECLARED, ;; Available
            assigned-emergency: u0,
            hours-contributed: u0,
            reliability-score: u85, ;; Default score
            last-active: stacks-block-height,
            emergency-contacts: emergency-contacts
        })
        
        ;; Update counter
        (var-set next-volunteer-id (+ volunteer-id u1))
        
        (ok volunteer-id)
    )
)

;; Allocate resources
(define-public (allocate-resources
    (emergency-id uint)
    (resource-type uint)
    (quantity-needed uint)
    (priority-level uint)
    (delivery-deadline uint)
    (supplier-info (string-ascii 100)))
    (let (
        (allocation-id (var-get next-allocation-id))
        (emergency (unwrap! (map-get? emergencies emergency-id) ERR-NOT-FOUND))
    )
        ;; Only emergency coordinator can allocate resources
        (asserts! (is-eq tx-sender (get coordinator emergency)) ERR-UNAUTHORIZED)
        
        ;; Validate inputs
        (asserts! (> quantity-needed u0) ERR-INVALID-DATA)
        (asserts! (<= priority-level u3) ERR-INVALID-DATA)
        
        ;; Create resource allocation
        (map-set resource-allocations allocation-id {
            emergency-id: emergency-id,
            resource-type: resource-type,
            quantity-needed: quantity-needed,
            quantity-allocated: u0,
            quantity-delivered: u0,
            priority-level: priority-level,
            requested-by: tx-sender,
            allocated-at: stacks-block-height,
            delivery-deadline: delivery-deadline,
            supplier-info: supplier-info
        })
        
        ;; Update counter
        (var-set next-allocation-id (+ allocation-id u1))
        
        (ok allocation-id)
    )
)

;; Record aid distribution
(define-public (record-aid-distribution
    (emergency-id uint)
    (distribution-id uint)
    (recipient-area (string-ascii 100))
    (aid-type uint)
    (quantity-distributed uint)
    (beneficiaries-served uint)
    (impact-assessment uint))
    (let (
        (emergency (unwrap! (map-get? emergencies emergency-id) ERR-NOT-FOUND))
    )
        ;; Only emergency coordinator or response team can record distributions
        (asserts! (or (is-eq tx-sender (get coordinator emergency))
                     (is-eq tx-sender contract-owner)) ERR-UNAUTHORIZED)
        
        ;; Validate data
        (asserts! (> quantity-distributed u0) ERR-INVALID-DATA)
        (asserts! (> beneficiaries-served u0) ERR-INVALID-DATA)
        (asserts! (and (> impact-assessment u0) (<= impact-assessment u10)) ERR-INVALID-DATA)
        
        ;; Record distribution
        (map-set aid-distributions {emergency-id: emergency-id, distribution-id: distribution-id} {
            recipient-area: recipient-area,
            aid-type: aid-type,
            quantity-distributed: quantity-distributed,
            beneficiaries-served: beneficiaries-served,
            distribution-date: stacks-block-height,
            verified-by: tx-sender,
            impact-assessment: impact-assessment,
            follow-up-needed: (< impact-assessment u7)
        })
        
        ;; Update emergency resources delivered
        (map-set emergencies emergency-id 
            (merge emergency {
                resources-delivered: (+ (get resources-delivered emergency) quantity-distributed)
            })
        )
        
        (ok true)
    )
)

;; Allocate funds with transparency
(define-public (allocate-funds
    (emergency-id uint)
    (amount uint)
    (purpose (string-ascii 200))
    (transparency-report (string-ascii 300)))
    (let (
        (emergency (unwrap! (map-get? emergencies emergency-id) ERR-NOT-FOUND))
        (fund-id emergency-id) ;; Simple mapping for this example
    )
        ;; Only contract owner can allocate funds
        (asserts! (is-eq tx-sender contract-owner) ERR-OWNER-ONLY)
        
        ;; Validate amount
        (asserts! (> amount u0) ERR-INVALID-DATA)
        
        ;; Create fund allocation record
        (map-set fund-allocations fund-id {
            emergency-id: emergency-id,
            allocated-amount: amount,
            purpose: purpose,
            allocated-by: tx-sender,
            allocated-at: stacks-block-height,
            spent-amount: u0,
            remaining-amount: amount,
            transparency-report: transparency-report
        })
        
        ;; Update emergency fund allocation
        (map-set emergencies emergency-id 
            (merge emergency {
                funds-allocated: (+ (get funds-allocated emergency) amount)
            })
        )
        
        ;; Update total funds
        (var-set total-relief-funds (+ (var-get total-relief-funds) amount))
        
        (ok fund-id)
    )
)

;; read only functions

;; Get emergency details
(define-read-only (get-emergency (emergency-id uint))
    (map-get? emergencies emergency-id)
)

;; Get response team details
(define-read-only (get-response-team (team-id uint))
    (map-get? response-teams team-id)
)

;; Get volunteer details
(define-read-only (get-volunteer (volunteer-id uint))
    (map-get? volunteers volunteer-id)
)

;; Get resource allocation
(define-read-only (get-resource-allocation (allocation-id uint))
    (map-get? resource-allocations allocation-id)
)

;; Get aid distribution
(define-read-only (get-aid-distribution (emergency-id uint) (distribution-id uint))
    (map-get? aid-distributions {emergency-id: emergency-id, distribution-id: distribution-id})
)

;; Get fund allocation
(define-read-only (get-fund-allocation (fund-id uint))
    (map-get? fund-allocations fund-id)
)

;; Get platform statistics
(define-read-only (get-platform-stats)
    (ok {
        total-emergencies: (- (var-get next-emergency-id) u1),
        active-teams: (- (var-get next-team-id) u1),
        registered-volunteers: (- (var-get next-volunteer-id) u1),
        total-allocations: (- (var-get next-allocation-id) u1),
        total-relief-funds: (var-get total-relief-funds),
        total-distributed: (var-get total-distributed)
    })
)

;; Calculate emergency priority score
(define-read-only (calculate-priority-score (emergency-id uint))
    (match (map-get? emergencies emergency-id)
        emergency
            (let (
                (severity-weight (* (get severity-level emergency) u20))
                (population-weight (/ (get affected-population emergency) u1000))
                (time-weight (/ (- stacks-block-height (get declared-at emergency)) u144)) ;; Days since declared
            )
                (ok (+ severity-weight population-weight time-weight))
            )
        ERR-NOT-FOUND
    )
)

;; private functions

;; Validate resource delivery
(define-private (validate-resource-delivery (allocation-id uint) (delivered-quantity uint))
    (match (map-get? resource-allocations allocation-id)
        allocation
            (let (
                (new-delivered (+ (get quantity-delivered allocation) delivered-quantity))
                (needed (get quantity-needed allocation))
            )
                (asserts! (<= new-delivered needed) ERR-INVALID-DATA)
                (ok new-delivered)
            )
        ERR-NOT-FOUND
    )
)

;; Update volunteer reliability score
(define-private (update-volunteer-score (volunteer-id uint) (performance-rating uint))
    (match (map-get? volunteers volunteer-id)
        volunteer
            (let (
                (current-score (get reliability-score volunteer))
                (new-score (/ (+ current-score performance-rating) u2))
            )
                (map-set volunteers volunteer-id 
                    (merge volunteer {reliability-score: new-score})
                )
                (ok new-score)
            )
        ERR-NOT-FOUND
    )
)

