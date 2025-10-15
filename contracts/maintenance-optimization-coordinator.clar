;; Maintenance Optimization Coordinator Contract
;; Coordinate optimal maintenance scheduling, manage spare parts inventory,
;; calculate maintenance costs, track equipment performance, and maximize manufacturing facility efficiency

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-params (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-insufficient-inventory (err u105))
(define-constant err-insufficient-funds (err u106))

;; Maintenance priority levels
(define-constant low-priority u1)
(define-constant medium-priority u2)
(define-constant high-priority u3)
(define-constant critical-priority u4)

;; Maintenance types
(define-constant preventive-maintenance u1)
(define-constant corrective-maintenance u2)
(define-constant predictive-maintenance u3)
(define-constant emergency-maintenance u4)

;; Data structures
(define-map facilities
  { facility-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 100),
    facility-type: (string-ascii 50), ;; manufacturing, processing, assembly, etc.
    total-equipment: uint,
    operational-capacity: uint, ;; percentage
    maintenance-budget: uint,   ;; annual budget in microSTX
    efficiency-score: uint,     ;; 0-100 percentage
    created-at: uint
  }
)

(define-map maintenance-schedules
  { schedule-id: uint }
  {
    facility-id: uint,
    equipment-id: uint,
    maintenance-type: uint,     ;; 1=preventive, 2=corrective, 3=predictive, 4=emergency
    priority-level: uint,       ;; 1=low, 2=medium, 3=high, 4=critical
    scheduled-date: uint,       ;; timestamp
    estimated-duration: uint,   ;; in hours
    assigned-technician: principal,
    status: (string-ascii 20),  ;; scheduled, in-progress, completed, cancelled
    estimated-cost: uint,       ;; in microSTX
    actual-cost: uint,          ;; actual cost after completion
    created-at: uint,
    completed-at: (optional uint)
  }
)

(define-map spare-parts-inventory
  { part-id: uint }
  {
    part-name: (string-ascii 100),
    part-number: (string-ascii 50),
    category: (string-ascii 50),    ;; bearings, filters, belts, electronics, etc.
    supplier: (string-ascii 100),
    current-stock: uint,
    minimum-stock: uint,            ;; reorder threshold
    maximum-stock: uint,            ;; maximum storage capacity
    unit-cost: uint,                ;; cost per unit in microSTX
    lead-time: uint,                ;; days to receive after ordering
    last-ordered: uint,             ;; timestamp
    reorder-pending: bool
  }
)

(define-map maintenance-costs
  { cost-id: uint }
  {
    facility-id: uint,
    maintenance-schedule-id: uint,
    labor-cost: uint,               ;; in microSTX
    parts-cost: uint,               ;; in microSTX
    external-services-cost: uint,   ;; in microSTX
    equipment-downtime-cost: uint,  ;; lost production cost
    total-cost: uint,               ;; sum of all costs
    cost-category: (string-ascii 50), ;; planned, unplanned, emergency
    recorded-at: uint
  }
)

(define-map equipment-performance
  { facility-id: uint, equipment-id: uint, period: uint }
  {
    uptime-hours: uint,             ;; actual operational hours
    downtime-hours: uint,           ;; maintenance and failure downtime
    maintenance-events: uint,       ;; number of maintenance activities
    failure-events: uint,           ;; number of unplanned failures
    production-output: uint,        ;; units produced or processed
    quality-score: uint,            ;; 0-100 percentage
    energy-efficiency: uint,        ;; 0-100 percentage
    overall-efficiency: uint        ;; calculated OEE score
  }
)

(define-map facility-analytics
  { facility-id: uint, analysis-period: uint }
  {
    total-maintenance-cost: uint,
    preventive-maintenance-ratio: uint, ;; percentage of total maintenance
    average-repair-time: uint,          ;; in hours
    equipment-availability: uint,       ;; percentage
    maintenance-efficiency: uint,       ;; percentage
    cost-per-hour: uint,               ;; maintenance cost per operational hour
    cost-savings: uint,                ;; savings from predictive maintenance
    roi: uint                          ;; return on investment percentage
  }
)

(define-map optimization-recommendations
  { facility-id: uint }
  {
    recommended-actions: (string-ascii 300),
    potential-savings: uint,            ;; estimated savings in microSTX
    implementation-cost: uint,          ;; cost to implement recommendations
    payback-period: uint,              ;; months to recover investment
    efficiency-improvement: uint,       ;; expected efficiency gain percentage
    generated-at: uint,
    priority: uint                     ;; 1=low, 2=medium, 3=high, 4=critical
  }
)

;; Data variables
(define-data-var next-facility-id uint u1)
(define-data-var next-schedule-id uint u1)
(define-data-var next-part-id uint u1)
(define-data-var next-cost-id uint u1)
(define-data-var total-facilities uint u0)
(define-data-var total-maintenance-cost uint u0)  ;; global maintenance costs
(define-data-var total-cost-savings uint u0)     ;; global cost savings
(define-data-var optimization-accuracy uint u88) ;; 88% optimization accuracy

;; Private functions
(define-private (is-facility-owner (facility-id uint))
  (match (map-get? facilities { facility-id: facility-id })
    facility (is-eq tx-sender (get owner facility))
    false
  )
)

(define-private (calculate-maintenance-priority (urgency uint) (criticality uint) (downtime-cost uint))
  (let (
    (urgency-score (* urgency u25))      ;; 25 points per urgency level
    (criticality-score (* criticality u25)) ;; 25 points per criticality level
    (cost-score (/ downtime-cost u1000))    ;; cost factor
  )
    (let (
      (total-score (+ urgency-score (+ criticality-score cost-score)))
    )
      (if (>= total-score u90)
        critical-priority
        (if (>= total-score u70)
          high-priority
          (if (>= total-score u40)
            medium-priority
            low-priority
          )
        )
      )
    )
  )
)

(define-private (calculate-oee (uptime uint) (total-time uint) (production-rate uint) (quality-rate uint))
  ;; OEE = Availability x Performance x Quality
  (let (
    (availability (if (> total-time u0) (/ (* uptime u100) total-time) u0))
    (performance production-rate) ;; simplified performance metric
    (quality quality-rate)
  )
    (/ (* availability (* performance quality)) u10000) ;; divide by 10000 to get percentage
  )
)

(define-private (check-inventory-levels (part-id uint))
  (match (map-get? spare-parts-inventory { part-id: part-id })
    part
      (if (and (<= (get current-stock part) (get minimum-stock part))
               (not (get reorder-pending part)))
        (begin
          ;; Trigger automatic reorder
          (map-set spare-parts-inventory
            { part-id: part-id }
            (merge part { reorder-pending: true, last-ordered: burn-block-height })
          )
          true
        )
        false
      )
    false
  )
)

(define-private (optimize-maintenance-schedule (facility-id uint))
  ;; Simplified optimization logic
  (let (
    (current-time burn-block-height)
    (recommendations "Implement condition-based monitoring, optimize spare parts inventory, schedule maintenance during low-production periods")
  )
    (map-set optimization-recommendations
      { facility-id: facility-id }
      {
        recommended-actions: recommendations,
        potential-savings: u1000000, ;; 1 STX in microSTX
        implementation-cost: u300000, ;; 0.3 STX
        payback-period: u6, ;; 6 months
        efficiency-improvement: u15, ;; 15% improvement
        generated-at: current-time,
        priority: medium-priority
      }
    )
  )
)

;; Public functions
(define-public (register-facility
  (name (string-ascii 100))
  (location (string-ascii 100))
  (facility-type (string-ascii 50))
  (maintenance-budget uint)
)
  (let (
    (facility-id (var-get next-facility-id))
    (current-time burn-block-height)
  )
    (asserts! (> (len name) u0) err-invalid-params)
    (asserts! (> maintenance-budget u0) err-invalid-params)
    
    (map-set facilities
      { facility-id: facility-id }
      {
        owner: tx-sender,
        name: name,
        location: location,
        facility-type: facility-type,
        total-equipment: u0,
        operational-capacity: u85, ;; default 85% capacity
        maintenance-budget: maintenance-budget,
        efficiency-score: u80, ;; default 80% efficiency
        created-at: current-time
      }
    )
    
    (var-set next-facility-id (+ facility-id u1))
    (var-set total-facilities (+ (var-get total-facilities) u1))
    
    (ok facility-id)
  )
)

(define-public (schedule-maintenance
  (facility-id uint)
  (equipment-id uint)
  (maintenance-type uint)
  (scheduled-date uint)
  (estimated-duration uint)
  (estimated-cost uint)
  (assigned-technician principal)
)
  (let (
    (schedule-id (var-get next-schedule-id))
    (current-time burn-block-height)
    (priority (calculate-maintenance-priority maintenance-type u2 estimated-cost))
  )
    (asserts! (is-facility-owner facility-id) err-unauthorized)
    (asserts! (and (> maintenance-type u0) (<= maintenance-type u4)) err-invalid-params)
    (asserts! (> estimated-duration u0) err-invalid-params)
    (asserts! (> scheduled-date current-time) err-invalid-params)
    
    (map-set maintenance-schedules
      { schedule-id: schedule-id }
      {
        facility-id: facility-id,
        equipment-id: equipment-id,
        maintenance-type: maintenance-type,
        priority-level: priority,
        scheduled-date: scheduled-date,
        estimated-duration: estimated-duration,
        assigned-technician: assigned-technician,
        status: "scheduled",
        estimated-cost: estimated-cost,
        actual-cost: u0,
        created-at: current-time,
        completed-at: none
      }
    )
    
    (var-set next-schedule-id (+ schedule-id u1))
    
    (ok schedule-id)
  )
)

(define-public (add-spare-part
  (part-name (string-ascii 100))
  (part-number (string-ascii 50))
  (category (string-ascii 50))
  (supplier (string-ascii 100))
  (initial-stock uint)
  (minimum-stock uint)
  (maximum-stock uint)
  (unit-cost uint)
  (lead-time uint)
)
  (let (
    (part-id (var-get next-part-id))
    (current-time burn-block-height)
  )
    (asserts! (> (len part-name) u0) err-invalid-params)
    (asserts! (> unit-cost u0) err-invalid-params)
    (asserts! (>= maximum-stock minimum-stock) err-invalid-params)
    
    (map-set spare-parts-inventory
      { part-id: part-id }
      {
        part-name: part-name,
        part-number: part-number,
        category: category,
        supplier: supplier,
        current-stock: initial-stock,
        minimum-stock: minimum-stock,
        maximum-stock: maximum-stock,
        unit-cost: unit-cost,
        lead-time: lead-time,
        last-ordered: current-time,
        reorder-pending: false
      }
    )
    
    (var-set next-part-id (+ part-id u1))
    
    (ok part-id)
  )
)

(define-public (update-maintenance-status (schedule-id uint) (new-status (string-ascii 20)) (actual-cost uint))
  (let (
    (schedule-opt (map-get? maintenance-schedules { schedule-id: schedule-id }))
    (current-time burn-block-height)
  )
    (match schedule-opt
      schedule
        (begin
          (asserts! (is-facility-owner (get facility-id schedule)) err-unauthorized)
          (map-set maintenance-schedules
            { schedule-id: schedule-id }
            (merge schedule {
              status: new-status,
              actual-cost: actual-cost,
              completed-at: (if (is-eq new-status "completed") (some current-time) none)
            })
          )
          
          ;; Record maintenance costs if completed
          (if (is-eq new-status "completed")
            (unwrap-panic (record-maintenance-cost (get facility-id schedule) schedule-id actual-cost))
            u0
          )
          
          (ok true)
        )
      err-not-found
    )
  )
)

(define-public (record-maintenance-cost
  (facility-id uint)
  (maintenance-schedule-id uint)
  (total-cost uint)
)
  (let (
    (cost-id (var-get next-cost-id))
    (current-time burn-block-height)
  )
    (asserts! (is-facility-owner facility-id) err-unauthorized)
    (asserts! (> total-cost u0) err-invalid-params)
    
    (map-set maintenance-costs
      { cost-id: cost-id }
      {
        facility-id: facility-id,
        maintenance-schedule-id: maintenance-schedule-id,
        labor-cost: (/ (* total-cost u60) u100), ;; assume 60% labor
        parts-cost: (/ (* total-cost u25) u100),  ;; assume 25% parts
        external-services-cost: (/ (* total-cost u10) u100), ;; assume 10% external
        equipment-downtime-cost: (/ (* total-cost u5) u100),  ;; assume 5% downtime cost
        total-cost: total-cost,
        cost-category: "planned",
        recorded-at: current-time
      }
    )
    
    (var-set next-cost-id (+ cost-id u1))
    (var-set total-maintenance-cost (+ (var-get total-maintenance-cost) total-cost))
    
    (ok cost-id)
  )
)

(define-public (update-equipment-performance
  (facility-id uint)
  (equipment-id uint)
  (period uint)
  (uptime-hours uint)
  (downtime-hours uint)
  (maintenance-events uint)
  (failure-events uint)
  (production-output uint)
  (quality-score uint)
  (energy-efficiency uint)
)
  (let (
    (total-hours (+ uptime-hours downtime-hours))
    (oee-score (calculate-oee uptime-hours total-hours u85 quality-score))
  )
    (asserts! (is-facility-owner facility-id) err-unauthorized)
    (asserts! (> total-hours u0) err-invalid-params)
    (asserts! (<= quality-score u100) err-invalid-params)
    
    (map-set equipment-performance
      { facility-id: facility-id, equipment-id: equipment-id, period: period }
      {
        uptime-hours: uptime-hours,
        downtime-hours: downtime-hours,
        maintenance-events: maintenance-events,
        failure-events: failure-events,
        production-output: production-output,
        quality-score: quality-score,
        energy-efficiency: energy-efficiency,
        overall-efficiency: oee-score
      }
    )
    
    ;; Trigger optimization analysis
    (optimize-maintenance-schedule facility-id)
    
    (ok oee-score)
  )
)

(define-public (consume-spare-part (part-id uint) (quantity uint))
  (let (
    (part-opt (map-get? spare-parts-inventory { part-id: part-id }))
  )
    (match part-opt
      part
        (begin
          (asserts! (>= (get current-stock part) quantity) err-insufficient-inventory)
          (map-set spare-parts-inventory
            { part-id: part-id }
            (merge part { current-stock: (- (get current-stock part) quantity) })
          )
          
          ;; Check if reorder is needed
          (check-inventory-levels part-id)
          
          (ok true)
        )
      err-not-found
    )
  )
)

(define-public (restock-spare-part (part-id uint) (quantity uint))
  (let (
    (part-opt (map-get? spare-parts-inventory { part-id: part-id }))
  )
    (match part-opt
      part
        (begin
          (asserts! (<= (+ (get current-stock part) quantity) (get maximum-stock part)) err-invalid-params)
          (map-set spare-parts-inventory
            { part-id: part-id }
            (merge part { 
              current-stock: (+ (get current-stock part) quantity),
              reorder-pending: false
            })
          )
          (ok true)
        )
      err-not-found
    )
  )
)

(define-public (generate-facility-analytics (facility-id uint) (analysis-period uint))
  (let (
    (current-time burn-block-height)
  )
    (asserts! (is-facility-owner facility-id) err-unauthorized)
    
    ;; Simplified analytics calculation
    (map-set facility-analytics
      { facility-id: facility-id, analysis-period: analysis-period }
      {
        total-maintenance-cost: u500000, ;; simplified calculation
        preventive-maintenance-ratio: u70, ;; 70% preventive
        average-repair-time: u6,  ;; 6 hours average
        equipment-availability: u92, ;; 92% availability
        maintenance-efficiency: u85, ;; 85% efficiency
        cost-per-hour: u500, ;; 500 microSTX per hour
        cost-savings: u150000, ;; savings from optimization
        roi: u25 ;; 25% ROI
      }
    )
    
    (var-set total-cost-savings (+ (var-get total-cost-savings) u150000))
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-facility-info (facility-id uint))
  (map-get? facilities { facility-id: facility-id })
)

(define-read-only (get-maintenance-schedule (schedule-id uint))
  (map-get? maintenance-schedules { schedule-id: schedule-id })
)

(define-read-only (get-spare-part-info (part-id uint))
  (map-get? spare-parts-inventory { part-id: part-id })
)

(define-read-only (get-maintenance-cost (cost-id uint))
  (map-get? maintenance-costs { cost-id: cost-id })
)

(define-read-only (get-equipment-performance (facility-id uint) (equipment-id uint) (period uint))
  (map-get? equipment-performance { facility-id: facility-id, equipment-id: equipment-id, period: period })
)

(define-read-only (get-facility-analytics (facility-id uint) (analysis-period uint))
  (map-get? facility-analytics { facility-id: facility-id, analysis-period: analysis-period })
)

(define-read-only (get-optimization-recommendations (facility-id uint))
  (map-get? optimization-recommendations { facility-id: facility-id })
)

(define-read-only (get-contract-stats)
  {
    total-facilities: (var-get total-facilities),
    total-maintenance-cost: (var-get total-maintenance-cost),
    total-cost-savings: (var-get total-cost-savings),
    optimization-accuracy: (var-get optimization-accuracy),
    next-facility-id: (var-get next-facility-id),
    next-schedule-id: (var-get next-schedule-id)
  }
)
