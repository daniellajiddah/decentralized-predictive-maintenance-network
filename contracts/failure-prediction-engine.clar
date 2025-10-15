;; Failure Prediction Engine Contract
;; Predict equipment failures using IoT sensor data, analyze machine performance patterns,
;; calculate failure probabilities, schedule preventive maintenance, and minimize industrial downtime

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-params (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-insufficient-balance (err u105))

;; Failure risk thresholds
(define-constant low-risk-threshold u25)     ;; 25% failure probability
(define-constant medium-risk-threshold u50)  ;; 50% failure probability
(define-constant high-risk-threshold u75)    ;; 75% failure probability
(define-constant critical-risk-threshold u90) ;; 90% failure probability

;; Equipment health score ranges
(define-constant excellent-health u90) ;; 90-100% health
(define-constant good-health u70)      ;; 70-89% health
(define-constant poor-health u50)      ;; 50-69% health
(define-constant critical-health u30)  ;; Below 30% health

;; Data structures
(define-map equipment-registry
  { equipment-id: uint }
  {
    owner: principal,
    equipment-type: (string-ascii 50),
    manufacturer: (string-ascii 50),
    model: (string-ascii 50),
    installation-date: uint,
    location: (string-ascii 100),
    criticality-level: uint, ;; 1=low, 2=medium, 3=high, 4=critical
    operational-status: (string-ascii 20), ;; active, maintenance, offline
    last-maintenance: uint,
    next-scheduled-maintenance: uint
  }
)

(define-map sensor-data
  { equipment-id: uint, timestamp: uint }
  {
    temperature: uint,        ;; in Celsius
    vibration: uint,         ;; in Hz
    pressure: uint,          ;; in PSI
    current: uint,           ;; in Amperes
    voltage: uint,           ;; in Volts
    rpm: uint,               ;; rotations per minute
    oil-temperature: uint,   ;; in Celsius
    bearing-temperature: uint, ;; in Celsius
    recorded-by: principal
  }
)

(define-map failure-predictions
  { equipment-id: uint }
  {
    failure-probability: uint,     ;; percentage 0-100
    predicted-failure-date: uint,  ;; timestamp
    confidence-level: uint,        ;; percentage 0-100
    contributing-factors: (string-ascii 200),
    recommended-actions: (string-ascii 200),
    last-updated: uint,
    alert-level: uint             ;; 1=low, 2=medium, 3=high, 4=critical
  }
)

(define-map equipment-health-scores
  { equipment-id: uint, period: uint } ;; period as monthly timestamp
  {
    overall-health-score: uint,    ;; 0-100 percentage
    component-scores: (string-ascii 200), ;; JSON-like string of component health
    degradation-rate: uint,        ;; percentage per month
    efficiency-rating: uint,       ;; 0-100 percentage
    reliability-index: uint,       ;; 0-100 percentage
    maintenance-history: (string-ascii 100),
    calculated-at: uint
  }
)

(define-map failure-alerts
  { alert-id: uint }
  {
    equipment-id: uint,
    alert-type: (string-ascii 30), ;; temperature, vibration, electrical, mechanical
    severity: uint,                ;; 1=low, 2=medium, 3=high, 4=critical
    message: (string-ascii 200),
    threshold-exceeded: uint,      ;; the value that triggered the alert
    normal-range: (string-ascii 50), ;; expected normal range
    created-at: uint,
    acknowledged: bool,
    resolved: bool,
    resolved-at: (optional uint)
  }
)

(define-map maintenance-recommendations
  { equipment-id: uint }
  {
    maintenance-type: (string-ascii 50), ;; preventive, corrective, predictive
    urgency-level: uint,           ;; 1=low, 2=medium, 3=high, 4=critical
    estimated-cost: uint,          ;; in microSTX
    estimated-duration: uint,      ;; in hours
    spare-parts-needed: (string-ascii 200),
    recommended-date: uint,        ;; timestamp
    cost-of-delay: uint,          ;; cost if maintenance is delayed
    generated-at: uint
  }
)

(define-map performance-analytics
  { equipment-id: uint, metric-period: uint }
  {
    uptime-percentage: uint,       ;; 0-100
    mtbf: uint,                    ;; mean time between failures in hours
    mttr: uint,                    ;; mean time to repair in hours
    availability: uint,            ;; 0-100 percentage
    performance-efficiency: uint,  ;; 0-100 percentage
    quality-rate: uint,           ;; 0-100 percentage
    oee: uint                     ;; overall equipment effectiveness 0-100
  }
)

;; Data variables
(define-data-var next-equipment-id uint u1)
(define-data-var next-alert-id uint u1)
(define-data-var total-equipment uint u0)
(define-data-var total-active-alerts uint u0)
(define-data-var prediction-accuracy uint u85) ;; 85% default accuracy
(define-data-var maintenance-cost-savings uint u0) ;; total savings in microSTX

;; Private functions
(define-private (is-equipment-owner (equipment-id uint))
  (match (map-get? equipment-registry { equipment-id: equipment-id })
    equipment (is-eq tx-sender (get owner equipment))
    false
  )
)

(define-private (calculate-health-score (equipment-id uint))
  (let (
    (current-time burn-block-height)
    (sensor-data-opt (map-get? sensor-data { equipment-id: equipment-id, timestamp: current-time }))
  )
    (match sensor-data-opt
      sensor-reading
        (let (
          ;; Simplified health calculation based on sensor readings
          (temp-score (calculate-temperature-score (get temperature sensor-reading)))
          (vibration-score (calculate-vibration-score (get vibration sensor-reading)))
          (electrical-score (calculate-electrical-score (get current sensor-reading) (get voltage sensor-reading)))
        )
          (/ (+ temp-score vibration-score electrical-score) u3)
        )
      u50 ;; default score if no recent sensor data
    )
  )
)

(define-private (calculate-temperature-score (temperature uint))
  ;; Assume normal operating temperature is 20-80C
  (if (and (>= temperature u20) (<= temperature u80))
    u100
    (if (or (< temperature u10) (> temperature u100))
      u20
      u70
    )
  )
)

(define-private (calculate-vibration-score (vibration uint))
  ;; Assume normal vibration is 0-60Hz
  (if (and (>= vibration u0) (<= vibration u60))
    u100
    (if (> vibration u100)
      u30
      u80
    )
  )
)

(define-private (calculate-electrical-score (current uint) (voltage uint))
  ;; Simplified electrical health based on current and voltage stability
  (let (
    (current-health (if (and (>= current u1) (<= current u50)) u100 u60))
    (voltage-health (if (and (>= voltage u100) (<= voltage u250)) u100 u60))
  )
    (/ (+ current-health voltage-health) u2)
  )
)

(define-private (calculate-failure-probability (health-score uint) (days-since-maintenance uint))
  (let (
    (health-factor (- u100 health-score)) ;; higher health = lower failure probability
    (time-factor (/ days-since-maintenance u30)) ;; maintenance age factor
  )
    (if (<= (+ health-factor (* time-factor u5)) u100) (+ health-factor (* time-factor u5)) u100)
  )
)

(define-private (determine-alert-level (failure-probability uint))
  (if (>= failure-probability critical-risk-threshold)
    u4 ;; critical
    (if (>= failure-probability high-risk-threshold)
      u3 ;; high
      (if (>= failure-probability medium-risk-threshold)
        u2 ;; medium
        u1 ;; low
      )
    )
  )
)

(define-private (generate-maintenance-recommendation (equipment-id uint) (failure-prob uint))
  (let (
    (urgency (determine-alert-level failure-prob))
    (maintenance-type (if (>= failure-prob high-risk-threshold) "corrective" "preventive"))
    (estimated-cost (if (>= failure-prob critical-risk-threshold) u500000 u200000)) ;; microSTX
  )
    (map-set maintenance-recommendations
      { equipment-id: equipment-id }
      {
        maintenance-type: maintenance-type,
        urgency-level: urgency,
        estimated-cost: estimated-cost,
        estimated-duration: u8, ;; 8 hours default
        spare-parts-needed: "bearings, filters, oil",
        recommended-date: (+ burn-block-height u144), ;; 24 hours from now
        cost-of-delay: (* estimated-cost u2), ;; double cost if delayed
        generated-at: burn-block-height
      }
    )
    urgency
  )
)

;; Public functions
(define-public (register-equipment
  (equipment-type (string-ascii 50))
  (manufacturer (string-ascii 50))
  (model (string-ascii 50))
  (location (string-ascii 100))
  (criticality-level uint)
)
  (let (
    (equipment-id (var-get next-equipment-id))
    (current-time burn-block-height)
  )
    (asserts! (and (> criticality-level u0) (<= criticality-level u4)) err-invalid-params)
    (asserts! (> (len equipment-type) u0) err-invalid-params)
    
    (map-set equipment-registry
      { equipment-id: equipment-id }
      {
        owner: tx-sender,
        equipment-type: equipment-type,
        manufacturer: manufacturer,
        model: model,
        installation-date: current-time,
        location: location,
        criticality-level: criticality-level,
        operational-status: "active",
        last-maintenance: current-time,
        next-scheduled-maintenance: (+ current-time u4320) ;; 30 days from now
      }
    )
    
    (var-set next-equipment-id (+ equipment-id u1))
    (var-set total-equipment (+ (var-get total-equipment) u1))
    
    (ok equipment-id)
  )
)

(define-public (record-sensor-readings
  (equipment-id uint)
  (temperature uint)
  (vibration uint)
  (pressure uint)
  (current uint)
  (voltage uint)
  (rpm uint)
  (oil-temperature uint)
  (bearing-temperature uint)
)
  (let (
    (current-time burn-block-height)
  )
    (asserts! (is-some (map-get? equipment-registry { equipment-id: equipment-id })) err-not-found)
    
    (map-set sensor-data
      { equipment-id: equipment-id, timestamp: current-time }
      {
        temperature: temperature,
        vibration: vibration,
        pressure: pressure,
        current: current,
        voltage: voltage,
        rpm: rpm,
        oil-temperature: oil-temperature,
        bearing-temperature: bearing-temperature,
        recorded-by: tx-sender
      }
    )
    
    ;; Automatically trigger prediction analysis
    (unwrap-panic (analyze-failure-risk equipment-id))
    
    (ok true)
  )
)

(define-public (analyze-failure-risk (equipment-id uint))
  (let (
    (health-score (calculate-health-score equipment-id))
    (equipment-data-opt (map-get? equipment-registry { equipment-id: equipment-id }))
    (current-time burn-block-height)
  )
    (asserts! (is-some equipment-data-opt) err-not-found)
    
    (match equipment-data-opt
      equipment-data
        (let (
          (days-since-maintenance (/ (- current-time (get last-maintenance equipment-data)) u144))
          (failure-prob (calculate-failure-probability health-score days-since-maintenance))
          (alert-level (determine-alert-level failure-prob))
          (predicted-failure-date (+ current-time (* (- u100 failure-prob) u144)))
        )
          ;; Update failure prediction
          (map-set failure-predictions
            { equipment-id: equipment-id }
            {
              failure-probability: failure-prob,
              predicted-failure-date: predicted-failure-date,
              confidence-level: (var-get prediction-accuracy),
              contributing-factors: "temperature, vibration, maintenance age",
              recommended-actions: "schedule preventive maintenance, monitor closely",
              last-updated: current-time,
              alert-level: alert-level
            }
          )
          
          ;; Generate maintenance recommendation if needed
          (if (>= failure-prob medium-risk-threshold)
            (generate-maintenance-recommendation equipment-id failure-prob)
            u0
          )
          
          ;; Create alert if high risk
          (if (>= failure-prob high-risk-threshold)
            (unwrap-panic (create-failure-alert equipment-id "predictive" alert-level "High failure probability detected"))
            u0
          )
          
          (ok failure-prob)
        )
      err-not-found
    )
  )
)

(define-public (create-failure-alert
  (equipment-id uint)
  (alert-type (string-ascii 30))
  (severity uint)
  (message (string-ascii 200))
)
  (let (
    (alert-id (var-get next-alert-id))
    (current-time burn-block-height)
  )
    (asserts! (is-equipment-owner equipment-id) err-unauthorized)
    (asserts! (and (> severity u0) (<= severity u4)) err-invalid-params)
    
    (map-set failure-alerts
      { alert-id: alert-id }
      {
        equipment-id: equipment-id,
        alert-type: alert-type,
        severity: severity,
        message: message,
        threshold-exceeded: u0, ;; simplified for this implementation
        normal-range: "within acceptable limits",
        created-at: current-time,
        acknowledged: false,
        resolved: false,
        resolved-at: none
      }
    )
    
    (var-set next-alert-id (+ alert-id u1))
    (var-set total-active-alerts (+ (var-get total-active-alerts) u1))
    
    (ok alert-id)
  )
)

(define-public (acknowledge-alert (alert-id uint))
  (let (
    (alert-opt (map-get? failure-alerts { alert-id: alert-id }))
  )
    (match alert-opt
      alert
        (begin
          (asserts! (is-equipment-owner (get equipment-id alert)) err-unauthorized)
          (map-set failure-alerts
            { alert-id: alert-id }
            (merge alert { acknowledged: true })
          )
          (ok true)
        )
      err-not-found
    )
  )
)

(define-public (resolve-alert (alert-id uint))
  (let (
    (alert-opt (map-get? failure-alerts { alert-id: alert-id }))
    (current-time burn-block-height)
  )
    (match alert-opt
      alert
        (begin
          (asserts! (is-equipment-owner (get equipment-id alert)) err-unauthorized)
          (map-set failure-alerts
            { alert-id: alert-id }
            (merge alert { 
              resolved: true, 
              resolved-at: (some current-time)
            })
          )
          (var-set total-active-alerts (- (var-get total-active-alerts) u1))
          (ok true)
        )
      err-not-found
    )
  )
)

(define-public (update-equipment-status (equipment-id uint) (new-status (string-ascii 20)))
  (let (
    (equipment-opt (map-get? equipment-registry { equipment-id: equipment-id }))
  )
    (asserts! (is-equipment-owner equipment-id) err-unauthorized)
    
    (match equipment-opt
      equipment
        (begin
          (map-set equipment-registry
            { equipment-id: equipment-id }
            (merge equipment { operational-status: new-status })
          )
          (ok true)
        )
      err-not-found
    )
  )
)

(define-public (record-maintenance-completion (equipment-id uint))
  (let (
    (equipment-opt (map-get? equipment-registry { equipment-id: equipment-id }))
    (current-time burn-block-height)
  )
    (asserts! (is-equipment-owner equipment-id) err-unauthorized)
    
    (match equipment-opt
      equipment
        (begin
          (map-set equipment-registry
            { equipment-id: equipment-id }
            (merge equipment { 
              last-maintenance: current-time,
              next-scheduled-maintenance: (+ current-time u4320), ;; 30 days from now
              operational-status: "active"
            })
          )
          
          ;; Reset failure prediction after maintenance
          (map-set failure-predictions
            { equipment-id: equipment-id }
            {
              failure-probability: u10, ;; low probability after maintenance
              predicted-failure-date: (+ current-time u8640), ;; 60 days from now
              confidence-level: u95,
              contributing-factors: "recently maintained",
              recommended-actions: "monitor normal operations",
              last-updated: current-time,
              alert-level: u1
            }
          )
          
          (ok true)
        )
      err-not-found
    )
  )
)

;; Read-only functions
(define-read-only (get-equipment-info (equipment-id uint))
  (map-get? equipment-registry { equipment-id: equipment-id })
)

(define-read-only (get-sensor-data (equipment-id uint) (timestamp uint))
  (map-get? sensor-data { equipment-id: equipment-id, timestamp: timestamp })
)

(define-read-only (get-failure-prediction (equipment-id uint))
  (map-get? failure-predictions { equipment-id: equipment-id })
)

(define-read-only (get-health-score (equipment-id uint) (period uint))
  (map-get? equipment-health-scores { equipment-id: equipment-id, period: period })
)

(define-read-only (get-alert-details (alert-id uint))
  (map-get? failure-alerts { alert-id: alert-id })
)

(define-read-only (get-maintenance-recommendation (equipment-id uint))
  (map-get? maintenance-recommendations { equipment-id: equipment-id })
)

(define-read-only (get-performance-analytics (equipment-id uint) (metric-period uint))
  (map-get? performance-analytics { equipment-id: equipment-id, metric-period: metric-period })
)

(define-read-only (get-contract-stats)
  {
    total-equipment: (var-get total-equipment),
    total-active-alerts: (var-get total-active-alerts),
    next-equipment-id: (var-get next-equipment-id),
    next-alert-id: (var-get next-alert-id),
    prediction-accuracy: (var-get prediction-accuracy),
    maintenance-cost-savings: (var-get maintenance-cost-savings)
  }
)
