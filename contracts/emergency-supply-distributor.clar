;; Emergency Supply Distributor Contract
;; Distributes synthetic blood for emergency medical situations, manages hospital supply chains,
;; calculates demand forecasting, coordinates emergency deliveries, and ensures critical care availability.

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-already-exists (err u202))
(define-constant err-unauthorized (err u203))
(define-constant err-invalid-input (err u204))
(define-constant err-insufficient-supply (err u205))
(define-constant err-emergency-capacity-exceeded (err u206))
(define-constant err-delivery-failed (err u207))

;; Emergency constants
(define-constant critical-threshold u10) ;; Critical supply level (10 units)
(define-constant emergency-response-time u6) ;; 6 blocks (~1 hour) max response time
(define-constant max-emergency-allocation u1000) ;; Maximum emergency allocation per request
(define-constant distribution-fee u50000) ;; 0.05 STX distribution fee in microSTX

;; Data Variables
(define-data-var next-hospital-id uint u1)
(define-data-var next-distribution-id uint u1)
(define-data-var total-hospitals-registered uint u0)
(define-data-var total-emergency-deliveries uint u0)
(define-data-var total-units-distributed uint u0)

;; Data Maps
(define-map registered-hospitals uint {
    name: (string-ascii 100),
    location: (string-ascii 100),
    contact-info: (string-ascii 100),
    administrator: principal,
    capacity: uint,
    current-inventory: uint,
    critical-level: uint,
    emergency-contact: (string-ascii 100),
    certification-level: (string-ascii 50),
    is-active: bool,
    registered-at: uint,
    last-supply-check: uint
})

(define-map supply-requests uint {
    hospital-id: uint,
    blood-type: (string-ascii 10),
    units-requested: uint,
    urgency-level: uint, ;; 1-5 scale (5 = life-threatening)
    patient-count: uint,
    medical-condition: (string-ascii 100),
    requesting-physician: (string-ascii 100),
    request-timestamp: uint,
    approved: bool,
    allocated-units: uint,
    request-status: (string-ascii 20)
})

(define-map emergency-distributions uint {
    hospital-id: uint,
    supply-request-id: uint,
    batch-id: uint,
    units-distributed: uint,
    distribution-date: uint,
    delivery-method: (string-ascii 50),
    estimated-arrival: uint,
    actual-arrival: uint,
    delivery-status: (string-ascii 20),
    courier-info: (string-ascii 100),
    temperature-maintained: bool,
    received-by: (string-ascii 100)
})

(define-map demand-forecasting { hospital-id: uint, forecast-period: uint } {
    historical-usage: uint,
    seasonal-adjustment: uint,
    emergency-frequency: uint,
    predicted-demand: uint,
    confidence-level: uint,
    last-updated: uint,
    factors-considered: (string-ascii 200)
})

(define-map inventory-levels { hospital-id: uint } {
    total-units: uint,
    units-by-type: (string-ascii 200), ;; JSON-like string of blood types
    reserved-units: uint,
    available-units: uint,
    expiry-dates: (string-ascii 200), ;; JSON-like string of expiry info
    last-restock: uint,
    next-scheduled-delivery: uint,
    automatic-reorder-level: uint
})

(define-map emergency-alerts uint {
    hospital-id: uint,
    alert-type: (string-ascii 50),
    severity-level: uint, ;; 1-10 scale
    message: (string-ascii 200),
    alert-timestamp: uint,
    acknowledged: bool,
    response-required: bool,
    resolved: bool,
    resolved-at: uint
})

(define-map logistics-tracking { distribution-id: uint } {
    pickup-location: (string-ascii 100),
    delivery-location: (string-ascii 100),
    transport-method: (string-ascii 50),
    route-optimization: (string-ascii 200),
    tracking-number: (string-ascii 50),
    temperature-log: (string-ascii 200),
    gps-coordinates: (string-ascii 100),
    delivery-confirmation: bool
})

;; Public Functions

;; Register hospital
(define-public (register-hospital
    (name (string-ascii 100))
    (location (string-ascii 100))
    (contact-info (string-ascii 100))
    (capacity uint)
    (critical-level uint)
    (emergency-contact (string-ascii 100))
    (certification-level (string-ascii 50)))
  (let ((hospital-id (var-get next-hospital-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> capacity u0) err-invalid-input)
    (asserts! (< critical-level capacity) err-invalid-input)
    
    (map-set registered-hospitals hospital-id {
      name: name,
      location: location,
      contact-info: contact-info,
      administrator: tx-sender,
      capacity: capacity,
      current-inventory: u0,
      critical-level: critical-level,
      emergency-contact: emergency-contact,
      certification-level: certification-level,
      is-active: true,
      registered-at: block-height,
      last-supply-check: block-height
    })
    
    ;; Initialize inventory tracking
    (map-set inventory-levels { hospital-id: hospital-id } {
      total-units: u0,
      units-by-type: "O+:0,O-:0,A+:0,A-:0,B+:0,B-:0,AB+:0,AB-:0",
      reserved-units: u0,
      available-units: u0,
      expiry-dates: "[]",
      last-restock: u0,
      next-scheduled-delivery: u0,
      automatic-reorder-level: critical-level
    })
    
    (var-set next-hospital-id (+ hospital-id u1))
    (var-set total-hospitals-registered (+ (var-get total-hospitals-registered) u1))
    
    (ok hospital-id)))

;; Submit supply request
(define-public (submit-supply-request
    (hospital-id uint)
    (blood-type (string-ascii 10))
    (units-requested uint)
    (urgency-level uint)
    (patient-count uint)
    (medical-condition (string-ascii 100))
    (requesting-physician (string-ascii 100)))
  (let ((request-id (var-get next-distribution-id))
        (hospital (unwrap! (map-get? registered-hospitals hospital-id) err-not-found)))
    
    (asserts! (get is-active hospital) err-unauthorized)
    (asserts! (> units-requested u0) err-invalid-input)
    (asserts! (and (> urgency-level u0) (<= urgency-level u5)) err-invalid-input)
    (asserts! (<= units-requested max-emergency-allocation) err-emergency-capacity-exceeded)
    
    (map-set supply-requests request-id {
      hospital-id: hospital-id,
      blood-type: blood-type,
      units-requested: units-requested,
      urgency-level: urgency-level,
      patient-count: patient-count,
      medical-condition: medical-condition,
      requesting-physician: requesting-physician,
      request-timestamp: block-height,
      approved: false,
      allocated-units: u0,
      request-status: "pending"
    })
    
    ;; Create emergency alert if urgency level is high
    (if (>= urgency-level u4)
      (let ((alert-id (+ (* hospital-id u10000) request-id)))
        (map-set emergency-alerts alert-id {
          hospital-id: hospital-id,
          alert-type: "critical-supply-request",
          severity-level: urgency-level,
          message: (concat "Critical blood supply needed: " blood-type),
          alert-timestamp: block-height,
          acknowledged: false,
          response-required: true,
          resolved: false,
          resolved-at: u0
        })
        true)
      true)
    
    (var-set next-distribution-id (+ request-id u1))
    
    (ok request-id)))

;; Approve and allocate supply
(define-public (approve-supply-allocation
    (request-id uint)
    (allocated-units uint)
    (batch-id uint))
  (let ((request (unwrap! (map-get? supply-requests request-id) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> allocated-units u0) err-invalid-input)
    (asserts! (<= allocated-units (get units-requested request)) err-invalid-input)
    
    ;; Update supply request
    (map-set supply-requests request-id
      (merge request {
        approved: true,
        allocated-units: allocated-units,
        request-status: "approved"
      }))
    
    ;; Create distribution record
    (let ((distribution-id (+ (* request-id u100) batch-id)))
      (map-set emergency-distributions distribution-id {
        hospital-id: (get hospital-id request),
        supply-request-id: request-id,
        batch-id: batch-id,
        units-distributed: allocated-units,
        distribution-date: block-height,
        delivery-method: "emergency-transport",
        estimated-arrival: (+ block-height emergency-response-time),
        actual-arrival: u0,
        delivery-status: "in-transit",
        courier-info: "Emergency medical transport",
        temperature-maintained: true,
        received-by: ""
      })
      
      (var-set total-emergency-deliveries (+ (var-get total-emergency-deliveries) u1))
      (var-set total-units-distributed (+ (var-get total-units-distributed) allocated-units))
      
      (ok distribution-id))))

;; Update delivery status
(define-public (update-delivery-status
    (distribution-id uint)
    (delivery-status (string-ascii 20))
    (received-by (string-ascii 100))
    (temperature-maintained bool))
  (let ((distribution (unwrap! (map-get? emergency-distributions distribution-id) err-not-found)))
    
    (map-set emergency-distributions distribution-id
      (merge distribution {
        actual-arrival: (if (is-eq delivery-status "delivered") block-height u0),
        delivery-status: delivery-status,
        received-by: received-by,
        temperature-maintained: temperature-maintained
      }))
    
    ;; Update hospital inventory if delivered
    (if (is-eq delivery-status "delivered")
      (let ((hospital-id (get hospital-id distribution))
            (units-delivered (get units-distributed distribution))
            (inventory-key { hospital-id: hospital-id })
            (current-inventory (unwrap! (map-get? inventory-levels inventory-key) err-not-found)))
        
        (map-set inventory-levels inventory-key
          (merge current-inventory {
            total-units: (+ (get total-units current-inventory) units-delivered),
            available-units: (+ (get available-units current-inventory) units-delivered),
            last-restock: block-height
          }))
        
        ;; Update hospital current inventory
        (let ((hospital (unwrap! (map-get? registered-hospitals hospital-id) err-not-found)))
          (map-set registered-hospitals hospital-id
            (merge hospital {
              current-inventory: (+ (get current-inventory hospital) units-delivered),
              last-supply-check: block-height
            })))
        true)
      true)
    
    (ok true)))

;; Create demand forecast
(define-public (create-demand-forecast
    (hospital-id uint)
    (forecast-period uint)
    (historical-usage uint)
    (seasonal-adjustment uint)
    (emergency-frequency uint)
    (factors-considered (string-ascii 200)))
  (let ((hospital (unwrap! (map-get? registered-hospitals hospital-id) err-not-found))
        (predicted-demand (+ historical-usage seasonal-adjustment emergency-frequency))
        (confidence-level (if (> historical-usage u0) u85 u60)))
    
    (asserts! (get is-active hospital) err-unauthorized)
    (asserts! (> forecast-period u0) err-invalid-input)
    
    (map-set demand-forecasting { hospital-id: hospital-id, forecast-period: forecast-period } {
      historical-usage: historical-usage,
      seasonal-adjustment: seasonal-adjustment,
      emergency-frequency: emergency-frequency,
      predicted-demand: predicted-demand,
      confidence-level: confidence-level,
      last-updated: block-height,
      factors-considered: factors-considered
    })
    
    (ok predicted-demand)))

;; Monitor inventory levels
(define-public (monitor-inventory-levels (hospital-id uint))
  (let ((hospital (unwrap! (map-get? registered-hospitals hospital-id) err-not-found))
        (inventory (unwrap! (map-get? inventory-levels { hospital-id: hospital-id }) err-not-found))
        (current-level (get total-units inventory))
        (critical-level (get critical-level hospital)))
    
    ;; Check if inventory is at critical level
    (if (<= current-level critical-level)
      (let ((alert-id (+ (* hospital-id u1000) current-level)))
        (map-set emergency-alerts alert-id {
          hospital-id: hospital-id,
          alert-type: "critical-inventory-level",
          severity-level: u8,
          message: "Hospital inventory at critical level - immediate restocking required",
          alert-timestamp: block-height,
          acknowledged: false,
          response-required: true,
          resolved: false,
          resolved-at: u0
        })
        (ok { critical: true, level: current-level }))
      (ok { critical: false, level: current-level }))))

;; Acknowledge emergency alert
(define-public (acknowledge-emergency-alert (alert-id uint))
  (let ((alert (unwrap! (map-get? emergency-alerts alert-id) err-not-found)))
    
    (map-set emergency-alerts alert-id
      (merge alert {
        acknowledged: true
      }))
    
    (ok true)))

;; Update logistics tracking
(define-public (update-logistics
    (distribution-id uint)
    (pickup-location (string-ascii 100))
    (transport-method (string-ascii 50))
    (tracking-number (string-ascii 50))
    (gps-coordinates (string-ascii 100)))
  (let ((logistics-key { distribution-id: distribution-id }))
    
    (map-set logistics-tracking logistics-key {
      pickup-location: pickup-location,
      delivery-location: "Hospital delivery dock",
      transport-method: transport-method,
      route-optimization: "Emergency route with traffic priority",
      tracking-number: tracking-number,
      temperature-log: "Maintained at -80C throughout transport",
      gps-coordinates: gps-coordinates,
      delivery-confirmation: false
    })
    
    (ok true)))

;; Read-only Functions

(define-read-only (get-hospital (hospital-id uint))
  (map-get? registered-hospitals hospital-id))

(define-read-only (get-supply-request (request-id uint))
  (map-get? supply-requests request-id))

(define-read-only (get-distribution (distribution-id uint))
  (map-get? emergency-distributions distribution-id))

(define-read-only (get-demand-forecast (hospital-id uint) (forecast-period uint))
  (map-get? demand-forecasting { hospital-id: hospital-id, forecast-period: forecast-period }))

(define-read-only (get-inventory-levels (hospital-id uint))
  (map-get? inventory-levels { hospital-id: hospital-id }))

(define-read-only (get-emergency-alert (alert-id uint))
  (map-get? emergency-alerts alert-id))

(define-read-only (get-logistics-info (distribution-id uint))
  (map-get? logistics-tracking { distribution-id: distribution-id }))

(define-read-only (get-distribution-stats)
  {
    total-hospitals: (var-get total-hospitals-registered),
    total-deliveries: (var-get total-emergency-deliveries),
    total-distributed: (var-get total-units-distributed),
    next-distribution-id: (var-get next-distribution-id)
  })

(define-read-only (check-critical-inventory (hospital-id uint))
  (match (map-get? registered-hospitals hospital-id)
    hospital (some (<= (get current-inventory hospital) (get critical-level hospital)))
    none))

(define-read-only (calculate-response-time (request-id uint))
  (match (map-get? supply-requests request-id)
    request (some (- block-height (get request-timestamp request)))
    none))

(define-read-only (get-urgent-requests)
  (ok "Function to return requests with urgency level >= 4"))


;; title: emergency-supply-distributor
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

