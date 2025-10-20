;; TemperatureControlledLogistics - Temperature Monitor Contract
;; Continuously monitors temperature during transportation with automated alerts and compliance reporting

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_SHIPMENT_NOT_FOUND (err u404))
(define-constant ERR_INVALID_TEMPERATURE (err u400))
(define-constant ERR_INVALID_TIMESTAMP (err u402))
(define-constant ERR_SHIPMENT_ALREADY_EXISTS (err u403))
(define-constant ERR_SHIPMENT_COMPLETED (err u405))

;; Data structures
(define-map shipments
  { shipment-id: (string-ascii 64) }
  {
    origin: (string-ascii 100),
    destination: (string-ascii 100),
    product-type: (string-ascii 50),
    min-temp: int,
    max-temp: int,
    current-temp: int,
    status: (string-ascii 20),
    created-at: uint,
    completed-at: (optional uint),
    carrier: principal,
    alerts-count: uint,
    compliance-status: bool
  }
)

(define-map temperature-readings
  { shipment-id: (string-ascii 64), timestamp: uint }
  {
    temperature: int,
    location: (string-ascii 100),
    sensor-id: (string-ascii 32),
    recorded-by: principal,
    alert-triggered: bool
  }
)

(define-map shipment-alerts
  { shipment-id: (string-ascii 64), alert-id: uint }
  {
    alert-type: (string-ascii 30),
    temperature: int,
    threshold-breached: int,
    timestamp: uint,
    severity: (string-ascii 10),
    resolved: bool
  }
)

(define-map authorized-carriers
  { carrier: principal }
  {
    name: (string-ascii 50),
    certified: bool,
    registration-date: uint,
    active: bool
  }
)

;; Data variables
(define-data-var next-alert-id uint u1)
(define-data-var total-shipments uint u0)
(define-data-var total-alerts uint u0)

;; Private functions
(define-private (is-authorized-carrier (carrier principal))
  (match (map-get? authorized-carriers { carrier: carrier })
    authorized-info (get active authorized-info)
    false
  )
)

(define-private (is-temperature-valid (temp int))
  (and (>= temp -80) (<= temp 80))
)

(define-private (check-temperature-compliance (shipment-id (string-ascii 64)) (temperature int))
  (match (map-get? shipments { shipment-id: shipment-id })
    shipment-data
      (let
        (
          (min-temp (get min-temp shipment-data))
          (max-temp (get max-temp shipment-data))
          (within-range (and (>= temperature min-temp) (<= temperature max-temp)))
        )
        {
          compliant: within-range,
          breach-type: (if within-range "none" 
                       (if (< temperature min-temp) "too-cold" "too-hot")),
          threshold-breached: (if within-range 0 
                              (if (< temperature min-temp) min-temp max-temp))
        }
      )
    { compliant: false, breach-type: "shipment-not-found", threshold-breached: 0 }
  )
)

(define-private (create-temperature-alert (shipment-id (string-ascii 64)) (temperature int) (breach-info { compliant: bool, breach-type: (string-ascii 20), threshold-breached: int }))
  (if (not (get compliant breach-info))
    (let
      (
        (alert-id (var-get next-alert-id))
        (severity (if (or (is-eq (get breach-type breach-info) "too-cold")
                          (is-eq (get breach-type breach-info) "too-hot"))
                    "high" "medium"))
      )
      (map-set shipment-alerts 
        { shipment-id: shipment-id, alert-id: alert-id }
        {
          alert-type: (get breach-type breach-info),
          temperature: temperature,
          threshold-breached: (get threshold-breached breach-info),
          timestamp: stacks-block-height,
          severity: severity,
          resolved: false
        }
      )
      (var-set next-alert-id (+ alert-id u1))
      (var-set total-alerts (+ (var-get total-alerts) u1))
      true
    )
    false
  )
)

;; Public functions
(define-public (register-carrier (carrier principal) (name (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (ok (map-set authorized-carriers
      { carrier: carrier }
      {
        name: name,
        certified: true,
        registration-date: stacks-block-height,
        active: true
      }
    ))
  )
)

(define-public (create-shipment 
  (shipment-id (string-ascii 64))
  (origin (string-ascii 100))
  (destination (string-ascii 100))
  (product-type (string-ascii 50))
  (min-temp int)
  (max-temp int)
  (carrier principal)
)
  (begin
    (asserts! (is-none (map-get? shipments { shipment-id: shipment-id })) ERR_SHIPMENT_ALREADY_EXISTS)
    (asserts! (is-authorized-carrier carrier) ERR_UNAUTHORIZED)
    (asserts! (< min-temp max-temp) ERR_INVALID_TEMPERATURE)
    (ok (begin
      (map-set shipments
        { shipment-id: shipment-id }
        {
          origin: origin,
          destination: destination,
          product-type: product-type,
          min-temp: min-temp,
          max-temp: max-temp,
          current-temp: min-temp,
          status: "in-transit",
          created-at: stacks-block-height,
          completed-at: none,
          carrier: carrier,
          alerts-count: u0,
          compliance-status: true
        }
      )
      (var-set total-shipments (+ (var-get total-shipments) u1))
      shipment-id
    ))
  )
)

(define-public (record-temperature 
  (shipment-id (string-ascii 64))
  (temperature int)
  (location (string-ascii 100))
  (sensor-id (string-ascii 32))
)
  (let
    (
      (shipment-data (unwrap! (map-get? shipments { shipment-id: shipment-id }) ERR_SHIPMENT_NOT_FOUND))
      (compliance-check (check-temperature-compliance shipment-id temperature))
      (alert-created (create-temperature-alert shipment-id temperature compliance-check))
    )
    (asserts! (is-temperature-valid temperature) ERR_INVALID_TEMPERATURE)
    (asserts! (is-eq (get status shipment-data) "in-transit") ERR_SHIPMENT_COMPLETED)
    (asserts! (or (is-eq tx-sender (get carrier shipment-data)) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    
    (map-set temperature-readings
      { shipment-id: shipment-id, timestamp: stacks-block-height }
      {
        temperature: temperature,
        location: location,
        sensor-id: sensor-id,
        recorded-by: tx-sender,
        alert-triggered: alert-created
      }
    )
    
    (map-set shipments
      { shipment-id: shipment-id }
      (merge shipment-data {
        current-temp: temperature,
        alerts-count: (if alert-created (+ (get alerts-count shipment-data) u1) (get alerts-count shipment-data)),
        compliance-status: (get compliant compliance-check)
      })
    )
    
    (ok {
      temperature-recorded: temperature,
      alert-triggered: alert-created,
      compliance-status: (get compliant compliance-check)
    })
  )
)

(define-public (complete-shipment (shipment-id (string-ascii 64)))
  (let
    (
      (shipment-data (unwrap! (map-get? shipments { shipment-id: shipment-id }) ERR_SHIPMENT_NOT_FOUND))
    )
    (asserts! (or (is-eq tx-sender (get carrier shipment-data)) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status shipment-data) "in-transit") ERR_SHIPMENT_COMPLETED)
    
    (ok (map-set shipments
      { shipment-id: shipment-id }
      (merge shipment-data {
        status: "delivered",
        completed-at: (some stacks-block-height)
      })
    ))
  )
)

(define-public (resolve-alert (shipment-id (string-ascii 64)) (alert-id uint))
  (let
    (
      (alert-data (unwrap! (map-get? shipment-alerts { shipment-id: shipment-id, alert-id: alert-id }) ERR_SHIPMENT_NOT_FOUND))
      (shipment-data (unwrap! (map-get? shipments { shipment-id: shipment-id }) ERR_SHIPMENT_NOT_FOUND))
    )
    (asserts! (or (is-eq tx-sender (get carrier shipment-data)) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    
    (ok (map-set shipment-alerts
      { shipment-id: shipment-id, alert-id: alert-id }
      (merge alert-data { resolved: true })
    ))
  )
)

;; Read-only functions
(define-read-only (get-shipment-info (shipment-id (string-ascii 64)))
  (map-get? shipments { shipment-id: shipment-id })
)

(define-read-only (get-temperature-reading (shipment-id (string-ascii 64)) (timestamp uint))
  (map-get? temperature-readings { shipment-id: shipment-id, timestamp: timestamp })
)

(define-read-only (get-alert-info (shipment-id (string-ascii 64)) (alert-id uint))
  (map-get? shipment-alerts { shipment-id: shipment-id, alert-id: alert-id })
)

(define-read-only (get-carrier-info (carrier principal))
  (map-get? authorized-carriers { carrier: carrier })
)

(define-read-only (get-shipment-compliance-status (shipment-id (string-ascii 64)))
  (match (map-get? shipments { shipment-id: shipment-id })
    shipment-data
      (some {
        compliance-status: (get compliance-status shipment-data),
        alerts-count: (get alerts-count shipment-data),
        current-temperature: (get current-temp shipment-data),
        status: (get status shipment-data)
      })
    none
  )
)

(define-read-only (get-system-stats)
  {
    total-shipments: (var-get total-shipments),
    total-alerts: (var-get total-alerts),
    next-alert-id: (var-get next-alert-id)
  }
)

(define-read-only (is-shipment-compliant (shipment-id (string-ascii 64)))
  (match (map-get? shipments { shipment-id: shipment-id })
    shipment-data (get compliance-status shipment-data)
    false
  )
)