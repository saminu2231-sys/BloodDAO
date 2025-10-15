;; BloodDAO - Emergency Requests Contract
;; This contract manages emergency blood requests, medical facility registration,
;; and request fulfillment for the BloodDAO system

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_NOT_FOUND (err u201))
(define-constant ERR_ALREADY_EXISTS (err u202))
(define-constant ERR_INVALID_INPUT (err u203))
(define-constant ERR_REQUEST_EXPIRED (err u204))
(define-constant ERR_REQUEST_FULFILLED (err u205))
(define-constant ERR_INSUFFICIENT_UNITS (err u206))
(define-constant ERR_FACILITY_NOT_VERIFIED (err u207))
(define-constant ERR_INVALID_PRIORITY (err u208))

;; Priority levels (1 = Critical, 5 = Routine)
(define-constant PRIORITY_CRITICAL u1)
(define-constant PRIORITY_URGENT u2)
(define-constant PRIORITY_HIGH u3)
(define-constant PRIORITY_MEDIUM u4)
(define-constant PRIORITY_ROUTINE u5)

;; Request expiration time (24 hours in blocks)
(define-constant REQUEST_EXPIRY_BLOCKS u144)

;; Data Variables
(define-data-var next-request-id uint u1)
(define-data-var next-facility-id uint u1)
(define-data-var total-requests uint u0)
(define-data-var total-facilities uint u0)
(define-data-var fulfilled-requests uint u0)
(define-data-var contract-admin principal CONTRACT_OWNER)

;; Data Maps

;; Emergency request registry - maps request ID to request information
(define-map emergency-requests
  uint
  {
    facility: principal,
    patient-blood-type: (string-ascii 3),
    patient-rh-factor: bool,
    units-needed: uint,
    units-fulfilled: uint,
    priority-level: uint,
    location: (string-ascii 100),
    hospital-name: (string-ascii 100),
    patient-id: (string-ascii 50),
    medical-reason: (string-ascii 200),
    doctor-name: (string-ascii 100),
    doctor-license: (string-ascii 50),
    created-at: uint,
    expires-at: uint,
    status: (string-ascii 20),
    fulfilled-by: (optional principal),
    fulfillment-date: (optional uint),
    notes: (string-ascii 300)
  }
)

;; Medical facility registry - maps facility principal to facility information
(define-map medical-facilities
  principal
  {
    id: uint,
    name: (string-ascii 100),
    facility-type: (string-ascii 50),
    license-number: (string-ascii 50),
    location: (string-ascii 100),
    contact-phone: (string-ascii 20),
    contact-email: (string-ascii 100),
    verified: bool,
    verification-date: uint,
    registration-date: uint,
    total-requests: uint,
    successful-requests: uint,
    average-response-time: uint
  }
)

;; Request fulfillment tracking - maps request ID to fulfillment details
(define-map request-fulfillments
  uint
  {
    request-id: uint,
    blood-unit-ids: (list 10 uint),
    donor-principals: (list 10 principal),
    fulfillment-method: (string-ascii 50),
    transport-details: (string-ascii 200),
    estimated-arrival: uint,
    actual-arrival: (optional uint),
    quality-check-passed: bool,
    receiving-staff: (string-ascii 100)
  }
)

;; Active requests by priority for quick access
(define-map priority-requests
  uint ;; priority level
  (list 50 uint) ;; request IDs
)

;; Location-based active requests
(define-map location-requests
  (string-ascii 100) ;; location
  (list 100 uint) ;; request IDs
)

;; Helper Functions

;; Get current block height as timestamp
(define-private (get-current-time)
  stacks-block-height
)

;; Calculate request expiration time
(define-private (calculate-expiry-time (creation-time uint))
  (+ creation-time REQUEST_EXPIRY_BLOCKS)
)

;; Check if request is expired
(define-private (is-request-expired (expires-at uint))
  (> (get-current-time) expires-at)
)

;; Validate priority level
(define-private (is-valid-priority (priority uint))
  (and (>= priority PRIORITY_CRITICAL) (<= priority PRIORITY_ROUTINE))
)

;; Calculate match score between request and available resources
(define-private (calculate-match-score 
  (request-location (string-ascii 100))
  (donor-location (string-ascii 100))
  (priority uint)
)
  ;; Simplified scoring: higher priority and closer location = higher score
  ;; In real implementation, would use geographic distance calculation
  (let (
    (priority-score (- u6 priority)) ;; Invert priority (1 becomes 5, 5 becomes 1)
    (location-score (if (is-eq request-location donor-location) u10 u5))
  )
    (+ priority-score location-score)
  )
)

;; Format blood type string
(define-private (format-blood-type (blood-type (string-ascii 3)) (rh-factor bool))
  (if rh-factor
    (concat blood-type "+")
    (concat blood-type "-")
  )
)

;; Public Functions

;; Register a new medical facility
(define-public (register-medical-facility
  (name (string-ascii 100))
  (facility-type (string-ascii 50))
  (license-number (string-ascii 50))
  (location (string-ascii 100))
  (contact-phone (string-ascii 20))
  (contact-email (string-ascii 100))
)
  (let (
    (facility-id (var-get next-facility-id))
    (current-time (get-current-time))
  )
    ;; Check if facility already exists
    (asserts! (is-none (map-get? medical-facilities tx-sender)) ERR_ALREADY_EXISTS)
    
    ;; Validate input parameters
    (asserts! (and 
      (> (len name) u0)
      (> (len facility-type) u0)
      (> (len license-number) u0)
      (> (len location) u0)
      (> (len contact-phone) u0)
      (> (len contact-email) u0)
    ) ERR_INVALID_INPUT)
    
    ;; Register the facility
    (map-set medical-facilities tx-sender {
      id: facility-id,
      name: name,
      facility-type: facility-type,
      license-number: license-number,
      location: location,
      contact-phone: contact-phone,
      contact-email: contact-email,
      verified: false,
      verification-date: u0,
      registration-date: current-time,
      total-requests: u0,
      successful-requests: u0,
      average-response-time: u0
    })
    
    ;; Update counters
    (var-set next-facility-id (+ facility-id u1))
    (var-set total-facilities (+ (var-get total-facilities) u1))
    
    (ok facility-id)
  )
)

;; Verify medical facility (only admin)
(define-public (verify-medical-facility (facility principal))
  (let (
    (facility-info (unwrap! (map-get? medical-facilities facility) ERR_NOT_FOUND))
    (current-time (get-current-time))
  )
    ;; Check if caller is admin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_UNAUTHORIZED)
    
    ;; Update facility verification status
    (map-set medical-facilities facility (merge facility-info {
      verified: true,
      verification-date: current-time
    }))
    
    (ok true)
  )
)

;; Create emergency blood request
(define-public (create-emergency-request
  (patient-blood-type (string-ascii 3))
  (patient-rh-factor bool)
  (units-needed uint)
  (priority-level uint)
  (hospital-name (string-ascii 100))
  (patient-id (string-ascii 50))
  (medical-reason (string-ascii 200))
  (doctor-name (string-ascii 100))
  (doctor-license (string-ascii 50))
  (notes (string-ascii 300))
)
  (let (
    (facility-info (unwrap! (map-get? medical-facilities tx-sender) ERR_UNAUTHORIZED))
    (request-id (var-get next-request-id))
    (current-time (get-current-time))
    (expiry-time (calculate-expiry-time current-time))
  )
    ;; Check if facility is verified
    (asserts! (get verified facility-info) ERR_FACILITY_NOT_VERIFIED)
    
    ;; Validate input parameters
    (asserts! (and 
      (> (len patient-blood-type) u0)
      (> units-needed u0)
      (is-valid-priority priority-level)
      (> (len hospital-name) u0)
      (> (len patient-id) u0)
      (> (len medical-reason) u0)
      (> (len doctor-name) u0)
      (> (len doctor-license) u0)
    ) ERR_INVALID_INPUT)
    
    ;; Create the emergency request
    (map-set emergency-requests request-id {
      facility: tx-sender,
      patient-blood-type: patient-blood-type,
      patient-rh-factor: patient-rh-factor,
      units-needed: units-needed,
      units-fulfilled: u0,
      priority-level: priority-level,
      location: (get location facility-info),
      hospital-name: hospital-name,
      patient-id: patient-id,
      medical-reason: medical-reason,
      doctor-name: doctor-name,
      doctor-license: doctor-license,
      created-at: current-time,
      expires-at: expiry-time,
      status: "active",
      fulfilled-by: none,
      fulfillment-date: none,
      notes: notes
    })
    
    ;; Update facility's request count
    (map-set medical-facilities tx-sender (merge facility-info {
      total-requests: (+ (get total-requests facility-info) u1)
    }))
    
    ;; Update counters
    (var-set next-request-id (+ request-id u1))
    (var-set total-requests (+ (var-get total-requests) u1))
    
    (ok request-id)
  )
)

;; Fulfill emergency request
(define-public (fulfill-emergency-request
  (request-id uint)
  (blood-unit-ids (list 10 uint))
  (transport-details (string-ascii 200))
  (estimated-arrival uint)
)
  (let (
    (request-info (unwrap! (map-get? emergency-requests request-id) ERR_NOT_FOUND))
    (current-time (get-current-time))
    (units-provided (len blood-unit-ids))
  )
    ;; Check if request is still active and not expired
    (asserts! (is-eq (get status request-info) "active") ERR_REQUEST_FULFILLED)
    (asserts! (not (is-request-expired (get expires-at request-info))) ERR_REQUEST_EXPIRED)
    
    ;; Check if sufficient units are provided
    (asserts! (>= units-provided (get units-needed request-info)) ERR_INSUFFICIENT_UNITS)
    
    ;; Validate transport details
    (asserts! (> (len transport-details) u0) ERR_INVALID_INPUT)
    (asserts! (> estimated-arrival current-time) ERR_INVALID_INPUT)
    
    ;; Update request status to fulfilled
    (map-set emergency-requests request-id (merge request-info {
      status: "fulfilled",
      units-fulfilled: units-provided,
      fulfilled-by: (some tx-sender),
      fulfillment-date: (some current-time)
    }))
    
    ;; Create fulfillment record
    (map-set request-fulfillments request-id {
      request-id: request-id,
      blood-unit-ids: blood-unit-ids,
      donor-principals: (list), ;; Simplified - would get from blood units
      fulfillment-method: "direct-delivery",
      transport-details: transport-details,
      estimated-arrival: estimated-arrival,
      actual-arrival: none,
      quality-check-passed: false, ;; Will be updated upon receipt
      receiving-staff: ""
    })
    
    ;; Update facility's successful requests
    (let (
      (facility-info (unwrap! (map-get? medical-facilities (get facility request-info)) ERR_NOT_FOUND))
    )
      (map-set medical-facilities (get facility request-info) (merge facility-info {
        successful-requests: (+ (get successful-requests facility-info) u1)
      }))
    )
    
    ;; Update global counter
    (var-set fulfilled-requests (+ (var-get fulfilled-requests) u1))
    
    (ok true)
  )
)

;; Update request status
(define-public (update-request-status (request-id uint) (new-status (string-ascii 20)))
  (let (
    (request-info (unwrap! (map-get? emergency-requests request-id) ERR_NOT_FOUND))
  )
    ;; Only facility that created request or admin can update status
    (asserts! (or 
      (is-eq tx-sender (get facility request-info))
      (is-eq tx-sender (var-get contract-admin))
    ) ERR_UNAUTHORIZED)
    
    ;; Update status
    (map-set emergency-requests request-id (merge request-info {
      status: new-status
    }))
    
    (ok true)
  )
)

;; Confirm blood receipt and quality
(define-public (confirm-blood-receipt 
  (request-id uint)
  (quality-check-passed bool)
  (receiving-staff (string-ascii 100))
)
  (let (
    (request-info (unwrap! (map-get? emergency-requests request-id) ERR_NOT_FOUND))
    (fulfillment-info (unwrap! (map-get? request-fulfillments request-id) ERR_NOT_FOUND))
    (current-time (get-current-time))
  )
    ;; Only the requesting facility can confirm receipt
    (asserts! (is-eq tx-sender (get facility request-info)) ERR_UNAUTHORIZED)
    
    ;; Update fulfillment record
    (map-set request-fulfillments request-id (merge fulfillment-info {
      actual-arrival: (some current-time),
      quality-check-passed: quality-check-passed,
      receiving-staff: receiving-staff
    }))
    
    ;; Update request status
    (map-set emergency-requests request-id (merge request-info {
      status: (if quality-check-passed "completed" "quality-failed")
    }))
    
    (ok true)
  )
)

;; Read-Only Functions

;; Get emergency request details
(define-read-only (get-request-details (request-id uint))
  (map-get? emergency-requests request-id)
)

;; Get medical facility information
(define-read-only (get-facility-info (facility principal))
  (map-get? medical-facilities facility)
)

;; Get fulfillment details
(define-read-only (get-fulfillment-details (request-id uint))
  (map-get? request-fulfillments request-id)
)

;; Get active requests by priority
(define-read-only (get-priority-requests (priority-level uint))
  (default-to (list) (map-get? priority-requests priority-level))
)

;; Check if facility is verified
(define-read-only (is-facility-verified (facility principal))
  (match (map-get? medical-facilities facility)
    facility-info (get verified facility-info)
    false
  )
)

;; Get system statistics
(define-read-only (get-system-stats)
  {
    total-requests: (var-get total-requests),
    fulfilled-requests: (var-get fulfilled-requests),
    total-facilities: (var-get total-facilities),
    next-request-id: (var-get next-request-id),
    fulfillment-rate: (if (> (var-get total-requests) u0)
      (/ (* (var-get fulfilled-requests) u100) (var-get total-requests))
      u0
    )
  }
)

;; Calculate compatibility score for request matching
(define-read-only (calculate-request-compatibility 
  (request-id uint)
  (donor-location (string-ascii 100))
)
  (match (map-get? emergency-requests request-id)
    request-info (calculate-match-score
      (get location request-info)
      donor-location
      (get priority-level request-info)
    )
    u0
  )
)

;; Get active requests in a location
(define-read-only (get-location-requests (location (string-ascii 100)))
  (default-to (list) (map-get? location-requests location))
)

;; Get critical priority requests (emergency)
(define-read-only (get-critical-requests)
  (get-priority-requests PRIORITY_CRITICAL)
)

;; Get facility performance metrics
(define-read-only (get-facility-performance (facility principal))
  (match (map-get? medical-facilities facility)
    facility-info (ok {
      total-requests: (get total-requests facility-info),
      successful-requests: (get successful-requests facility-info),
      success-rate: (if (> (get total-requests facility-info) u0)
        (/ (* (get successful-requests facility-info) u100) (get total-requests facility-info))
        u0
      ),
      average-response-time: (get average-response-time facility-info)
    })
    (err ERR_NOT_FOUND)
  )
)

;; Check request urgency based on priority and time remaining
(define-read-only (get-request-urgency (request-id uint))
  (match (map-get? emergency-requests request-id)
    request-info (let (
      (time-remaining (- (get expires-at request-info) (get-current-time)))
      (priority (get priority-level request-info))
    )
      (ok {
        priority-level: priority,
        time-remaining-blocks: time-remaining,
        urgency-score: (/ (* priority u100) (+ time-remaining u1))
      })
    )
    (err ERR_NOT_FOUND)
  )
)

;; title: emergency-requests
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

