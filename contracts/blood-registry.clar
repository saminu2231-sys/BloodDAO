;; BloodDAO - Blood Registry Contract
;; This contract manages blood donors, blood inventory, and donor verification
;; for the BloodDAO emergency blood pool system

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_INPUT (err u103))
(define-constant ERR_DONATION_TOO_RECENT (err u104))
(define-constant ERR_EXPIRED_BLOOD (err u105))
(define-constant ERR_INSUFFICIENT_AMOUNT (err u106))
(define-constant ERR_NOT_VERIFIED (err u107))

;; Minimum days between donations (56 days for whole blood)
(define-constant MIN_DONATION_INTERVAL u56)

;; Blood shelf life in days (35 days for red blood cells)
(define-constant BLOOD_SHELF_LIFE u35)

;; Data Variables
(define-data-var next-donor-id uint u1)
(define-data-var next-blood-unit-id uint u1)
(define-data-var total-donors uint u0)
(define-data-var total-blood-units uint u0)
(define-data-var contract-admin principal CONTRACT_OWNER)

;; Data Maps

;; Donor registry - maps donor principal to donor information
(define-map donors
  principal
  {
    id: uint,
    blood-type: (string-ascii 3),
    rh-factor: bool,
    location: (string-ascii 100),
    verified: bool,
    last-donation: uint,
    total-donations: uint,
    medical-clearance: bool,
    emergency-contact: (string-ascii 100),
    registration-date: uint
  }
)

;; Blood unit inventory - maps blood unit ID to blood information
(define-map blood-units
  uint
  {
    blood-type: (string-ascii 3),
    rh-factor: bool,
    collection-date: uint,
    expiration-date: uint,
    location: (string-ascii 100),
    status: (string-ascii 20),
    donor: principal,
    volume-ml: uint
  }
)

;; Authorized medical verifiers - maps principal to verification info
(define-map medical-verifiers
  principal
  {
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    specialty: (string-ascii 50),
    authorized: bool,
    authorization-date: uint
  }
)

;; Blood type compatibility map for efficient lookups
(define-map blood-compatibility
  (string-ascii 4) ;; recipient blood type (e.g., "O-", "AB+")
  (list 8 (string-ascii 4)) ;; compatible donor types
)

;; Location-based blood inventory for quick searches
(define-map location-inventory
  (string-ascii 100) ;; location
  (list 100 uint) ;; blood unit IDs
)

;; Helper Functions

;; Get current block height as timestamp
(define-private (get-current-time)
  stacks-block-height
)

;; Format blood type with Rh factor (e.g., "O", true -> "O+")
(define-private (format-blood-type (blood-type (string-ascii 3)) (rh-factor bool))
  (if rh-factor
    (concat blood-type "+")
    (concat blood-type "-")
  )
)

;; Check if blood unit is expired
(define-private (is-blood-expired (expiration-date uint))
  (> (get-current-time) expiration-date)
)

;; Check if donor can donate (respects minimum interval)
(define-private (can-donor-donate (last-donation uint))
  (> (- (get-current-time) last-donation) MIN_DONATION_INTERVAL)
)

;; Initialize blood compatibility matrix
(define-private (init-compatibility)
  (begin
    (map-set blood-compatibility "O-" (list "O-"))
    (map-set blood-compatibility "O+" (list "O-" "O+"))
    (map-set blood-compatibility "A-" (list "O-" "A-"))
    (map-set blood-compatibility "A+" (list "O-" "O+" "A-" "A+"))
    (map-set blood-compatibility "B-" (list "O-" "B-"))
    (map-set blood-compatibility "B+" (list "O-" "O+" "B-" "B+"))
    (map-set blood-compatibility "AB-" (list "O-" "A-" "B-" "AB-"))
    (map-set blood-compatibility "AB+" (list "O-" "O+" "A-" "A+" "B-" "B+" "AB-" "AB+"))
  )
)

;; Public Functions

;; Register a new blood donor
(define-public (register-donor 
  (blood-type (string-ascii 3))
  (rh-factor bool)
  (location (string-ascii 100))
  (emergency-contact (string-ascii 100))
)
  (let (
    (donor-id (var-get next-donor-id))
    (current-time (get-current-time))
  )
    ;; Check if donor already exists
    (asserts! (is-none (map-get? donors tx-sender)) ERR_ALREADY_EXISTS)
    
    ;; Validate input parameters
    (asserts! (and 
      (> (len blood-type) u0)
      (> (len location) u0)
      (> (len emergency-contact) u0)
    ) ERR_INVALID_INPUT)
    
    ;; Register the donor
    (map-set donors tx-sender {
      id: donor-id,
      blood-type: blood-type,
      rh-factor: rh-factor,
      location: location,
      verified: false,
      last-donation: u0,
      total-donations: u0,
      medical-clearance: false,
      emergency-contact: emergency-contact,
      registration-date: current-time
    })
    
    ;; Update counters
    (var-set next-donor-id (+ donor-id u1))
    (var-set total-donors (+ (var-get total-donors) u1))
    
    (ok donor-id)
  )
)

;; Verify a donor (only by authorized medical verifiers)
(define-public (verify-donor (donor principal) (medical-clearance bool))
  (let (
    (verifier-info (unwrap! (map-get? medical-verifiers tx-sender) ERR_UNAUTHORIZED))
    (donor-info (unwrap! (map-get? donors donor) ERR_NOT_FOUND))
  )
    ;; Check if caller is authorized verifier
    (asserts! (get authorized verifier-info) ERR_UNAUTHORIZED)
    
    ;; Update donor verification status
    (map-set donors donor (merge donor-info {
      verified: true,
      medical-clearance: medical-clearance
    }))
    
    (ok true)
  )
)

;; Add medical verifier (only contract admin)
(define-public (add-medical-verifier 
  (verifier principal)
  (name (string-ascii 100))
  (license-number (string-ascii 50))
  (specialty (string-ascii 50))
)
  (begin
    ;; Check if caller is admin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_UNAUTHORIZED)
    
    ;; Add verifier
    (map-set medical-verifiers verifier {
      name: name,
      license-number: license-number,
      specialty: specialty,
      authorized: true,
      authorization-date: (get-current-time)
    })
    
    (ok true)
  )
)

;; Add blood unit to inventory (only verified donors or medical facilities)
(define-public (add-blood-unit 
  (donor principal)
  (volume-ml uint)
  (location (string-ascii 100))
)
  (let (
    (donor-info (unwrap! (map-get? donors donor) ERR_NOT_FOUND))
    (blood-unit-id (var-get next-blood-unit-id))
    (collection-date (get-current-time))
    (expiration-date (+ collection-date BLOOD_SHELF_LIFE))
  )
    ;; Check if donor is verified and has medical clearance
    (asserts! (get verified donor-info) ERR_NOT_VERIFIED)
    (asserts! (get medical-clearance donor-info) ERR_NOT_VERIFIED)
    
    ;; Check if enough time has passed since last donation
    (if (> (get last-donation donor-info) u0)
      (asserts! (can-donor-donate (get last-donation donor-info)) ERR_DONATION_TOO_RECENT)
      true
    )
    
    ;; Validate volume
    (asserts! (and (>= volume-ml u350) (<= volume-ml u500)) ERR_INVALID_INPUT)
    
    ;; Create blood unit
    (map-set blood-units blood-unit-id {
      blood-type: (get blood-type donor-info),
      rh-factor: (get rh-factor donor-info),
      collection-date: collection-date,
      expiration-date: expiration-date,
      location: location,
      status: "available",
      donor: donor,
      volume-ml: volume-ml
    })
    
    ;; Update donor's last donation and total
    (map-set donors donor (merge donor-info {
      last-donation: collection-date,
      total-donations: (+ (get total-donations donor-info) u1)
    }))
    
    ;; Update counters
    (var-set next-blood-unit-id (+ blood-unit-id u1))
    (var-set total-blood-units (+ (var-get total-blood-units) u1))
    
    (ok blood-unit-id)
  )
)

;; Update blood unit status
(define-public (update-blood-status (blood-unit-id uint) (new-status (string-ascii 20)))
  (let (
    (blood-unit (unwrap! (map-get? blood-units blood-unit-id) ERR_NOT_FOUND))
    (caller tx-sender)
  )
    ;; Only admin, medical verifiers, or the donor can update status
    (asserts! (or 
      (is-eq caller (var-get contract-admin))
      (is-some (map-get? medical-verifiers caller))
      (is-eq caller (get donor blood-unit))
    ) ERR_UNAUTHORIZED)
    
    ;; Update status
    (map-set blood-units blood-unit-id (merge blood-unit {
      status: new-status
    }))
    
    (ok true)
  )
)

;; Read-Only Functions

;; Get donor information
(define-read-only (get-donor-info (donor principal))
  (map-get? donors donor)
)

;; Get blood unit information
(define-read-only (get-blood-unit-info (blood-unit-id uint))
  (map-get? blood-units blood-unit-id)
)

;; Check if donor is eligible to donate
(define-read-only (is-donor-eligible (donor principal))
  (match (map-get? donors donor)
    donor-info (and 
      (get verified donor-info)
      (get medical-clearance donor-info)
      (can-donor-donate (get last-donation donor-info))
    )
    false
  )
)

;; Get available blood units by type and location
(define-read-only (get-available-blood (blood-type (string-ascii 3)) (rh-factor bool) (location (string-ascii 100)))
  (let (
    (target-type (format-blood-type blood-type rh-factor))
  )
    ;; This is a simplified version - in a full implementation, 
    ;; you would iterate through blood-units and filter
    (ok target-type)
  )
)

;; Get compatible donors for a blood type
(define-read-only (get-compatible-blood-types (recipient-blood-type (string-ascii 3)) (recipient-rh bool))
  (let (
    (recipient-type (format-blood-type recipient-blood-type recipient-rh))
  )
    (default-to (list) (map-get? blood-compatibility recipient-type))
  )
)

;; Get total system statistics
(define-read-only (get-system-stats)
  {
    total-donors: (var-get total-donors),
    total-blood-units: (var-get total-blood-units),
    next-donor-id: (var-get next-donor-id),
    next-blood-unit-id: (var-get next-blood-unit-id)
  }
)

;; Check if caller is medical verifier
(define-read-only (is-medical-verifier (verifier principal))
  (match (map-get? medical-verifiers verifier)
    verifier-info (get authorized verifier-info)
    false
  )
)

;; Get donor's donation history summary
(define-read-only (get-donation-history (donor principal))
  (match (map-get? donors donor)
    donor-info (ok {
      total-donations: (get total-donations donor-info),
      last-donation: (get last-donation donor-info),
      eligible-to-donate: (is-donor-eligible donor),
      days-until-eligible: (if (> (get last-donation donor-info) u0)
        (if (can-donor-donate (get last-donation donor-info))
          u0
          (- MIN_DONATION_INTERVAL (- (get-current-time) (get last-donation donor-info)))
        )
        u0
      )
    })
    (err ERR_NOT_FOUND)
  )
)

;; Initialize the contract
(init-compatibility)

;; title: blood-registry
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

