;; Agricultural Water Management System
;; Manages irrigation district water allocation, usage monitoring, and conservation programs

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INSUFFICIENT-ALLOCATION (err u101))
(define-constant ERR-NOT-FOUND (err u102))
(define-constant ERR-INVALID-INPUT (err u103))
(define-constant ERR-SEASON-CLOSED (err u104))

;; Data variables
(define-data-var district-manager principal tx-sender)
(define-data-var total-water-supply uint u100000000) ;; 100M gallons
(define-data-var current-season uint u2024)
(define-data-var water-rate uint u50) ;; Price per 1000 gallons in STX micro

;; Data maps
(define-map water-allocations
  { farmer: principal, season: uint }
  {
    allocated-amount: uint,
    used-amount: uint,
    farm-acreage: uint,
    crop-type: (string-ascii 50),
    allocation-date: uint
  }
)

(define-map usage-records
  { farmer: principal, date: uint }
  {
    water-used: uint,
    meter-reading: uint,
    conservation-bonus: uint,
    recorded-by: principal
  }
)

(define-map conservation-programs
  { program-id: uint }
  {
    program-name: (string-ascii 100),
    water-savings-target: uint,
    incentive-rate: uint,
    active: bool
  }
)

(define-map farmer-enrollments
  { farmer: principal, program-id: uint }
  {
    enrolled-date: uint,
    target-savings: uint,
    achieved-savings: uint,
    incentives-earned: uint
  }
)

(define-map water-bills
  { farmer: principal, season: uint }
  {
    base-charge: uint,
    usage-charge: uint,
    conservation-credit: uint,
    total-due: uint,
    paid: bool
  }
)

;; Public functions
(define-public (allocate-water (farmer principal) (amount uint) (farm-acreage uint) (crop-type (string-ascii 50)))
  (let
    (
      (season (var-get current-season))
    )
    (asserts! (is-eq tx-sender (var-get district-manager)) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-INPUT)
    (asserts! (> farm-acreage u0) ERR-INVALID-INPUT)
    
    ;; Create water allocation
    (map-set water-allocations
      { farmer: farmer, season: season }
      {
        allocated-amount: amount,
        used-amount: u0,
        farm-acreage: farm-acreage,
        crop-type: crop-type,
        allocation-date: stacks-block-height
      }
    )
    
    (ok amount)
  )
)

(define-public (record-water-usage (farmer principal) (water-used uint) (meter-reading uint))
  (let
    (
      (season (var-get current-season))
      (allocation (unwrap! (map-get? water-allocations { farmer: farmer, season: season }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (var-get district-manager)) ERR-NOT-AUTHORIZED)
    (asserts! (> water-used u0) ERR-INVALID-INPUT)
    (asserts! (<= (+ (get used-amount allocation) water-used) (get allocated-amount allocation)) ERR-INSUFFICIENT-ALLOCATION)
    
    ;; Record usage
    (map-set usage-records
      { farmer: farmer, date: stacks-block-height }
      {
        water-used: water-used,
        meter-reading: meter-reading,
        conservation-bonus: u0,
        recorded-by: tx-sender
      }
    )
    
    ;; Update allocation
    (map-set water-allocations
      { farmer: farmer, season: season }
      (merge allocation {
        used-amount: (+ (get used-amount allocation) water-used)
      })
    )
    
    (ok water-used)
  )
)

(define-public (create-conservation-program (program-name (string-ascii 100)) (water-savings-target uint) (incentive-rate uint))
  (let
    (
      (program-id (+ stacks-block-height u1000)) ;; Simple ID generation
    )
    (asserts! (is-eq tx-sender (var-get district-manager)) ERR-NOT-AUTHORIZED)
    (asserts! (> water-savings-target u0) ERR-INVALID-INPUT)
    
    (map-set conservation-programs
      { program-id: program-id }
      {
        program-name: program-name,
        water-savings-target: water-savings-target,
        incentive-rate: incentive-rate,
        active: true
      }
    )
    
    (ok program-id)
  )
)

(define-public (enroll-in-conservation (program-id uint) (target-savings uint))
  (let
    (
      (program (unwrap! (map-get? conservation-programs { program-id: program-id }) ERR-NOT-FOUND))
    )
    (asserts! (get active program) ERR-SEASON-CLOSED)
    (asserts! (> target-savings u0) ERR-INVALID-INPUT)
    
    (map-set farmer-enrollments
      { farmer: tx-sender, program-id: program-id }
      {
        enrolled-date: stacks-block-height,
        target-savings: target-savings,
        achieved-savings: u0,
        incentives-earned: u0
      }
    )
    
    (ok true)
  )
)

(define-public (calculate-bill (farmer principal))
  (let
    (
      (season (var-get current-season))
      (allocation (unwrap! (map-get? water-allocations { farmer: farmer, season: season }) ERR-NOT-FOUND))
      (base-charge u1000000) ;; 1 STX base fee
      (usage-charge (* (get used-amount allocation) (var-get water-rate)))
      (conservation-credit u0) ;; Simplified - would calculate based on programs
      (total-due (+ base-charge usage-charge))
    )
    (asserts! (is-eq tx-sender (var-get district-manager)) ERR-NOT-AUTHORIZED)
    
    (map-set water-bills
      { farmer: farmer, season: season }
      {
        base-charge: base-charge,
        usage-charge: usage-charge,
        conservation-credit: conservation-credit,
        total-due: total-due,
        paid: false
      }
    )
    
    (ok total-due)
  )
)

(define-public (pay-water-bill)
  (let
    (
      (season (var-get current-season))
      (bill (unwrap! (map-get? water-bills { farmer: tx-sender, season: season }) ERR-NOT-FOUND))
      (amount-due (get total-due bill))
    )
    (asserts! (not (get paid bill)) ERR-INVALID-INPUT)
    (asserts! (>= (stx-get-balance tx-sender) amount-due) ERR-INSUFFICIENT-ALLOCATION)
    
    ;; Transfer payment
    (try! (stx-transfer? amount-due tx-sender (var-get district-manager)))
    
    ;; Mark as paid
    (map-set water-bills
      { farmer: tx-sender, season: season }
      (merge bill { paid: true })
    )
    
    (ok amount-due)
  )
)

(define-public (set-water-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender (var-get district-manager)) ERR-NOT-AUTHORIZED)
    (var-set water-rate new-rate)
    (ok true)
  )
)

(define-public (update-season (new-season uint))
  (begin
    (asserts! (is-eq tx-sender (var-get district-manager)) ERR-NOT-AUTHORIZED)
    (var-set current-season new-season)
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-water-allocation (farmer principal))
  (map-get? water-allocations { farmer: farmer, season: (var-get current-season) })
)

(define-read-only (get-usage-record (farmer principal) (date uint))
  (map-get? usage-records { farmer: farmer, date: date })
)

(define-read-only (get-conservation-program (program-id uint))
  (map-get? conservation-programs { program-id: program-id })
)

(define-read-only (get-farmer-enrollment (farmer principal) (program-id uint))
  (map-get? farmer-enrollments { farmer: farmer, program-id: program-id })
)

(define-read-only (get-water-bill (farmer principal))
  (map-get? water-bills { farmer: farmer, season: (var-get current-season) })
)

(define-read-only (get-current-season)
  (var-get current-season)
)

(define-read-only (get-water-rate)
  (var-get water-rate)
)

(define-read-only (get-total-supply)
  (var-get total-water-supply)
)
