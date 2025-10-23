;; Senior Services Coordinator Smart Contract
;; Coordinates elderly services with program eligibility and healthcare integration

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-enrolled (err u103))
(define-constant err-not-eligible (err u104))
(define-constant err-invalid-status (err u105))
(define-constant err-program-full (err u106))

;; Enrollment statuses
(define-constant status-active u1)
(define-constant status-inactive u2)
(define-constant status-pending u3)
(define-constant status-expired u4)

;; Service types
(define-constant service-meals u1)
(define-constant service-healthcare u2)
(define-constant service-social u3)
(define-constant service-transport u4)

;; Data Variables
(define-data-var senior-counter uint u0)
(define-data-var program-counter uint u0)
(define-data-var delivery-counter uint u0)
(define-data-var total-enrollments uint u0)
(define-data-var total-deliveries uint u0)

;; Data Maps
(define-map seniors
  { senior-id: uint }
  {
    name: (string-ascii 100),
    age: uint,
    address: (string-ascii 150),
    emergency-contact: (string-ascii 100),
    case-manager: principal,
    enrollment-date: uint,
    eligibility-expires: uint,
    status: uint,
    dietary-restrictions: (string-utf8 200),
    medical-notes: (string-utf8 300)
  }
)

(define-map programs
  { program-id: uint }
  {
    program-name: (string-ascii 100),
    service-type: uint,
    capacity: uint,
    enrolled-count: uint,
    active: bool,
    coordinator: principal,
    description: (string-utf8 300)
  }
)

(define-map enrollments
  { senior-id: uint, program-id: uint }
  {
    enrolled-at: uint,
    status: uint,
    attendance-count: uint,
    last-service: uint
  }
)

(define-map meal-deliveries
  { delivery-id: uint }
  {
    senior-id: uint,
    delivery-date: uint,
    meal-type: (string-ascii 30),
    delivered: bool,
    confirmed-by: (optional principal),
    notes: (string-utf8 200)
  }
)

(define-map healthcare-appointments
  { appointment-id: uint }
  {
    senior-id: uint,
    appointment-date: uint,
    provider: (string-ascii 100),
    service-type: (string-ascii 50),
    completed: bool,
    notes: (string-utf8 200)
  }
)

(define-map authorized-case-managers principal bool)

(define-map senior-stats
  { senior-id: uint }
  { total-services: uint, last-contact: uint, wellness-score: uint }
)

(define-map program-stats
  { program-id: uint }
  { total-enrolled: uint, completion-rate: uint }
)

;; Authorization Functions
(define-public (add-case-manager (manager principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set authorized-case-managers manager true))
  )
)

(define-public (remove-case-manager (manager principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-delete authorized-case-managers manager))
  )
)

(define-read-only (is-case-manager (manager principal))
  (default-to false (map-get? authorized-case-managers manager))
)

;; Senior Management Functions
(define-public (register-senior
  (name (string-ascii 100))
  (age uint)
  (address (string-ascii 150))
  (emergency-contact (string-ascii 100))
  (dietary-restrictions (string-utf8 200))
  (medical-notes (string-utf8 300)))
  (let
    (
      (senior-id (+ (var-get senior-counter) u1))
      (eligibility-period u52560)
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-case-manager tx-sender)) err-unauthorized)
    
    (map-set seniors
      { senior-id: senior-id }
      {
        name: name,
        age: age,
        address: address,
        emergency-contact: emergency-contact,
        case-manager: tx-sender,
        enrollment-date: stacks-block-height,
        eligibility-expires: (+ stacks-block-height eligibility-period),
        status: status-active,
        dietary-restrictions: dietary-restrictions,
        medical-notes: medical-notes
      }
    )
    
    (map-set senior-stats
      { senior-id: senior-id }
      { total-services: u0, last-contact: stacks-block-height, wellness-score: u100 }
    )
    
    (var-set senior-counter senior-id)
    (ok senior-id)
  )
)

(define-public (update-senior-status (senior-id uint) (new-status uint))
  (let
    (
      (senior (unwrap! (map-get? seniors { senior-id: senior-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-case-manager tx-sender)) err-unauthorized)
    
    (map-set seniors
      { senior-id: senior-id }
      (merge senior { status: new-status })
    )
    
    (ok true)
  )
)

;; Program Management Functions
(define-public (create-program
  (program-name (string-ascii 100))
  (service-type uint)
  (capacity uint)
  (description (string-utf8 300)))
  (let
    (
      (program-id (+ (var-get program-counter) u1))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-case-manager tx-sender)) err-unauthorized)
    
    (map-set programs
      { program-id: program-id }
      {
        program-name: program-name,
        service-type: service-type,
        capacity: capacity,
        enrolled-count: u0,
        active: true,
        coordinator: tx-sender,
        description: description
      }
    )
    
    (map-set program-stats
      { program-id: program-id }
      { total-enrolled: u0, completion-rate: u0 }
    )
    
    (var-set program-counter program-id)
    (ok program-id)
  )
)

(define-public (enroll-in-program (senior-id uint) (program-id uint))
  (let
    (
      (senior (unwrap! (map-get? seniors { senior-id: senior-id }) err-not-found))
      (program (unwrap! (map-get? programs { program-id: program-id }) err-not-found))
      (stats (default-to
        { total-services: u0, last-contact: u0, wellness-score: u0 }
        (map-get? senior-stats { senior-id: senior-id })))
      (prog-stats (default-to
        { total-enrolled: u0, completion-rate: u0 }
        (map-get? program-stats { program-id: program-id })))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-case-manager tx-sender)) err-unauthorized)
    (asserts! (is-eq (get status senior) status-active) err-not-eligible)
    (asserts! (get active program) err-invalid-status)
    (asserts! (< (get enrolled-count program) (get capacity program)) err-program-full)
    
    (map-set enrollments
      { senior-id: senior-id, program-id: program-id }
      {
        enrolled-at: stacks-block-height,
        status: status-active,
        attendance-count: u0,
        last-service: stacks-block-height
      }
    )
    
    (map-set programs
      { program-id: program-id }
      (merge program { enrolled-count: (+ (get enrolled-count program) u1) })
    )
    
    (map-set senior-stats
      { senior-id: senior-id }
      (merge stats { total-services: (+ (get total-services stats) u1) })
    )
    
    (map-set program-stats
      { program-id: program-id }
      (merge prog-stats { total-enrolled: (+ (get total-enrolled prog-stats) u1) })
    )
    
    (var-set total-enrollments (+ (var-get total-enrollments) u1))
    (ok true)
  )
)

;; Meal Delivery Functions
(define-public (schedule-meal-delivery
  (senior-id uint)
  (delivery-date uint)
  (meal-type (string-ascii 30)))
  (let
    (
      (senior (unwrap! (map-get? seniors { senior-id: senior-id }) err-not-found))
      (delivery-id (+ (var-get delivery-counter) u1))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-case-manager tx-sender)) err-unauthorized)
    (asserts! (is-eq (get status senior) status-active) err-not-eligible)
    
    (map-set meal-deliveries
      { delivery-id: delivery-id }
      {
        senior-id: senior-id,
        delivery-date: delivery-date,
        meal-type: meal-type,
        delivered: false,
        confirmed-by: none,
        notes: u""
      }
    )
    
    (var-set delivery-counter delivery-id)
    (ok delivery-id)
  )
)

(define-public (confirm-meal-delivery (delivery-id uint) (notes (string-utf8 200)))
  (let
    (
      (delivery (unwrap! (map-get? meal-deliveries { delivery-id: delivery-id }) err-not-found))
      (stats (default-to
        { total-services: u0, last-contact: u0, wellness-score: u0 }
        (map-get? senior-stats { senior-id: (get senior-id delivery) })))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-case-manager tx-sender)) err-unauthorized)
    
    (map-set meal-deliveries
      { delivery-id: delivery-id }
      (merge delivery {
        delivered: true,
        confirmed-by: (some tx-sender),
        notes: notes
      })
    )
    
    (map-set senior-stats
      { senior-id: (get senior-id delivery) }
      (merge stats { last-contact: stacks-block-height })
    )
    
    (var-set total-deliveries (+ (var-get total-deliveries) u1))
    (ok true)
  )
)

;; Healthcare Functions
(define-public (schedule-healthcare-appointment
  (senior-id uint)
  (appointment-date uint)
  (provider (string-ascii 100))
  (service-type (string-ascii 50)))
  (let
    (
      (senior (unwrap! (map-get? seniors { senior-id: senior-id }) err-not-found))
      (appointment-id (+ (var-get senior-counter) u1))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-case-manager tx-sender)) err-unauthorized)
    (asserts! (is-eq (get status senior) status-active) err-not-eligible)
    
    (map-set healthcare-appointments
      { appointment-id: appointment-id }
      {
        senior-id: senior-id,
        appointment-date: appointment-date,
        provider: provider,
        service-type: service-type,
        completed: false,
        notes: u""
      }
    )
    
    (ok appointment-id)
  )
)

(define-public (complete-appointment (appointment-id uint) (notes (string-utf8 200)))
  (let
    (
      (appointment (unwrap! (map-get? healthcare-appointments { appointment-id: appointment-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-case-manager tx-sender)) err-unauthorized)
    
    (map-set healthcare-appointments
      { appointment-id: appointment-id }
      (merge appointment {
        completed: true,
        notes: notes
      })
    )
    
    (ok true)
  )
)

;; Read-Only Functions
(define-read-only (get-senior (senior-id uint))
  (map-get? seniors { senior-id: senior-id })
)

(define-read-only (get-program (program-id uint))
  (map-get? programs { program-id: program-id })
)

(define-read-only (get-enrollment (senior-id uint) (program-id uint))
  (map-get? enrollments { senior-id: senior-id, program-id: program-id })
)

(define-read-only (get-meal-delivery (delivery-id uint))
  (map-get? meal-deliveries { delivery-id: delivery-id })
)

(define-read-only (get-appointment (appointment-id uint))
  (map-get? healthcare-appointments { appointment-id: appointment-id })
)

(define-read-only (get-senior-stats (senior-id uint))
  (map-get? senior-stats { senior-id: senior-id })
)

(define-read-only (get-program-stats (program-id uint))
  (map-get? program-stats { program-id: program-id })
)

(define-read-only (get-total-enrollments)
  (ok (var-get total-enrollments))
)

(define-read-only (get-total-deliveries)
  (ok (var-get total-deliveries))
)

(define-read-only (is-senior-eligible (senior-id uint))
  (match (map-get? seniors { senior-id: senior-id })
    senior (ok (and
      (is-eq (get status senior) status-active)
      (>= (get eligibility-expires senior) stacks-block-height)
    ))
    err-not-found
  )
)

;; Initialize contract owner as authorized case manager
(map-set authorized-case-managers contract-owner true)
