;; Medical Equipment Rental Smart Contract
;; Manages durable medical equipment rentals with prescription verification,
;; delivery scheduling, maintenance tracking, and insurance billing

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u101))
(define-constant ERR_EQUIPMENT_NOT_FOUND (err u102))
(define-constant ERR_EQUIPMENT_NOT_AVAILABLE (err u103))
(define-constant ERR_INVALID_PRESCRIPTION (err u104))
(define-constant ERR_RENTAL_NOT_FOUND (err u105))
(define-constant ERR_INVALID_DELIVERY_DATE (err u106))
(define-constant ERR_MAINTENANCE_OVERDUE (err u107))

;; data maps and vars
(define-map equipment
  { equipment-id: uint }
  {
    name: (string-ascii 64),
    category: (string-ascii 32),
    daily-rate: uint,
    available: bool,
    last-maintenance: uint,
    maintenance-interval: uint
  }
)

(define-map prescriptions
  { prescription-id: uint }
  {
    patient: principal,
    doctor: principal,
    equipment-type: (string-ascii 32),
    duration-days: uint,
    issued-at: uint,
    verified: bool
  }
)

(define-map rentals
  { rental-id: uint }
  {
    patient: principal,
    equipment-id: uint,
    prescription-id: uint,
    start-date: uint,
    end-date: uint,
    delivery-date: uint,
    daily-rate: uint,
    total-cost: uint,
    insurance-claim-id: (optional uint),
    status: (string-ascii 20)
  }
)

(define-map insurance-claims
  { claim-id: uint }
  {
    rental-id: uint,
    insurance-provider: principal,
    amount: uint,
    status: (string-ascii 20),
    submitted-at: uint
  }
)

(define-data-var next-equipment-id uint u1)
(define-data-var next-prescription-id uint u1)
(define-data-var next-rental-id uint u1)
(define-data-var next-claim-id uint u1)

;; private functions
(define-private (is-maintenance-due (equipment-id uint))
  (match (map-get? equipment { equipment-id: equipment-id })
    equipment-data
    (> (- burn-block-height (get last-maintenance equipment-data))
       (get maintenance-interval equipment-data))
    false
  )
)

(define-private (calculate-total-cost (daily-rate uint) (days uint))
  (* daily-rate days)
)

;; public functions

;; Equipment management
(define-public (register-equipment (name (string-ascii 64)) 
                                  (category (string-ascii 32))
                                  (daily-rate uint)
                                  (maintenance-interval uint))
  (let ((equipment-id (var-get next-equipment-id)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set equipment
      { equipment-id: equipment-id }
      {
        name: name,
        category: category,
        daily-rate: daily-rate,
        available: true,
        last-maintenance: burn-block-height,
        maintenance-interval: maintenance-interval
      }
    )
    (var-set next-equipment-id (+ equipment-id u1))
    (ok equipment-id)
  )
)

(define-public (update-equipment-maintenance (equipment-id uint))
  (let ((equipment-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) ERR_EQUIPMENT_NOT_FOUND)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set equipment
      { equipment-id: equipment-id }
      (merge equipment-data { last-maintenance: burn-block-height })
    )
    (ok true)
  )
)

;; Prescription verification
(define-public (submit-prescription (patient principal)
                                   (equipment-type (string-ascii 32))
                                   (duration-days uint))
  (let ((prescription-id (var-get next-prescription-id)))
    (map-set prescriptions
      { prescription-id: prescription-id }
      {
        patient: patient,
        doctor: tx-sender,
        equipment-type: equipment-type,
        duration-days: duration-days,
        issued-at: burn-block-height,
        verified: false
      }
    )
    (var-set next-prescription-id (+ prescription-id u1))
    (ok prescription-id)
  )
)

(define-public (verify-prescription (prescription-id uint))
  (let ((prescription-data (unwrap! (map-get? prescriptions { prescription-id: prescription-id }) ERR_INVALID_PRESCRIPTION)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set prescriptions
      { prescription-id: prescription-id }
      (merge prescription-data { verified: true })
    )
    (ok true)
  )
)

;; Rental management
(define-public (create-rental (equipment-id uint)
                             (prescription-id uint)
                             (delivery-date uint))
  (let (
    (rental-id (var-get next-rental-id))
    (equipment-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) ERR_EQUIPMENT_NOT_FOUND))
    (prescription-data (unwrap! (map-get? prescriptions { prescription-id: prescription-id }) ERR_INVALID_PRESCRIPTION))
    (duration (get duration-days prescription-data))
    (daily-rate (get daily-rate equipment-data))
    (total-cost (calculate-total-cost daily-rate duration))
  )
    (asserts! (get available equipment-data) ERR_EQUIPMENT_NOT_AVAILABLE)
    (asserts! (get verified prescription-data) ERR_INVALID_PRESCRIPTION)
    (asserts! (is-eq (get patient prescription-data) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (>= delivery-date burn-block-height) ERR_INVALID_DELIVERY_DATE)
    (asserts! (not (is-maintenance-due equipment-id)) ERR_MAINTENANCE_OVERDUE)
    
    ;; Update equipment availability
    (map-set equipment
      { equipment-id: equipment-id }
      (merge equipment-data { available: false })
    )
    
    ;; Create rental record
    (map-set rentals
      { rental-id: rental-id }
      {
        patient: tx-sender,
        equipment-id: equipment-id,
        prescription-id: prescription-id,
        start-date: delivery-date,
        end-date: (+ delivery-date duration),
        delivery-date: delivery-date,
        daily-rate: daily-rate,
        total-cost: total-cost,
        insurance-claim-id: none,
        status: "active"
      }
    )
    
    (var-set next-rental-id (+ rental-id u1))
    (ok rental-id)
  )
)

(define-public (return-equipment (rental-id uint))
  (let (
    (rental-data (unwrap! (map-get? rentals { rental-id: rental-id }) ERR_RENTAL_NOT_FOUND))
    (equipment-id (get equipment-id rental-data))
    (equipment-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) ERR_EQUIPMENT_NOT_FOUND))
  )
    (asserts! (is-eq (get patient rental-data) tx-sender) ERR_NOT_AUTHORIZED)
    
    ;; Update rental status
    (map-set rentals
      { rental-id: rental-id }
      (merge rental-data { status: "returned" })
    )
    
    ;; Make equipment available again
    (map-set equipment
      { equipment-id: equipment-id }
      (merge equipment-data { available: true })
    )
    
    (ok true)
  )
)

;; Insurance billing
(define-public (submit-insurance-claim (rental-id uint)
                                      (insurance-provider principal)
                                      (amount uint))
  (let (
    (claim-id (var-get next-claim-id))
    (rental-data (unwrap! (map-get? rentals { rental-id: rental-id }) ERR_RENTAL_NOT_FOUND))
  )
    (asserts! (is-eq (get patient rental-data) tx-sender) ERR_NOT_AUTHORIZED)
    
    (map-set insurance-claims
      { claim-id: claim-id }
      {
        rental-id: rental-id,
        insurance-provider: insurance-provider,
        amount: amount,
        status: "pending",
        submitted-at: burn-block-height
      }
    )
    
    ;; Update rental with claim reference
    (map-set rentals
      { rental-id: rental-id }
      (merge rental-data { insurance-claim-id: (some claim-id) })
    )
    
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

;; read only functions
(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment { equipment-id: equipment-id })
)

(define-read-only (get-prescription (prescription-id uint))
  (map-get? prescriptions { prescription-id: prescription-id })
)

(define-read-only (get-rental (rental-id uint))
  (map-get? rentals { rental-id: rental-id })
)

(define-read-only (get-insurance-claim (claim-id uint))
  (map-get? insurance-claims { claim-id: claim-id })
)

(define-read-only (check-maintenance-status (equipment-id uint))
  (ok (is-maintenance-due equipment-id))
)

