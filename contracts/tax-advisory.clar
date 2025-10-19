(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u101))
(define-constant ERR_PROPERTY_NOT_FOUND (err u102))
(define-constant ERR_APPEAL_EXISTS (err u103))
(define-constant ERR_INVALID_STATUS (err u104))

(define-data-var next-property-id uint u1)
(define-data-var next-appeal-id uint u1)

(define-map properties
  { property-id: uint }
  {
    owner: principal,
    address: (string-ascii 200),
    current-assessment: uint,
    market-value: uint,
    consultant: principal,
    status: (string-ascii 20),
    registration-date: uint
  }
)

(define-map tax-appeals
  { appeal-id: uint }
  {
    property-id: uint,
    consultant: principal,
    original-assessment: uint,
    disputed-assessment: uint,
    grounds: (string-ascii 400),
    filing-date: uint,
    status: (string-ascii 20),
    hearing-date: uint
  }
)

(define-map savings-tracking
  { property-id: uint }
  {
    original-tax: uint,
    reduced-tax: uint,
    annual-savings: uint,
    consultant-fee: uint,
    completion-date: uint
  }
)

(define-public (register-property (address (string-ascii 200)) (current-assessment uint) (market-value uint))
  (let
    (
      (property-id (var-get next-property-id))
    )
    (map-set properties
      { property-id: property-id }
      {
        owner: tx-sender,
        address: address,
        current-assessment: current-assessment,
        market-value: market-value,
        consultant: tx-sender,
        status: "active",
        registration-date: burn-block-height
      }
    )
    (var-set next-property-id (+ property-id u1))
    (ok property-id)
  )
)

(define-public (file-appeal (property-id uint) (disputed-assessment uint) (grounds (string-ascii 400)))
  (let
    (
      (property-data (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
      (appeal-id (var-get next-appeal-id))
    )
    (asserts! (or (is-eq (get owner property-data) tx-sender) (is-eq (get consultant property-data) tx-sender)) ERR_UNAUTHORIZED)
    
    (map-set tax-appeals
      { appeal-id: appeal-id }
      {
        property-id: property-id,
        consultant: tx-sender,
        original-assessment: (get current-assessment property-data),
        disputed-assessment: disputed-assessment,
        grounds: grounds,
        filing-date: burn-block-height,
        status: "filed",
        hearing-date: u0
      }
    )
    
    (var-set next-appeal-id (+ appeal-id u1))
    (ok appeal-id)
  )
)

(define-public (schedule-hearing (appeal-id uint) (hearing-date uint))
  (let
    (
      (appeal-data (unwrap! (map-get? tax-appeals { appeal-id: appeal-id }) ERR_APPEAL_EXISTS))
    )
    (asserts! (is-eq (get consultant appeal-data) tx-sender) ERR_UNAUTHORIZED)
    
    (map-set tax-appeals
      { appeal-id: appeal-id }
      (merge appeal-data {
        hearing-date: hearing-date,
        status: "scheduled"
      })
    )
    (ok true)
  )
)

(define-public (complete-appeal (appeal-id uint) (final-assessment uint))
  (let
    (
      (appeal-data (unwrap! (map-get? tax-appeals { appeal-id: appeal-id }) ERR_APPEAL_EXISTS))
      (property-data (unwrap! (map-get? properties { property-id: (get property-id appeal-data) }) ERR_PROPERTY_NOT_FOUND))
    )
    (asserts! (is-eq (get consultant appeal-data) tx-sender) ERR_UNAUTHORIZED)
    
    (map-set tax-appeals
      { appeal-id: appeal-id }
      (merge appeal-data { status: "completed" })
    )
    
    (map-set properties
      { property-id: (get property-id appeal-data) }
      (merge property-data { current-assessment: final-assessment })
    )
    
    (ok true)
  )
)

(define-public (record-savings (property-id uint) (original-tax uint) (reduced-tax uint) (consultant-fee uint))
  (let
    (
      (property-data (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
      (annual-savings (- original-tax reduced-tax))
    )
    (asserts! (or (is-eq (get owner property-data) tx-sender) (is-eq (get consultant property-data) tx-sender)) ERR_UNAUTHORIZED)
    
    (map-set savings-tracking
      { property-id: property-id }
      {
        original-tax: original-tax,
        reduced-tax: reduced-tax,
        annual-savings: annual-savings,
        consultant-fee: consultant-fee,
        completion-date: burn-block-height
      }
    )
    (ok annual-savings)
  )
)

(define-public (update-property-status (property-id uint) (new-status (string-ascii 20)))
  (let
    (
      (property-data (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
    )
    (asserts! (or (is-eq (get owner property-data) tx-sender) (is-eq (get consultant property-data) tx-sender)) ERR_UNAUTHORIZED)
    
    (map-set properties
      { property-id: property-id }
      (merge property-data { status: new-status })
    )
    (ok true)
  )
)

(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-appeal (appeal-id uint))
  (map-get? tax-appeals { appeal-id: appeal-id })
)

(define-read-only (get-savings (property-id uint))
  (map-get? savings-tracking { property-id: property-id })
)

(define-read-only (get-next-property-id)
  (var-get next-property-id)
)

