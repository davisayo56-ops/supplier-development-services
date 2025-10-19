(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u101))
(define-constant ERR_VENDOR_NOT_FOUND (err u102))
(define-constant ERR_INVALID_SCORE (err u103))
(define-constant ERR_ASSESSMENT_EXISTS (err u104))

(define-data-var next-vendor-id uint u1)
(define-data-var next-assessment-id uint u1)

(define-map vendors
  { vendor-id: uint }
  {
    name: (string-ascii 100),
    consultant: principal,
    registration-date: uint,
    overall-score: uint,
    status: (string-ascii 20),
    last-assessment: uint
  }
)

(define-map capability-assessments
  { assessment-id: uint }
  {
    vendor-id: uint,
    assessor: principal,
    quality-score: uint,
    delivery-score: uint,
    cost-score: uint,
    compliance-score: uint,
    assessment-date: uint,
    notes: (string-ascii 300)
  }
)

(define-map improvement-plans
  { vendor-id: uint }
  {
    plan-date: uint,
    target-score: uint,
    action-items: (string-ascii 500),
    deadline: uint,
    completed: bool
  }
)

(define-public (register-vendor (name (string-ascii 100)))
  (let
    (
      (vendor-id (var-get next-vendor-id))
    )
    (map-set vendors
      { vendor-id: vendor-id }
      {
        name: name,
        consultant: tx-sender,
        registration-date: burn-block-height,
        overall-score: u0,
        status: "active",
        last-assessment: u0
      }
    )
    (var-set next-vendor-id (+ vendor-id u1))
    (ok vendor-id)
  )
)

(define-public (conduct-assessment (vendor-id uint) (quality-score uint) (delivery-score uint) (cost-score uint) (compliance-score uint) (notes (string-ascii 300)))
  (let
    (
      (vendor-data (unwrap! (map-get? vendors { vendor-id: vendor-id }) ERR_VENDOR_NOT_FOUND))
      (assessment-id (var-get next-assessment-id))
      (overall-score (/ (+ quality-score delivery-score cost-score compliance-score) u4))
    )
    (asserts! (is-eq (get consultant vendor-data) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (and (>= quality-score u1) (<= quality-score u100)) ERR_INVALID_SCORE)
    (asserts! (and (>= delivery-score u1) (<= delivery-score u100)) ERR_INVALID_SCORE)
    (asserts! (and (>= cost-score u1) (<= cost-score u100)) ERR_INVALID_SCORE)
    (asserts! (and (>= compliance-score u1) (<= compliance-score u100)) ERR_INVALID_SCORE)
    
    (map-set capability-assessments
      { assessment-id: assessment-id }
      {
        vendor-id: vendor-id,
        assessor: tx-sender,
        quality-score: quality-score,
        delivery-score: delivery-score,
        cost-score: cost-score,
        compliance-score: compliance-score,
        assessment-date: burn-block-height,
        notes: notes
      }
    )
    
    (map-set vendors
      { vendor-id: vendor-id }
      (merge vendor-data {
        overall-score: overall-score,
        last-assessment: burn-block-height
      })
    )
    
    (var-set next-assessment-id (+ assessment-id u1))
    (ok assessment-id)
  )
)

(define-public (create-improvement-plan (vendor-id uint) (target-score uint) (action-items (string-ascii 500)) (deadline uint))
  (let
    (
      (vendor-data (unwrap! (map-get? vendors { vendor-id: vendor-id }) ERR_VENDOR_NOT_FOUND))
    )
    (asserts! (is-eq (get consultant vendor-data) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (and (>= target-score u1) (<= target-score u100)) ERR_INVALID_SCORE)
    
    (map-set improvement-plans
      { vendor-id: vendor-id }
      {
        plan-date: burn-block-height,
        target-score: target-score,
        action-items: action-items,
        deadline: deadline,
        completed: false
      }
    )
    (ok true)
  )
)

(define-public (mark-plan-completed (vendor-id uint))
  (let
    (
      (vendor-data (unwrap! (map-get? vendors { vendor-id: vendor-id }) ERR_VENDOR_NOT_FOUND))
      (plan-data (unwrap! (map-get? improvement-plans { vendor-id: vendor-id }) ERR_VENDOR_NOT_FOUND))
    )
    (asserts! (is-eq (get consultant vendor-data) tx-sender) ERR_UNAUTHORIZED)
    
    (map-set improvement-plans
      { vendor-id: vendor-id }
      (merge plan-data { completed: true })
    )
    (ok true)
  )
)

(define-public (update-vendor-status (vendor-id uint) (new-status (string-ascii 20)))
  (let
    (
      (vendor-data (unwrap! (map-get? vendors { vendor-id: vendor-id }) ERR_VENDOR_NOT_FOUND))
    )
    (asserts! (is-eq (get consultant vendor-data) tx-sender) ERR_UNAUTHORIZED)
    
    (map-set vendors
      { vendor-id: vendor-id }
      (merge vendor-data { status: new-status })
    )
    (ok true)
  )
)

(define-read-only (get-vendor (vendor-id uint))
  (map-get? vendors { vendor-id: vendor-id })
)

(define-read-only (get-assessment (assessment-id uint))
  (map-get? capability-assessments { assessment-id: assessment-id })
)

(define-read-only (get-improvement-plan (vendor-id uint))
  (map-get? improvement-plans { vendor-id: vendor-id })
)

(define-read-only (get-next-vendor-id)
  (var-get next-vendor-id)
)

