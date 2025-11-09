;; title: ethical-production-tracker
;; version: 1.0.0
;; summary: Verifies fair labor practices and ethical production standards

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_NOT_CERTIFIED (err u102))

(define-constant CERT_TYPE_FAIR_LABOR u1)
(define-constant CERT_TYPE_ORGANIC u2)
(define-constant CERT_TYPE_SUSTAINABLE u3)
(define-constant CERT_TYPE_ETHICAL_SOURCING u4)

(define-data-var total-producers uint u0)
(define-data-var total-products uint u0)
(define-data-var total-certifications uint u0)
(define-data-var total-payments uint u0)

(define-map producers
  principal
  {
    name: (string-ascii 100),
    location: (string-ascii 100),
    product-type: (string-ascii 50),
    registered-at: uint,
    workers-count: uint,
    certifications: uint,
    total-earnings: uint,
    verified: bool
  }
)

(define-map products
  uint
  {
    product-id: uint,
    producer: principal,
    product-name: (string-ascii 100),
    batch-number: (string-ascii 50),
    production-date: uint,
    certified: bool,
    audit-hash: (buff 32),
    fair-trade-premium: uint
  }
)

(define-map certifications
  uint
  {
    certification-id: uint,
    producer: principal,
    cert-type: uint,
    issued-by: principal,
    issued-at: uint,
    expires-at: uint,
    audit-report-hash: (buff 32),
    valid: bool
  }
)

(define-map fair-trade-payments
  uint
  {
    payment-id: uint,
    producer: principal,
    buyer: principal,
    product-id: uint,
    amount: uint,
    premium: uint,
    paid-at: uint
  }
)

(define-map auditors
  principal
  {
    name: (string-ascii 100),
    registered-at: uint,
    audits-completed: uint,
    active: bool
  }
)

(define-map social-impact
  principal
  {
    producer: principal,
    workers-benefited: uint,
    community-projects: uint,
    environmental-score: uint,
    updated-at: uint
  }
)

(define-public (register-producer
    (name (string-ascii 100))
    (location (string-ascii 100))
    (product-type (string-ascii 50))
    (workers-count uint)
  )
  (let ((producer tx-sender))
    (map-set producers producer {
      name: name,
      location: location,
      product-type: product-type,
      registered-at: burn-block-height,
      workers-count: workers-count,
      certifications: u0,
      total-earnings: u0,
      verified: false
    })
    (var-set total-producers (+ (var-get total-producers) u1))
    (ok true)
  )
)

(define-public (register-auditor (name (string-ascii 100)))
  (let ((auditor tx-sender))
    (map-set auditors auditor {
      name: name,
      registered-at: burn-block-height,
      audits-completed: u0,
      active: true
    })
    (ok true)
  )
)

(define-public (issue-certification
    (producer principal)
    (cert-type uint)
    (duration uint)
    (audit-report-hash (buff 32))
  )
  (let
    ((auditor tx-sender)
     (auditor-data (unwrap! (map-get? auditors auditor) ERR_UNAUTHORIZED))
     (producer-data (unwrap! (map-get? producers producer) ERR_NOT_FOUND))
     (cert-id (+ (var-get total-certifications) u1))
     (expires-at (+ burn-block-height duration)))
    
    (asserts! (get active auditor-data) ERR_UNAUTHORIZED)
    
    (map-set certifications cert-id {
      certification-id: cert-id,
      producer: producer,
      cert-type: cert-type,
      issued-by: auditor,
      issued-at: burn-block-height,
      expires-at: expires-at,
      audit-report-hash: audit-report-hash,
      valid: true
    })
    
    (map-set producers producer
      (merge producer-data {
        certifications: (+ (get certifications producer-data) u1),
        verified: true
      }))
    
    (map-set auditors auditor
      (merge auditor-data {
        audits-completed: (+ (get audits-completed auditor-data) u1)
      }))
    
    (var-set total-certifications cert-id)
    (ok cert-id)
  )
)

(define-public (register-product
    (product-name (string-ascii 100))
    (batch-number (string-ascii 50))
    (audit-hash (buff 32))
    (fair-trade-premium uint)
  )
  (let
    ((producer tx-sender)
     (producer-data (unwrap! (map-get? producers producer) ERR_UNAUTHORIZED))
     (product-id (+ (var-get total-products) u1)))
    
    (asserts! (get verified producer-data) ERR_NOT_CERTIFIED)
    
    (map-set products product-id {
      product-id: product-id,
      producer: producer,
      product-name: product-name,
      batch-number: batch-number,
      production-date: burn-block-height,
      certified: true,
      audit-hash: audit-hash,
      fair-trade-premium: fair-trade-premium
    })
    
    (var-set total-products product-id)
    (ok product-id)
  )
)

(define-public (process-payment
    (product-id uint)
    (amount uint)
    (premium uint)
  )
  (let
    ((buyer tx-sender)
     (product (unwrap! (map-get? products product-id) ERR_NOT_FOUND))
     (producer (get producer product))
     (producer-data (unwrap! (map-get? producers producer) ERR_NOT_FOUND))
     (payment-id (+ (var-get total-payments) u1)))
    
    (asserts! (get certified product) ERR_NOT_CERTIFIED)
    
    (map-set fair-trade-payments payment-id {
      payment-id: payment-id,
      producer: producer,
      buyer: buyer,
      product-id: product-id,
      amount: amount,
      premium: premium,
      paid-at: burn-block-height
    })
    
    (map-set producers producer
      (merge producer-data {
        total-earnings: (+ (get total-earnings producer-data) amount)
      }))
    
    (var-set total-payments payment-id)
    (ok payment-id)
  )
)

(define-public (update-social-impact
    (workers-benefited uint)
    (community-projects uint)
    (environmental-score uint)
  )
  (let ((producer tx-sender))
    (map-set social-impact producer {
      producer: producer,
      workers-benefited: workers-benefited,
      community-projects: community-projects,
      environmental-score: environmental-score,
      updated-at: burn-block-height
    })
    (ok true)
  )
)

(define-read-only (get-producer (producer principal))
  (ok (map-get? producers producer))
)

(define-read-only (get-product (product-id uint))
  (ok (map-get? products product-id))
)

(define-read-only (get-certification (cert-id uint))
  (ok (map-get? certifications cert-id))
)

(define-read-only (get-payment (payment-id uint))
  (ok (map-get? fair-trade-payments payment-id))
)

(define-read-only (get-social-impact (producer principal))
  (ok (map-get? social-impact producer))
)

(define-read-only (get-statistics)
  (ok {
    total-producers: (var-get total-producers),
    total-products: (var-get total-products),
    total-certifications: (var-get total-certifications),
    total-payments: (var-get total-payments)
  })
)
