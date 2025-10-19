;; Farm Registry Contract
;; Registers farms and tracks agricultural practices
;; Provides farm verification and sustainable practice monitoring

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-FARM-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-REGISTERED (err u102))
(define-constant ERR-INVALID-DATA (err u103))
(define-constant ERR-CERTIFICATION-EXPIRED (err u104))

;; Data Variables
(define-data-var next-farm-id uint u1)
(define-data-var next-product-id uint u1)
(define-data-var verification-validity-period uint u8640) ;; ~60 days

;; Data Maps
(define-map farms
  { farm-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 200),
    size-acres: uint,
    farm-type: (string-ascii 50),
    registration-date: uint,
    verified: bool,
    certification-status: (string-ascii 50),
    practices: (list 20 (string-ascii 50)),
    contact-info: (string-ascii 200)
  }
)

(define-map products
  { product-id: uint }
  {
    farm-id: uint,
    product-name: (string-ascii 100),
    variety: (string-ascii 50),
    planting-date: uint,
    harvest-date: (optional uint),
    quantity: uint,
    unit: (string-ascii 20),
    organic-status: bool,
    fair-trade-status: bool,
    quality-grade: (string-ascii 10),
    batch-number: (string-ascii 50)
  }
)

(define-map supply-chain-tracking
  { product-id: uint, step-id: uint }
  {
    step-type: (string-ascii 30),
    location: (string-ascii 100),
    timestamp: uint,
    operator: principal,
    conditions: (string-ascii 200),
    temperature: (optional int),
    humidity: (optional uint),
    quality-check: bool
  }
)

(define-map certifications
  { farm-id: uint, cert-type: (string-ascii 30) }
  {
    certifying-body: (string-ascii 100),
    issue-date: uint,
    expiry-date: uint,
    certificate-number: (string-ascii 50),
    status: (string-ascii 20),
    verification-hash: (buff 32)
  }
)

(define-map quality-metrics
  { product-id: uint }
  {
    pesticide-free: bool,
    chemical-free: bool,
    soil-health-score: uint,
    water-usage: uint,
    carbon-footprint: uint,
    sustainability-score: uint,
    traceability-score: uint
  }
)

;; Authorization Functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (is-farm-owner (farm-id uint))
  (match (map-get? farms {farm-id: farm-id})
    farm (is-eq tx-sender (get owner farm))
    false
  )
)

;; Farm Registration Functions
(define-public (register-farm
  (name (string-ascii 100))
  (location (string-ascii 200))
  (size-acres uint)
  (farm-type (string-ascii 50))
  (practices (list 20 (string-ascii 50)))
  (contact-info (string-ascii 200))
  )
  (let
    (
      (farm-id (var-get next-farm-id))
    )
    (map-set farms
      {farm-id: farm-id}
      {
        owner: tx-sender,
        name: name,
        location: location,
        size-acres: size-acres,
        farm-type: farm-type,
        registration-date: block-height,
        verified: false,
        certification-status: "pending",
        practices: practices,
        contact-info: contact-info
      }
    )
    (var-set next-farm-id (+ farm-id u1))
    (ok farm-id)
  )
)

(define-public (verify-farm (farm-id uint))
  (let
    (
      (farm (unwrap! (map-get? farms {farm-id: farm-id}) ERR-FARM-NOT-FOUND))
    )
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (ok (map-set farms
      {farm-id: farm-id}
      (merge farm {
        verified: true,
        certification-status: "verified"
      })
    ))
  )
)

;; Product Registration Functions
(define-public (register-product
  (farm-id uint)
  (product-name (string-ascii 100))
  (variety (string-ascii 50))
  (planting-date uint)
  (quantity uint)
  (unit (string-ascii 20))
  (organic-status bool)
  (fair-trade-status bool)
  (batch-number (string-ascii 50))
  )
  (let
    (
      (product-id (var-get next-product-id))
    )
    (asserts! (is-farm-owner farm-id) ERR-UNAUTHORIZED)
    (asserts! (is-some (map-get? farms {farm-id: farm-id})) ERR-FARM-NOT-FOUND)
    
    (map-set products
      {product-id: product-id}
      {
        farm-id: farm-id,
        product-name: product-name,
        variety: variety,
        planting-date: planting-date,
        harvest-date: none,
        quantity: quantity,
        unit: unit,
        organic-status: organic-status,
        fair-trade-status: fair-trade-status,
        quality-grade: "A",
        batch-number: batch-number
      }
    )
    
    (var-set next-product-id (+ product-id u1))
    (ok product-id)
  )
)

(define-public (record-harvest (product-id uint) (harvest-date uint) (final-quantity uint) (quality-grade (string-ascii 10)))
  (let
    (
      (product (unwrap! (map-get? products {product-id: product-id}) ERR-INVALID-DATA))
    )
    (asserts! (is-farm-owner (get farm-id product)) ERR-UNAUTHORIZED)
    (ok (map-set products
      {product-id: product-id}
      (merge product {
        harvest-date: (some harvest-date),
        quantity: final-quantity,
        quality-grade: quality-grade
      })
    ))
  )
)

;; Supply Chain Tracking Functions
(define-public (add-supply-chain-step
  (product-id uint)
  (step-id uint)
  (step-type (string-ascii 30))
  (location (string-ascii 100))
  (conditions (string-ascii 200))
  (temperature (optional int))
  (humidity (optional uint))
  (quality-check bool)
  )
  (begin
    (asserts! (is-some (map-get? products {product-id: product-id})) ERR-INVALID-DATA)
    (ok (map-set supply-chain-tracking
      {product-id: product-id, step-id: step-id}
      {
        step-type: step-type,
        location: location,
        timestamp: block-height,
        operator: tx-sender,
        conditions: conditions,
        temperature: temperature,
        humidity: humidity,
        quality-check: quality-check
      }
    ))
  )
)

;; Certification Functions
(define-public (add-certification
  (farm-id uint)
  (cert-type (string-ascii 30))
  (certifying-body (string-ascii 100))
  (issue-date uint)
  (expiry-date uint)
  (certificate-number (string-ascii 50))
  (verification-hash (buff 32))
  )
  (begin
    (asserts! (or (is-farm-owner farm-id) (is-contract-owner)) ERR-UNAUTHORIZED)
    (ok (map-set certifications
      {farm-id: farm-id, cert-type: cert-type}
      {
        certifying-body: certifying-body,
        issue-date: issue-date,
        expiry-date: expiry-date,
        certificate-number: certificate-number,
        status: "active",
        verification-hash: verification-hash
      }
    ))
  )
)

(define-public (update-quality-metrics
  (product-id uint)
  (pesticide-free bool)
  (chemical-free bool)
  (soil-health-score uint)
  (water-usage uint)
  (carbon-footprint uint)
  (sustainability-score uint)
  )
  (let
    (
      (product (unwrap! (map-get? products {product-id: product-id}) ERR-INVALID-DATA))
    )
    (asserts! (is-farm-owner (get farm-id product)) ERR-UNAUTHORIZED)
    (ok (map-set quality-metrics
      {product-id: product-id}
      {
        pesticide-free: pesticide-free,
        chemical-free: chemical-free,
        soil-health-score: soil-health-score,
        water-usage: water-usage,
        carbon-footprint: carbon-footprint,
        sustainability-score: sustainability-score,
        traceability-score: u100
      }
    ))
  )
)

;; Query Functions
(define-read-only (get-farm (farm-id uint))
  (map-get? farms {farm-id: farm-id})
)

(define-read-only (get-product (product-id uint))
  (map-get? products {product-id: product-id})
)

(define-read-only (get-supply-chain-step (product-id uint) (step-id uint))
  (map-get? supply-chain-tracking {product-id: product-id, step-id: step-id})
)

(define-read-only (get-certification (farm-id uint) (cert-type (string-ascii 30)))
  (map-get? certifications {farm-id: farm-id, cert-type: cert-type})
)

(define-read-only (get-quality-metrics (product-id uint))
  (map-get? quality-metrics {product-id: product-id})
)

(define-read-only (is-certification-valid (farm-id uint) (cert-type (string-ascii 30)))
  (match (map-get? certifications {farm-id: farm-id, cert-type: cert-type})
    cert
      (and
        (is-eq (get status cert) "active")
        (> (get expiry-date cert) block-height)
      )
    false
  )
)

(define-read-only (get-product-traceability (product-id uint))
  (match (map-get? products {product-id: product-id})
    product
      {
        product-id: product-id,
        farm-id: (get farm-id product),
        product-name: (get product-name product),
        organic-status: (get organic-status product),
        fair-trade-status: (get fair-trade-status product),
        batch-number: (get batch-number product),
        quality-grade: (get quality-grade product)
      }
    {
      product-id: product-id,
      farm-id: u0,
      product-name: "",
      organic-status: false,
      fair-trade-status: false,
      batch-number: "",
      quality-grade: ""
    }
  )
)

(define-read-only (get-contract-info)
  {
    owner: CONTRACT-OWNER,
    next-farm-id: (var-get next-farm-id),
    next-product-id: (var-get next-product-id),
    verification-validity-period: (var-get verification-validity-period)
  }
)


;; title: farm-registry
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

