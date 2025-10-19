;; Certification Tracker Contract
;; Tracks organic and fair trade certifications
;; Manages certification lifecycle and compliance verification

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u200))
(define-constant ERR-CERT-NOT-FOUND (err u201))
(define-constant ERR-CERT-EXPIRED (err u202))
(define-constant ERR-INVALID-CERTIFIER (err u203))
(define-constant ERR-ALREADY-CERTIFIED (err u204))

;; Data Variables
(define-data-var next-cert-id uint u1)
(define-data-var next-audit-id uint u1)

;; Certification Types
(define-constant ORGANIC "ORGANIC")
(define-constant FAIR-TRADE "FAIR_TRADE")
(define-constant RAINFOREST-ALLIANCE "RAINFOREST_ALLIANCE")
(define-constant NON-GMO "NON_GMO")
(define-constant BIODYNAMIC "BIODYNAMIC")

;; Data Maps
(define-map certified-entities
  { entity-id: uint, cert-type: (string-ascii 30) }
  {
    entity-type: (string-ascii 20), ;; "farm", "processor", "distributor"
    entity-name: (string-ascii 100),
    certifier: (string-ascii 100),
    certification-date: uint,
    expiry-date: uint,
    certificate-number: (string-ascii 50),
    status: (string-ascii 20), ;; "active", "suspended", "expired", "revoked"
    compliance-score: uint,
    last-audit-date: uint,
    next-audit-due: uint
  }
)

(define-map authorized-certifiers
  { certifier-id: (string-ascii 50) }
  {
    name: (string-ascii 100),
    accreditation: (string-ascii 100),
    authorized-types: (list 10 (string-ascii 30)),
    active: bool,
    contact-info: (string-ascii 200)
  }
)

(define-map audit-records
  { audit-id: uint }
  {
    entity-id: uint,
    cert-type: (string-ascii 30),
    auditor: (string-ascii 100),
    audit-date: uint,
    audit-type: (string-ascii 20), ;; "initial", "surveillance", "recertification"
    findings: (string-ascii 500),
    compliance-score: uint,
    corrective-actions: (list 10 (string-ascii 100)),
    status: (string-ascii 20), ;; "passed", "conditional", "failed"
    next-audit-date: uint
  }
)

(define-map certification-standards
  { cert-type: (string-ascii 30) }
  {
    standard-name: (string-ascii 100),
    version: (string-ascii 20),
    requirements: (list 20 (string-ascii 100)),
    validity-period: uint, ;; in blocks
    audit-frequency: uint, ;; in blocks
    minimum-compliance-score: uint
  }
)

(define-map product-certifications
  { product-id: uint, cert-type: (string-ascii 30) }
  {
    entity-id: uint,
    certification-inherited: bool,
    specific-certification: bool,
    chain-of-custody: bool,
    batch-certified: bool,
    certification-date: uint,
    traceability-code: (string-ascii 50)
  }
)

(define-map compliance-violations
  { violation-id: uint }
  {
    entity-id: uint,
    cert-type: (string-ascii 30),
    violation-type: (string-ascii 50),
    description: (string-ascii 300),
    severity: (string-ascii 20), ;; "minor", "major", "critical"
    reported-date: uint,
    corrective-action: (string-ascii 200),
    resolution-date: (optional uint),
    status: (string-ascii 20) ;; "open", "resolved", "escalated"
  }
)

;; Authorization Functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (is-authorized-certifier (certifier-id (string-ascii 50)))
  (match (map-get? authorized-certifiers {certifier-id: certifier-id})
    certifier (get active certifier)
    false
  )
)

;; Certifier Management
(define-public (register-certifier
  (certifier-id (string-ascii 50))
  (name (string-ascii 100))
  (accreditation (string-ascii 100))
  (authorized-types (list 10 (string-ascii 30)))
  (contact-info (string-ascii 200))
  )
  (begin
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (ok (map-set authorized-certifiers
      {certifier-id: certifier-id}
      {
        name: name,
        accreditation: accreditation,
        authorized-types: authorized-types,
        active: true,
        contact-info: contact-info
      }
    ))
  )
)

;; Certification Functions
(define-public (issue-certification
  (entity-id uint)
  (entity-type (string-ascii 20))
  (entity-name (string-ascii 100))
  (cert-type (string-ascii 30))
  (certifier (string-ascii 100))
  (certificate-number (string-ascii 50))
  (validity-period uint)
  )
  (let
    (
      (expiry-date (+ block-height validity-period))
      (next-audit-due (+ block-height (/ validity-period u3))) ;; Audit every 1/3 of validity period
    )
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (asserts! (is-none (map-get? certified-entities {entity-id: entity-id, cert-type: cert-type})) ERR-ALREADY-CERTIFIED)
    
    (ok (map-set certified-entities
      {entity-id: entity-id, cert-type: cert-type}
      {
        entity-type: entity-type,
        entity-name: entity-name,
        certifier: certifier,
        certification-date: block-height,
        expiry-date: expiry-date,
        certificate-number: certificate-number,
        status: "active",
        compliance-score: u100,
        last-audit-date: block-height,
        next-audit-due: next-audit-due
      }
    ))
  )
)

(define-public (renew-certification
  (entity-id uint)
  (cert-type (string-ascii 30))
  (new-expiry-date uint)
  (compliance-score uint)
  )
  (let
    (
      (certification (unwrap! (map-get? certified-entities {entity-id: entity-id, cert-type: cert-type}) ERR-CERT-NOT-FOUND))
    )
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (ok (map-set certified-entities
      {entity-id: entity-id, cert-type: cert-type}
      (merge certification {
        expiry-date: new-expiry-date,
        status: "active",
        compliance-score: compliance-score,
        last-audit-date: block-height,
        next-audit-due: (+ block-height (/ (- new-expiry-date block-height) u3))
      })
    ))
  )
)

(define-public (suspend-certification
  (entity-id uint)
  (cert-type (string-ascii 30))
  (reason (string-ascii 200))
  )
  (let
    (
      (certification (unwrap! (map-get? certified-entities {entity-id: entity-id, cert-type: cert-type}) ERR-CERT-NOT-FOUND))
    )
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (ok (map-set certified-entities
      {entity-id: entity-id, cert-type: cert-type}
      (merge certification {
        status: "suspended"
      })
    ))
  )
)

;; Audit Functions
(define-public (record-audit
  (entity-id uint)
  (cert-type (string-ascii 30))
  (auditor (string-ascii 100))
  (audit-type (string-ascii 20))
  (findings (string-ascii 500))
  (compliance-score uint)
  (corrective-actions (list 10 (string-ascii 100)))
  (result-status (string-ascii 20))
  )
  (let
    (
      (audit-id (var-get next-audit-id))
      (next-audit-date (+ block-height u4320)) ;; ~30 days
    )
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    
    (map-set audit-records
      {audit-id: audit-id}
      {
        entity-id: entity-id,
        cert-type: cert-type,
        auditor: auditor,
        audit-date: block-height,
        audit-type: audit-type,
        findings: findings,
        compliance-score: compliance-score,
        corrective-actions: corrective-actions,
        status: result-status,
        next-audit-date: next-audit-date
      }
    )
    
    ;; Update certification with audit results
    (match (map-get? certified-entities {entity-id: entity-id, cert-type: cert-type})
      cert
        (map-set certified-entities
          {entity-id: entity-id, cert-type: cert-type}
          (merge cert {
            compliance-score: compliance-score,
            last-audit-date: block-height,
            next-audit-due: next-audit-date,
            status: (if (is-eq result-status "passed") "active" "conditional")
          })
        )
      true
    )
    
    (var-set next-audit-id (+ audit-id u1))
    (ok audit-id)
  )
)

;; Product Certification Functions
(define-public (certify-product
  (product-id uint)
  (entity-id uint)
  (cert-type (string-ascii 30))
  (chain-of-custody bool)
  (batch-certified bool)
  (traceability-code (string-ascii 50))
  )
  (begin
    ;; Verify entity has valid certification
    (asserts! (is-certification-active entity-id cert-type) ERR-CERT-EXPIRED)
    (ok (map-set product-certifications
      {product-id: product-id, cert-type: cert-type}
      {
        entity-id: entity-id,
        certification-inherited: true,
        specific-certification: false,
        chain-of-custody: chain-of-custody,
        batch-certified: batch-certified,
        certification-date: block-height,
        traceability-code: traceability-code
      }
    ))
  )
)

;; Compliance Functions
(define-public (report-violation
  (entity-id uint)
  (cert-type (string-ascii 30))
  (violation-type (string-ascii 50))
  (description (string-ascii 300))
  (severity (string-ascii 20))
  )
  (let
    (
      (violation-id (var-get next-cert-id)) ;; Reusing counter
    )
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (ok (map-set compliance-violations
      {violation-id: violation-id}
      {
        entity-id: entity-id,
        cert-type: cert-type,
        violation-type: violation-type,
        description: description,
        severity: severity,
        reported-date: block-height,
        corrective-action: "",
        resolution-date: none,
        status: "open"
      }
    ))
  )
)

;; Verification Functions
(define-read-only (is-certification-active (entity-id uint) (cert-type (string-ascii 30)))
  (match (map-get? certified-entities {entity-id: entity-id, cert-type: cert-type})
    cert
      (and
        (is-eq (get status cert) "active")
        (> (get expiry-date cert) block-height)
        (>= (get compliance-score cert) u70)
      )
    false
  )
)

(define-read-only (get-certification (entity-id uint) (cert-type (string-ascii 30)))
  (map-get? certified-entities {entity-id: entity-id, cert-type: cert-type})
)

(define-read-only (get-product-certification (product-id uint) (cert-type (string-ascii 30)))
  (map-get? product-certifications {product-id: product-id, cert-type: cert-type})
)

(define-read-only (get-audit-record (audit-id uint))
  (map-get? audit-records {audit-id: audit-id})
)

(define-read-only (verify-product-certification (product-id uint) (cert-type (string-ascii 30)))
  (match (map-get? product-certifications {product-id: product-id, cert-type: cert-type})
    product-cert
      {
        certified: (is-certification-active (get entity-id product-cert) cert-type),
        chain-of-custody: (get chain-of-custody product-cert),
        traceability-code: (get traceability-code product-cert),
        certification-date: (get certification-date product-cert)
      }
    {
      certified: false,
      chain-of-custody: false,
      traceability-code: "",
      certification-date: u0
    }
  )
)

(define-read-only (get-contract-info)
  {
    owner: CONTRACT-OWNER,
    next-cert-id: (var-get next-cert-id),
    next-audit-id: (var-get next-audit-id)
  }
)


;; title: certification-tracker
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

