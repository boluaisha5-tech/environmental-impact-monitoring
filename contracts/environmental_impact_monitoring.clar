;; title: environmental_impact_monitoring
;; version: 1.0.0
;; summary: Smart contract for Environmental Impact Monitoring

;; Error Constants
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INSUFFICIENT-PERMISSIONS (err u403))

;; Data Structures
(define-map facilities
  { facility-id: uint }
  {
    name: (string-ascii 256),
    location: (string-ascii 256),
    facility-type: (string-ascii 64),
    owner: principal,
    created-at: uint,
    is-active: bool
  }
)

(define-map emissions-records
  { record-id: uint }
  {
    facility-id: uint,
    emission-type: (string-ascii 64),
    amount: uint,
    unit: (string-ascii 32),
    recorded-at: uint,
    verified: bool,
    verifier: (optional principal)
  }
)

(define-map environmental-scores
  { facility-id: uint }
  {
    carbon-footprint: uint,
    water-usage: uint,
    waste-generated: uint,
    renewable-energy-percent: uint,
    last-updated: uint,
    overall-score: uint
  }
)

(define-map verifiers
  { verifier: principal }
  {
    is-authorized: bool,
    authorized-at: uint
  }
)

(define-map compliance-certifications
  { facility-id: uint }
  {
    certification-name: (string-ascii 256),
    expiry-date: uint,
    issued-by: principal,
    issued-at: uint
  }
)

;; State Variables
(define-data-var facility-counter uint u0)
(define-data-var record-counter uint u0)
(define-data-var contract-owner principal tx-sender)

;; Register a new facility for monitoring
(define-public (register-facility (name (string-ascii 256)) (location (string-ascii 256)) (facility-type (string-ascii 64)))
  (let
    (
      (facility-id (+ (var-get facility-counter) u1))
      (caller tx-sender)
    )
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    (map-set facilities
      { facility-id: facility-id }
      {
        name: name,
        location: location,
        facility-type: facility-type,
        owner: caller,
        created-at: burn-block-height,
        is-active: true
      }
    )
    (var-set facility-counter facility-id)
    (ok facility-id)
  )
)

;; Record emissions for a facility
(define-public (record-emissions (facility-id uint) (emission-type (string-ascii 64)) (amount uint) (unit (string-ascii 32)))
  (let
    (
      (record-id (+ (var-get record-counter) u1))
      (facility (map-get? facilities { facility-id: facility-id }))
    )
    (asserts! (is-some facility) ERR-NOT-FOUND)
    (asserts! (is-eq (get owner (unwrap! facility ERR-NOT-FOUND)) tx-sender) ERR-NOT-AUTHORIZED)
    (map-set emissions-records
      { record-id: record-id }
      {
        facility-id: facility-id,
        emission-type: emission-type,
        amount: amount,
        unit: unit,
        recorded-at: burn-block-height,
        verified: false,
        verifier: none
      }
    )
    (var-set record-counter record-id)
    (ok record-id)
  )
)

;; Verify an emissions record
(define-public (verify-emissions (record-id uint))
  (let
    (
      (record (map-get? emissions-records { record-id: record-id }))
      (verifier-info (map-get? verifiers { verifier: tx-sender }))
    )
    (asserts! (is-some record) ERR-NOT-FOUND)
    (asserts! (and (is-some verifier-info) (get is-authorized (unwrap! verifier-info ERR-NOT-FOUND))) ERR-INSUFFICIENT-PERMISSIONS)
    (map-set emissions-records
      { record-id: record-id }
      (merge (unwrap! record ERR-NOT-FOUND) { verified: true, verifier: (some tx-sender) })
    )
    (ok true)
  )
)

;; Update environmental score for a facility
(define-public (update-environmental-score (facility-id uint) (carbon-footprint uint) (water-usage uint) (waste-generated uint) (renewable-energy-percent uint))
  (let
    (
      (facility (map-get? facilities { facility-id: facility-id }))
      (overall-score (/ (+ (- u100 carbon-footprint) (- u100 water-usage) (- u100 waste-generated) renewable-energy-percent) u4))
    )
    (asserts! (is-some facility) ERR-NOT-FOUND)
    (asserts! (is-eq (get owner (unwrap! facility ERR-NOT-FOUND)) tx-sender) ERR-NOT-AUTHORIZED)
    (map-set environmental-scores
      { facility-id: facility-id }
      {
        carbon-footprint: carbon-footprint,
        water-usage: water-usage,
        waste-generated: waste-generated,
        renewable-energy-percent: renewable-energy-percent,
        last-updated: burn-block-height,
        overall-score: overall-score
      }
    )
    (ok overall-score)
  )
)

;; Add verifier authorization
(define-public (authorize-verifier (verifier principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (map-set verifiers
      { verifier: verifier }
      {
        is-authorized: true,
        authorized-at: burn-block-height
      }
    )
    (ok true)
  )
)

;; Issue compliance certification
(define-public (issue-certification (facility-id uint) (certification-name (string-ascii 256)) (expiry-date uint))
  (let
    (
      (facility (map-get? facilities { facility-id: facility-id }))
    )
    (asserts! (is-some facility) ERR-NOT-FOUND)
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (map-set compliance-certifications
      { facility-id: facility-id }
      {
        certification-name: certification-name,
        expiry-date: expiry-date,
        issued-by: tx-sender,
        issued-at: burn-block-height
      }
    )
    (ok true)
  )
)

;; Query facility details
(define-read-only (get-facility (facility-id uint))
  (map-get? facilities { facility-id: facility-id })
)

;; Query emissions record
(define-read-only (get-emissions-record (record-id uint))
  (map-get? emissions-records { record-id: record-id })
)

;; Query environmental score
(define-read-only (get-environmental-score (facility-id uint))
  (map-get? environmental-scores { facility-id: facility-id })
)

;; Query compliance certification
(define-read-only (get-certification (facility-id uint))
  (map-get? compliance-certifications { facility-id: facility-id })
)

;; Query verifier status
(define-read-only (is-verifier-authorized (verifier principal))
  (match (map-get? verifiers { verifier: verifier })
    verifier-info (get is-authorized verifier-info)
    false
  )
)
