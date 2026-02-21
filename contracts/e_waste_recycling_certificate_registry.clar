;; title: e_waste_recycling_certificate_registry
;; version: 1.0.0
;; summary: Smart contract for E-Waste Recycling Certificate Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-data-var certificate-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map certificates
  { cert-id: uint }
  {
    issuer: principal,
    facility-name: (string-ascii 100),
    waste-quantity-kg: uint,
    recycling-rate: uint,
    issued-at: uint,
    expiration-at: uint,
    verified: bool
  }
)

(define-map facility-registry
  { facility-address: principal }
  {
    facility-name: (string-ascii 100),
    registration-date: uint,
    total-certificates: uint,
    status: (string-ascii 20)
  }
)

(define-map certificate-ownership
  { cert-id: uint }
  { owner: principal }
)

(define-read-only (get-certificate (cert-id uint))
  (map-get? certificates { cert-id: cert-id })
)

(define-read-only (get-facility-info (facility-address principal))
  (map-get? facility-registry { facility-address: facility-address })
)

(define-read-only (get-certificate-owner (cert-id uint))
  (map-get? certificate-ownership { cert-id: cert-id })
)

(define-public (register-facility (facility-name (string-ascii 100)))
  (let ((facility-data {
    facility-name: facility-name,
    registration-date: burn-block-height,
    total-certificates: u0,
    status: "active"
  }))
    (map-set facility-registry { facility-address: tx-sender } facility-data)
    (ok true)
  )
)

(define-public (issue-certificate
  (facility-address principal)
  (waste-quantity-kg uint)
  (recycling-rate uint)
  (validity-months uint)
)
  (let (
    (cert-id (var-get certificate-counter))
    (facility-info (map-get? facility-registry { facility-address: facility-address }))
    (expiration (+ burn-block-height (* validity-months u43200)))
  )
    (if (is-none facility-info)
      (err ERR-NOT-FOUND)
      (if (> recycling-rate u100)
        (err ERR-INVALID-INPUT)
        (let ((facility-data (unwrap! facility-info (err ERR-NOT-FOUND))))
          (begin
            (map-set certificates
              { cert-id: cert-id }
              {
                issuer: tx-sender,
                facility-name: (get facility-name facility-data),
                waste-quantity-kg: waste-quantity-kg,
                recycling-rate: recycling-rate,
                issued-at: burn-block-height,
                expiration-at: expiration,
                verified: false
              }
            )
            (map-set certificate-ownership { cert-id: cert-id } { owner: facility-address })
            (var-set certificate-counter (+ cert-id u1))
            (ok cert-id)
          )
        )
      )
    )
  )
)

(define-public (verify-certificate (cert-id uint))
  (let ((cert (map-get? certificates { cert-id: cert-id })))
    (if (is-none cert)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (var-get contract-owner)))
        (err ERR-UNAUTHORIZED)
        (let ((cert-data (unwrap! cert (err ERR-NOT-FOUND))))
          (map-set certificates
            { cert-id: cert-id }
            (merge cert-data { verified: true })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (transfer-certificate (cert-id uint) (new-owner principal))
  (let ((current-owner (map-get? certificate-ownership { cert-id: cert-id })))
    (if (is-none current-owner)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (unwrap! (get owner current-owner) (err ERR-UNAUTHORIZED))))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set certificate-ownership { cert-id: cert-id } { owner: new-owner })
          (ok true)
        )
      )
    )
  )
)

(define-public (revoke-certificate (cert-id uint))
  (let ((cert (map-get? certificates { cert-id: cert-id })))
    (if (is-none cert)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (var-get contract-owner)))
        (err ERR-UNAUTHORIZED)
        (let ((cert-data (unwrap! cert (err ERR-NOT-FOUND))))
          (map-set certificates
            { cert-id: cert-id }
            (merge cert-data { expiration-at: burn-block-height })
          )
          (ok true)
        )
      )
    )
  )
)
