;; title: industrial_crane_operator_registry
;; version: 1.0.0
;; summary: Smart contract for Industrial Crane Operator Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var next-operator-id uint u1)
(define-data-var total-active-operators uint u0)

(define-map operators
  { operator-id: uint }
  {
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    certification-level: uint,
    is-active: bool,
    created-at: uint,
    updated-at: uint
  }
)

(define-map operator-by-license
  { license-number: (string-ascii 50) }
  { operator-id: uint }
)

(define-map operator-certifications
  { operator-id: uint }
  {
    crane-types: (string-ascii 200),
    max-capacity-tons: uint,
    expiration-block: uint
  }
)

(define-read-only (get-operator (operator-id uint))
  (map-get? operators { operator-id: operator-id })
)

(define-read-only (get-operator-by-license (license-number (string-ascii 50)))
  (let ((lookup (map-get? operator-by-license { license-number: license-number })))
    (match lookup
      operator-data (map-get? operators { operator-id: (get operator-id operator-data) })
      none
    )
  )
)

(define-read-only (get-operator-certifications (operator-id uint))
  (map-get? operator-certifications { operator-id: operator-id })
)

(define-public (register-operator (name (string-ascii 100)) (license-number (string-ascii 50)) (certification-level uint))
  (let ((current-id (var-get next-operator-id)))
    (asserts! (is-none (map-get? operator-by-license { license-number: license-number })) (err ERR-ALREADY-EXISTS))
    (asserts! (> certification-level u0) (err ERR-INVALID-LICENSE))
    (map-set operators
      { operator-id: current-id }
      {
        name: name,
        license-number: license-number,
        certification-level: certification-level,
        is-active: true,
        created-at: burn-block-height,
        updated-at: burn-block-height
      }
    )
    (map-set operator-by-license
      { license-number: license-number }
      { operator-id: current-id }
    )
    (var-set next-operator-id (+ current-id u1))
    (var-set total-active-operators (+ (var-get total-active-operators) u1))
    (ok current-id)
  )
)

(define-public (add-certification (operator-id uint) (crane-types (string-ascii 200)) (max-capacity-tons uint) (expiration-blocks uint))
  (let ((operator (map-get? operators { operator-id: operator-id })))
    (asserts! (is-some operator) (err ERR-NOT-FOUND))
    (asserts! (> max-capacity-tons u0) (err ERR-INVALID-LICENSE))
    (map-set operator-certifications
      { operator-id: operator-id }
      {
        crane-types: crane-types,
        max-capacity-tons: max-capacity-tons,
        expiration-block: (+ burn-block-height expiration-blocks)
      }
    )
    (ok true)
  )
)

(define-public (deactivate-operator (operator-id uint))
  (let ((operator (map-get? operators { operator-id: operator-id })))
    (asserts! (is-some operator) (err ERR-NOT-FOUND))
    (let ((op-data (unwrap! operator (err ERR-NOT-FOUND))))
      (asserts! (get is-active op-data) (err ERR-UNAUTHORIZED))
      (map-set operators
        { operator-id: operator-id }
        (merge op-data { is-active: false, updated-at: burn-block-height })
      )
      (var-set total-active-operators (- (var-get total-active-operators) u1))
      (ok true)
    )
  )
)

(define-public (renew-certification (operator-id uint) (additional-blocks uint))
  (let ((cert (map-get? operator-certifications { operator-id: operator-id })))
    (asserts! (is-some cert) (err ERR-NOT-FOUND))
    (let ((cert-data (unwrap! cert (err ERR-NOT-FOUND))))
      (map-set operator-certifications
        { operator-id: operator-id }
        (merge cert-data { expiration-block: (+ (get expiration-block cert-data) additional-blocks) })
      )
      (ok true)
    )
  )
)

(define-public (get-total-active-operators)
  (ok (var-get total-active-operators))
)
