;; title: casino_gaming_license_registry
;; version: 1.0.0
;; summary: Smart contract for Casino Gaming License Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant ADMIN tx-sender)

(define-data-var license-counter uint u0)

(define-map licenses
  { license-id: uint }
  {
    operator: principal,
    jurisdiction: (string-ascii 50),
    issued-at: uint,
    expires-at: uint,
    status: (string-ascii 20),
    license-type: (string-ascii 30)
  }
)

(define-map operator-licenses
  { operator: principal }
  { license-ids: (list 10 uint) }
)

(define-map license-suspensions
  { license-id: uint }
  {
    suspended-at: uint,
    reason: (string-ascii 100),
    suspension-status: (string-ascii 20)
  }
)

(define-read-only (get-license (license-id uint))
  (map-get? licenses { license-id: license-id })
)

(define-read-only (get-operator-licenses (operator principal))
  (map-get? operator-licenses { operator: operator })
)

(define-read-only (get-suspension-info (license-id uint))
  (map-get? license-suspensions { license-id: license-id })
)

(define-public (issue-license
  (operator principal)
  (jurisdiction (string-ascii 50))
  (license-type (string-ascii 30))
  (validity-days uint)
)
  (let ((new-id (+ (var-get license-counter) u1)))
    (if (is-eq tx-sender ADMIN)
      (begin
        (map-set licenses
          { license-id: new-id }
          {
            operator: operator,
            jurisdiction: jurisdiction,
            issued-at: burn-block-height,
            expires-at: (+ burn-block-height (* validity-days u144)),
            status: "active",
            license-type: license-type
          }
        )
        (var-set license-counter new-id)
        (ok new-id)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (renew-license (license-id uint) (additional-days uint))
  (let ((license (map-get? licenses { license-id: license-id })))
    (match license
      license-data
        (if (is-eq tx-sender (get operator license-data))
          (begin
            (map-set licenses
              { license-id: license-id }
              (merge license-data { expires-at: (+ (get expires-at license-data) (* additional-days u144)) })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (suspend-license
  (license-id uint)
  (reason (string-ascii 100))
)
  (let ((license (map-get? licenses { license-id: license-id })))
    (match license
      license-data
        (if (is-eq tx-sender ADMIN)
          (begin
            (map-set license-suspensions
              { license-id: license-id }
              {
                suspended-at: burn-block-height,
                reason: reason,
                suspension-status: "suspended"
              }
            )
            (map-set licenses
              { license-id: license-id }
              (merge license-data { status: "suspended" })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (revoke-license (license-id uint))
  (let ((license (map-get? licenses { license-id: license-id })))
    (match license
      license-data
        (if (is-eq tx-sender ADMIN)
          (begin
            (map-set licenses
              { license-id: license-id }
              (merge license-data { status: "revoked" })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (verify-license (license-id uint))
  (let ((license (map-get? licenses { license-id: license-id })))
    (match license
      license-data
        (if (and
          (is-eq (get status license-data) "active")
          (>= (get expires-at license-data) burn-block-height)
        )
          (ok true)
          (ok false)
        )
      (err ERR-NOT-FOUND)
    )
  )
)
