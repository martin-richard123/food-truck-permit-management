;; title: food_truck_permit_management
;; version: 1.0.0
;; summary: Smart contract for Food Truck Permit Management

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u402)
(define-constant ERR-PERMIT-EXPIRED u403)
(define-constant ERR-ALREADY-EXISTS u405)
(define-constant PERMIT-DURATION u26280)

(define-data-var next-permit-id uint u0)
(define-data-var permit-count uint u0)

(define-map permits
  { permit-id: uint }
  {
    owner: principal,
    truck-name: (string-ascii 64),
    location: (string-ascii 128),
    status: (string-ascii 20),
    created-at: uint,
    expires-at: uint,
    active: bool
  }
)

(define-map operator-permits
  { operator: principal, permit-id: uint }
  { approved: bool }
)

(define-read-only (get-permit (permit-id uint))
  (map-get? permits { permit-id: permit-id })
)

(define-read-only (is-permit-valid (permit-id uint))
  (let ((permit (map-get? permits { permit-id: permit-id })))
    (if (is-none permit)
      false
      (let ((permit-data (unwrap-panic permit)))
        (and
          (get active permit-data)
          (< burn-block-height (get expires-at permit-data))
        )
      )
    )
  )
)

(define-read-only (get-active-permits-count)
  (ok (var-get permit-count))
)

(define-public (issue-permit (truck-name (string-ascii 64)) (location (string-ascii 128)))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (let (
      (permit-id (var-get next-permit-id))
      (expires-at (+ burn-block-height PERMIT-DURATION))
    )
      (map-set permits
        { permit-id: permit-id }
        {
          owner: tx-sender,
          truck-name: truck-name,
          location: location,
          status: "active",
          created-at: burn-block-height,
          expires-at: expires-at,
          active: true
        }
      )
      (var-set next-permit-id (+ permit-id u1))
      (var-set permit-count (+ (var-get permit-count) u1))
      (ok permit-id)
    )
  )
)

(define-public (revoke-permit (permit-id uint))
  (let ((permit (map-get? permits { permit-id: permit-id })))
    (if (is-none permit)
      (err ERR-NOT-FOUND)
      (let ((permit-data (unwrap-panic permit)))
        (if (not (is-eq tx-sender CONTRACT-OWNER))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set permits
              { permit-id: permit-id }
              (merge permit-data { status: "revoked", active: false })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (renew-permit (permit-id uint))
  (let ((permit (map-get? permits { permit-id: permit-id })))
    (if (is-none permit)
      (err ERR-NOT-FOUND)
      (let (
        (permit-data (unwrap-panic permit))
        (new-expires-at (+ burn-block-height PERMIT-DURATION))
      )
        (if (not (is-eq tx-sender (get owner permit-data)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set permits
              { permit-id: permit-id }
              (merge permit-data { expires-at: new-expires-at, status: "active" })
            )
            (ok new-expires-at)
          )
        )
      )
    )
  )
)

(define-public (transfer-permit (permit-id uint) (new-owner principal))
  (let ((permit (map-get? permits { permit-id: permit-id })))
    (if (is-none permit)
      (err ERR-NOT-FOUND)
      (let ((permit-data (unwrap-panic permit)))
        (if (not (is-eq tx-sender (get owner permit-data)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set permits
              { permit-id: permit-id }
              (merge permit-data { owner: new-owner })
            )
            (ok true)
          )
        )
      )
    )
  )
)
