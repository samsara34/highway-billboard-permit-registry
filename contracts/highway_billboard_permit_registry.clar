;; title: highway_billboard_permit_registry
;; version: 1.0.0
;; summary: Smart contract for Highway Billboard Permit Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-PERMIT-EXPIRED u410)
(define-constant ERR-DUPLICATE-PERMIT u409)

(define-data-var permit-counter uint u0)

(define-map permits
  { permit-id: uint }
  {
    owner: principal,
    location: (string-ascii 100),
    highway-name: (string-ascii 50),
    permit-status: (string-ascii 20),
    expiration-block: uint,
    created-at: uint,
    renewal-count: uint
  }
)

(define-map permit-by-location
  { location: (string-ascii 100) }
  { permit-id: uint }
)

(define-map owner-permits
  { owner: principal, permit-id: uint }
  { active: bool }
)

(define-read-only (get-permit (permit-id uint))
  (map-get? permits { permit-id: permit-id })
)

(define-read-only (is-permit-active (permit-id uint))
  (match (map-get? permits { permit-id: permit-id })
    permit-data
      (if (< burn-block-height (get expiration-block permit-data))
        (ok true)
        (err ERR-PERMIT-EXPIRED)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-location-permit (location (string-ascii 100)))
  (map-get? permit-by-location { location: location })
)

(define-public (issue-permit (location (string-ascii 100)) (highway-name (string-ascii 50)) (duration-blocks uint))
  (let
    ((new-permit-id (+ (var-get permit-counter) u1))
     (expiration (+ burn-block-height duration-blocks)))
    (if (is-some (map-get? permit-by-location { location: location }))
      (err ERR-DUPLICATE-PERMIT)
      (begin
        (map-set permits
          { permit-id: new-permit-id }
          {
            owner: tx-sender,
            location: location,
            highway-name: highway-name,
            permit-status: "ACTIVE",
            expiration-block: expiration,
            created-at: burn-block-height,
            renewal-count: u0
          }
        )
        (map-set permit-by-location { location: location } { permit-id: new-permit-id })
        (map-set owner-permits { owner: tx-sender, permit-id: new-permit-id } { active: true })
        (var-set permit-counter new-permit-id)
        (ok new-permit-id)
      )
    )
  )
)

(define-public (renew-permit (permit-id uint) (additional-duration-blocks uint))
  (match (map-get? permits { permit-id: permit-id })
    permit-data
      (if (not (is-eq (get owner permit-data) tx-sender))
        (err ERR-UNAUTHORIZED)
        (let ((new-expiration (+ (get expiration-block permit-data) additional-duration-blocks)))
          (map-set permits
            { permit-id: permit-id }
            (merge permit-data {
              expiration-block: new-expiration,
              renewal-count: (+ (get renewal-count permit-data) u1)
            })
          )
          (ok true)
        )
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (revoke-permit (permit-id uint))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (match (map-get? permits { permit-id: permit-id })
      permit-data
        (begin
          (map-set permits
            { permit-id: permit-id }
            (merge permit-data { permit-status: "REVOKED" })
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (transfer-permit (permit-id uint) (new-owner principal))
  (match (map-get? permits { permit-id: permit-id })
    permit-data
      (if (not (is-eq (get owner permit-data) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set permits
            { permit-id: permit-id }
            (merge permit-data { owner: new-owner })
          )
          (map-set owner-permits { owner: tx-sender, permit-id: permit-id } { active: false })
          (map-set owner-permits { owner: new-owner, permit-id: permit-id } { active: true })
          (ok true)
        )
      )
    (err ERR-NOT-FOUND)
  )
)
