;; title: floor_installation_registry
;; version: 1.0.0
;; summary: Smart contract for Floor Installation Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var next-installation-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-map installations
  { installation-id: uint }
  {
    property-address: (string-ascii 100),
    installer: principal,
    floor-type: (string-ascii 50),
    square-footage: uint,
    installation-date: uint,
    completion-date: (optional uint),
    cost: uint,
    status: (string-ascii 20)
  }
)

(define-map installer-ratings
  { installer: principal }
  {
    total-projects: uint,
    average-rating: uint,
    completed-installations: uint
  }
)

(define-map property-installations
  { property-address: (string-ascii 100) }
  { installation-ids: (list 100 uint) }
)

(define-public (register-installation
  (property-address (string-ascii 100))
  (installer principal)
  (floor-type (string-ascii 50))
  (square-footage uint)
  (cost uint)
)
  (let
    ((install-id (var-get next-installation-id)))
    (map-set installations
      { installation-id: install-id }
      {
        property-address: property-address,
        installer: installer,
        floor-type: floor-type,
        square-footage: square-footage,
        installation-date: burn-block-height,
        completion-date: none,
        cost: cost,
        status: "in-progress"
      }
    )
    (var-set next-installation-id (+ install-id u1))
    (ok install-id)
  )
)

(define-public (complete-installation (installation-id uint))
  (let
    ((installation (map-get? installations { installation-id: installation-id })))
    (if (is-none installation)
      (err ERR-NOT-FOUND)
      (let
        ((inst (unwrap-panic installation)))
        (if (not (is-eq tx-sender (get installer inst)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set installations
              { installation-id: installation-id }
              (merge inst { completion-date: (some burn-block-height), status: "completed" })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (rate-installer (installer principal) (rating uint))
  (if (or (> rating u5) (< rating u1))
    (err ERR-INVALID-INPUT)
    (let
      ((current-rating (map-get? installer-ratings { installer: installer })))
      (if (is-none current-rating)
        (map-set installer-ratings
          { installer: installer }
          { total-projects: u1, average-rating: rating, completed-installations: u1 }
        )
        (let
          ((rating-data (unwrap-panic current-rating)))
          (map-set installer-ratings
            { installer: installer }
            {
              total-projects: (+ (get total-projects rating-data) u1),
              average-rating: (/ (+ (get average-rating rating-data) rating) u2),
              completed-installations: (get completed-installations rating-data)
            }
          )
        )
      )
      (ok true)
    )
  )
)

(define-public (cancel-installation (installation-id uint))
  (let
    ((installation (map-get? installations { installation-id: installation-id })))
    (if (is-none installation)
      (err ERR-NOT-FOUND)
      (let
        ((inst (unwrap-panic installation)))
        (if (not (is-eq tx-sender (get-owner)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set installations
              { installation-id: installation-id }
              (merge inst { status: "cancelled" })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-read-only (get-installation (installation-id uint))
  (map-get? installations { installation-id: installation-id })
)

(define-read-only (get-installer-rating (installer principal))
  (map-get? installer-ratings { installer: installer })
)

(define-read-only (get-owner)
  (var-get contract-owner)
)
