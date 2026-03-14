;; title: foam_insulation_registry
;; version: 1.0.0
;; summary: Smart contract for Foam Insulation Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-DUPLICATE-ENTRY u409)

(define-data-var registry-owner principal tx-sender)
(define-data-var total-installations uint u0)

(define-map installations
  { installation-id: uint }
  {
    owner: principal,
    location: (string-ascii 100),
    foam-type: (string-ascii 50),
    thickness-mm: uint,
    area-sqm: uint,
    installation-date: uint,
    certification-status: bool,
    registered-at: uint
  }
)

(define-map installer-records
  { installer-address: principal }
  {
    total-projects: uint,
    certification-level: (string-ascii 30),
    registration-date: uint,
    active: bool
  }
)

(define-map foam-batches
  { batch-id: (string-ascii 50) }
  {
    manufacturer: (string-ascii 100),
    production-date: uint,
    quantity-units: uint,
    quality-rating: uint,
    registered-by: principal
  }
)

(define-read-only (get-installation (installation-id uint))
  (map-get? installations { installation-id: installation-id })
)

(define-read-only (get-installer-info (installer-address principal))
  (map-get? installer-records { installer-address: installer-address })
)

(define-read-only (get-total-installations)
  (ok (var-get total-installations))
)

(define-public (register-installer (certification-level (string-ascii 30)))
  (let ((installer tx-sender))
    (if (is-some (map-get? installer-records { installer-address: installer }))
      (err ERR-DUPLICATE-ENTRY)
      (begin
        (map-set installer-records
          { installer-address: installer }
          {
            total-projects: u0,
            certification-level: certification-level,
            registration-date: burn-block-height,
            active: true
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (register-installation
  (location (string-ascii 100))
  (foam-type (string-ascii 50))
  (thickness-mm uint)
  (area-sqm uint)
)
  (let (
    (installation-id (+ (var-get total-installations) u1))
    (installer tx-sender)
  )
    (if (is-none (map-get? installer-records { installer-address: installer }))
      (err ERR-UNAUTHORIZED)
      (begin
        (map-set installations
          { installation-id: installation-id }
          {
            owner: installer,
            location: location,
            foam-type: foam-type,
            thickness-mm: thickness-mm,
            area-sqm: area-sqm,
            installation-date: burn-block-height,
            certification-status: false,
            registered-at: burn-block-height
          }
        )
        (var-set total-installations installation-id)
        (ok installation-id)
      )
    )
  )
)

(define-public (certify-installation (installation-id uint))
  (let ((requester tx-sender))
    (if (not (is-eq requester (var-get registry-owner)))
      (err ERR-UNAUTHORIZED)
      (match (map-get? installations { installation-id: installation-id })
        installation (begin
          (map-set installations
            { installation-id: installation-id }
            (merge installation { certification-status: true })
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
    )
  )
)

(define-public (register-foam-batch
  (batch-id (string-ascii 50))
  (manufacturer (string-ascii 100))
  (quantity-units uint)
  (quality-rating uint)
)
  (if (> quality-rating u100)
    (err ERR-INVALID-INPUT)
    (begin
      (map-set foam-batches
        { batch-id: batch-id }
        {
          manufacturer: manufacturer,
          production-date: burn-block-height,
          quantity-units: quantity-units,
          quality-rating: quality-rating,
          registered-by: tx-sender
        }
      )
      (ok true)
    )
  )
)

(define-public (update-installer-status (installer principal) (active bool))
  (if (not (is-eq tx-sender (var-get registry-owner)))
    (err ERR-UNAUTHORIZED)
    (match (map-get? installer-records { installer-address: installer })
      record (begin
        (map-set installer-records
          { installer-address: installer }
          (merge record { active: active })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
