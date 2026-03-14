;; title: day_care_van_registry
;; version: 1.0.0
;; summary: Smart contract for Day Care Van Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-VAN-EXISTS u409)

(define-data-var next-van-id uint u1)
(define-data-var total-vans uint u0)

(define-map vans
  { van-id: uint }
  {
    owner: principal,
    license-plate: (string-ascii 10),
    capacity: uint,
    status: (string-ascii 20),
    registration-date: uint,
    last-inspection: uint
  }
)

(define-map van-by-plate
  { plate: (string-ascii 10) }
  { van-id: uint }
)

(define-map inspections
  { van-id: uint }
  {
    inspector: principal,
    inspection-date: uint,
    passed: bool,
    notes: (string-ascii 100)
  }
)

(define-public (register-van (license-plate (string-ascii 10)) (capacity uint))
  (let
    (
      (van-id (var-get next-van-id))
      (existing (map-get? van-by-plate { plate: license-plate }))
    )
    (if (is-some existing)
      (err ERR-VAN-EXISTS)
      (begin
        (map-set vans
          { van-id: van-id }
          {
            owner: tx-sender,
            license-plate: license-plate,
            capacity: capacity,
            status: "active",
            registration-date: burn-block-height,
            last-inspection: u0
          }
        )
        (map-set van-by-plate
          { plate: license-plate }
          { van-id: van-id }
        )
        (var-set next-van-id (+ van-id u1))
        (var-set total-vans (+ (var-get total-vans) u1))
        (ok van-id)
      )
    )
  )
)

(define-public (update-van-status (van-id uint) (new-status (string-ascii 20)))
  (let
    ((van (map-get? vans { van-id: van-id })))
    (if (is-none van)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap! van (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (ok (map-set vans
          { van-id: van-id }
          (merge (unwrap! van (err ERR-NOT-FOUND)) { status: new-status })
        ))
      )
    )
  )
)

(define-public (record-inspection (van-id uint) (passed bool) (notes (string-ascii 100)))
  (let
    ((van (map-get? vans { van-id: van-id })))
    (if (is-none van)
      (err ERR-NOT-FOUND)
      (begin
        (map-set inspections
          { van-id: van-id }
          {
            inspector: tx-sender,
            inspection-date: burn-block-height,
            passed: passed,
            notes: notes
          }
        )
        (map-set vans
          { van-id: van-id }
          (merge (unwrap! van (err ERR-NOT-FOUND)) { last-inspection: burn-block-height })
        )
        (ok true)
      )
    )
  )
)

(define-public (deregister-van (van-id uint))
  (let
    ((van (map-get? vans { van-id: van-id })))
    (if (is-none van)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap! van (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (ok (map-set vans
          { van-id: van-id }
          (merge (unwrap! van (err ERR-NOT-FOUND)) { status: "inactive" })
        ))
      )
    )
  )
)

(define-read-only (get-van (van-id uint))
  (map-get? vans { van-id: van-id })
)

(define-read-only (get-van-by-plate (plate (string-ascii 10)))
  (map-get? van-by-plate { plate: plate })
)

(define-read-only (get-latest-inspection (van-id uint))
  (map-get? inspections { van-id: van-id })
)

(define-read-only (get-total-vans)
  (ok (var-get total-vans))
)
