;; title: elevator_inspection_registry
;; version: 1.0.0
;; summary: Smart contract for Elevator Inspection Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-STATUS u400)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var next-elevator-id uint u0)
(define-data-var next-inspection-id uint u0)

(define-map elevators
  { elevator-id: uint }
  { 
    building-address: (string-ascii 100),
    owner: principal,
    floor-count: uint,
    created-at: uint,
    last-inspection-id: uint
  }
)

(define-map inspections
  { inspection-id: uint }
  {
    elevator-id: uint,
    inspector: principal,
    status: (string-ascii 20),
    notes: (string-ascii 200),
    inspection-date: uint,
    next-due-date: uint,
    passed: bool
  }
)

(define-map inspector-credentials
  { inspector: principal }
  { certified: bool, expiry-block: uint }
)

(define-read-only (get-elevator (elevator-id uint))
  (map-get? elevators { elevator-id: elevator-id })
)

(define-read-only (get-inspection (inspection-id uint))
  (map-get? inspections { inspection-id: inspection-id })
)

(define-read-only (is-inspector-certified (inspector principal))
  (let ((cred (map-get? inspector-credentials { inspector: inspector })))
    (if (is-none cred)
      false
      (let ((credential (unwrap-panic cred)))
        (and (get certified credential) (> (get expiry-block credential) burn-block-height))
      )
    )
  )
)

(define-public (register-elevator (building-address (string-ascii 100)) (floor-count uint))
  (let ((elevator-id (var-get next-elevator-id)))
    (map-set elevators
      { elevator-id: elevator-id }
      {
        building-address: building-address,
        owner: tx-sender,
        floor-count: floor-count,
        created-at: burn-block-height,
        last-inspection-id: u0
      }
    )
    (var-set next-elevator-id (+ elevator-id u1))
    (ok elevator-id)
  )
)

(define-public (certify-inspector (inspector principal) (expiry-blocks uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (begin
      (map-set inspector-credentials
        { inspector: inspector }
        { certified: true, expiry-block: (+ burn-block-height expiry-blocks) }
      )
      (ok true)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (submit-inspection (elevator-id uint) (status (string-ascii 20)) (notes (string-ascii 200)) (passed bool))
  (if (not (is-inspector-certified tx-sender))
    (err ERR-UNAUTHORIZED)
    (let ((elevator (map-get? elevators { elevator-id: elevator-id })))
      (if (is-none elevator)
        (err ERR-NOT-FOUND)
        (let ((inspection-id (var-get next-inspection-id)))
          (map-set inspections
            { inspection-id: inspection-id }
            {
              elevator-id: elevator-id,
              inspector: tx-sender,
              status: status,
              notes: notes,
              inspection-date: burn-block-height,
              next-due-date: (+ burn-block-height u157680),
              passed: passed
            }
          )
          (map-set elevators
            { elevator-id: elevator-id }
            (merge (unwrap-panic elevator) { last-inspection-id: inspection-id })
          )
          (var-set next-inspection-id (+ inspection-id u1))
          (ok inspection-id)
        )
      )
    )
  )
)

(define-public (revoke-inspector-certification (inspector principal))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (begin
      (map-set inspector-credentials
        { inspector: inspector }
        { certified: false, expiry-block: u0 }
      )
      (ok true)
    )
    (err ERR-UNAUTHORIZED)
  )
)
