;; title: disaster_cleanup_registry
;; version: 1.0.0
;; summary: Smart contract for Disaster Cleanup Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-DUPLICATE-ENTRY u409)
(define-constant ERR-NOT-ACTIVE u410)

(define-data-var total-cleanups uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map cleanups
  { cleanup-id: uint }
  {
    location: (string-ascii 100),
    status: (string-ascii 20),
    coordinator: principal,
    volunteers: uint,
    created-at: uint,
    updated-at: uint
  }
)

(define-map coordinator-cleanups
  { coordinator: principal }
  { cleanup-ids: (list 50 uint) }
)

(define-map volunteer-records
  { volunteer: principal, cleanup-id: uint }
  { hours-contributed: uint, verified: bool }
)

(define-read-only (get-cleanup (cleanup-id uint))
  (map-get? cleanups { cleanup-id: cleanup-id })
)

(define-read-only (get-cleanup-status (cleanup-id uint))
  (match (map-get? cleanups { cleanup-id: cleanup-id })
    cleanup-data (ok (get status cleanup-data))
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-total-cleanups)
  (ok (var-get total-cleanups))
)

(define-public (register-cleanup (location (string-ascii 100)))
  (let
    (
      (cleanup-id (+ (var-get total-cleanups) u1))
    )
    (map-set cleanups
      { cleanup-id: cleanup-id }
      {
        location: location,
        status: "active",
        coordinator: tx-sender,
        volunteers: u0,
        created-at: burn-block-height,
        updated-at: burn-block-height
      }
    )
    (var-set total-cleanups cleanup-id)
    (ok cleanup-id)
  )
)

(define-public (add-volunteer (cleanup-id uint) (hours uint))
  (match (map-get? cleanups { cleanup-id: cleanup-id })
    cleanup-data
    (if (is-eq (get status cleanup-data) "active")
      (begin
        (map-set volunteer-records
          { volunteer: tx-sender, cleanup-id: cleanup-id }
          { hours-contributed: hours, verified: false }
        )
        (map-set cleanups
          { cleanup-id: cleanup-id }
          (merge cleanup-data { volunteers: (+ (get volunteers cleanup-data) u1), updated-at: burn-block-height })
        )
        (ok true)
      )
      (err ERR-NOT-ACTIVE)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (update-cleanup-status (cleanup-id uint) (new-status (string-ascii 20)))
  (match (map-get? cleanups { cleanup-id: cleanup-id })
    cleanup-data
    (if (is-eq (get coordinator cleanup-data) tx-sender)
      (begin
        (map-set cleanups
          { cleanup-id: cleanup-id }
          (merge cleanup-data { status: new-status, updated-at: burn-block-height })
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (verify-volunteer (cleanup-id uint) (volunteer principal))
  (if (is-eq tx-sender (var-get contract-owner))
    (match (map-get? volunteer-records { volunteer: volunteer, cleanup-id: cleanup-id })
      record
      (begin
        (map-set volunteer-records
          { volunteer: volunteer, cleanup-id: cleanup-id }
          (merge record { verified: true })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (close-cleanup (cleanup-id uint))
  (match (map-get? cleanups { cleanup-id: cleanup-id })
    cleanup-data
    (if (is-eq (get coordinator cleanup-data) tx-sender)
      (begin
        (map-set cleanups
          { cleanup-id: cleanup-id }
          (merge cleanup-data { status: "completed", updated-at: burn-block-height })
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)
