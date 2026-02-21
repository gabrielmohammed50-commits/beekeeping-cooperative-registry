;; title: beekeeping_cooperative_registry
;; version: 1.0.0
;; summary: Smart contract for Beekeeping Cooperative Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-cooperatives uint u0)

(define-map cooperatives
  { coop-id: uint }
  { name: (string-ascii 64), location: (string-ascii 128), owner: principal, registered-block: uint, hive-count: uint, is-active: bool }
)

(define-map beekeepers
  { beekeeper-id: uint }
  { name: (string-ascii 64), coop-id: uint, certification-level: uint, registration-block: uint }
)

(define-map coop-membership
  { coop-id: uint, beekeeper-id: uint }
  { join-block: uint, status: (string-ascii 32) }
)

(define-read-only (get-cooperative (coop-id uint))
  (map-get? cooperatives { coop-id: coop-id })
)

(define-read-only (get-beekeeper (beekeeper-id uint))
  (map-get? beekeepers { beekeeper-id: beekeeper-id })
)

(define-read-only (get-membership-status (coop-id uint) (beekeeper-id uint))
  (map-get? coop-membership { coop-id: coop-id, beekeeper-id: beekeeper-id })
)

(define-public (register-cooperative (name (string-ascii 64)) (location (string-ascii 128)) (initial-hives uint))
  (let ((coop-id (+ (var-get total-cooperatives) u1)))
    (if (> (len name) u0)
      (begin
        (map-set cooperatives
          { coop-id: coop-id }
          { name: name, location: location, owner: tx-sender, registered-block: burn-block-height, hive-count: initial-hives, is-active: true }
        )
        (var-set total-cooperatives coop-id)
        (ok coop-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (register-beekeeper (name (string-ascii 64)) (coop-id uint) (certification-level uint))
  (if (is-some (map-get? cooperatives { coop-id: coop-id }))
    (let ((beekeeper-id (+ (var-get total-cooperatives) u1000)))
      (begin
        (map-set beekeepers
          { beekeeper-id: beekeeper-id }
          { name: name, coop-id: coop-id, certification-level: certification-level, registration-block: burn-block-height }
        )
        (ok beekeeper-id)
      )
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (add-member-to-cooperative (coop-id uint) (beekeeper-id uint))
  (if (and (is-some (map-get? cooperatives { coop-id: coop-id })) (is-some (map-get? beekeepers { beekeeper-id: beekeeper-id })))
    (if (is-none (map-get? coop-membership { coop-id: coop-id, beekeeper-id: beekeeper-id }))
      (begin
        (map-set coop-membership
          { coop-id: coop-id, beekeeper-id: beekeeper-id }
          { join-block: burn-block-height, status: "active" }
        )
        (ok true)
      )
      (err ERR-ALREADY-EXISTS)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (update-hive-count (coop-id uint) (new-hive-count uint))
  (let ((coop (map-get? cooperatives { coop-id: coop-id })))
    (if (is-some coop)
      (if (is-eq (get owner (unwrap! coop (err ERR-NOT-FOUND))) tx-sender)
        (begin
          (map-set cooperatives
            { coop-id: coop-id }
            (merge (unwrap! coop (err ERR-NOT-FOUND)) { hive-count: new-hive-count })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-cooperative (coop-id uint))
  (let ((coop (map-get? cooperatives { coop-id: coop-id })))
    (if (is-some coop)
      (if (is-eq (get owner (unwrap! coop (err ERR-NOT-FOUND))) tx-sender)
        (begin
          (map-set cooperatives
            { coop-id: coop-id }
            (merge (unwrap! coop (err ERR-NOT-FOUND)) { is-active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
