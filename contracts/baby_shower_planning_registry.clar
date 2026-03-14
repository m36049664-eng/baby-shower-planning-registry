;; title: baby_shower_planning_registry
;; version: 1.0.0
;; summary: Smart contract for Baby Shower Planning Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-GIFT-CLAIMED u410)

(define-data-var registry-counter uint u0)

(define-map registries
  { registry-id: uint }
  {
    organizer: principal,
    event-name: (string-ascii 100),
    event-date: uint,
    guest-count: uint,
    created-at: uint,
    is-active: bool
  }
)

(define-map registry-gifts
  { registry-id: uint, gift-id: uint }
  {
    gift-name: (string-ascii 100),
    description: (string-ascii 256),
    price: uint,
    quantity: uint,
    claimed-by: (optional principal),
    claimed-at: (optional uint)
  }
)

(define-map gift-counter
  { registry-id: uint }
  { count: uint }
)

(define-read-only (get-registry (registry-id uint))
  (map-get? registries { registry-id: registry-id })
)

(define-read-only (get-gift (registry-id uint) (gift-id uint))
  (map-get? registry-gifts { registry-id: registry-id, gift-id: gift-id })
)

(define-read-only (get-next-registry-id)
  (var-get registry-counter)
)

(define-public (create-registry (event-name (string-ascii 100)) (event-date uint) (guest-count uint))
  (let
    (
      (new-id (var-get registry-counter))
    )
    (if (> event-date burn-block-height)
      (begin
        (map-set registries
          { registry-id: new-id }
          {
            organizer: tx-sender,
            event-name: event-name,
            event-date: event-date,
            guest-count: guest-count,
            created-at: burn-block-height,
            is-active: true
          }
        )
        (map-set gift-counter { registry-id: new-id } { count: u0 })
        (var-set registry-counter (+ new-id u1))
        (ok new-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (add-gift (registry-id uint) (gift-name (string-ascii 100)) (description (string-ascii 256)) (price uint) (quantity uint))
  (let
    (
      (registry (map-get? registries { registry-id: registry-id }))
      (gift-counter-val (map-get? gift-counter { registry-id: registry-id }))
    )
    (if (is-none registry)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get organizer (unwrap! registry (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (let ((current-count (get count (unwrap! gift-counter-val (err ERR-NOT-FOUND)))))
            (map-set registry-gifts
              { registry-id: registry-id, gift-id: current-count }
              {
                gift-name: gift-name,
                description: description,
                price: price,
                quantity: quantity,
                claimed-by: none,
                claimed-at: none
              }
            )
            (map-set gift-counter { registry-id: registry-id } { count: (+ current-count u1) })
            (ok current-count)
          )
        )
      )
    )
  )
)

(define-public (claim-gift (registry-id uint) (gift-id uint))
  (let
    (
      (gift (map-get? registry-gifts { registry-id: registry-id, gift-id: gift-id }))
    )
    (if (is-none gift)
      (err ERR-NOT-FOUND)
      (let ((gift-data (unwrap! gift (err ERR-NOT-FOUND))))
        (if (is-some (get claimed-by gift-data))
          (err ERR-GIFT-CLAIMED)
          (begin
            (map-set registry-gifts
              { registry-id: registry-id, gift-id: gift-id }
              (merge gift-data { claimed-by: (some tx-sender), claimed-at: (some burn-block-height) })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (close-registry (registry-id uint))
  (let
    (
      (registry (map-get? registries { registry-id: registry-id }))
    )
    (if (is-none registry)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get organizer (unwrap! registry (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set registries
            { registry-id: registry-id }
            (merge (unwrap! registry (err ERR-NOT-FOUND)) { is-active: false })
          )
          (ok true)
        )
      )
    )
  )
)
