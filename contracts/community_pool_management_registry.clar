;; title: community_pool_management_registry
;; version: 1.0.0
;; summary: Smart contract for Community Pool Management Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-POOL-EXISTS u409)
(define-constant ERR-INSUFFICIENT-FUNDS u402)

(define-data-var next-pool-id uint u0)
(define-data-var total-pools uint u0)

(define-map pools
  { pool-id: uint }
  {
    pool-name: (string-ascii 100),
    manager: principal,
    balance: uint,
    member-count: uint,
    created-at: uint,
    is-active: bool
  }
)

(define-map pool-members
  { pool-id: uint, member: principal }
  {
    contribution: uint,
    joined-at: uint
  }
)

(define-map pool-names
  { name: (string-ascii 100) }
  { pool-id: uint }
)

(define-read-only (get-pool (pool-id uint))
  (map-get? pools { pool-id: pool-id })
)

(define-read-only (get-member-info (pool-id uint) (member principal))
  (map-get? pool-members { pool-id: pool-id, member: member })
)

(define-read-only (get-pool-by-name (name (string-ascii 100)))
  (map-get? pool-names { name: name })
)

(define-public (create-pool (name (string-ascii 100)) (initial-balance uint))
  (let
    (
      (pool-id (var-get next-pool-id))
    )
    (asserts! (> initial-balance u0) (err ERR-INVALID-AMOUNT))
    (asserts! (is-none (map-get? pool-names { name: name })) (err ERR-POOL-EXISTS))
    (map-set pools
      { pool-id: pool-id }
      {
        pool-name: name,
        manager: tx-sender,
        balance: initial-balance,
        member-count: u1,
        created-at: burn-block-height,
        is-active: true
      }
    )
    (map-set pool-names { name: name } { pool-id: pool-id })
    (map-set pool-members
      { pool-id: pool-id, member: tx-sender }
      {
        contribution: initial-balance,
        joined-at: burn-block-height
      }
    )
    (var-set next-pool-id (+ pool-id u1))
    (var-set total-pools (+ (var-get total-pools) u1))
    (ok pool-id)
  )
)

(define-public (join-pool (pool-id uint) (contribution uint))
  (let
    (
      (pool (map-get? pools { pool-id: pool-id }))
    )
    (asserts! (is-some pool) (err ERR-NOT-FOUND))
    (asserts! (> contribution u0) (err ERR-INVALID-AMOUNT))
    (let
      (
        (pool-data (unwrap! pool (err ERR-NOT-FOUND)))
      )
      (asserts! (get is-active pool-data) (err ERR-UNAUTHORIZED))
      (map-set pool-members
        { pool-id: pool-id, member: tx-sender }
        {
          contribution: contribution,
          joined-at: burn-block-height
        }
      )
      (map-set pools
        { pool-id: pool-id }
        {
          pool-name: (get pool-name pool-data),
          manager: (get manager pool-data),
          balance: (+ (get balance pool-data) contribution),
          member-count: (+ (get member-count pool-data) u1),
          created-at: (get created-at pool-data),
          is-active: true
        }
      )
      (ok true)
    )
  )
)

(define-public (withdraw-from-pool (pool-id uint) (amount uint))
  (let
    (
      (pool (map-get? pools { pool-id: pool-id }))
    )
    (asserts! (is-some pool) (err ERR-NOT-FOUND))
    (let
      (
        (pool-data (unwrap! pool (err ERR-NOT-FOUND)))
      )
      (asserts! (or (is-eq (get manager pool-data) tx-sender) (is-eq CONTRACT-OWNER tx-sender)) (err ERR-UNAUTHORIZED))
      (asserts! (<= amount (get balance pool-data)) (err ERR-INSUFFICIENT-FUNDS))
      (map-set pools
        { pool-id: pool-id }
        {
          pool-name: (get pool-name pool-data),
          manager: (get manager pool-data),
          balance: (- (get balance pool-data) amount),
          member-count: (get member-count pool-data),
          created-at: (get created-at pool-data),
          is-active: (get is-active pool-data)
        }
      )
      (ok amount)
    )
  )
)

(define-public (deactivate-pool (pool-id uint))
  (let
    (
      (pool (map-get? pools { pool-id: pool-id }))
    )
    (asserts! (is-some pool) (err ERR-NOT-FOUND))
    (let
      (
        (pool-data (unwrap! pool (err ERR-NOT-FOUND)))
      )
      (asserts! (is-eq (get manager pool-data) tx-sender) (err ERR-UNAUTHORIZED))
      (map-set pools
        { pool-id: pool-id }
        {
          pool-name: (get pool-name pool-data),
          manager: (get manager pool-data),
          balance: (get balance pool-data),
          member-count: (get member-count pool-data),
          created-at: (get created-at pool-data),
          is-active: false
        }
      )
      (ok true)
    )
  )
)
