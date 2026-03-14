;; title: deck_construction_registry
;; version: 1.0.0
;; summary: Smart contract for Deck Construction Registry

(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u403))
(define-constant ERR-INVALID-DECK (err u400))
(define-constant ERR-DUPLICATE (err u409))

(define-data-var deck-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map decks
  { deck-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    description: (string-ascii 500),
    card-count: uint,
    created-at: uint,
    updated-at: uint
  }
)

(define-map deck-cards
  { deck-id: uint, card-index: uint }
  {
    card-name: (string-ascii 100),
    rarity: (string-ascii 20),
    quantity: uint
  }
)

(define-map deck-permissions
  { deck-id: uint, user: principal }
  { can-edit: bool }
)

(define-public (register-deck (name (string-ascii 100)) (description (string-ascii 500)))
  (let
    (
      (deck-id (var-get deck-counter))
    )
    (map-set decks
      { deck-id: deck-id }
      {
        owner: tx-sender,
        name: name,
        description: description,
        card-count: u0,
        created-at: burn-block-height,
        updated-at: burn-block-height
      }
    )
    (var-set deck-counter (+ deck-id u1))
    (ok deck-id)
  )
)

(define-public (add-card (deck-id uint) (card-name (string-ascii 100)) (rarity (string-ascii 20)) (quantity uint))
  (let
    (
      (deck (map-get? decks { deck-id: deck-id }))
    )
    (if (is-none deck)
      ERR-NOT-FOUND
      (if (not (is-deck-owner deck-id tx-sender))
        ERR-UNAUTHORIZED
        (let
          (
            (current-deck (unwrap-panic deck))
            (card-index (get card-count current-deck))
          )
          (map-set deck-cards
            { deck-id: deck-id, card-index: card-index }
            {
              card-name: card-name,
              rarity: rarity,
              quantity: quantity
            }
          )
          (map-set decks
            { deck-id: deck-id }
            (merge current-deck { card-count: (+ card-index u1), updated-at: burn-block-height })
          )
          (ok card-index)
        )
      )
    )
  )
)

(define-public (grant-access (deck-id uint) (user principal))
  (if (not (is-deck-owner deck-id tx-sender))
    ERR-UNAUTHORIZED
    (begin
      (map-set deck-permissions
        { deck-id: deck-id, user: user }
        { can-edit: true }
      )
      (ok true)
    )
  )
)

(define-public (revoke-access (deck-id uint) (user principal))
  (if (not (is-deck-owner deck-id tx-sender))
    ERR-UNAUTHORIZED
    (begin
      (map-delete deck-permissions { deck-id: deck-id, user: user })
      (ok true)
    )
  )
)

(define-public (delete-deck (deck-id uint))
  (if (not (is-deck-owner deck-id tx-sender))
    ERR-UNAUTHORIZED
    (begin
      (map-delete decks { deck-id: deck-id })
      (ok true)
    )
  )
)

(define-read-only (get-deck (deck-id uint))
  (map-get? decks { deck-id: deck-id })
)

(define-read-only (get-card (deck-id uint) (card-index uint))
  (map-get? deck-cards { deck-id: deck-id, card-index: card-index })
)

(define-read-only (has-access (deck-id uint) (user principal))
  (let
    (
      (owner-check (is-deck-owner deck-id user))
      (perm-check (map-get? deck-permissions { deck-id: deck-id, user: user }))
    )
    (or owner-check (is-some perm-check))
  )
)

(define-private (is-deck-owner (deck-id uint) (user principal))
  (match (map-get? decks { deck-id: deck-id })
    deck (is-eq (get owner deck) user)
    false
  )
)
