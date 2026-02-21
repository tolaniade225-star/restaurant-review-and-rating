;; title: restaurant_review_and_rating
;; version: 1.0.0
;; summary: Smart contract for Restaurant Review and Rating

;; Error codes
(define-constant ERR-NOT-FOUND (err u100))
(define-constant ERR-UNAUTHORIZED (err u101))
(define-constant ERR-INVALID-RATING (err u102))
(define-constant ERR-ALREADY-REVIEWED (err u103))
(define-constant ERR-INVALID-RESTAURANT (err u104))
(define-constant ERR-REVIEW-NOT-FOUND (err u105))

;; Data structures
(define-map restaurants
  { restaurant-id: uint }
  {
    name: (string-ascii 256),
    address: (string-ascii 256),
    owner: principal,
    created-at: uint,
    cuisine-type: (string-ascii 64),
    average-rating: uint,
    total-reviews: uint
  }
)

(define-map reviews
  { review-id: uint }
  {
    restaurant-id: uint,
    reviewer: principal,
    rating: uint,
    comment: (string-ascii 512),
    created-at: uint,
    helpful-count: uint
  }
)

(define-map user-restaurant-reviews
  { reviewer: principal, restaurant-id: uint }
  { review-id: uint }
)

(define-map review-helpful
  { review-id: uint, user: principal }
  { marked-helpful: bool }
)

;; Data variables
(define-data-var next-restaurant-id uint u1)
(define-data-var next-review-id uint u1)
(define-data-var contract-owner principal tx-sender)

;; Register a new restaurant
(define-public (register-restaurant (name (string-ascii 256)) (address (string-ascii 256)) (cuisine-type (string-ascii 64)))
  (let
    (
      (restaurant-id (var-get next-restaurant-id))
    )
    (map-insert restaurants
      { restaurant-id: restaurant-id }
      {
        name: name,
        address: address,
        owner: tx-sender,
        created-at: burn-block-height,
        cuisine-type: cuisine-type,
        average-rating: u0,
        total-reviews: u0
      }
    )
    (var-set next-restaurant-id (+ restaurant-id u1))
    (ok restaurant-id)
  )
)

;; Submit a review for a restaurant
(define-public (submit-review (restaurant-id uint) (rating uint) (comment (string-ascii 512)))
  (if (< rating u1)
    (err ERR-INVALID-RATING)
    (if (> rating u5)
      (err ERR-INVALID-RATING)
      (if (is-none (map-get? restaurants { restaurant-id: restaurant-id }))
        (err ERR-INVALID-RESTAURANT)
        (if (is-some (map-get? user-restaurant-reviews { reviewer: tx-sender, restaurant-id: restaurant-id }))
          (err ERR-ALREADY-REVIEWED)
          (let
            (
              (review-id (var-get next-review-id))
              (restaurant (unwrap-panic (map-get? restaurants { restaurant-id: restaurant-id })))
              (new-total-reviews (+ (get total-reviews restaurant) u1))
              (new-average-rating (/ (+ (* (get average-rating restaurant) (get total-reviews restaurant)) rating) new-total-reviews))
            )
            (map-insert reviews
              { review-id: review-id }
              {
                restaurant-id: restaurant-id,
                reviewer: tx-sender,
                rating: rating,
                comment: comment,
                created-at: burn-block-height,
                helpful-count: u0
              }
            )
            (map-insert user-restaurant-reviews
              { reviewer: tx-sender, restaurant-id: restaurant-id }
              { review-id: review-id }
            )
            (map-set restaurants
              { restaurant-id: restaurant-id }
              (merge restaurant { average-rating: new-average-rating, total-reviews: new-total-reviews })
            )
            (var-set next-review-id (+ review-id u1))
            (ok review-id)
          )
        )
      )
    )
  )
)

;; Mark a review as helpful
(define-public (mark-review-helpful (review-id uint))
  (if (is-none (map-get? reviews { review-id: review-id }))
    (err ERR-REVIEW-NOT-FOUND)
    (if (is-some (map-get? review-helpful { review-id: review-id, user: tx-sender }))
      (ok u0)
      (let
        (
          (review (unwrap-panic (map-get? reviews { review-id: review-id })))
        )
        (map-insert review-helpful
          { review-id: review-id, user: tx-sender }
          { marked-helpful: true }
        )
        (map-set reviews
          { review-id: review-id }
          (merge review { helpful-count: (+ (get helpful-count review) u1) })
        )
        (ok u1)
      )
    )
  )
)

;; Get restaurant details
(define-read-only (get-restaurant (restaurant-id uint))
  (map-get? restaurants { restaurant-id: restaurant-id })
)

;; Get review details
(define-read-only (get-review (review-id uint))
  (map-get? reviews { review-id: review-id })
)

;; Get user's review for a restaurant
(define-read-only (get-user-review (reviewer principal) (restaurant-id uint))
  (map-get? user-restaurant-reviews { reviewer: reviewer, restaurant-id: restaurant-id })
)

;; Get average rating for a restaurant
(define-read-only (get-restaurant-average-rating (restaurant-id uint))
  (match (map-get? restaurants { restaurant-id: restaurant-id })
    restaurant (ok (get average-rating restaurant))
    (err ERR-NOT-FOUND)
  )
)

;; Update restaurant details (owner only)
(define-public (update-restaurant (restaurant-id uint) (name (string-ascii 256)) (address (string-ascii 256)))
  (match (map-get? restaurants { restaurant-id: restaurant-id })
    restaurant
    (if (is-eq (get owner restaurant) tx-sender)
      (begin
        (map-set restaurants
          { restaurant-id: restaurant-id }
          (merge restaurant { name: name, address: address })
        )
        (ok u1)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)
