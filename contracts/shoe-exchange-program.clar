;; Basic Shoe Size Exchange Contract
;; Children's footwear sharing system with size listings and condition tracking

(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_SHOE_NOT_FOUND (err u101))
(define-constant ERR_INVALID_SIZE (err u102))
(define-constant ERR_INVALID_CONDITION (err u103))

(define-data-var next-shoe-id uint u1)

(define-map shoes
  { shoe-id: uint }
  {
    owner: principal,
    size: uint,
    condition: (string-ascii 20),
    brand: (string-ascii 50),
    color: (string-ascii 20),
    available: bool,
    listed-at: uint
  }
)

(define-map size-listings
  { size: uint }
  { count: uint }
)

(define-read-only (get-shoe (shoe-id uint))
  (map-get? shoes { shoe-id: shoe-id })
)

(define-read-only (get-shoes-by-size (size uint))
  (map-get? size-listings { size: size })
)

(define-read-only (is-valid-condition (condition (string-ascii 20)))
  (or (is-eq condition "new")
      (is-eq condition "excellent")
      (is-eq condition "good")
      (is-eq condition "fair"))
)

(define-public (list-shoe (size uint) (condition (string-ascii 20)) (brand (string-ascii 50)) (color (string-ascii 20)))
  (let ((shoe-id (var-get next-shoe-id)))
    (asserts! (and (>= size u1) (<= size u50)) ERR_INVALID_SIZE)
    (asserts! (is-valid-condition condition) ERR_INVALID_CONDITION)

    (map-set shoes
      { shoe-id: shoe-id }
      {
        owner: tx-sender,
        size: size,
        condition: condition,
        brand: brand,
        color: color,
        available: true,
        listed-at: stacks-block-height
      }
    )

    (map-set size-listings
      { size: size }
      { count: (+ (default-to u0 (get count (map-get? size-listings { size: size }))) u1) }
    )

    (var-set next-shoe-id (+ shoe-id u1))
    (ok shoe-id)
  )
)

(define-public (update-availability (shoe-id uint) (available bool))
  (let ((shoe (unwrap! (map-get? shoes { shoe-id: shoe-id }) ERR_SHOE_NOT_FOUND)))
    (asserts! (is-eq (get owner shoe) tx-sender) ERR_UNAUTHORIZED)

    (map-set shoes
      { shoe-id: shoe-id }
      (merge shoe { available: available })
    )
    (ok true)
  )
)

(define-public (transfer-shoe (shoe-id uint) (new-owner principal))
  (let ((shoe (unwrap! (map-get? shoes { shoe-id: shoe-id }) ERR_SHOE_NOT_FOUND)))
    (asserts! (is-eq (get owner shoe) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get available shoe) ERR_UNAUTHORIZED)

    (map-set shoes
      { shoe-id: shoe-id }
      (merge shoe {
        owner: new-owner,
        available: false,
        listed-at: stacks-block-height
      })
    )
    (ok true)
  )
)
