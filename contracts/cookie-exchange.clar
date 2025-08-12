;; Digital Cookie Exchange Club
;; Core contract for neighbor cookie/treat coordination

(define-constant ERR_NOT_OWNER (err u100))
(define-constant ERR_RECIPE_NOT_FOUND (err u101))
(define-constant ERR_INVALID_PICKUP (err u102))
(define-constant ERR_ALREADY_SCHEDULED (err u103))

;; Recipe data structure
(define-map recipes
  { recipe-id: uint }
  {
    baker: principal,
    name: (string-ascii 50),
    allergens: (string-ascii 100),
    available-quantity: uint,
    pickup-location: (string-ascii 100),
    created-at: uint
  })

;; Pickup scheduling
(define-map pickup-schedule
  { recipe-id: uint, requester: principal }
  {
    pickup-time: uint,
    quantity: uint,
    scheduled-at: uint
  })

(define-data-var recipe-counter uint u0)

;; Share a recipe with allergy information
(define-public (share-recipe (name (string-ascii 50)) (allergens (string-ascii 100)) (quantity uint) (location (string-ascii 100)))
  (let ((recipe-id (+ (var-get recipe-counter) u1)))
    (map-set recipes
      { recipe-id: recipe-id }
      {
        baker: tx-sender,
        name: name,
        allergens: allergens,
        available-quantity: quantity,
        pickup-location: location,
        created-at: stacks-block-height
      })
    (var-set recipe-counter recipe-id)
    (ok recipe-id)))

;; Schedule pickup for treats
(define-public (schedule-pickup (recipe-id uint) (pickup-time uint) (quantity uint))
  (let ((recipe (unwrap! (map-get? recipes { recipe-id: recipe-id }) ERR_RECIPE_NOT_FOUND)))
    (asserts! (>= (get available-quantity recipe) quantity) ERR_INVALID_PICKUP)
    (asserts! (is-none (map-get? pickup-schedule { recipe-id: recipe-id, requester: tx-sender })) ERR_ALREADY_SCHEDULED)

    (map-set pickup-schedule
      { recipe-id: recipe-id, requester: tx-sender }
      {
        pickup-time: pickup-time,
        quantity: quantity,
        scheduled-at: stacks-block-height
      })

    (map-set recipes
      { recipe-id: recipe-id }
      (merge recipe { available-quantity: (- (get available-quantity recipe) quantity) }))

    (ok true)))

;; Update available quantity (baker only)
(define-public (update-quantity (recipe-id uint) (new-quantity uint))
  (let ((recipe (unwrap! (map-get? recipes { recipe-id: recipe-id }) ERR_RECIPE_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get baker recipe)) ERR_NOT_OWNER)
    (map-set recipes
      { recipe-id: recipe-id }
      (merge recipe { available-quantity: new-quantity }))
    (ok true)))

;; Read-only functions
(define-read-only (get-recipe (recipe-id uint))
  (map-get? recipes { recipe-id: recipe-id }))

(define-read-only (get-pickup-info (recipe-id uint) (requester principal))
  (map-get? pickup-schedule { recipe-id: recipe-id, requester: requester }))

(define-read-only (get-recipe-count)
  (var-get recipe-counter))
