;; title: handyman_service_registry
;; version: 1.0.0
;; summary: Smart contract for Handyman Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-SERVICE-NOT-ACTIVE u503)

(define-data-var next-handyman-id uint u1)
(define-data-var next-service-id uint u1)

(define-map handymen
  { id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    email: (string-ascii 100),
    phone: (string-ascii 20),
    hourly-rate: uint,
    is-active: bool,
    created-at: uint,
    rating: uint
  }
)

(define-map services
  { id: uint }
  {
    handyman-id: uint,
    service-type: (string-ascii 50),
    description: (string-ascii 200),
    price: uint,
    is-available: bool,
    created-at: uint
  }
)

(define-map service-requests
  { id: uint }
  {
    service-id: uint,
    requester: principal,
    status: (string-ascii 20),
    requested-at: uint,
    completion-date: uint
  }
)

(define-read-only (get-handyman (handyman-id uint))
  (map-get? handymen { id: handyman-id })
)

(define-read-only (get-service (service-id uint))
  (map-get? services { id: service-id })
)

(define-read-only (get-next-handyman-id)
  (var-get next-handyman-id)
)

(define-public (register-handyman (name (string-ascii 100)) (email (string-ascii 100)) (phone (string-ascii 20)) (hourly-rate uint))
  (let ((handyman-id (var-get next-handyman-id)))
    (if (> (len name) u0)
      (begin
        (map-set handymen
          { id: handyman-id }
          {
            owner: tx-sender,
            name: name,
            email: email,
            phone: phone,
            hourly-rate: hourly-rate,
            is-active: true,
            created-at: burn-block-height,
            rating: u0
          }
        )
        (var-set next-handyman-id (+ handyman-id u1))
        (ok handyman-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (add-service (handyman-id uint) (service-type (string-ascii 50)) (description (string-ascii 200)) (price uint))
  (let ((handyman (map-get? handymen { id: handyman-id })))
    (if (is-none handyman)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap-panic handyman)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (let ((service-id (var-get next-service-id)))
          (map-set services
            { id: service-id }
            {
              handyman-id: handyman-id,
              service-type: service-type,
              description: description,
              price: price,
              is-available: true,
              created-at: burn-block-height
            }
          )
          (var-set next-service-id (+ service-id u1))
          (ok service-id)
        )
      )
    )
  )
)

(define-public (request-service (service-id uint) (requester principal))
  (let ((service (map-get? services { id: service-id })))
    (if (is-none service)
      (err ERR-NOT-FOUND)
      (if (not (get is-available (unwrap-panic service)))
        (err ERR-SERVICE-NOT-ACTIVE)
        (let ((request-id (var-get next-service-id)))
          (map-set service-requests
            { id: request-id }
            {
              service-id: service-id,
              requester: requester,
              status: "pending",
              requested-at: burn-block-height,
              completion-date: u0
            }
          )
          (ok request-id)
        )
      )
    )
  )
)

(define-public (deactivate-handyman (handyman-id uint))
  (let ((handyman (map-get? handymen { id: handyman-id })))
    (if (is-none handyman)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap-panic handyman)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set handymen
            { id: handyman-id }
            (merge (unwrap-panic handyman) { is-active: false })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (rate-handyman (handyman-id uint) (rating uint))
  (if (> rating u5)
    (err ERR-INVALID-INPUT)
    (let ((handyman (map-get? handymen { id: handyman-id })))
      (if (is-none handyman)
        (err ERR-NOT-FOUND)
        (begin
          (map-set handymen
            { id: handyman-id }
            (merge (unwrap-panic handyman) { rating: rating })
          )
          (ok true)
        )
      )
    )
  )
)
