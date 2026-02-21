;; title: equestrian_show_registration_system
;; version: 1.0.0
;; summary: Smart contract for Equestrian Show Registration System

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-DUPLICATE-REGISTRATION u409)
(define-constant ERR-SHOW-CLOSED u403)

(define-data-var next-show-id uint u0)
(define-data-var next-registration-id uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map shows
  { show-id: uint }
  { name: (string-ascii 64), location: (string-ascii 64), registration-fee: uint, max-participants: uint, registered-count: uint, status: (string-ascii 16), created-block: uint }
)

(define-map registrations
  { registration-id: uint }
  { show-id: uint, rider: principal, horse-name: (string-ascii 64), registration-block: uint, paid: bool }
)

(define-map rider-registrations
  { show-id: uint, rider: principal }
  { registration-id: uint }
)

(define-public (create-show (name (string-ascii 64)) (location (string-ascii 64)) (fee uint) (max-participants uint))
  (let ((show-id (var-get next-show-id)))
    (if (is-eq tx-sender (var-get contract-owner))
      (begin
        (map-set shows
          { show-id: show-id }
          { name: name, location: location, registration-fee: fee, max-participants: max-participants, registered-count: u0, status: "open", created-block: burn-block-height }
        )
        (var-set next-show-id (+ show-id u1))
        (ok show-id)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (register-for-show (show-id uint) (horse-name (string-ascii 64)))
  (let ((show (map-get? shows { show-id: show-id })))
    (if (is-none show)
      (err ERR-NOT-FOUND)
      (let ((show-data (unwrap! show (err ERR-NOT-FOUND)))
            (existing-reg (map-get? rider-registrations { show-id: show-id, rider: tx-sender })))
        (if (not (is-none existing-reg))
          (err ERR-DUPLICATE-REGISTRATION)
          (if (not (is-eq (get status show-data) "open"))
            (err ERR-SHOW-CLOSED)
            (if (>= (get registered-count show-data) (get max-participants show-data))
              (err ERR-SHOW-CLOSED)
              (let ((registration-id (var-get next-registration-id)))
                (map-set registrations
                  { registration-id: registration-id }
                  { show-id: show-id, rider: tx-sender, horse-name: horse-name, registration-block: burn-block-height, paid: false }
                )
                (map-set rider-registrations
                  { show-id: show-id, rider: tx-sender }
                  { registration-id: registration-id }
                )
                (map-set shows
                  { show-id: show-id }
                  (merge show-data { registered-count: (+ (get registered-count show-data) u1) })
                )
                (var-set next-registration-id (+ registration-id u1))
                (ok registration-id)
              )
            )
          )
        )
      )
    )
  )
)

(define-public (pay-registration-fee (registration-id uint))
  (let ((reg (map-get? registrations { registration-id: registration-id })))
    (if (is-none reg)
      (err ERR-NOT-FOUND)
      (let ((reg-data (unwrap! reg (err ERR-NOT-FOUND))))
        (if (not (is-eq (get rider reg-data) tx-sender))
          (err ERR-UNAUTHORIZED)
          (let ((show (map-get? shows { show-id: (get show-id reg-data) })))
            (if (is-none show)
              (err ERR-NOT-FOUND)
              (begin
                (map-set registrations
                  { registration-id: registration-id }
                  (merge reg-data { paid: true })
                )
                (ok true)
              )
            )
          )
        )
      )
    )
  )
)

(define-public (close-show (show-id uint))
  (let ((show (map-get? shows { show-id: show-id })))
    (if (not (is-eq tx-sender (var-get contract-owner)))
      (err ERR-UNAUTHORIZED)
      (if (is-none show)
        (err ERR-NOT-FOUND)
        (begin
          (map-set shows
            { show-id: show-id }
            (merge (unwrap! show (err ERR-NOT-FOUND)) { status: "closed" })
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-show-details (show-id uint))
  (map-get? shows { show-id: show-id })
)

(define-read-only (get-registration-details (registration-id uint))
  (map-get? registrations { registration-id: registration-id })
)

(define-read-only (get-rider-registration (show-id uint) (rider principal))
  (map-get? rider-registrations { show-id: show-id, rider: rider })
)
