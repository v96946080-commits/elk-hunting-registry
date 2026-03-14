;; title: elk_hunting_registry
;; version: 1.0.0
;; summary: Smart contract for Elk Hunting Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant ERR-SEASON-CLOSED u401)
(define-constant ERR-QUOTA-EXCEEDED u402)

(define-data-var total-hunters uint u0)
(define-data-var season-active bool true)
(define-data-var quota-remaining uint u100)

(define-map hunters
  { hunter-id: principal }
  {
    name: (string-ascii 50),
    license-number: (string-ascii 20),
    registered-at: uint,
    kills-count: uint,
    license-valid: bool
  }
)

(define-map kill-records
  { kill-id: uint }
  {
    hunter: principal,
    weight: uint,
    location: (string-ascii 100),
    recorded-at: uint,
    verified: bool
  }
)

(define-map kill-counter
  { hunter-id: principal }
  { count: uint }
)

(define-read-only (get-hunter-info (hunter principal))
  (map-get? hunters { hunter-id: hunter })
)

(define-read-only (is-license-valid (hunter principal))
  (match (map-get? hunters { hunter-id: hunter })
    hunter-data (ok (get license-valid hunter-data))
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-season-status)
  (ok {
    active: (var-get season-active),
    quota-remaining: (var-get quota-remaining),
    total-hunters: (var-get total-hunters)
  })
)

(define-public (register-hunter (license-number (string-ascii 20)) (name (string-ascii 50)))
  (let ((hunter-principal tx-sender))
    (if (is-some (map-get? hunters { hunter-id: hunter-principal }))
      (err ERR-UNAUTHORIZED)
      (begin
        (map-set hunters
          { hunter-id: hunter-principal }
          {
            name: name,
            license-number: license-number,
            registered-at: burn-block-height,
            kills-count: u0,
            license-valid: true
          }
        )
        (var-set total-hunters (+ (var-get total-hunters) u1))
        (map-set kill-counter { hunter-id: hunter-principal } { count: u0 })
        (ok true)
      )
    )
  )
)

(define-public (record-kill (weight uint) (location (string-ascii 100)))
  (let ((hunter-principal tx-sender))
    (if (not (var-get season-active))
      (err ERR-SEASON-CLOSED)
      (if (is-eq (var-get quota-remaining) u0)
        (err ERR-QUOTA-EXCEEDED)
        (match (map-get? hunters { hunter-id: hunter-principal })
          hunter-data
          (if (not (get license-valid hunter-data))
            (err ERR-INVALID-LICENSE)
            (let ((new-kill-id (+ (get kills-count hunter-data) u1)))
              (map-set kill-records
                { kill-id: new-kill-id }
                {
                  hunter: hunter-principal,
                  weight: weight,
                  location: location,
                  recorded-at: burn-block-height,
                  verified: false
                }
              )
              (map-set hunters
                { hunter-id: hunter-principal }
                (merge hunter-data { kills-count: new-kill-id })
              )
              (var-set quota-remaining (- (var-get quota-remaining) u1))
              (ok new-kill-id)
            )
          )
          (err ERR-NOT-FOUND)
        )
      )
    )
  )
)

(define-public (verify-kill (kill-id uint))
  (match (map-get? kill-records { kill-id: kill-id })
    kill-data
    (begin
      (map-set kill-records
        { kill-id: kill-id }
        (merge kill-data { verified: true })
      )
      (ok true)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (revoke-license (hunter principal))
  (match (map-get? hunters { hunter-id: hunter })
    hunter-data
    (begin
      (map-set hunters
        { hunter-id: hunter }
        (merge hunter-data { license-valid: false })
      )
      (ok true)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (update-season-status (active bool) (new-quota uint))
  (begin
    (var-set season-active active)
    (var-set quota-remaining new-quota)
    (ok true)
  )
)
