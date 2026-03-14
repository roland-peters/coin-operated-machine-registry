;; title: coin_operated_machine_registry
;; version: 1.0.0
;; summary: Smart contract for Coin Operated Machine Registry

;; Error codes
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)

;; Data structures
(define-map machines
  { machine-id: uint }
  {
    owner: principal,
    location: (string-ascii 100),
    machine-type: (string-ascii 50),
    coin-count: uint,
    status: (string-ascii 20),
    created-at: uint,
    last-serviced: uint
  }
)

(define-map machine-earnings
  { machine-id: uint }
  {
    total-coins: uint,
    total-value: uint,
    last-collection: uint
  }
)

(define-data-var next-machine-id uint u1)
(define-data-var total-machines uint u0)

;; Register a new coin operated machine
(define-public (register-machine (location (string-ascii 100)) (machine-type (string-ascii 50)))
  (let ((machine-id (var-get next-machine-id)))
    (if (> (len location) u0)
      (begin
        (map-set machines
          { machine-id: machine-id }
          {
            owner: tx-sender,
            location: location,
            machine-type: machine-type,
            coin-count: u0,
            status: "active",
            created-at: burn-block-height,
            last-serviced: burn-block-height
          }
        )
        (map-set machine-earnings
          { machine-id: machine-id }
          {
            total-coins: u0,
            total-value: u0,
            last-collection: burn-block-height
          }
        )
        (var-set next-machine-id (+ machine-id u1))
        (var-set total-machines (+ (var-get total-machines) u1))
        (ok machine-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

;; Record coins deposited into a machine
(define-public (deposit-coins (machine-id uint) (coin-amount uint) (coin-value uint))
  (let ((machine (map-get? machines { machine-id: machine-id })))
    (if (is-some machine)
      (let ((current-machine (unwrap! machine (err ERR-NOT-FOUND))))
        (if (is-eq tx-sender (get owner current-machine))
          (begin
            (map-set machines
              { machine-id: machine-id }
              (merge current-machine { coin-count: (+ (get coin-count current-machine) coin-amount) })
            )
            (let ((earnings (map-get? machine-earnings { machine-id: machine-id })))
              (if (is-some earnings)
                (let ((current-earnings (unwrap! earnings (err ERR-NOT-FOUND))))
                  (map-set machine-earnings
                    { machine-id: machine-id }
                    {
                      total-coins: (+ (get total-coins current-earnings) coin-amount),
                      total-value: (+ (get total-value current-earnings) coin-value),
                      last-collection: burn-block-height
                    }
                  )
                  (ok true)
                )
                (err ERR-NOT-FOUND)
              )
            )
          )
          (err ERR-UNAUTHORIZED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

;; Service a machine and reset coin count
(define-public (service-machine (machine-id uint))
  (let ((machine (map-get? machines { machine-id: machine-id })))
    (if (is-some machine)
      (let ((current-machine (unwrap! machine (err ERR-NOT-FOUND))))
        (if (is-eq tx-sender (get owner current-machine))
          (begin
            (map-set machines
              { machine-id: machine-id }
              (merge current-machine { coin-count: u0, last-serviced: burn-block-height })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

;; Update machine status
(define-public (update-machine-status (machine-id uint) (new-status (string-ascii 20)))
  (let ((machine (map-get? machines { machine-id: machine-id })))
    (if (is-some machine)
      (let ((current-machine (unwrap! machine (err ERR-NOT-FOUND))))
        (if (is-eq tx-sender (get owner current-machine))
          (begin
            (map-set machines
              { machine-id: machine-id }
              (merge current-machine { status: new-status })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

;; Read-only: Get machine details
(define-read-only (get-machine (machine-id uint))
  (map-get? machines { machine-id: machine-id })
)

;; Read-only: Get machine earnings
(define-read-only (get-machine-earnings (machine-id uint))
  (map-get? machine-earnings { machine-id: machine-id })
)

;; Read-only: Get total machines registered
(define-read-only (get-total-machines)
  (ok (var-get total-machines))
)
