;; title: talent_agency_artist_management
;; version: 1.0.0
;; summary: Smart contract for Talent Agency Artist Management

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u1))
(define-constant ERR-UNAUTHORIZED (err u2))
(define-constant ERR-INVALID-INPUT (err u3))
(define-constant ERR-ARTIST-EXISTS (err u4))
(define-constant ERR-INSUFFICIENT-BALANCE (err u5))
(define-constant ERR-CONTRACT-NOT-OWNER (err u6))

(define-map artists
  { artist-id: uint }
  {
    name: (string-ascii 256),
    genre: (string-ascii 128),
    manager: principal,
    commission-rate: uint,
    active: bool,
    joined-at: uint,
    total-earnings: uint
  }
)

(define-map artist-contracts
  { contract-id: uint }
  {
    artist-id: uint,
    client-name: (string-ascii 256),
    event-type: (string-ascii 128),
    event-date: uint,
    compensation: uint,
    status: (string-ascii 32),
    created-at: uint
  }
)

(define-map manager-artists
  { manager: principal }
  { artist-ids: (list 100 uint) }
)

(define-map artist-balance
  { artist-id: uint }
  { balance: uint }
)

(define-data-var next-artist-id uint u0)
(define-data-var next-contract-id uint u0)
(define-data-var total-artists uint u0)

(define-public (register-artist (name (string-ascii 256)) (genre (string-ascii 128)) (manager principal) (commission-rate uint))
  (begin
    (asserts! (and (> (len name) u0) (< commission-rate u101)) ERR-INVALID-INPUT)
    (let ((artist-id (var-get next-artist-id)))
      (map-set artists
        { artist-id: artist-id }
        {
          name: name,
          genre: genre,
          manager: manager,
          commission-rate: commission-rate,
          active: true,
          joined-at: burn-block-height,
          total-earnings: u0
        }
      )
      (var-set next-artist-id (+ artist-id u1))
      (var-set total-artists (+ (var-get total-artists) u1))
      (ok artist-id)
    )
  )
)

(define-public (create-artist-contract (artist-id uint) (client-name (string-ascii 256)) (event-type (string-ascii 128)) (event-date uint) (compensation uint))
  (begin
    (asserts! (is-some (map-get? artists { artist-id: artist-id })) ERR-NOT-FOUND)
    (asserts! (> compensation u0) ERR-INVALID-INPUT)
    (let ((contract-id (var-get next-contract-id)))
      (map-set artist-contracts
        { contract-id: contract-id }
        {
          artist-id: artist-id,
          client-name: client-name,
          event-type: event-type,
          event-date: event-date,
          compensation: compensation,
          status: "pending",
          created-at: burn-block-height
        }
      )
      (var-set next-contract-id (+ contract-id u1))
      (ok contract-id)
    )
  )
)

(define-public (approve-contract (contract-id uint))
  (begin
    (asserts! (is-some (map-get? artist-contracts { contract-id: contract-id })) ERR-NOT-FOUND)
    (let ((contract-data (unwrap! (map-get? artist-contracts { contract-id: contract-id }) ERR-NOT-FOUND)))
      (map-set artist-contracts
        { contract-id: contract-id }
        (merge contract-data { status: "approved" })
      )
      (ok true)
    )
  )
)

(define-public (process-payment (contract-id uint))
  (begin
    (asserts! (is-some (map-get? artist-contracts { contract-id: contract-id })) ERR-NOT-FOUND)
    (let (
      (contract-data (unwrap! (map-get? artist-contracts { contract-id: contract-id }) ERR-NOT-FOUND))
      (artist-data (unwrap! (map-get? artists { artist-id: (get artist-id (unwrap! (map-get? artist-contracts { contract-id: contract-id }) ERR-NOT-FOUND)) }) ERR-NOT-FOUND))
      (compensation (get compensation (unwrap! (map-get? artist-contracts { contract-id: contract-id }) ERR-NOT-FOUND)))
      (commission (/ (* (get compensation (unwrap! (map-get? artist-contracts { contract-id: contract-id }) ERR-NOT-FOUND)) (get commission-rate artist-data)) u100))
      (artist-payment (- (get compensation (unwrap! (map-get? artist-contracts { contract-id: contract-id }) ERR-NOT-FOUND)) (/ (* (get compensation (unwrap! (map-get? artist-contracts { contract-id: contract-id }) ERR-NOT-FOUND)) (get commission-rate artist-data)) u100)))
    )
      (asserts! (is-eq (get status contract-data) "approved") ERR-INVALID-INPUT)
      (let ((current-balance (get balance (default-to { balance: u0 } (map-get? artist-balance { artist-id: (get artist-id contract-data) })))))
        (map-set artist-balance
          { artist-id: (get artist-id contract-data) }
          { balance: (+ current-balance artist-payment) }
        )
        (map-set artists
          { artist-id: (get artist-id contract-data) }
          (merge artist-data { total-earnings: (+ (get total-earnings artist-data) compensation) })
        )
        (map-set artist-contracts
          { contract-id: contract-id }
          (merge contract-data { status: "paid" })
        )
      )
      (ok true)
    )
  )
)

(define-public (update-artist-status (artist-id uint) (active bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (is-some (map-get? artists { artist-id: artist-id })) ERR-NOT-FOUND)
    (let ((artist-data (unwrap! (map-get? artists { artist-id: artist-id }) ERR-NOT-FOUND)))
      (map-set artists
        { artist-id: artist-id }
        (merge artist-data { active: active })
      )
      (ok true)
    )
  )
)

(define-public (withdraw-artist-balance (artist-id uint) (amount uint))
  (begin
    (asserts! (is-some (map-get? artists { artist-id: artist-id })) ERR-NOT-FOUND)
    (let ((current-balance (get balance (default-to { balance: u0 } (map-get? artist-balance { artist-id: artist-id })))))
      (asserts! (>= current-balance amount) ERR-INSUFFICIENT-BALANCE)
      (map-set artist-balance
        { artist-id: artist-id }
        { balance: (- current-balance amount) }
      )
      (ok amount)
    )
  )
)

(define-read-only (get-artist (artist-id uint))
  (map-get? artists { artist-id: artist-id })
)

(define-read-only (get-artist-contract (contract-id uint))
  (map-get? artist-contracts { contract-id: contract-id })
)

(define-read-only (get-artist-balance (artist-id uint))
  (get balance (default-to { balance: u0 } (map-get? artist-balance { artist-id: artist-id })))
)

(define-read-only (get-total-artists)
  (var-get total-artists)
)

(define-read-only (get-contract-count)
  (var-get next-contract-id)
)
