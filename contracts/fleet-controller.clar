;; title: fleet-controller  
;; version: 1.0.0
;; summary: Controller handling business logic for fleet, upgrades and permissions
;; description: Shared fleet management platform with automated resource allocation and transparent usage tracking

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ASSET-NOT-FOUND (err u101))
(define-constant ERR-ASSET-IN-USE (err u102))
(define-constant ERR-INVALID-INPUT (err u103))
(define-constant ERR-NOT-OPERATOR (err u104))
(define-constant ERR-INSUFFICIENT-BALANCE (err u105))

;; Asset Status
(define-constant STATUS-AVAILABLE u1)
(define-constant STATUS-IN-USE u2)
(define-constant STATUS-MAINTENANCE u3)

;; Data Variables
(define-data-var asset-nonce uint u0)
(define-data-var booking-nonce uint u0)
(define-data-var total-assets uint u0)
(define-data-var total-bookings uint u0)
(define-data-var protocol-version uint u1)

;; Data Maps
(define-map fleet-assets
  uint
  {
    owner: principal,
    asset-type: (string-ascii 50),
    description: (string-ascii 200),
    hourly-rate: uint,
    status: uint,
    total-usage-hours: uint,
    created-at: uint
  }
)

(define-map asset-bookings
  uint
  {
    asset-id: uint,
    renter: principal,
    start-block: uint,
    end-block: uint,
    total-cost: uint,
    paid: bool,
    completed: bool
  }
)

(define-map operators
  { asset-id: uint, operator: principal }
  {
    authorized: bool,
    added-at: uint
  }
)

(define-map user-bookings
  principal
  (list 20 uint)
)

(define-map asset-earnings
  uint
  uint
)

;; Private Functions
(define-private (is-asset-owner (asset-id uint) (caller principal))
  (match (map-get? fleet-assets asset-id)
    asset (is-eq (get owner asset) caller)
    false
  )
)

(define-private (is-operator (asset-id uint) (caller principal))
  (match (map-get? operators { asset-id: asset-id, operator: caller })
    op (get authorized op)
    false
  )
)

(define-private (add-to-user-bookings (user principal) (booking-id uint))
  (let
    ((current-list (default-to (list) (map-get? user-bookings user))))
    (map-set user-bookings user (unwrap-panic (as-max-len? (append current-list booking-id) u20)))
  )
)

;; Read-Only Functions
(define-read-only (get-asset (asset-id uint))
  (map-get? fleet-assets asset-id)
)

(define-read-only (get-booking (booking-id uint))
  (map-get? asset-bookings booking-id)
)

(define-read-only (get-user-bookings (user principal))
  (map-get? user-bookings user)
)

(define-read-only (get-asset-earnings (asset-id uint))
  (default-to u0 (map-get? asset-earnings asset-id))
)

(define-read-only (get-total-assets)
  (var-get total-assets)
)

(define-read-only (get-protocol-version)
  (var-get protocol-version)
)

(define-read-only (check-operator (asset-id uint) (operator principal))
  (ok (is-operator asset-id operator))
)

;; Public Functions
(define-public (register-asset (asset-type (string-ascii 50)) (description (string-ascii 200)) (hourly-rate uint))
  (let
    ((asset-id (var-get asset-nonce)))
    (asserts! (> (len asset-type) u0) ERR-INVALID-INPUT)
    (asserts! (> hourly-rate u0) ERR-INVALID-INPUT)
    (map-set fleet-assets asset-id {
      owner: tx-sender,
      asset-type: asset-type,
      description: description,
      hourly-rate: hourly-rate,
      status: STATUS-AVAILABLE,
      total-usage-hours: u0,
      created-at: stacks-block-height
    })
    (map-set asset-earnings asset-id u0)
    (var-set asset-nonce (+ asset-id u1))
    (var-set total-assets (+ (var-get total-assets) u1))
    (ok asset-id)
  )
)

(define-public (add-operator (asset-id uint) (operator principal))
  (let
    ((asset (unwrap! (map-get? fleet-assets asset-id) ERR-ASSET-NOT-FOUND)))
    (asserts! (is-asset-owner asset-id tx-sender) ERR-NOT-AUTHORIZED)
    (map-set operators
      { asset-id: asset-id, operator: operator }
      {
        authorized: true,
        added-at: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-public (book-asset (asset-id uint) (duration-blocks uint))
  (let
    (
      (asset (unwrap! (map-get? fleet-assets asset-id) ERR-ASSET-NOT-FOUND))
      (booking-id (var-get booking-nonce))
      (total-cost (* (get hourly-rate asset) (/ duration-blocks u144)))
      (end-block (+ stacks-block-height duration-blocks))
    )
    (asserts! (is-eq (get status asset) STATUS-AVAILABLE) ERR-ASSET-IN-USE)
    (asserts! (> duration-blocks u0) ERR-INVALID-INPUT)
    (try! (stx-transfer? total-cost tx-sender (as-contract tx-sender)))
    (map-set asset-bookings booking-id {
      asset-id: asset-id,
      renter: tx-sender,
      start-block: stacks-block-height,
      end-block: end-block,
      total-cost: total-cost,
      paid: true,
      completed: false
    })
    (map-set fleet-assets asset-id (merge asset { status: STATUS-IN-USE }))
    (add-to-user-bookings tx-sender booking-id)
    (var-set booking-nonce (+ booking-id u1))
    (var-set total-bookings (+ (var-get total-bookings) u1))
    (ok booking-id)
  )
)

(define-public (complete-booking (booking-id uint))
  (let
    (
      (booking (unwrap! (map-get? asset-bookings booking-id) ERR-ASSET-NOT-FOUND))
      (asset (unwrap! (map-get? fleet-assets (get asset-id booking)) ERR-ASSET-NOT-FOUND))
      (usage-hours (/ (- (get end-block booking) (get start-block booking)) u144))
    )
    (asserts! (or
                (is-eq tx-sender (get renter booking))
                (is-asset-owner (get asset-id booking) tx-sender)
              ) ERR-NOT-AUTHORIZED)
    (asserts! (>= stacks-block-height (get end-block booking)) ERR-INVALID-INPUT)
    (map-set asset-bookings booking-id (merge booking { completed: true }))
    (map-set fleet-assets (get asset-id booking)
      (merge asset {
        status: STATUS-AVAILABLE,
        total-usage-hours: (+ (get total-usage-hours asset) usage-hours)
      })
    )
    (map-set asset-earnings (get asset-id booking)
      (+ (get-asset-earnings (get asset-id booking)) (get total-cost booking))
    )
    (try! (as-contract (stx-transfer? (get total-cost booking) tx-sender (get owner asset))))
    (ok true)
  )
)

(define-public (update-asset-status (asset-id uint) (new-status uint))
  (let
    ((asset (unwrap! (map-get? fleet-assets asset-id) ERR-ASSET-NOT-FOUND)))
    (asserts! (or
                (is-asset-owner asset-id tx-sender)
                (is-operator asset-id tx-sender)
              ) ERR-NOT-AUTHORIZED)
    (map-set fleet-assets asset-id (merge asset { status: new-status }))
    (ok true)
  )
)

(define-public (update-hourly-rate (asset-id uint) (new-rate uint))
  (let
    ((asset (unwrap! (map-get? fleet-assets asset-id) ERR-ASSET-NOT-FOUND)))
    (asserts! (is-asset-owner asset-id tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> new-rate u0) ERR-INVALID-INPUT)
    (map-set fleet-assets asset-id (merge asset { hourly-rate: new-rate }))
    (ok true)
  )
)

(define-public (upgrade-protocol (new-version uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> new-version (var-get protocol-version)) ERR-INVALID-INPUT)
    (var-set protocol-version new-version)
    (ok true)
  )
)

(define-public (transfer-asset (asset-id uint) (new-owner principal))
  (let
    ((asset (unwrap! (map-get? fleet-assets asset-id) ERR-ASSET-NOT-FOUND)))
    (asserts! (is-asset-owner asset-id tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status asset) STATUS-AVAILABLE) ERR-ASSET-IN-USE)
    (map-set fleet-assets asset-id (merge asset { owner: new-owner }))
    (ok true)
  )
)
