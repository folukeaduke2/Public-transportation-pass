;; Public Transportation Pass Manager
;; Unified transit payment system across multiple transport modes

(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u100))
(define-constant err-insufficient-balance (err u101))
(define-constant err-invalid-subscription (err u102))
(define-constant err-not-found (err u103))
(define-constant err-expired (err u104))

(define-data-var journey-counter uint u0)
(define-data-var pass-counter uint u0)

(define-map transit-passes
  { pass-id: uint }
  {
    holder: principal,
    balance: uint,
    subscription-type: (string-ascii 20),
    subscription-expires: uint,
    created-at: uint,
    total-journeys: uint,
    total-spent: uint
  }
)

(define-map user-passes
  { user: principal }
  { pass-id: uint, active: bool }
)

(define-map journeys
  { journey-id: uint }
  {
    pass-id: uint,
    transport-mode: (string-ascii 20),
    start-location: (string-ascii 50),
    end-location: (string-ascii 50),
    start-time: uint,
    end-time: uint,
    fare: uint,
    distance: uint
  }
)

(define-map transport-providers
  { provider: principal }
  {
    name: (string-ascii 100),
    transport-type: (string-ascii 20),
    registered: bool,
    total-transactions: uint
  }
)

(define-map fare-rules
  { transport-mode: (string-ascii 20) }
  {
    base-fare: uint,
    per-km-rate: uint,
    transfer-discount: uint
  }
)

(define-map subscription-plans
  { plan-type: (string-ascii 20) }
  {
    price: uint,
    duration: uint,
    unlimited-rides: bool,
    discount-rate: uint
  }
)

(define-map usage-statistics
  { pass-id: uint }
  {
    bus-trips: uint,
    train-trips: uint,
    bike-trips: uint,
    total-distance: uint,
    avg-fare: uint
  }
)

;; Read-only functions
(define-read-only (get-pass-info (pass-id uint))
  (ok (map-get? transit-passes { pass-id: pass-id }))
)

(define-read-only (get-user-pass (user principal))
  (ok (map-get? user-passes { user: user }))
)

(define-read-only (get-journey (journey-id uint))
  (ok (map-get? journeys { journey-id: journey-id }))
)

(define-read-only (get-fare-rules (mode (string-ascii 20)))
  (ok (map-get? fare-rules { transport-mode: mode }))
)

(define-read-only (get-usage-stats (pass-id uint))
  (ok (map-get? usage-statistics { pass-id: pass-id }))
)

;; Create transit pass
(define-public (create-pass)
  (let
    (
      (pass-id (+ (var-get pass-counter) u1))
    )
    (asserts! (is-none (map-get? user-passes { user: tx-sender })) err-unauthorized)
    
    (map-set transit-passes
      { pass-id: pass-id }
      {
        holder: tx-sender,
        balance: u0,
        subscription-type: "none",
        subscription-expires: u0,
        created-at: block-height,
        total-journeys: u0,
        total-spent: u0
      }
    )
    
    (map-set user-passes
      { user: tx-sender }
      { pass-id: pass-id, active: true }
    )
    
    (map-set usage-statistics
      { pass-id: pass-id }
      {
        bus-trips: u0,
        train-trips: u0,
        bike-trips: u0,
        total-distance: u0,
        avg-fare: u0
      }
    )
    
    (var-set pass-counter pass-id)
    (ok pass-id)
  )
)

;; Add balance
(define-public (top-up (amount uint))
  (let
    (
      (user-pass (unwrap! (map-get? user-passes { user: tx-sender }) err-not-found))
      (pass (unwrap! (map-get? transit-passes { pass-id: (get pass-id user-pass) }) err-not-found))
    )
    (map-set transit-passes
      { pass-id: (get pass-id user-pass) }
      (merge pass { balance: (+ (get balance pass) amount) })
    )
    (ok true)
  )
)

;; Subscribe to plan
(define-public (subscribe (plan-type (string-ascii 20)))
  (let
    (
      (user-pass (unwrap! (map-get? user-passes { user: tx-sender }) err-not-found))
      (pass (unwrap! (map-get? transit-passes { pass-id: (get pass-id user-pass) }) err-not-found))
      (plan (unwrap! (map-get? subscription-plans { plan-type: plan-type }) err-not-found))
    )
    (asserts! (>= (get balance pass) (get price plan)) err-insufficient-balance)
    
    (map-set transit-passes
      { pass-id: (get pass-id user-pass) }
      (merge pass {
        balance: (- (get balance pass) (get price plan)),
        subscription-type: plan-type,
        subscription-expires: (+ block-height (get duration plan))
      })
    )
    (ok true)
  )
)

;; Process journey
(define-public (start-journey
  (transport-mode (string-ascii 20))
  (start-location (string-ascii 50))
  (end-location (string-ascii 50))
  (distance uint)
)
  (let
    (
      (journey-id (+ (var-get journey-counter) u1))
      (user-pass (unwrap! (map-get? user-passes { user: tx-sender }) err-not-found))
      (pass (unwrap! (map-get? transit-passes { pass-id: (get pass-id user-pass) }) err-not-found))
      (fare-rule (unwrap! (map-get? fare-rules { transport-mode: transport-mode }) err-not-found))
      (fare (+ (get base-fare fare-rule) (* distance (get per-km-rate fare-rule))))
      (stats (default-to
        { bus-trips: u0, train-trips: u0, bike-trips: u0, total-distance: u0, avg-fare: u0 }
        (map-get? usage-statistics { pass-id: (get pass-id user-pass) })
      ))
    )
    ;; Check if subscription is active or balance sufficient
    (asserts!
      (or
        (and
          (> (get subscription-expires pass) block-height)
          (not (is-eq (get subscription-type pass) "none"))
        )
        (>= (get balance pass) fare)
      )
      err-insufficient-balance
    )
    
    ;; Record journey
    (map-set journeys
      { journey-id: journey-id }
      {
        pass-id: (get pass-id user-pass),
        transport-mode: transport-mode,
        start-location: start-location,
        end-location: end-location,
        start-time: block-height,
        end-time: u0,
        fare: fare,
        distance: distance
      }
    )
    
    ;; Deduct fare if not subscription
    (if (< (get subscription-expires pass) block-height)
      (map-set transit-passes
        { pass-id: (get pass-id user-pass) }
        (merge pass {
          balance: (- (get balance pass) fare),
          total-journeys: (+ (get total-journeys pass) u1),
          total-spent: (+ (get total-spent pass) fare)
        })
      )
      (map-set transit-passes
        { pass-id: (get pass-id user-pass) }
        (merge pass { total-journeys: (+ (get total-journeys pass) u1) })
      )
    )
    
    ;; Update statistics
    (map-set usage-statistics
      { pass-id: (get pass-id user-pass) }
      (merge stats {
        bus-trips: (if (is-eq transport-mode "bus") (+ (get bus-trips stats) u1) (get bus-trips stats)),
        train-trips: (if (is-eq transport-mode "train") (+ (get train-trips stats) u1) (get train-trips stats)),
        bike-trips: (if (is-eq transport-mode "bike") (+ (get bike-trips stats) u1) (get bike-trips stats)),
        total-distance: (+ (get total-distance stats) distance)
      })
    )
    
    (var-set journey-counter journey-id)
    (ok journey-id)
  )
)

;; Register provider
(define-public (register-provider
  (name (string-ascii 100))
  (transport-type (string-ascii 20))
)
  (begin
    (map-set transport-providers
      { provider: tx-sender }
      {
        name: name,
        transport-type: transport-type,
        registered: true,
        total-transactions: u0
      }
    )
    (ok true)
  )
)

;; Set fare rules (owner only)
(define-public (set-fare-rules
  (transport-mode (string-ascii 20))
  (base-fare uint)
  (per-km-rate uint)
  (transfer-discount uint)
)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (map-set fare-rules
      { transport-mode: transport-mode }
      {
        base-fare: base-fare,
        per-km-rate: per-km-rate,
        transfer-discount: transfer-discount
      }
    )
    (ok true)
  )
)

;; Set subscription plan (owner only)
(define-public (set-subscription-plan
  (plan-type (string-ascii 20))
  (price uint)
  (duration uint)
  (unlimited-rides bool)
  (discount-rate uint)
)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (map-set subscription-plans
      { plan-type: plan-type }
      {
        price: price,
        duration: duration,
        unlimited-rides: unlimited-rides,
        discount-rate: discount-rate
      }
    )
    (ok true)
  )
)

;; Initialize
(begin
  (var-set journey-counter u0)
  (var-set pass-counter u0)
  
  ;; Set default fare rules
  (map-set fare-rules { transport-mode: "bus" } { base-fare: u10, per-km-rate: u2, transfer-discount: u5 })
  (map-set fare-rules { transport-mode: "train" } { base-fare: u15, per-km-rate: u3, transfer-discount: u5 })
  (map-set fare-rules { transport-mode: "bike" } { base-fare: u5, per-km-rate: u1, transfer-discount: u0 })
  
  ;; Set default subscription plans
  (map-set subscription-plans { plan-type: "daily" } { price: u50, duration: u144, unlimited-rides: true, discount-rate: u0 })
  (map-set subscription-plans { plan-type: "weekly" } { price: u300, duration: u1008, unlimited-rides: true, discount-rate: u10 })
  (map-set subscription-plans { plan-type: "monthly" } { price: u1000, duration: u4320, unlimited-rides: true, discount-rate: u20 })
)


;; title: transit-pass-manager
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

