;; Rate and Availability Manager Smart Contract
;; Manages room rates across hotel network, synchronizes availability, coordinates loyalty programs,
;; handles reservations, and settles payments

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-not-available (err u105))
(define-constant err-invalid-dates (err u106))
(define-constant err-invalid-amount (err u107))

;; Data Variables
(define-data-var hotel-nonce uint u0)
(define-data-var room-nonce uint u0)
(define-data-var reservation-nonce uint u0)
(define-data-var loyalty-program-fee uint u100) ;; basis points for loyalty contribution

;; Reservation Status
(define-constant status-pending u1)
(define-constant status-confirmed u2)
(define-constant status-checked-in u3)
(define-constant status-completed u4)
(define-constant status-cancelled u5)

;; Data Maps

;; Hotel Registry
(define-map hotels
  { hotel-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 100),
    total-rooms: uint,
    active: bool,
    total-revenue: uint,
    loyalty-points-issued: uint,
    joined-at: uint
  }
)

;; Room Types and Rates
(define-map rooms
  { room-id: uint }
  {
    hotel-id: uint,
    room-type: (string-ascii 50),
    base-rate: uint,
    current-rate: uint,
    total-inventory: uint,
    available-inventory: uint,
    active: bool
  }
)

;; Room lookup by hotel
(define-map hotel-rooms
  { hotel-id: uint, index: uint }
  { room-id: uint }
)

(define-map hotel-room-count
  { hotel-id: uint }
  { count: uint }
)

;; Reservations
(define-map reservations
  { reservation-id: uint }
  {
    room-id: uint,
    guest: principal,
    check-in-date: uint,
    check-out-date: uint,
    num-nights: uint,
    total-amount: uint,
    loyalty-points-earned: uint,
    status: uint,
    created-at: uint
  }
)

;; Guest Loyalty Points
(define-map loyalty-balances
  { guest: principal }
  { points: uint, lifetime-points: uint }
)

;; Hotel Revenue Tracking
(define-map hotel-revenue
  { hotel-id: uint, period: uint }
  { revenue: uint, reservations: uint, occupancy-rate: uint }
)

;; Dynamic Pricing Adjustments
(define-map pricing-adjustments
  { room-id: uint, date: uint }
  { adjustment-percentage: uint } ;; basis points
)

;; Payment Settlement Queue
(define-map pending-settlements
  { hotel-id: uint }
  { amount: uint }
)

;; Read-only functions

(define-read-only (get-hotel (hotel-id uint))
  (map-get? hotels { hotel-id: hotel-id })
)

(define-read-only (get-room (room-id uint))
  (map-get? rooms { room-id: room-id })
)

(define-read-only (get-reservation (reservation-id uint))
  (map-get? reservations { reservation-id: reservation-id })
)

(define-read-only (get-loyalty-balance (guest principal))
  (default-to { points: u0, lifetime-points: u0 } 
    (map-get? loyalty-balances { guest: guest }))
)

(define-read-only (get-hotel-revenue (hotel-id uint) (period uint))
  (map-get? hotel-revenue { hotel-id: hotel-id, period: period })
)

(define-read-only (get-pending-settlement (hotel-id uint))
  (default-to { amount: u0 } (map-get? pending-settlements { hotel-id: hotel-id }))
)

(define-read-only (get-room-availability (room-id uint))
  (match (map-get? rooms { room-id: room-id })
    room (ok (get available-inventory room))
    err-not-found
  )
)

;; Public functions

;; Register a new hotel
(define-public (register-hotel 
    (name (string-ascii 100))
    (location (string-ascii 100))
    (total-rooms uint)
  )
  (let
    (
      (new-hotel-id (+ (var-get hotel-nonce) u1))
    )
    (map-set hotels
      { hotel-id: new-hotel-id }
      {
        owner: tx-sender,
        name: name,
        location: location,
        total-rooms: total-rooms,
        active: true,
        total-revenue: u0,
        loyalty-points-issued: u0,
        joined-at: block-height
      }
    )
    
    (var-set hotel-nonce new-hotel-id)
    (ok new-hotel-id)
  )
)

;; Add room type to hotel
(define-public (add-room-type
    (hotel-id uint)
    (room-type (string-ascii 50))
    (base-rate uint)
    (inventory uint)
  )
  (let
    (
      (hotel (unwrap! (map-get? hotels { hotel-id: hotel-id }) err-not-found))
      (new-room-id (+ (var-get room-nonce) u1))
    )
    ;; Only hotel owner can add rooms
    (asserts! (is-eq tx-sender (get owner hotel)) err-unauthorized)
    
    (map-set rooms
      { room-id: new-room-id }
      {
        hotel-id: hotel-id,
        room-type: room-type,
        base-rate: base-rate,
        current-rate: base-rate,
        total-inventory: inventory,
        available-inventory: inventory,
        active: true
      }
    )
    
    (var-set room-nonce new-room-id)
    (ok new-room-id)
  )
)

;; Update room rate (dynamic pricing)
(define-public (update-room-rate (room-id uint) (new-rate uint))
  (let
    (
      (room (unwrap! (map-get? rooms { room-id: room-id }) err-not-found))
      (hotel (unwrap! (map-get? hotels { hotel-id: (get hotel-id room) }) err-not-found))
    )
    ;; Only hotel owner can update rates
    (asserts! (is-eq tx-sender (get owner hotel)) err-unauthorized)
    (asserts! (> new-rate u0) err-invalid-amount)
    
    (map-set rooms
      { room-id: room-id }
      (merge room { current-rate: new-rate })
    )
    
    (ok true)
  )
)

;; Make a reservation
(define-public (make-reservation
    (room-id uint)
    (check-in-date uint)
    (check-out-date uint)
    (num-nights uint)
  )
  (let
    (
      (room (unwrap! (map-get? rooms { room-id: room-id }) err-not-found))
      (hotel (unwrap! (map-get? hotels { hotel-id: (get hotel-id room) }) err-not-found))
      (new-reservation-id (+ (var-get reservation-nonce) u1))
      (total-amount (* num-nights (get current-rate room)))
      (loyalty-fee (/ (* total-amount (var-get loyalty-program-fee)) u10000))
      (hotel-payment (- total-amount loyalty-fee))
      (loyalty-points-earned (* num-nights u10)) ;; 10 points per night
    )
    ;; Validate dates and availability
    (asserts! (< check-in-date check-out-date) err-invalid-dates)
    (asserts! (> (get available-inventory room) u0) err-not-available)
    (asserts! (get active hotel) err-not-found)
    
    ;; Transfer payment
    (try! (stx-transfer? total-amount tx-sender (as-contract tx-sender)))
    
    ;; Create reservation
    (map-set reservations
      { reservation-id: new-reservation-id }
      {
        room-id: room-id,
        guest: tx-sender,
        check-in-date: check-in-date,
        check-out-date: check-out-date,
        num-nights: num-nights,
        total-amount: total-amount,
        loyalty-points-earned: loyalty-points-earned,
        status: status-confirmed,
        created-at: block-height
      }
    )
    
    ;; Update room availability
    (map-set rooms
      { room-id: room-id }
      (merge room { 
        available-inventory: (- (get available-inventory room) u1)
      })
    )
    
    ;; Award loyalty points
    (let
      (
        (current-loyalty (get-loyalty-balance tx-sender))
      )
      (map-set loyalty-balances
        { guest: tx-sender }
        {
          points: (+ (get points current-loyalty) loyalty-points-earned),
          lifetime-points: (+ (get lifetime-points current-loyalty) loyalty-points-earned)
        }
      )
    )
    
    ;; Queue payment for hotel
    (let
      (
        (current-pending (get-pending-settlement (get hotel-id room)))
      )
      (map-set pending-settlements
        { hotel-id: (get hotel-id room) }
        { amount: (+ (get amount current-pending) hotel-payment) }
      )
    )
    
    ;; Update hotel stats
    (map-set hotels
      { hotel-id: (get hotel-id room) }
      (merge hotel { 
        total-revenue: (+ (get total-revenue hotel) hotel-payment),
        loyalty-points-issued: (+ (get loyalty-points-issued hotel) loyalty-points-earned)
      })
    )
    
    (var-set reservation-nonce new-reservation-id)
    (ok new-reservation-id)
  )
)

;; Check in guest
(define-public (check-in (reservation-id uint))
  (let
    (
      (reservation (unwrap! (map-get? reservations { reservation-id: reservation-id }) err-not-found))
      (room (unwrap! (map-get? rooms { room-id: (get room-id reservation) }) err-not-found))
      (hotel (unwrap! (map-get? hotels { hotel-id: (get hotel-id room) }) err-not-found))
    )
    ;; Only hotel owner can check in guests
    (asserts! (is-eq tx-sender (get owner hotel)) err-unauthorized)
    (asserts! (is-eq (get status reservation) status-confirmed) err-unauthorized)
    
    (map-set reservations
      { reservation-id: reservation-id }
      (merge reservation { status: status-checked-in })
    )
    
    (ok true)
  )
)

;; Complete reservation (check out)
(define-public (complete-reservation (reservation-id uint))
  (let
    (
      (reservation (unwrap! (map-get? reservations { reservation-id: reservation-id }) err-not-found))
      (room (unwrap! (map-get? rooms { room-id: (get room-id reservation) }) err-not-found))
      (hotel (unwrap! (map-get? hotels { hotel-id: (get hotel-id room) }) err-not-found))
    )
    ;; Only hotel owner can complete reservations
    (asserts! (is-eq tx-sender (get owner hotel)) err-unauthorized)
    (asserts! (is-eq (get status reservation) status-checked-in) err-unauthorized)
    
    (map-set reservations
      { reservation-id: reservation-id }
      (merge reservation { status: status-completed })
    )
    
    ;; Restore room availability
    (map-set rooms
      { room-id: (get room-id reservation) }
      (merge room { 
        available-inventory: (+ (get available-inventory room) u1)
      })
    )
    
    (ok true)
  )
)

;; Cancel reservation
(define-public (cancel-reservation (reservation-id uint))
  (let
    (
      (reservation (unwrap! (map-get? reservations { reservation-id: reservation-id }) err-not-found))
      (room (unwrap! (map-get? rooms { room-id: (get room-id reservation) }) err-not-found))
      (refund-amount (/ (* (get total-amount reservation) u8000) u10000)) ;; 80% refund
    )
    ;; Only guest can cancel
    (asserts! (is-eq tx-sender (get guest reservation)) err-unauthorized)
    (asserts! (is-eq (get status reservation) status-confirmed) err-unauthorized)
    
    ;; Process refund
    (try! (as-contract (stx-transfer? refund-amount tx-sender (get guest reservation))))
    
    (map-set reservations
      { reservation-id: reservation-id }
      (merge reservation { status: status-cancelled })
    )
    
    ;; Restore room availability
    (map-set rooms
      { room-id: (get room-id reservation) }
      (merge room { 
        available-inventory: (+ (get available-inventory room) u1)
      })
    )
    
    (ok true)
  )
)

;; Withdraw hotel settlement
(define-public (withdraw-settlement (hotel-id uint))
  (let
    (
      (hotel (unwrap! (map-get? hotels { hotel-id: hotel-id }) err-not-found))
      (pending (get-pending-settlement hotel-id))
      (amount (get amount pending))
    )
    ;; Only hotel owner can withdraw
    (asserts! (is-eq tx-sender (get owner hotel)) err-unauthorized)
    (asserts! (> amount u0) err-insufficient-funds)
    
    ;; Transfer funds
    (try! (as-contract (stx-transfer? amount tx-sender (get owner hotel))))
    
    ;; Clear pending settlement
    (map-set pending-settlements
      { hotel-id: hotel-id }
      { amount: u0 }
    )
    
    (ok amount)
  )
)

;; Redeem loyalty points for discount
(define-public (redeem-loyalty-points (points-to-redeem uint))
  (let
    (
      (balance (get-loyalty-balance tx-sender))
    )
    (asserts! (>= (get points balance) points-to-redeem) err-insufficient-funds)
    
    (map-set loyalty-balances
      { guest: tx-sender }
      (merge balance { 
        points: (- (get points balance) points-to-redeem)
      })
    )
    
    (ok true)
  )
)

;; Update loyalty program fee (owner only)
(define-public (update-loyalty-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u1000) err-invalid-amount) ;; Max 10%
    (var-set loyalty-program-fee new-fee)
    (ok true)
  )
)


;; title: rate-and-availability-manager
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

