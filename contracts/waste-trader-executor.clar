;; Waste Trader Executor Contract
;; Manages industrial waste trading lifecycle including listings, transactions, logistics, compliance, and settlements

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-insufficient-funds (err u104))
(define-constant err-already-exists (err u105))
(define-constant err-invalid-params (err u106))
(define-constant err-transaction-failed (err u107))

;; Data Variables
(define-data-var listing-nonce uint u0)
(define-data-var transaction-nonce uint u0)
(define-data-var platform-fee-percent uint u2) ;; 2% platform fee

;; Waste Listing Status
(define-constant status-listed u1)
(define-constant status-in-transaction u2)
(define-constant status-completed u3)
(define-constant status-cancelled u4)

;; Transaction Status
(define-constant tx-status-pending u1)
(define-constant tx-status-accepted u2)
(define-constant tx-status-in-transit u3)
(define-constant tx-status-delivered u4)
(define-constant tx-status-completed u5)
(define-constant tx-status-disputed u6)
(define-constant tx-status-cancelled u7)

;; Data Maps

;; Waste Listings
(define-map waste-listings
  { listing-id: uint }
  {
    producer: principal,
    waste-type: (string-ascii 100),
    composition: (string-ascii 200),
    quantity: uint,
    unit: (string-ascii 20),
    price-per-unit: uint,
    location: (string-ascii 100),
    status: uint,
    compliance-certs: (list 5 (string-ascii 50)),
    created-at: uint,
    updated-at: uint
  }
)

;; Transactions
(define-map transactions
  { transaction-id: uint }
  {
    listing-id: uint,
    buyer: principal,
    producer: principal,
    quantity: uint,
    total-price: uint,
    escrow-amount: uint,
    status: uint,
    logistics-provider: (optional principal),
    pickup-scheduled: (optional uint),
    delivery-scheduled: (optional uint),
    actual-delivery: (optional uint),
    created-at: uint,
    updated-at: uint
  }
)

;; Compliance Records
(define-map compliance-records
  { transaction-id: uint }
  {
    environmental-permits: (list 5 (string-ascii 50)),
    safety-certifications: (list 5 (string-ascii 50)),
    transport-licenses: (list 3 (string-ascii 50)),
    verified: bool,
    verification-date: (optional uint),
    verifier: (optional principal)
  }
)

;; Logistics Tracking
(define-map logistics-tracking
  { transaction-id: uint }
  {
    current-location: (string-ascii 100),
    route: (list 10 (string-ascii 100)),
    temperature-logs: (list 20 uint),
    status-updates: (list 10 (string-ascii 100)),
    last-updated: uint
  }
)

;; User Balances (for escrow)
(define-map user-balances
  { user: principal }
  { balance: uint }
)

;; Producer Listings Index
(define-map producer-listings
  { producer: principal, index: uint }
  { listing-id: uint }
)

(define-map producer-listing-count
  { producer: principal }
  { count: uint }
)

;; Read-only functions

(define-read-only (get-listing (listing-id uint))
  (map-get? waste-listings { listing-id: listing-id })
)

(define-read-only (get-transaction (transaction-id uint))
  (map-get? transactions { transaction-id: transaction-id })
)

(define-read-only (get-compliance-record (transaction-id uint))
  (map-get? compliance-records { transaction-id: transaction-id })
)

(define-read-only (get-logistics-tracking (transaction-id uint))
  (map-get? logistics-tracking { transaction-id: transaction-id })
)

(define-read-only (get-user-balance (user principal))
  (default-to u0 (get balance (map-get? user-balances { user: user })))
)

(define-read-only (get-platform-fee-percent)
  (var-get platform-fee-percent)
)

(define-read-only (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-percent)) u100)
)

;; Public functions

;; Create a new waste listing
(define-public (create-listing
  (waste-type (string-ascii 100))
  (composition (string-ascii 200))
  (quantity uint)
  (unit (string-ascii 20))
  (price-per-unit uint)
  (location (string-ascii 100))
  (compliance-certs (list 5 (string-ascii 50)))
)
  (let
    (
      (listing-id (+ (var-get listing-nonce) u1))
      (producer tx-sender)
    )
    (asserts! (> quantity u0) err-invalid-params)
    (asserts! (> price-per-unit u0) err-invalid-params)
    
    (map-set waste-listings
      { listing-id: listing-id }
      {
        producer: producer,
        waste-type: waste-type,
        composition: composition,
        quantity: quantity,
        unit: unit,
        price-per-unit: price-per-unit,
        location: location,
        status: status-listed,
        compliance-certs: compliance-certs,
        created-at: block-height,
        updated-at: block-height
      }
    )
    
    ;; Update producer listing index
    (let
      (
        (current-count (default-to u0 (get count (map-get? producer-listing-count { producer: producer }))))
      )
      (map-set producer-listings
        { producer: producer, index: current-count }
        { listing-id: listing-id }
      )
      (map-set producer-listing-count
        { producer: producer }
        { count: (+ current-count u1) }
      )
    )
    
    (var-set listing-nonce listing-id)
    (ok listing-id)
  )
)

;; Update listing status
(define-public (update-listing-status (listing-id uint) (new-status uint))
  (let
    (
      (listing (unwrap! (map-get? waste-listings { listing-id: listing-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get producer listing)) err-unauthorized)
    (asserts! (or (is-eq new-status status-listed)
                  (is-eq new-status status-cancelled)) err-invalid-status)
    
    (map-set waste-listings
      { listing-id: listing-id }
      (merge listing { status: new-status, updated-at: block-height })
    )
    (ok true)
  )
)

;; Create a transaction (buyer initiates purchase)
(define-public (create-transaction (listing-id uint) (quantity uint))
  (let
    (
      (listing (unwrap! (map-get? waste-listings { listing-id: listing-id }) err-not-found))
      (buyer tx-sender)
      (total-price (* quantity (get price-per-unit listing)))
      (transaction-id (+ (var-get transaction-nonce) u1))
      (buyer-balance (get-user-balance buyer))
    )
    (asserts! (is-eq (get status listing) status-listed) err-invalid-status)
    (asserts! (<= quantity (get quantity listing)) err-invalid-params)
    (asserts! (>= buyer-balance total-price) err-insufficient-funds)
    (asserts! (not (is-eq buyer (get producer listing))) err-invalid-params)
    
    ;; Transfer to escrow
    (map-set user-balances
      { user: buyer }
      { balance: (- buyer-balance total-price) }
    )
    
    ;; Create transaction
    (map-set transactions
      { transaction-id: transaction-id }
      {
        listing-id: listing-id,
        buyer: buyer,
        producer: (get producer listing),
        quantity: quantity,
        total-price: total-price,
        escrow-amount: total-price,
        status: tx-status-pending,
        logistics-provider: none,
        pickup-scheduled: none,
        delivery-scheduled: none,
        actual-delivery: none,
        created-at: block-height,
        updated-at: block-height
      }
    )
    
    ;; Update listing status
    (map-set waste-listings
      { listing-id: listing-id }
      (merge listing { 
        status: status-in-transaction,
        updated-at: block-height
      })
    )
    
    (var-set transaction-nonce transaction-id)
    (ok transaction-id)
  )
)

;; Producer accepts transaction
(define-public (accept-transaction (transaction-id uint))
  (let
    (
      (transaction (unwrap! (map-get? transactions { transaction-id: transaction-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get producer transaction)) err-unauthorized)
    (asserts! (is-eq (get status transaction) tx-status-pending) err-invalid-status)
    
    (map-set transactions
      { transaction-id: transaction-id }
      (merge transaction {
        status: tx-status-accepted,
        updated-at: block-height
      })
    )
    (ok true)
  )
)

;; Assign logistics provider
(define-public (assign-logistics
  (transaction-id uint)
  (logistics-provider principal)
  (pickup-time uint)
  (delivery-time uint)
)
  (let
    (
      (transaction (unwrap! (map-get? transactions { transaction-id: transaction-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get producer transaction))
                  (is-eq tx-sender (get buyer transaction))) err-unauthorized)
    (asserts! (is-eq (get status transaction) tx-status-accepted) err-invalid-status)
    
    (map-set transactions
      { transaction-id: transaction-id }
      (merge transaction {
        logistics-provider: (some logistics-provider),
        pickup-scheduled: (some pickup-time),
        delivery-scheduled: (some delivery-time),
        status: tx-status-in-transit,
        updated-at: block-height
      })
    )
    
    ;; Initialize logistics tracking
    (map-set logistics-tracking
      { transaction-id: transaction-id }
      {
        current-location: "",
        route: (list),
        temperature-logs: (list),
        status-updates: (list),
        last-updated: block-height
      }
    )
    (ok true)
  )
)

;; Update logistics tracking
(define-public (update-logistics
  (transaction-id uint)
  (current-location (string-ascii 100))
)
  (let
    (
      (transaction (unwrap! (map-get? transactions { transaction-id: transaction-id }) err-not-found))
      (tracking (unwrap! (map-get? logistics-tracking { transaction-id: transaction-id }) err-not-found))
    )
    (asserts! (is-eq (some tx-sender) (get logistics-provider transaction)) err-unauthorized)
    
    (map-set logistics-tracking
      { transaction-id: transaction-id }
      (merge tracking {
        current-location: current-location,
        last-updated: block-height
      })
    )
    (ok true)
  )
)

;; Confirm delivery
(define-public (confirm-delivery (transaction-id uint))
  (let
    (
      (transaction (unwrap! (map-get? transactions { transaction-id: transaction-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get buyer transaction)) err-unauthorized)
    (asserts! (is-eq (get status transaction) tx-status-in-transit) err-invalid-status)
    
    (map-set transactions
      { transaction-id: transaction-id }
      (merge transaction {
        status: tx-status-delivered,
        actual-delivery: (some block-height),
        updated-at: block-height
      })
    )
    (ok true)
  )
)

;; Complete transaction and release payment
(define-public (complete-transaction (transaction-id uint))
  (let
    (
      (transaction (unwrap! (map-get? transactions { transaction-id: transaction-id }) err-not-found))
      (escrow-amount (get escrow-amount transaction))
      (platform-fee (calculate-platform-fee escrow-amount))
      (producer-payment (- escrow-amount platform-fee))
      (producer (get producer transaction))
      (producer-balance (get-user-balance producer))
      (contract-balance (get-user-balance contract-owner))
    )
    (asserts! (is-eq tx-sender (get buyer transaction)) err-unauthorized)
    (asserts! (is-eq (get status transaction) tx-status-delivered) err-invalid-status)
    
    ;; Release payment to producer
    (map-set user-balances
      { user: producer }
      { balance: (+ producer-balance producer-payment) }
    )
    
    ;; Platform fee to contract owner
    (map-set user-balances
      { user: contract-owner }
      { balance: (+ contract-balance platform-fee) }
    )
    
    ;; Update transaction status
    (map-set transactions
      { transaction-id: transaction-id }
      (merge transaction {
        status: tx-status-completed,
        escrow-amount: u0,
        updated-at: block-height
      })
    )
    
    ;; Update listing
    (let
      (
        (listing (unwrap! (map-get? waste-listings { listing-id: (get listing-id transaction) }) err-not-found))
        (remaining-quantity (- (get quantity listing) (get quantity transaction)))
      )
      (if (is-eq remaining-quantity u0)
        (map-set waste-listings
          { listing-id: (get listing-id transaction) }
          (merge listing {
            status: status-completed,
            quantity: u0,
            updated-at: block-height
          })
        )
        (map-set waste-listings
          { listing-id: (get listing-id transaction) }
          (merge listing {
            status: status-listed,
            quantity: remaining-quantity,
            updated-at: block-height
          })
        )
      )
    )
    (ok true)
  )
)

;; Add compliance record
(define-public (add-compliance-record
  (transaction-id uint)
  (environmental-permits (list 5 (string-ascii 50)))
  (safety-certifications (list 5 (string-ascii 50)))
  (transport-licenses (list 3 (string-ascii 50)))
)
  (let
    (
      (transaction (unwrap! (map-get? transactions { transaction-id: transaction-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get producer transaction))
                  (is-eq tx-sender contract-owner)) err-unauthorized)
    
    (map-set compliance-records
      { transaction-id: transaction-id }
      {
        environmental-permits: environmental-permits,
        safety-certifications: safety-certifications,
        transport-licenses: transport-licenses,
        verified: false,
        verification-date: none,
        verifier: none
      }
    )
    (ok true)
  )
)

;; Verify compliance
(define-public (verify-compliance (transaction-id uint))
  (let
    (
      (compliance (unwrap! (map-get? compliance-records { transaction-id: transaction-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set compliance-records
      { transaction-id: transaction-id }
      (merge compliance {
        verified: true,
        verification-date: (some block-height),
        verifier: (some tx-sender)
      })
    )
    (ok true)
  )
)

;; Deposit funds to user balance
(define-public (deposit (amount uint))
  (let
    (
      (user tx-sender)
      (current-balance (get-user-balance user))
    )
    (asserts! (> amount u0) err-invalid-params)
    (try! (stx-transfer? amount user (as-contract tx-sender)))
    
    (map-set user-balances
      { user: user }
      { balance: (+ current-balance amount) }
    )
    (ok true)
  )
)

;; Withdraw funds from user balance
(define-public (withdraw (amount uint))
  (let
    (
      (user tx-sender)
      (current-balance (get-user-balance user))
    )
    (asserts! (> amount u0) err-invalid-params)
    (asserts! (>= current-balance amount) err-insufficient-funds)
    
    (try! (as-contract (stx-transfer? amount tx-sender user)))
    
    (map-set user-balances
      { user: user }
      { balance: (- current-balance amount) }
    )
    (ok true)
  )
)

;; Admin function to update platform fee
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u10) err-invalid-params) ;; Max 10%
    (var-set platform-fee-percent new-fee)
    (ok true)
  )
)


;; title: waste-trader-executor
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

