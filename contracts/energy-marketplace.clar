
;; title: energy-marketplace
;; version: 1.0.0
;; summary: Peer-to-peer energy trading marketplace
;; description: Enables solar panel owners to sell excess energy directly to neighbors

;; constants
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-INVALID-AMOUNT (err u201))
(define-constant ERR-INVALID-PRICE (err u202))
(define-constant ERR-LISTING-NOT-FOUND (err u203))
(define-constant ERR-INSUFFICIENT-BALANCE (err u204))
(define-constant ERR-CANNOT-BUY-OWN-LISTING (err u205))
(define-constant ERR-LISTING-EXPIRED (err u206))
(define-constant ERR-LISTING-NOT-ACTIVE (err u207))

(define-constant CONTRACT-OWNER tx-sender)
(define-constant MIN-LISTING-DURATION u144) ;; ~1 day in blocks
(define-constant MAX-LISTING-DURATION u1008) ;; ~1 week in blocks

;; data vars
(define-data-var next-listing-id uint u1)
(define-data-var platform-fee-percentage uint u250) ;; 2.5% (250 basis points)

;; data maps
(define-map energy-listings uint {
  seller: principal,
  energy-amount: uint, ;; in kWh
  price-per-kwh: uint, ;; in microSTX per kWh
  expiry-block: uint,
  is-active: bool,
  created-block: uint,
  location: (string-ascii 50)
})

(define-map energy-transactions uint {
  listing-id: uint,
  buyer: principal,
  seller: principal,
  energy-amount: uint,
  total-price: uint,
  platform-fee: uint,
  transaction-block: uint
})

(define-map user-balances principal uint)
(define-map user-energy-produced principal uint)
(define-map user-energy-consumed principal uint)

;; public functions
(define-public (create-energy-listing (energy-amount uint) (price-per-kwh uint) (duration uint) (location (string-ascii 50)))
  (let ((listing-id (var-get next-listing-id))
        (seller tx-sender))
    (asserts! (> energy-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (> price-per-kwh u0) ERR-INVALID-PRICE)
    (asserts! (and (>= duration MIN-LISTING-DURATION) (<= duration MAX-LISTING-DURATION)) ERR-INVALID-AMOUNT)
    
    (map-set energy-listings listing-id {
      seller: seller,
      energy-amount: energy-amount,
      price-per-kwh: price-per-kwh,
      expiry-block: (+ stacks-block-height duration),
      is-active: true,
      created-block: stacks-block-height,
      location: location
    })
    
    (var-set next-listing-id (+ listing-id u1))
    (ok listing-id)))

(define-public (purchase-energy (listing-id uint) (energy-amount uint))
  (let ((listing (unwrap! (map-get? energy-listings listing-id) ERR-LISTING-NOT-FOUND))
        (buyer tx-sender)
        (seller (get seller listing))
        (available-energy (get energy-amount listing))
        (price-per-kwh (get price-per-kwh listing))
        (total-price (* energy-amount price-per-kwh))
        (platform-fee (/ (* total-price (var-get platform-fee-percentage)) u10000))
        (seller-payment (- total-price platform-fee))
        (buyer-balance (default-to u0 (map-get? user-balances buyer))))
    
    (asserts! (get is-active listing) ERR-LISTING-NOT-ACTIVE)
    (asserts! (< stacks-block-height (get expiry-block listing)) ERR-LISTING-EXPIRED)
    (asserts! (not (is-eq buyer seller)) ERR-CANNOT-BUY-OWN-LISTING)
    (asserts! (> energy-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= energy-amount available-energy) ERR-INVALID-AMOUNT)
    (asserts! (>= buyer-balance total-price) ERR-INSUFFICIENT-BALANCE)
    
    ;; Transfer funds
    (map-set user-balances buyer (- buyer-balance total-price))
    (map-set user-balances seller 
      (+ (default-to u0 (map-get? user-balances seller)) seller-payment))
    
    ;; Update energy tracking
    (map-set user-energy-produced seller 
      (+ (default-to u0 (map-get? user-energy-produced seller)) energy-amount))
    (map-set user-energy-consumed buyer 
      (+ (default-to u0 (map-get? user-energy-consumed buyer)) energy-amount))
    
    ;; Update or remove listing
    (if (is-eq energy-amount available-energy)
      (map-set energy-listings listing-id 
        (merge listing { is-active: false }))
      (map-set energy-listings listing-id 
        (merge listing { energy-amount: (- available-energy energy-amount) })))
    
    ;; Record transaction
    (map-set energy-transactions (var-get next-listing-id) {
      listing-id: listing-id,
      buyer: buyer,
      seller: seller,
      energy-amount: energy-amount,
      total-price: total-price,
      platform-fee: platform-fee,
      transaction-block: stacks-block-height
    })
    
    (var-set next-listing-id (+ (var-get next-listing-id) u1))
    (ok true)))

(define-public (cancel-listing (listing-id uint))
  (let ((listing (unwrap! (map-get? energy-listings listing-id) ERR-LISTING-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get seller listing)) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active listing) ERR-LISTING-NOT-ACTIVE)
    
    (map-set energy-listings listing-id 
      (merge listing { is-active: false }))
    
    (ok true)))

(define-public (deposit-funds (amount uint))
  (let ((current-balance (default-to u0 (map-get? user-balances tx-sender))))
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set user-balances tx-sender (+ current-balance amount))
    
    (ok true)))

(define-public (withdraw-funds (amount uint))
  (let ((current-balance (default-to u0 (map-get? user-balances tx-sender))))
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (>= current-balance amount) ERR-INSUFFICIENT-BALANCE)
    
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
    (map-set user-balances tx-sender (- current-balance amount))
    
    (ok true)))

(define-public (update-platform-fee (new-fee-percentage uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-fee-percentage u1000) ERR-INVALID-AMOUNT) ;; Max 10%
    (var-set platform-fee-percentage new-fee-percentage)
    (ok true)))

;; read only functions
(define-read-only (get-listing (listing-id uint))
  (map-get? energy-listings listing-id))

(define-read-only (get-user-balance (user principal))
  (default-to u0 (map-get? user-balances user)))

(define-read-only (get-user-energy-produced (user principal))
  (default-to u0 (map-get? user-energy-produced user)))

(define-read-only (get-user-energy-consumed (user principal))
  (default-to u0 (map-get? user-energy-consumed user)))

(define-read-only (get-transaction (transaction-id uint))
  (map-get? energy-transactions transaction-id))

(define-read-only (get-platform-fee-percentage)
  (var-get platform-fee-percentage))

(define-read-only (is-listing-active (listing-id uint))
  (match (map-get? energy-listings listing-id)
    listing (and (get is-active listing) (< stacks-block-height (get expiry-block listing)))
    false))

(define-read-only (calculate-total-cost (listing-id uint) (energy-amount uint))
  (match (map-get? energy-listings listing-id)
    listing 
      (let ((total-price (* energy-amount (get price-per-kwh listing)))
            (platform-fee (/ (* total-price (var-get platform-fee-percentage)) u10000)))
        (some { total-price: total-price, platform-fee: platform-fee, seller-payment: (- total-price platform-fee) }))
    none))

