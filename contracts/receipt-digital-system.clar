;; Digital Receipt System
;; A comprehensive on-chain receipt storage and verification system
;; Author: Generated for production use
;; Version: 1.0.0

;; ===================================
;; CONSTANTS & ERRORS
;; ===================================

;; Error codes
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_RECEIPT_NOT_FOUND (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_MERCHANT_NOT_VERIFIED (err u103))
(define-constant ERR_RECEIPT_ALREADY_EXISTS (err u104))
(define-constant ERR_INVALID_RECEIPT_DATA (err u105))
(define-constant ERR_RETURN_WINDOW_EXPIRED (err u106))
(define-constant ERR_RETURN_ALREADY_PROCESSED (err u107))
(define-constant ERR_INSUFFICIENT_BALANCE (err u108))

;; Contract constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant RETURN_WINDOW_BLOCKS u144000) ;; ~100 days (assuming 10 min blocks)
(define-constant MIN_RECEIPT_AMOUNT u1)
(define-constant MAX_RECEIPT_AMOUNT u1000000000000) ;; 1M STX in microSTX

;; ===================================
;; DATA STRUCTURES
;; ===================================

;; Receipt structure
(define-map receipts
  { receipt-id: uint }
  {
    customer: principal,
    merchant: principal,
    amount: uint,
    currency: (string-ascii 8),
    items-hash: (buff 32),
    timestamp: uint,
    block-height: uint,
    metadata: (string-utf8 256),
    is-verified: bool,
    return-status: (string-ascii 16)
  }
)

;; Merchant verification data
(define-map verified-merchants
  { merchant: principal }
  {
    business-name: (string-utf8 128),
    registration-number: (string-ascii 64),
    verified-at: uint,
    verifier: principal,
    is-active: bool
  }
)

;; Return requests
(define-map return-requests
  { receipt-id: uint }
  {
    requested-by: principal,
    request-timestamp: uint,
    reason: (string-utf8 256),
    status: (string-ascii 16),
    processed-by: (optional principal),
    processed-at: (optional uint)
  }
)

;; Customer receipt tracking
(define-map customer-receipts
  { customer: principal, index: uint }
  { receipt-id: uint }
)

;; Merchant receipt tracking
(define-map merchant-receipts
  { merchant: principal, index: uint }
  { receipt-id: uint }
)

;; ===================================
;; DATA VARIABLES
;; ===================================

(define-data-var next-receipt-id uint u1)
(define-data-var total-receipts uint u0)
(define-data-var total-verified-merchants uint u0)
(define-data-var contract-paused bool false)

;; Customer and merchant counters
(define-map customer-receipt-count { customer: principal } { count: uint })
(define-map merchant-receipt-count { merchant: principal } { count: uint })

;; ===================================
;; VALIDATION HELPERS
;; ===================================

(define-private (is-valid-amount (amount uint))
  (and (>= amount MIN_RECEIPT_AMOUNT)
       (<= amount MAX_RECEIPT_AMOUNT)))

(define-private (is-valid-currency (currency (string-ascii 8)))
  (or (is-eq currency "STX")
      (is-eq currency "USD")
      (is-eq currency "EUR")
      (is-eq currency "BTC")))

(define-private (is-merchant-verified (merchant principal))
  (match (map-get? verified-merchants { merchant: merchant })
    merchant-data (get is-active merchant-data)
    false))

(define-private (is-return-window-valid (receipt-block-height uint))
  (< (- stacks-block-height receipt-block-height) RETURN_WINDOW_BLOCKS))

;; ===================================
;; MERCHANT VERIFICATION FUNCTIONS
;; ===================================

(define-public (verify-merchant
    (merchant principal)
    (business-name (string-utf8 128))
    (registration-number (string-ascii 64)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (not (get-contract-paused)) ERR_UNAUTHORIZED)

    (map-set verified-merchants
      { merchant: merchant }
      {
        business-name: business-name,
        registration-number: registration-number,
        verified-at: stacks-block-height,
        verifier: tx-sender,
        is-active: true
      })

    (var-set total-verified-merchants (+ (var-get total-verified-merchants) u1))
    (ok true)))

(define-public (revoke-merchant-verification (merchant principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (not (get-contract-paused)) ERR_UNAUTHORIZED)

    (match (map-get? verified-merchants { merchant: merchant })
      merchant-data (begin
        (map-set verified-merchants
          { merchant: merchant }
          (merge merchant-data { is-active: false }))
        (ok true))
      ERR_MERCHANT_NOT_VERIFIED)))

;; ===================================
;; RECEIPT MANAGEMENT FUNCTIONS
;; ===================================

(define-public (create-receipt
    (customer principal)
    (amount uint)
    (currency (string-ascii 8))
    (items-hash (buff 32))
    (metadata (string-utf8 256)))
  (let ((receipt-id (var-get next-receipt-id))
        (customer-count (default-to u0 (get count (map-get? customer-receipt-count { customer: customer }))))
        (merchant-count (default-to u0 (get count (map-get? merchant-receipt-count { merchant: tx-sender })))))

    (asserts! (not (get-contract-paused)) ERR_UNAUTHORIZED)
    (asserts! (is-valid-amount amount) ERR_INVALID_AMOUNT)
    (asserts! (is-valid-currency currency) ERR_INVALID_RECEIPT_DATA)
    (asserts! (> (len metadata) u0) ERR_INVALID_RECEIPT_DATA)

    ;; Store the receipt
    (map-set receipts
      { receipt-id: receipt-id }
      {
        customer: customer,
        merchant: tx-sender,
        amount: amount,
        currency: currency,
        items-hash: items-hash,
        timestamp: stacks-block-height,
        block-height: stacks-block-height,
        metadata: metadata,
        is-verified: (is-merchant-verified tx-sender),
        return-status: "none"
      })

    ;; Update tracking maps
    (map-set customer-receipts
      { customer: customer, index: customer-count }
      { receipt-id: receipt-id })

    (map-set merchant-receipts
      { merchant: tx-sender, index: merchant-count }
      { receipt-id: receipt-id })

    ;; Update counters
    (map-set customer-receipt-count
      { customer: customer }
      { count: (+ customer-count u1) })

    (map-set merchant-receipt-count
      { merchant: tx-sender }
      { count: (+ merchant-count u1) })

    ;; Update global counters
    (var-set next-receipt-id (+ receipt-id u1))
    (var-set total-receipts (+ (var-get total-receipts) u1))

    (ok receipt-id)))

(define-public (verify-receipt (receipt-id uint))
  (begin
    (asserts! (is-merchant-verified tx-sender) ERR_MERCHANT_NOT_VERIFIED)
    (asserts! (not (get-contract-paused)) ERR_UNAUTHORIZED)

    (match (map-get? receipts { receipt-id: receipt-id })
      receipt-data (begin
        (asserts! (is-eq (get merchant receipt-data) tx-sender) ERR_UNAUTHORIZED)
        (map-set receipts
          { receipt-id: receipt-id }
          (merge receipt-data { is-verified: true }))
        (ok true))
      ERR_RECEIPT_NOT_FOUND)))

;; ===================================
;; RETURN PROCESSING FUNCTIONS
;; ===================================

(define-public (request-return
    (receipt-id uint)
    (reason (string-utf8 256)))
  (match (map-get? receipts { receipt-id: receipt-id })
    receipt-data (begin
      (asserts! (is-eq (get customer receipt-data) tx-sender) ERR_UNAUTHORIZED)
      (asserts! (is-return-window-valid (get block-height receipt-data)) ERR_RETURN_WINDOW_EXPIRED)
      (asserts! (is-eq (get return-status receipt-data) "none") ERR_RETURN_ALREADY_PROCESSED)
      (asserts! (not (get-contract-paused)) ERR_UNAUTHORIZED)

      ;; Create return request
      (map-set return-requests
        { receipt-id: receipt-id }
        {
          requested-by: tx-sender,
          request-timestamp: stacks-block-height,
          reason: reason,
          status: "pending",
          processed-by: none,
          processed-at: none
        })

      ;; Update receipt status
      (map-set receipts
        { receipt-id: receipt-id }
        (merge receipt-data { return-status: "requested" }))

      (ok true))
    ERR_RECEIPT_NOT_FOUND))

(define-public (process-return
    (receipt-id uint)
    (approved bool))
  (match (map-get? receipts { receipt-id: receipt-id })
    receipt-data (begin
      (asserts! (is-eq (get merchant receipt-data) tx-sender) ERR_UNAUTHORIZED)
      (asserts! (is-eq (get return-status receipt-data) "requested") ERR_RETURN_ALREADY_PROCESSED)
      (asserts! (not (get-contract-paused)) ERR_UNAUTHORIZED)

      (match (map-get? return-requests { receipt-id: receipt-id })
        return-data (let ((new-status (if approved "approved" "rejected"))
                         (new-return-status (if approved "returned" "denied")))
          ;; Update return request
          (map-set return-requests
            { receipt-id: receipt-id }
            (merge return-data {
              status: new-status,
              processed-by: (some tx-sender),
              processed-at: (some stacks-block-height)
            }))

          ;; Update receipt
          (map-set receipts
            { receipt-id: receipt-id }
            (merge receipt-data { return-status: new-return-status }))

          (ok approved))
        ERR_RECEIPT_NOT_FOUND))
    ERR_RECEIPT_NOT_FOUND))

;; ===================================
;; READ-ONLY FUNCTIONS
;; ===================================

(define-read-only (get-receipt (receipt-id uint))
  (map-get? receipts { receipt-id: receipt-id }))

(define-read-only (get-merchant-verification (merchant principal))
  (map-get? verified-merchants { merchant: merchant }))

(define-read-only (get-return-request (receipt-id uint))
  (map-get? return-requests { receipt-id: receipt-id }))

(define-read-only (get-customer-receipt-count (customer principal))
  (default-to u0 (get count (map-get? customer-receipt-count { customer: customer }))))

(define-read-only (get-merchant-receipt-count (merchant principal))
  (default-to u0 (get count (map-get? merchant-receipt-count { merchant: merchant }))))

(define-read-only (get-customer-receipt-by-index (customer principal) (index uint))
  (map-get? customer-receipts { customer: customer, index: index }))

(define-read-only (get-merchant-receipt-by-index (merchant principal) (index uint))
  (map-get? merchant-receipts { merchant: merchant, index: index }))

(define-read-only (get-contract-stats)
  (ok {
    total-receipts: (var-get total-receipts),
    total-verified-merchants: (var-get total-verified-merchants),
    next-receipt-id: (var-get next-receipt-id),
    contract-paused: (var-get contract-paused)
  }))

(define-read-only (get-contract-paused)
  (var-get contract-paused))

;; ===================================
;; ADMIN FUNCTIONS
;; ===================================

(define-public (pause-contract)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set contract-paused true)
    (ok true)))

(define-public (unpause-contract)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set contract-paused false)
    (ok true)))

;; ===================================
;; RECEIPT VERIFICATION HELPERS
;; ===================================

(define-read-only (verify-receipt-hash
    (receipt-id uint)
    (expected-hash (buff 32)))
  (match (get-receipt receipt-id)
    receipt-data (ok (is-eq (get items-hash receipt-data) expected-hash))
    ERR_RECEIPT_NOT_FOUND))

(define-read-only (is-receipt-returnable (receipt-id uint))
  (match (get-receipt receipt-id)
    receipt-data (ok (and
      (is-return-window-valid (get block-height receipt-data))
      (is-eq (get return-status receipt-data) "none")))
    ERR_RECEIPT_NOT_FOUND))
