;; ClimateDeriv - Synthetic Climate Derivatives Contract
;; version: 1.0.0
;; summary: A smart contract for tracking and trading synthetic derivatives based on climate patterns,
;;          precipitation indices, and catastrophe event probabilities
;; description: This contract enables creation, trading, and settlement of climate-based derivative positions

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-params (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-insufficient-balance (err u105))
(define-constant err-position-closed (err u106))
(define-constant err-oracle-not-authorized (err u107))
(define-constant err-settlement-failed (err u108))

;; Derivative types
(define-constant DERIVATIVE-TYPE-PRECIPITATION u1)
(define-constant DERIVATIVE-TYPE-TEMPERATURE u2)
(define-constant DERIVATIVE-TYPE-CATASTROPHE u3)

;; Position status
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-SETTLED u2)
(define-constant STATUS-CANCELLED u3)

;; Data Variables
(define-data-var next-derivative-id uint u1)
(define-data-var next-position-id uint u1)
(define-data-var platform-fee-rate uint u25) ;; 0.25% (in basis points: 25/10000)

;; Data Maps

;; Authorized oracles who can submit climate data
(define-map authorized-oracles principal bool)

;; Climate derivative definitions
(define-map derivatives
    uint
    {
        derivative-type: uint,
        region: (string-ascii 50),
        strike-value: uint,
        expiration-block: uint,
        premium-rate: uint,
        created-at: uint,
        creator: principal,
        is-active: bool
    }
)

;; Trading positions
(define-map positions
    uint
    {
        derivative-id: uint,
        holder: principal,
        size: uint, ;; position size in micro-units
        entry-price: uint,
        collateral: uint,
        opened-at: uint,
        status: uint,
        settled-value: (optional uint)
    }
)

;; Climate data readings from oracles
(define-map climate-data
    {derivative-id: uint, reading-height: uint}
    {
        value: uint,
        oracle: principal,
        timestamp: uint
    }
)

;; Precipitation indices by region
(define-map precipitation-index
    {region: (string-ascii 50), period: uint}
    {
        total-mm: uint,
        avg-mm: uint,
        days-recorded: uint,
        last-updated: uint
    }
)

;; Catastrophe event probabilities
(define-map catastrophe-probability
    {region: (string-ascii 50), event-type: (string-ascii 30)}
    {
        probability: uint, ;; in basis points (0-10000 = 0%-100%)
        severity-index: uint,
        last-updated: uint,
        oracle: principal
    }
)

;; User balances (for collateral management)
(define-map user-balances principal uint)

;; Read-only functions

(define-read-only (get-derivative (derivative-id uint))
    (map-get? derivatives derivative-id)
)

(define-read-only (get-position (position-id uint))
    (map-get? positions position-id)
)

(define-read-only (get-climate-data (derivative-id uint) (reading-height uint))
    (map-get? climate-data {derivative-id: derivative-id, reading-height: reading-height})
)

(define-read-only (get-precipitation-index (region (string-ascii 50)) (period uint))
    (map-get? precipitation-index {region: region, period: period})
)

(define-read-only (get-catastrophe-probability (region (string-ascii 50)) (event-type (string-ascii 30)))
    (map-get? catastrophe-probability {region: region, event-type: event-type})
)

(define-read-only (get-user-balance (user principal))
    (default-to u0 (map-get? user-balances user))
)

(define-read-only (is-oracle-authorized (oracle principal))
    (default-to false (map-get? authorized-oracles oracle))
)

(define-read-only (get-platform-fee-rate)
    (var-get platform-fee-rate)
)

;; Calculate potential payout for a position
(define-read-only (calculate-payout (position-id uint) (current-value uint))
    (let
        (
            (position (unwrap! (map-get? positions position-id) err-not-found))
            (derivative (unwrap! (map-get? derivatives (get derivative-id position)) err-not-found))
            (strike (get strike-value derivative))
            (size (get size position))
        )
        (ok (if (> current-value strike)
            ;; In the money: payout proportional to difference
            (/ (* size (- current-value strike)) strike)
            ;; Out of the money
            u0
        ))
    )
)

;; Private functions

(define-private (is-contract-owner)
    (is-eq tx-sender contract-owner)
)

;; Public functions

;; Oracle management
(define-public (authorize-oracle (oracle principal))
    (begin
        (asserts! (is-contract-owner) err-owner-only)
        (ok (map-set authorized-oracles oracle true))
    )
)

(define-public (revoke-oracle (oracle principal))
    (begin
        (asserts! (is-contract-owner) err-owner-only)
        (ok (map-set authorized-oracles oracle false))
    )
)

;; Create a new climate derivative
(define-public (create-derivative
    (derivative-type uint)
    (region (string-ascii 50))
    (strike-value uint)
    (expiration-block uint)
    (premium-rate uint))
    (let
        (
            (derivative-id (var-get next-derivative-id))
        )
        (asserts! (or (is-eq derivative-type DERIVATIVE-TYPE-PRECIPITATION)
                      (or (is-eq derivative-type DERIVATIVE-TYPE-TEMPERATURE)
                          (is-eq derivative-type DERIVATIVE-TYPE-CATASTROPHE))) err-invalid-params)
        (asserts! (> strike-value u0) err-invalid-params)
        (asserts! (> expiration-block block-height) err-invalid-params)

        (map-set derivatives derivative-id
            {
                derivative-type: derivative-type,
                region: region,
                strike-value: strike-value,
                expiration-block: expiration-block,
                premium-rate: premium-rate,
                created-at: block-height,
                creator: tx-sender,
                is-active: true
            }
        )
        (var-set next-derivative-id (+ derivative-id u1))
        (ok derivative-id)
    )
)

;; Deposit collateral
(define-public (deposit-collateral (amount uint))
    (let
        (
            (current-balance (get-user-balance tx-sender))
        )
        (asserts! (> amount u0) err-invalid-params)
        (map-set user-balances tx-sender (+ current-balance amount))
        (ok true)
    )
)

;; Withdraw collateral
(define-public (withdraw-collateral (amount uint))
    (let
        (
            (current-balance (get-user-balance tx-sender))
        )
        (asserts! (>= current-balance amount) err-insufficient-balance)
        (map-set user-balances tx-sender (- current-balance amount))
        (ok true)
    )
)

;; Open a position on a derivative
(define-public (open-position
    (derivative-id uint)
    (size uint)
    (collateral-amount uint))
    (let
        (
            (position-id (var-get next-position-id))
            (derivative (unwrap! (map-get? derivatives derivative-id) err-not-found))
            (user-balance (get-user-balance tx-sender))
            (premium (/ (* size (get premium-rate derivative)) u10000))
        )
        (asserts! (get is-active derivative) err-invalid-params)
        (asserts! (> (get expiration-block derivative) block-height) err-invalid-params)
        (asserts! (>= user-balance collateral-amount) err-insufficient-balance)
        (asserts! (> size u0) err-invalid-params)

        ;; Lock collateral
        (map-set user-balances tx-sender (- user-balance collateral-amount))

        (map-set positions position-id
            {
                derivative-id: derivative-id,
                holder: tx-sender,
                size: size,
                entry-price: premium,
                collateral: collateral-amount,
                opened-at: block-height,
                status: STATUS-ACTIVE,
                settled-value: none
            }
        )
        (var-set next-position-id (+ position-id u1))
        (ok position-id)
    )
)

;; Submit climate data (oracle only)
(define-public (submit-climate-data
    (derivative-id uint)
    (value uint))
    (begin
        (asserts! (is-oracle-authorized tx-sender) err-oracle-not-authorized)
        (asserts! (is-some (map-get? derivatives derivative-id)) err-not-found)

        (map-set climate-data
            {derivative-id: derivative-id, reading-height: block-height}
            {
                value: value,
                oracle: tx-sender,
                timestamp: block-height
            }
        )
        (ok true)
    )
)

;; Update precipitation index (oracle only)
(define-public (update-precipitation-index
    (region (string-ascii 50))
    (period uint)
    (total-mm uint)
    (avg-mm uint)
    (days-recorded uint))
    (begin
        (asserts! (is-oracle-authorized tx-sender) err-oracle-not-authorized)
        (asserts! (> days-recorded u0) err-invalid-params)

        (map-set precipitation-index
            {region: region, period: period}
            {
                total-mm: total-mm,
                avg-mm: avg-mm,
                days-recorded: days-recorded,
                last-updated: block-height
            }
        )
        (ok true)
    )
)

;; Update catastrophe event probability (oracle only)
(define-public (update-catastrophe-probability
    (region (string-ascii 50))
    (event-type (string-ascii 30))
    (probability uint)
    (severity-index uint))
    (begin
        (asserts! (is-oracle-authorized tx-sender) err-oracle-not-authorized)
        (asserts! (<= probability u10000) err-invalid-params) ;; Max 100%

        (map-set catastrophe-probability
            {region: region, event-type: event-type}
            {
                probability: probability,
                severity-index: severity-index,
                last-updated: block-height,
                oracle: tx-sender
            }
        )
        (ok true)
    )
)

;; Settle a position
(define-public (settle-position (position-id uint))
    (let
        (
            (position (unwrap! (map-get? positions position-id) err-not-found))
            (derivative (unwrap! (map-get? derivatives (get derivative-id position)) err-not-found))
            (climate-reading (map-get? climate-data
                {derivative-id: (get derivative-id position),
                 reading-height: (get expiration-block derivative)}))
        )
        (asserts! (is-eq (get holder position) tx-sender) err-unauthorized)
        (asserts! (is-eq (get status position) STATUS-ACTIVE) err-position-closed)
        (asserts! (>= block-height (get expiration-block derivative)) err-invalid-params)

        (match climate-reading
            reading
            (let
                (
                    (final-value (get value reading))
                    (payout (unwrap! (calculate-payout position-id final-value) err-settlement-failed))
                    (total-return (+ (get collateral position) payout))
                    (user-balance (get-user-balance tx-sender))
                )
                ;; Update position status
                (map-set positions position-id
                    (merge position {
                        status: STATUS-SETTLED,
                        settled-value: (some final-value)
                    })
                )
                ;; Return collateral plus payout
                (map-set user-balances tx-sender (+ user-balance total-return))
                (ok total-return)
            )
            ;; No climate data available at expiration
            err-settlement-failed
        )
    )
)

;; Close a position before expiration (forfeit position, recover collateral minus fee)
(define-public (close-position (position-id uint))
    (let
        (
            (position (unwrap! (map-get? positions position-id) err-not-found))
            (fee (/ (get collateral position) u100)) ;; 1% early close fee
            (refund (- (get collateral position) fee))
            (user-balance (get-user-balance tx-sender))
        )
        (asserts! (is-eq (get holder position) tx-sender) err-unauthorized)
        (asserts! (is-eq (get status position) STATUS-ACTIVE) err-position-closed)

        (map-set positions position-id
            (merge position {status: STATUS-CANCELLED})
        )
        (map-set user-balances tx-sender (+ user-balance refund))
        (ok refund)
    )
)

;; Update platform fee rate (owner only)
(define-public (set-platform-fee-rate (new-rate uint))
    (begin
        (asserts! (is-contract-owner) err-owner-only)
        (asserts! (<= new-rate u1000) err-invalid-params) ;; Max 10%
        (ok (var-set platform-fee-rate new-rate))
    )
)

;; Initialize contract with owner as first oracle
(begin
    (map-set authorized-oracles contract-owner true)
)
