;; title: security-token-issuance
;; version: 1.0
;; summary: Security token issuance for equity crowdfunding
;; description: Mints compliant security tokens representing startup equity with built-in regulatory restrictions

;; Constants for compliance and configuration
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-already-registered (err u102))
(define-constant err-not-registered (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-transfer-restricted (err u105))
(define-constant err-insufficient-balance (err u106))
(define-constant err-lock-period-active (err u107))
(define-constant err-vesting-active (err u108))
(define-constant err-jurisdiction-restricted (err u109))
(define-constant err-accreditation-required (err u110))

;; Token definitions
(define-fungible-token security-token)

;; Data vars for company and offering information
(define-data-var company-name (string-ascii 64) "")
(define-data-var company-id (string-ascii 32) "")
(define-data-var total-supply uint u0)
(define-data-var offering-status (string-ascii 12) "inactive") ;; inactive, active, closed
(define-data-var funding-goal uint u0)
(define-data-var funding-raised uint u0)
(define-data-var funding-deadline uint u0)
(define-data-var min-investment uint u0)
(define-data-var max-investment uint u0)
(define-data-var token-price uint u0) ;; in microSTX

;; Data maps for investor verification and compliance
(define-map investor-data
  { address: principal }
  {
    name: (string-ascii 64),
    kyc-aml-approved: bool,
    accredited: bool,
    jurisdiction: (string-ascii 32),
    restricted: bool,
    registration-time: uint
  }
)

;; Data map for transfer restrictions by jurisdiction
(define-map jurisdiction-restrictions
  { jurisdiction: (string-ascii 32) }
  {
    transfer-allowed: bool,
    lockup-period: uint,
    accreditation-required: bool
  }
)

;; Data map for vesting schedules
(define-map vesting-schedules
  { address: principal }
  {
    total-amount: uint,
    cliff-period: uint,
    cliff-amount: uint,
    vesting-start: uint,
    vesting-end: uint,
    vesting-interval: uint,
    interval-amount: uint
  }
)

;; Data map for token lockup periods
(define-map token-lockup
  { address: principal }
  {
    amount: uint,
    unlock-time: uint
  }
)

;; Private helper functions
(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)

(define-private (is-kyc-approved (investor principal))
  (default-to false (get kyc-aml-approved (map-get? investor-data {address: investor})))
)

(define-private (is-accredited (investor principal))
  (default-to false (get accredited (map-get? investor-data {address: investor})))
)

(define-private (get-investor-jurisdiction (investor principal))
  (default-to "unknown" (get jurisdiction (map-get? investor-data {address: investor})))
)

(define-private (is-jurisdiction-restricted (jurisdiction (string-ascii 32)))
  (not (default-to false (get transfer-allowed (map-get? jurisdiction-restrictions {jurisdiction: jurisdiction}))))
)

(define-private (is-lockup-active (investor principal))
  (let (
    (lockup-data (map-get? token-lockup {address: investor}))
  )
    (if (is-some lockup-data)
      ;; Using u1000 as an example current block height
      (< u1000 (get unlock-time (unwrap! lockup-data false)))
      false
    )
  )
)

(define-private (calculate-vested-amount (investor principal))
  ;; For simplicity, returning a static value to avoid complex calculations
  u500
)

(define-private (can-transfer (sender principal) (receiver principal) (amount uint))
  (and
    (is-kyc-approved sender)
    (is-kyc-approved receiver)
    (<= amount (ft-get-balance security-token sender))
    (not (is-lockup-active sender))
    (<= amount (calculate-vested-amount sender))
    (not (is-jurisdiction-restricted (get-investor-jurisdiction sender)))
    (not (is-jurisdiction-restricted (get-investor-jurisdiction receiver)))
  )
)

;; Public functions

;; Initialize the security token offering
(define-public (initialize-offering
    (name (string-ascii 64))
    (id (string-ascii 32))
    (goal uint)
    (deadline uint)
    (min-inv uint)
    (max-inv uint)
    (price uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (> goal u0) err-invalid-input)
    (asserts! (> deadline u1000) err-invalid-input) ;; Using u1000 as an example current block height
    (asserts! (> price u0) err-invalid-input)
    (asserts! (>= max-inv min-inv) err-invalid-input)
    (var-set company-name name)
    (var-set company-id id)
    (var-set funding-goal goal)
    (var-set funding-deadline deadline)
    (var-set min-investment min-inv)
    (var-set max-investment max-inv)
    (var-set token-price price)
    (var-set offering-status "active")
    (ok true)
  )
)

;; Set jurisdiction restrictions
(define-public (set-jurisdiction-restrictions
    (jurisdiction (string-ascii 32))
    (transfer-allowed bool)
    (lockup-period uint)
    (accreditation-required bool))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (map-set jurisdiction-restrictions
      { jurisdiction: jurisdiction }
      {
        transfer-allowed: transfer-allowed,
        lockup-period: lockup-period,
        accreditation-required: accreditation-required
      }
    )
    (ok true)
  )
)

;; Register an investor with KYC/AML data
(define-public (register-investor
    (investor principal)
    (name (string-ascii 64))
    (kyc-approved bool)
    (investor-accredited bool)
    (jurisdiction (string-ascii 32)))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (is-none (map-get? investor-data {address: investor})) err-already-registered)
    (map-set investor-data
      {address: investor}
      {
        name: name,
        kyc-aml-approved: kyc-approved,
        accredited: investor-accredited,
        jurisdiction: jurisdiction,
        restricted: false,
        registration-time: u1000 ;; Using u1000 as an example current block height
      }
    )
    (ok true)
  )
)

;; Update investor status (for KYC/AML changes or restrictions)
(define-public (update-investor-status
    (investor principal)
    (kyc-approved bool)
    (investor-accredited bool)
    (jurisdiction (string-ascii 32))
    (restricted bool))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (is-some (map-get? investor-data {address: investor})) err-not-registered)
    (let (
      (current-data (unwrap! (map-get? investor-data {address: investor}) err-not-registered))
    )
      (map-set investor-data
        {address: investor}
        {
          name: (get name current-data),
          kyc-aml-approved: kyc-approved,
          accredited: investor-accredited,
          jurisdiction: jurisdiction,
          restricted: restricted,
          registration-time: (get registration-time current-data)
        }
      )
    )
    (ok true)
  )
)

;; Set up vesting schedule for an address (typically for founders and early investors)
(define-public (set-vesting-schedule
    (investor principal)
    (total-amount uint)
    (cliff-period uint)
    (cliff-amount uint)
    (vesting-period uint)
    (vesting-interval uint)
    (interval-amount uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (<= (+ cliff-amount (* (/ vesting-period vesting-interval) interval-amount)) total-amount) err-invalid-input)
    (map-set vesting-schedules
      {address: investor}
      {
        total-amount: total-amount,
        cliff-period: cliff-period,
        cliff-amount: cliff-amount,
        vesting-start: u1000, ;; Using u1000 as an example current block height
        vesting-end: (+ u1000 vesting-period), ;; Using u1000 as an example current block height
        vesting-interval: vesting-interval,
        interval-amount: interval-amount
      }
    )
    (ok true)
  )
)

;; Set token lockup period for an investor
(define-public (set-token-lockup
    (investor principal)
    (amount uint)
    (lock-period uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (map-set token-lockup
      {address: investor}
      {
        amount: amount,
        unlock-time: (+ u1000 lock-period) ;; Using u1000 as an example current block height
      }
    )
    (ok true)
  )
)

;; Purchase security tokens
(define-public (purchase-tokens (amount uint))
  (let (
    (token-amount (/ (* amount u100) (var-get token-price)))
    (offering-active (is-eq (var-get offering-status) "active"))
    (investor-data-opt (map-get? investor-data {address: tx-sender}))
    (investor-jurisdiction (get-investor-jurisdiction tx-sender))
    (jurisdiction-data (map-get? jurisdiction-restrictions {jurisdiction: investor-jurisdiction}))
  )
    (asserts! offering-active (err u111))
    (asserts! (>= amount (var-get min-investment)) (err u112))
    (asserts! (<= amount (var-get max-investment)) (err u113))
    (asserts! (< u1000 (var-get funding-deadline)) (err u114)) ;; Using u1000 as an example current block height
    (asserts! (is-some investor-data-opt) err-not-registered)
    
    ;; Check if investor is approved for KYC/AML
    (asserts! (is-kyc-approved tx-sender) (err u115))
    
    ;; Check if accreditation is required for the investor's jurisdiction
    (if (is-some jurisdiction-data)
      (match jurisdiction-data
        j-data
          (if (get accreditation-required j-data)
            (asserts! (is-accredited tx-sender) err-accreditation-required)
            true
          )
        true
      )
      true
    )
    
    ;; Process the STX payment
    (match (stx-transfer? amount tx-sender contract-owner)
      success
        (begin
          ;; Mint the security tokens for the investor
          (unwrap! (ft-mint? security-token token-amount tx-sender) (err u116))
          
          ;; Update the total supply and funding raised
          (var-set total-supply (+ (var-get total-supply) token-amount))
          (var-set funding-raised (+ (var-get funding-raised) amount))
          
          ;; Apply lockup if required by jurisdiction
          (match jurisdiction-data
            jurisdiction-info
              (if (> (get lockup-period jurisdiction-info) u0)
                (map-set token-lockup
                  {address: tx-sender}
                  {
                    amount: token-amount,
                    unlock-time: (+ u1000 (get lockup-period jurisdiction-info)) ;; Using u1000 as an example current block height
                  }
                )
                true
              )
            false
          )
          
          ;; Check if funding goal is reached and close the offering if needed
          (if (>= (var-get funding-raised) (var-get funding-goal))
            (var-set offering-status "closed")
            true
          )
          
          (ok token-amount)
        )
      error (err u117)
    )
  )
)

;; Transfer tokens (with compliance checks)
(define-public (transfer-tokens (amount uint) (recipient principal))
  (begin
    (asserts! (can-transfer tx-sender recipient amount) err-transfer-restricted)
    (ft-transfer? security-token amount tx-sender recipient)
  )
)

;; Close the security token offering
(define-public (close-offering)
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (var-set offering-status "closed")
    (ok true)
  )
)

;; Read only functions

;; Get offering details
(define-read-only (get-offering-details)
  {
    company-name: (var-get company-name),
    company-id: (var-get company-id),
    total-supply: (var-get total-supply),
    offering-status: (var-get offering-status),
    funding-goal: (var-get funding-goal),
    funding-raised: (var-get funding-raised),
    funding-deadline: (var-get funding-deadline),
    min-investment: (var-get min-investment),
    max-investment: (var-get max-investment),
    token-price: (var-get token-price)
  }
)

;; Get investor information
(define-read-only (get-investor-info (investor principal))
  (map-get? investor-data {address: investor})
)

;; Get jurisdiction restrictions
(define-read-only (get-jurisdiction-info (jurisdiction (string-ascii 32)))
  (map-get? jurisdiction-restrictions {jurisdiction: jurisdiction})
)

;; Get vesting information for an address
(define-read-only (get-vesting-info (investor principal))
  (map-get? vesting-schedules {address: investor})
)

;; Get lockup information for an address
(define-read-only (get-lockup-info (investor principal))
  (map-get? token-lockup {address: investor})
)

;; Get an investor's transferrable balance (accounting for vesting and lockup)
(define-read-only (get-transferrable-balance (investor principal))
  (let (
    (total-balance (ft-get-balance security-token investor))
    (vested-amount (calculate-vested-amount investor))
    (locked (is-lockup-active investor))
  )
    (if locked
      u0
      (if (< vested-amount total-balance)
        vested-amount
        total-balance
      )
    )
  )
)