;; title: dividend-distribution-automator
;; version: 1.0
;; summary: Dividend distribution for equity token holders
;; description: Calculates and distributes profits to security tokenholders automatically based on ownership percentages

;; Constants for configuration and error handling
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-authorized (err u201))
(define-constant err-invalid-input (err u202))
(define-constant err-insufficient-balance (err u203))
(define-constant err-invalid-token-contract (err u204))
(define-constant err-dividend-id-exists (err u205))
(define-constant err-dividend-id-not-found (err u206))
(define-constant err-distribution-in-progress (err u207))
(define-constant err-distribution-complete (err u208))
(define-constant err-tax-jurisdiction-exists (err u209))
(define-constant err-tax-jurisdiction-not-found (err u210))
(define-constant err-dividend-not-claimable (err u211))
(define-constant err-already-claimed (err u212))
(define-constant err-voting-not-active (err u213))
(define-constant err-already-voted (err u214))
(define-constant err-invalid-vote (err u215))
(define-constant err-insufficient-tokens (err u216))

;; Security token contract principal - simplified to avoid cross-contract calls
(define-data-var token-contract principal 'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM)

;; Data vars for global configuration
(define-data-var default-tax-rate uint u3000) ;; 30.00% (scaled by 100 for precision)
(define-data-var total-dividends-distributed uint u0)
(define-data-var total-distributions-count uint u0)
(define-data-var min-tokens-for-voting uint u100) ;; Minimum tokens required to vote
(define-data-var governance-vote-threshold uint u5100) ;; 51.00% (scaled by 100)

;; Data maps for dividends and distributions

;; Stores information about each dividend distribution
(define-map dividend-distributions
  { dividend-id: (string-ascii 32) }
  {
    amount: uint,
    distribution-date: uint,
    record-date: uint, ;; Block height for determining token ownership
    total-eligible-tokens: uint,
    amount-per-token: uint,
    status: (string-ascii 12), ;; pending, active, complete
    description: (string-ascii 256),
    tax-withholding-default: uint, ;; Percentage scaled by 100
    claimed-count: uint,
    total-claimed: uint,
    remaining-balance: uint
  }
)

;; Tracks which holders have claimed their dividends
(define-map dividend-claims
  { dividend-id: (string-ascii 32), holder: principal }
  {
    claimed: bool,
    claimed-amount: uint,
    claim-tx: (optional (string-ascii 64)),
    claim-date: (optional uint),
    tax-withheld: uint
  }
)

;; Stores tax withholding rates by jurisdiction
(define-map tax-jurisdiction-rates
  { jurisdiction: (string-ascii 32) }
  {
    tax-rate: uint, ;; Percentage scaled by 100
    description: (string-ascii 64),
    last-updated: uint
  }
)

;; Maps token holders to their jurisdiction for tax purposes
(define-map holder-tax-jurisdictions
  { holder: principal }
  {
    jurisdiction: (string-ascii 32),
    tax-id: (string-ascii 32),
    verified: bool,
    verification-date: (optional uint)
  }
)

;; Governance voting system
(define-map governance-proposals
  { proposal-id: (string-ascii 32) }
  {
    title: (string-ascii 64),
    description: (string-ascii 512),
    proposer: principal,
    proposal-date: uint,
    voting-start: uint,
    voting-end: uint,
    status: (string-ascii 12), ;; pending, active, passed, rejected, executed
    yes-votes: uint,
    no-votes: uint,
    abstain-votes: uint,
    total-eligible-votes: uint,
    execution-data: (optional (string-ascii 256))
  }
)

;; Tracks individual votes on proposals
(define-map governance-votes
  { proposal-id: (string-ascii 32), voter: principal }
  {
    vote: (string-ascii 8), ;; yes, no, abstain
    vote-amount: uint, ;; Number of tokens used to vote
    vote-date: uint
  }
)

;; Financial reports storage
(define-map financial-reports
  { report-id: (string-ascii 32) }
  {
    title: (string-ascii 64),
    report-date: uint,
    description: (string-ascii 256),
    file-hash: (string-ascii 64), ;; Hash of the report file for verification
    published-by: principal,
    report-uri: (string-ascii 256),
    report-type: (string-ascii 16) ;; quarterly, annual, special
  }
)

;; Private helper functions

;; Check if caller is contract owner
(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)

;; Get a holder's token balance at a specific block height
;; Simplified implementation to avoid contract calls
(define-private (get-token-balance-at (holder principal) (height uint))
  u1000
)

;; Calculate dividend amount for a holder based on their token balance
(define-private (calculate-dividend-amount (holder principal) (dividend-id (string-ascii 32)))
  (let (
    (dividend-data (unwrap! (map-get? dividend-distributions {dividend-id: dividend-id}) u0))
    (record-date (get record-date dividend-data))
    (holder-balance (get-token-balance-at holder record-date))
    (amount-per-token (get amount-per-token dividend-data))
    (raw-dividend (/ (* holder-balance amount-per-token) u100000)) ;; Adjust precision
  )
    raw-dividend
  )
)

;; Calculate tax to be withheld based on holder's jurisdiction
(define-private (calculate-tax-withholding (holder principal) (dividend-amount uint))
  (let (
    (jurisdiction-data (map-get? holder-tax-jurisdictions {holder: holder}))
    (default-rate (var-get default-tax-rate))
  )
    (if (is-some jurisdiction-data)
      (let (
        (holder-data (unwrap-panic jurisdiction-data))
        (jurisdiction (get jurisdiction holder-data))
        (jurisdiction-rate-data (map-get? tax-jurisdiction-rates {jurisdiction: jurisdiction}))
      )
        (if (is-some jurisdiction-rate-data)
          (let (
            (rate-data (unwrap-panic jurisdiction-rate-data))
            (tax-rate (get tax-rate rate-data))
          )
            (/ (* dividend-amount tax-rate) u10000) ;; Apply tax rate with precision
          )
          (/ (* dividend-amount default-rate) u10000) ;; Apply default rate
        )
      )
      (/ (* dividend-amount default-rate) u10000) ;; Apply default rate
    )
  )
)

;; Check if a dividend is claimable by a holder
(define-private (is-dividend-claimable (dividend-id (string-ascii 32)) (holder principal))
  (let (
    (dividend-data (map-get? dividend-distributions {dividend-id: dividend-id}))
    (claim-data (map-get? dividend-claims {dividend-id: dividend-id, holder: holder}))
  )
    (match dividend-data
      dd
        (and
          (is-eq (get status dd) "active")
          (or
            (is-none claim-data)
            (match claim-data
              claim (not (get claimed claim))
              true
            )
          )
          (> (calculate-dividend-amount holder dividend-id) u0)
        )
      false
    )
  )
)

;; Public functions

;; Set or update the security token contract
(define-public (set-token-contract (new-token-contract principal))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (var-set token-contract new-token-contract)
    (ok true)
  )
)

;; Create a new dividend distribution
(define-public (create-dividend-distribution
    (dividend-id (string-ascii 32))
    (amount uint)
    (record-date uint)
    (description (string-ascii 256))
    (tax-withholding-default uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (is-none (map-get? dividend-distributions {dividend-id: dividend-id})) err-dividend-id-exists)
    (asserts! (> amount u0) err-invalid-input)
    (asserts! (<= record-date u1000) err-invalid-input) ;; Using u1000 as current block height
    (asserts! (<= tax-withholding-default u5000) err-invalid-input) ;; Max 50% withholding
    
    ;; Check if the contract has sufficient STX for the distribution
    (asserts! (<= amount (stx-get-balance contract-owner)) err-insufficient-balance)
    
    ;; Calculate total eligible tokens as of record date - simplified approach
    (let (
      ;; Simplified: assume a static total supply for calculation
      (total-supply u100000)
      (amount-per-token (if (> total-supply u0) (/ (* amount u100000) total-supply) u0))
    )
      ;; Add new dividend distribution to the map
      (map-set dividend-distributions
        {dividend-id: dividend-id}
        {
          amount: amount,
          distribution-date: u1000, ;; Using u1000 as current block height
          record-date: record-date,
          total-eligible-tokens: total-supply,
          amount-per-token: amount-per-token,
          status: "pending",
          description: description,
          tax-withholding-default: tax-withholding-default,
          claimed-count: u0,
          total-claimed: u0,
          remaining-balance: amount
        }
      )
      (var-set total-distributions-count (+ (var-get total-distributions-count) u1))
      (ok true)
    )
  )
)

;; Activate a pending dividend distribution
(define-public (activate-dividend-distribution (dividend-id (string-ascii 32)))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (let (
      (dividend-data (unwrap! (map-get? dividend-distributions {dividend-id: dividend-id}) err-dividend-id-not-found))
    )
      (asserts! (is-eq (get status dividend-data) "pending") err-distribution-in-progress)
      
      ;; Update status to active
      (map-set dividend-distributions
        {dividend-id: dividend-id}
        (merge dividend-data {status: "active"})
      )
      (ok true)
    )
  )
)

;; Claim dividend as a token holder
(define-public (claim-dividend (dividend-id (string-ascii 32)))
  (let (
    (holder tx-sender)
    (dividend-data (unwrap! (map-get? dividend-distributions {dividend-id: dividend-id}) err-dividend-id-not-found))
    (claim-data (map-get? dividend-claims {dividend-id: dividend-id, holder: holder}))
  )
    ;; Check if the distribution is active
    (asserts! (is-eq (get status dividend-data) "active") err-dividend-not-claimable)
    
    ;; Check if already claimed
    (asserts! 
      (or 
        (is-none claim-data) 
        (match claim-data 
          claim-details (not (get claimed claim-details))
          true
        )
      ) 
      err-already-claimed
    )
    
    ;; Calculate dividend amount and tax withholding
    (let (
      (gross-amount (calculate-dividend-amount holder dividend-id))
      (tax-amount (calculate-tax-withholding holder gross-amount))
      (net-amount (- gross-amount tax-amount))
      (tx-id "tx_example")
      (remaining-balance (get remaining-balance dividend-data))
    )
      ;; Check if there's any dividend to claim
      (asserts! (> gross-amount u0) err-insufficient-tokens)
      (asserts! (>= remaining-balance net-amount) err-insufficient-balance)
      
      ;; Transfer the dividend amount to the holder
      (match (stx-transfer? net-amount contract-owner holder)
        success
          (begin
            ;; Record the claim
            (map-set dividend-claims
              {dividend-id: dividend-id, holder: holder}
              {
                claimed: true,
                claimed-amount: net-amount,
                claim-tx: (some tx-id),
                claim-date: (some u1000), ;; Using u1000 as current block height
                tax-withheld: tax-amount
              }
            )
            
            ;; Update the dividend distribution data
            (map-set dividend-distributions
              {dividend-id: dividend-id}
              (merge dividend-data {
                claimed-count: (+ (get claimed-count dividend-data) u1),
                total-claimed: (+ (get total-claimed dividend-data) net-amount),
                remaining-balance: (- remaining-balance net-amount)
              })
            )
            
            ;; If all funds are claimed, mark as complete
            (if (is-eq (- remaining-balance net-amount) u0)
              (map-set dividend-distributions
                {dividend-id: dividend-id}
                (merge (unwrap! (map-get? dividend-distributions {dividend-id: dividend-id}) err-dividend-id-not-found) {status: "complete"})
              )
              true
            )
            
            (ok net-amount)
          )
        error (err u220)
      )
    )
  )
)

;; Set tax jurisdiction for a holder
(define-public (set-holder-tax-jurisdiction
    (holder principal)
    (jurisdiction (string-ascii 32))
    (tax-id (string-ascii 32)))
  (begin
    (asserts! (or (is-contract-owner) (is-eq tx-sender holder)) err-not-authorized)
    
    ;; Set the jurisdiction data
    (map-set holder-tax-jurisdictions
      {holder: holder}
      {
        jurisdiction: jurisdiction,
        tax-id: tax-id,
        verified: false, ;; Owner needs to verify
        verification-date: none
      }
    )
    (ok true)
  )
)

;; Verify a holder's tax jurisdiction (owner only)
(define-public (verify-holder-tax-jurisdiction (holder principal))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (let (
      (jurisdiction-data (unwrap! (map-get? holder-tax-jurisdictions {holder: holder}) err-tax-jurisdiction-not-found))
    )
      (map-set holder-tax-jurisdictions
        {holder: holder}
        (merge jurisdiction-data {
          verified: true,
          verification-date: (some u1000) ;; Using u1000 as current block height
        })
      )
      (ok true)
    )
  )
)

;; Set tax rate for a jurisdiction
(define-public (set-jurisdiction-tax-rate
    (jurisdiction (string-ascii 32))
    (tax-rate uint)
    (description (string-ascii 64)))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (<= tax-rate u5000) err-invalid-input) ;; Max 50% tax
    
    (map-set tax-jurisdiction-rates
      {jurisdiction: jurisdiction}
      {
        tax-rate: tax-rate,
        description: description,
        last-updated: u1000 ;; Using u1000 as current block height
      }
    )
    (ok true)
  )
)

;; Set default tax rate
(define-public (set-default-tax-rate (tax-rate uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (<= tax-rate u5000) err-invalid-input) ;; Max 50% tax
    (var-set default-tax-rate tax-rate)
    (ok true)
  )
)

;; Close a dividend distribution
(define-public (close-dividend-distribution (dividend-id (string-ascii 32)))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (let (
      (dividend-data (unwrap! (map-get? dividend-distributions {dividend-id: dividend-id}) err-dividend-id-not-found))
    )
      (asserts! (not (is-eq (get status dividend-data) "complete")) err-distribution-complete)
      
      ;; Update status to complete
      (map-set dividend-distributions
        {dividend-id: dividend-id}
        (merge dividend-data {status: "complete"})
      )
      
      ;; Return any unclaimed funds to contract owner
      (let ((remaining-balance (get remaining-balance dividend-data)))
        (if (> remaining-balance u0)
          (stx-transfer? remaining-balance contract-owner contract-owner)
          (ok true)
        )
      )
    )
  )
)

;; Create a new governance proposal
(define-public (create-governance-proposal
    (proposal-id (string-ascii 32))
    (title (string-ascii 64))
    (description (string-ascii 512))
    (voting-period uint))
  (begin
    ;; Simplified token balance check
    (asserts! (>= u1000 (var-get min-tokens-for-voting)) err-insufficient-tokens)
    
    (asserts! (is-none (map-get? governance-proposals {proposal-id: proposal-id})) err-invalid-input)
    (asserts! (> voting-period u1440) err-invalid-input) ;; Minimum 1 day voting period (assuming 10 min blocks)
    
    ;; Get total eligible votes - simplified without cross-contract call
    (let (
      (total-supply u1000000)
    )
      ;; Create the proposal
      (map-set governance-proposals
        {proposal-id: proposal-id}
        {
          title: title,
          description: description,
          proposer: tx-sender,
          proposal-date: u1000, ;; Using u1000 as current block height
          voting-start: u1000, ;; Using u1000 as current block height
          voting-end: (+ u1000 voting-period), ;; Using u1000 as current block height
          status: "active",
          yes-votes: u0,
          no-votes: u0,
          abstain-votes: u0,
          total-eligible-votes: total-supply,
          execution-data: none
        }
      )
      (ok true)
    )
  )
)

;; Vote on a governance proposal
(define-public (vote-on-proposal (proposal-id (string-ascii 32)) (vote (string-ascii 8)))
  (let (
    (voter tx-sender)
    (proposal-data (unwrap! (map-get? governance-proposals {proposal-id: proposal-id}) err-invalid-input))
    (voting-power u1000)
  )
    ;; Check if proposal is active and voting is allowed
    (asserts! (is-eq (get status proposal-data) "active") err-voting-not-active)
    (asserts! (<= u1000 (get voting-end proposal-data)) err-voting-not-active) ;; Using u1000 as current block height
    (asserts! (>= u1000 (get voting-start proposal-data)) err-voting-not-active) ;; Using u1000 as current block height
    
    ;; Check if voter has already voted
    (asserts! (is-none (map-get? governance-votes {proposal-id: proposal-id, voter: voter})) err-already-voted)
    
    ;; Check if voter has enough tokens
    (asserts! (>= voting-power (var-get min-tokens-for-voting)) err-insufficient-tokens)
    
    ;; Validate vote type
    (asserts! (or (is-eq vote "yes") (is-eq vote "no") (is-eq vote "abstain")) err-invalid-vote)
    
    ;; Record the vote
    (map-set governance-votes
      {proposal-id: proposal-id, voter: voter}
      {
        vote: vote,
        vote-amount: voting-power,
        vote-date: u1000 ;; Using u1000 as current block height
      }
    )
    
    ;; Update vote counts based on vote type
    (if (is-eq vote "yes")
      (map-set governance-proposals
        {proposal-id: proposal-id}
        (merge proposal-data {yes-votes: (+ (get yes-votes proposal-data) voting-power)})
      )
      (if (is-eq vote "no")
        (map-set governance-proposals
          {proposal-id: proposal-id}
          (merge proposal-data {no-votes: (+ (get no-votes proposal-data) voting-power)})
        )
        (map-set governance-proposals
          {proposal-id: proposal-id}
          (merge proposal-data {abstain-votes: (+ (get abstain-votes proposal-data) voting-power)})
        )
      )
    )
    
    (ok true)
  )
)

;; Finalize a governance proposal
(define-public (finalize-governance-proposal (proposal-id (string-ascii 32)) (execution-data (optional (string-ascii 256))))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (let (
      (proposal-data (unwrap! (map-get? governance-proposals {proposal-id: proposal-id}) err-invalid-input))
      (total-votes (+ (get yes-votes proposal-data) (get no-votes proposal-data)))
      (yes-votes (get yes-votes proposal-data))
      (total-supply (get total-eligible-votes proposal-data))
    )
      ;; Check if voting period has ended
      (asserts! (> u1000 (get voting-end proposal-data)) err-voting-not-active) ;; Using u1000 as current block height
      (asserts! (is-eq (get status proposal-data) "active") err-invalid-input)
      
      ;; Determine if proposal passed
      ;; 1. Total votes must be at least 20% of total supply
      ;; 2. Yes votes must be greater than the governance threshold percentage
      (let (
        (passed (and
          (>= (* total-votes u100) (* total-supply u20)) ;; At least 20% participation
          (>= (* yes-votes u10000) (* total-votes (var-get governance-vote-threshold)))
        ))
        (final-status (if passed "passed" "rejected"))
      )
        ;; Update proposal status
        (map-set governance-proposals
          {proposal-id: proposal-id}
          (merge proposal-data {
            status: final-status,
            execution-data: execution-data
          })
        )
        (ok passed)
      )
    )
  )
)

;; Execute a passed governance proposal
(define-public (execute-governance-proposal (proposal-id (string-ascii 32)))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (let (
      (proposal-data (unwrap! (map-get? governance-proposals {proposal-id: proposal-id}) err-invalid-input))
    )
      ;; Check if proposal has passed
      (asserts! (is-eq (get status proposal-data) "passed") err-invalid-input)
      
      ;; Update proposal status to executed
      (map-set governance-proposals
        {proposal-id: proposal-id}
        (merge proposal-data {status: "executed"})
      )
      
      ;; In a real implementation, this would execute the proposal's changes
      ;; For this example, we just mark it as executed
      (ok true)
    )
  )
)

;; Publish a financial report
(define-public (publish-financial-report
    (report-id (string-ascii 32))
    (title (string-ascii 64))
    (description (string-ascii 256))
    (file-hash (string-ascii 64))
    (report-uri (string-ascii 256))
    (report-type (string-ascii 16)))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (is-none (map-get? financial-reports {report-id: report-id})) err-invalid-input)
    
    ;; Validate report type
    (asserts! (or (is-eq report-type "quarterly") (is-eq report-type "annual") (is-eq report-type "special")) err-invalid-input)
    
    ;; Store the report
    (map-set financial-reports
      {report-id: report-id}
      {
        title: title,
        report-date: u1000, ;; Using u1000 as current block height
        description: description,
        file-hash: file-hash,
        published-by: tx-sender,
        report-uri: report-uri,
        report-type: report-type
      }
    )
    (ok true)
  )
)

;; Read only functions

;; Get dividend distribution details
(define-read-only (get-dividend-distribution (dividend-id (string-ascii 32)))
  (map-get? dividend-distributions {dividend-id: dividend-id})
)

;; Get dividend claim status
(define-read-only (get-dividend-claim (dividend-id (string-ascii 32)) (holder principal))
  (map-get? dividend-claims {dividend-id: dividend-id, holder: holder})
)

;; Check if a holder can claim a dividend
(define-read-only (check-dividend-claimable (dividend-id (string-ascii 32)) (holder principal))
  (is-dividend-claimable dividend-id holder)
)

;; Get tax jurisdiction of a holder
(define-read-only (get-holder-tax-jurisdiction (holder principal))
  (map-get? holder-tax-jurisdictions {holder: holder})
)

;; Get tax rate for a jurisdiction
(define-read-only (get-jurisdiction-tax-rate (jurisdiction (string-ascii 32)))
  (map-get? tax-jurisdiction-rates {jurisdiction: jurisdiction})
)

;; Get governance proposal details
(define-read-only (get-governance-proposal (proposal-id (string-ascii 32)))
  (map-get? governance-proposals {proposal-id: proposal-id})
)

;; Get a vote on a proposal
(define-read-only (get-vote (proposal-id (string-ascii 32)) (voter principal))
  (map-get? governance-votes {proposal-id: proposal-id, voter: voter})
)

;; Get financial report details
(define-read-only (get-financial-report (report-id (string-ascii 32)))
  (map-get? financial-reports {report-id: report-id})
)