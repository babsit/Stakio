;; Stakio Smart Contract
;; Stake STX tokens in pools and receive staking shares
;; Unstake your tokens after the commitment period completes

;; Constants
(define-constant POOL_OPERATOR tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INSUFFICIENT_STAKE (err u101))
(define-constant ERR_STAKE_NOT_FOUND (err u102))
(define-constant ERR_STILL_COMMITTED (err u103))
(define-constant ERR_INVALID_STAKE_AMOUNT (err u104))
(define-constant ERR_INVALID_COMMITMENT (err u105))
(define-constant ERR_ALREADY_UNSTAKED (err u106))

;; Minimum commitment period in blocks (approximately 1 day = 144 blocks)
(define-constant MIN_COMMITMENT_BLOCKS u144)

;; Token trait implementation
(define-fungible-token staking-share)

;; Data Variables
(define-data-var token-name (string-ascii 32) "Staking Share")
(define-data-var token-symbol (string-ascii 10) "STAKE")
(define-data-var token-decimals uint u6)
(define-data-var total-supply uint u0)
(define-data-var stake-counter uint u0)

;; Data Maps
(define-map staking-positions
  { staker: principal, stake-id: uint }
  {
    staked-amount: uint,
    entry-block: uint,
    release-block: uint,
    is-unstaked: bool
  }
)

(define-map staker-position-list
  { staker: principal }
  { stake-ids: (list 100 uint) }
)

;; Read-only functions
(define-read-only (get-name)
  (ok (var-get token-name))
)

(define-read-only (get-symbol)
  (ok (var-get token-symbol))
)

(define-read-only (get-decimals)
  (ok (var-get token-decimals))
)

(define-read-only (get-total-supply)
  (ok (ft-get-supply staking-share))
)

(define-read-only (get-balance (who principal))
  (ok (ft-get-balance staking-share who))
)

(define-read-only (get-position-details (staker principal) (stake-id uint))
  (map-get? staking-positions { staker: staker, stake-id: stake-id })
)

(define-read-only (get-staker-positions (staker principal))
  (default-to 
    { stake-ids: (list) }
    (map-get? staker-position-list { staker: staker })
  )
)

(define-read-only (get-current-block)
  (ok stacks-block-height)
)

(define-read-only (can-unstake (staker principal) (stake-id uint))
  (match (map-get? staking-positions { staker: staker, stake-id: stake-id })
    position-data
    (and 
      (>= stacks-block-height (get release-block position-data))
      (not (get is-unstaked position-data))
    )
    false
  )
)

(define-read-only (get-stake-counter)
  (var-get stake-counter)
)

;; Private functions
(define-private (record-stake-position (staker principal) (stake-id uint))
  (let ((existing-stakes (get stake-ids (get-staker-positions staker))))
    (match (as-max-len? (append existing-stakes stake-id) u100)
      updated-stakes (map-set staker-position-list
                       { staker: staker }
                       { stake-ids: updated-stakes })
      (map-set staker-position-list
        { staker: staker }
        { stake-ids: existing-stakes })
    )
  )
)

;; Public functions
(define-public (transfer (amount uint) (from principal) (to principal) (memo (optional (buff 34))))
  (begin
    (asserts! (or (is-eq from tx-sender) (is-eq from POOL_OPERATOR)) ERR_NOT_AUTHORIZED)
    (ft-transfer? staking-share amount from to)
  )
)

(define-public (stake-tokens (staked-amount uint) (commitment-period uint))
  (let (
    (stake-id (+ (var-get stake-counter) u1))
    (release-block (+ stacks-block-height commitment-period))
    (staker tx-sender)
  )
    ;; Input validation
    (asserts! (> staked-amount u0) ERR_INVALID_STAKE_AMOUNT)
    (asserts! (>= commitment-period MIN_COMMITMENT_BLOCKS) ERR_INVALID_COMMITMENT)
    (asserts! (>= (stx-get-balance staker) staked-amount) ERR_INSUFFICIENT_STAKE)
    
    ;; Transfer STX to contract
    (try! (stx-transfer? staked-amount staker (as-contract tx-sender)))
    
    ;; Mint Staking Share tokens to staker
    (try! (ft-mint? staking-share staked-amount staker))
    
    ;; Record the staking position
    (map-set staking-positions
      { staker: staker, stake-id: stake-id }
      {
        staked-amount: staked-amount,
        entry-block: stacks-block-height,
        release-block: release-block,
        is-unstaked: false
      }
    )
    
    ;; Add stake ID to staker's list
    (record-stake-position staker stake-id)
    
    ;; Update stake counter
    (var-set stake-counter stake-id)
    
    (ok { stake-id: stake-id, release-block: release-block })
  )
)

(define-public (unstake-tokens (stake-id uint))
  (let (
    (staker tx-sender)
    (position-key { staker: staker, stake-id: stake-id })
  )
    (match (map-get? staking-positions position-key)
      position-data
      (begin
        ;; Validate unstaking conditions
        (asserts! (not (get is-unstaked position-data)) ERR_ALREADY_UNSTAKED)
        (asserts! (>= stacks-block-height (get release-block position-data)) ERR_STILL_COMMITTED)
        (asserts! (>= (ft-get-balance staking-share staker) (get staked-amount position-data)) ERR_INSUFFICIENT_STAKE)
        
        ;; Burn Staking Share tokens
        (try! (ft-burn? staking-share (get staked-amount position-data) staker))
        
        ;; Transfer STX back to staker
        (try! (as-contract (stx-transfer? (get staked-amount position-data) tx-sender staker)))
        
        ;; Mark as unstaked
        (map-set staking-positions
          position-key
          (merge position-data { is-unstaked: true })
        )
        
        (ok (get staked-amount position-data))
      )
      ERR_STAKE_NOT_FOUND
    )
  )
)

(define-public (force-unstake (staker principal) (stake-id uint))
  (let (
    (position-key { staker: staker, stake-id: stake-id })
  )
    ;; Only pool operator can perform force unstake
    (asserts! (is-eq tx-sender POOL_OPERATOR) ERR_NOT_AUTHORIZED)
    
    (match (map-get? staking-positions position-key)
      position-data
      (begin
        ;; Validate unstaking conditions
        (asserts! (not (get is-unstaked position-data)) ERR_ALREADY_UNSTAKED)
        (asserts! (>= (ft-get-balance staking-share staker) (get staked-amount position-data)) ERR_INSUFFICIENT_STAKE)
        
        ;; Burn Staking Share tokens
        (try! (ft-burn? staking-share (get staked-amount position-data) staker))
        
        ;; Transfer STX back to staker
        (try! (as-contract (stx-transfer? (get staked-amount position-data) tx-sender staker)))
        
        ;; Mark as unstaked
        (map-set staking-positions
          position-key
          (merge position-data { is-unstaked: true })
        )
        
        (ok (get staked-amount position-data))
      )
      ERR_STAKE_NOT_FOUND
    )
  )
)

;; Initialize contract
(print "StakingPool contract initialized successfully")