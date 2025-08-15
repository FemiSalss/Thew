;; Thew - Financial Muscle Protocol
;; A subsidiary contract to QuickLend focusing on enhanced lending power
;; Built on Stacks blockchain using Clarity smart contracts
;; Provides leveraged lending capabilities and financial strength metrics

;; Contract constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-unauthorized (err u202))
(define-constant err-invalid-amount (err u203))
(define-constant err-insufficient-muscle (err u204))
(define-constant err-muscle-locked (err u205))
(define-constant err-payment-failed (err u206))
(define-constant err-contract-paused (err u207))
(define-constant err-invalid-multiplier (err u208))
(define-constant err-max-leverage-exceeded (err u209))
(define-constant err-insufficient-collateral (err u210))
(define-constant err-cooling-down (err u211))
(define-constant err-muscle-tier-invalid (err u212))
(define-constant err-boost-expired (err u213))
(define-constant err-already-boosted (err u214))
(define-constant err-insufficient-balance (err u215))

;; Financial muscle tiers and limits
(define-constant bronze-muscle-threshold u500000) ;; 0.5 STX
(define-constant silver-muscle-threshold u2000000) ;; 2 STX
(define-constant gold-muscle-threshold u10000000) ;; 10 STX
(define-constant platinum-muscle-threshold u50000000) ;; 50 STX

(define-constant bronze-leverage-multiplier u150) ;; 1.5x leverage
(define-constant silver-leverage-multiplier u200) ;; 2x leverage
(define-constant gold-leverage-multiplier u300) ;; 3x leverage
(define-constant platinum-leverage-multiplier u500) ;; 5x leverage

(define-constant max-muscle-lock-duration u4320) ;; 3 days in blocks
(define-constant min-muscle-lock-duration u1440) ;; 1 day minimum
(define-constant muscle-boost-duration u2880) ;; 2 days boost duration
(define-constant cooling-period u720) ;; 12 hours cooling period

;; Data variables
(define-data-var next-muscle-id uint u1)
(define-data-var total-muscle-locked uint u0)
(define-data-var muscle-boost-fee uint u100000) ;; 0.1 STX boost fee
(define-data-var leverage-fee-rate uint u200) ;; 2% fee on leveraged amounts
(define-data-var contract-paused bool false)
(define-data-var total-leveraged-volume uint u0)
(define-data-var performance-bonus-pool uint u0)

;; Data maps
(define-map muscle-positions
  { muscle-id: uint }
  {
    owner: principal,
    muscle-amount: uint,
    locked-until: uint,
    muscle-tier: (string-ascii 10), ;; "bronze", "silver", "gold", "platinum"
    leverage-multiplier: uint,
    created-at: uint,
    boost-expires-at: uint,
    total-leveraged: uint,
    earnings: uint
  }
)

(define-map user-muscle-stats
  { user: principal }
  {
    total-muscle-deployed: uint,
    active-muscle-positions: uint,
    muscle-tier: (string-ascii 10),
    last-boost-used: uint,
    total-leverage-used: uint,
    performance-score: uint,
    cooling-until: uint
  }
)

(define-map muscle-boosts
  { user: principal, boost-type: (string-ascii 15) }
  {
    active: bool,
    expires-at: uint,
    multiplier-bonus: uint
  }
)

(define-map leverage-loans
  { loan-id: uint }
  {
    borrower: principal,
    muscle-id: uint,
    base-amount: uint,
    leveraged-amount: uint,
    total-debt: uint,
    created-at: uint,
    expires-at: uint,
    status: (string-ascii 10) ;; "active", "repaid", "liquidated"
  }
)

;; Read-only functions
(define-read-only (get-muscle-position (muscle-id uint))
  (map-get? muscle-positions { muscle-id: muscle-id })
)

(define-read-only (get-user-muscle-stats (user principal))
  (default-to 
    { 
      total-muscle-deployed: u0,
      active-muscle-positions: u0,
      muscle-tier: "bronze",
      last-boost-used: u0,
      total-leverage-used: u0,
      performance-score: u100,
      cooling-until: u0
    }
    (map-get? user-muscle-stats { user: user })
  )
)

(define-read-only (get-leverage-loan (loan-id uint))
  (map-get? leverage-loans { loan-id: loan-id })
)

(define-read-only (calculate-muscle-tier (muscle-amount uint))
  (if (>= muscle-amount platinum-muscle-threshold)
    { tier: "platinum", multiplier: platinum-leverage-multiplier }
    (if (>= muscle-amount gold-muscle-threshold)
      { tier: "gold", multiplier: gold-leverage-multiplier }
      (if (>= muscle-amount silver-muscle-threshold)
        { tier: "silver", multiplier: silver-leverage-multiplier }
        { tier: "bronze", multiplier: bronze-leverage-multiplier }
      )
    )
  )
)

(define-read-only (calculate-max-leverage (muscle-amount uint) (boost-active bool))
  (let (
    (tier-info (calculate-muscle-tier muscle-amount))
    (base-multiplier (get multiplier tier-info))
    (final-multiplier (if boost-active (+ base-multiplier u50) base-multiplier)) ;; 0.5x bonus if boosted
  )
    (/ (* muscle-amount final-multiplier) u100)
  )
)

(define-read-only (get-muscle-boost (user principal) (boost-type (string-ascii 15)))
  (default-to
    { active: false, expires-at: u0, multiplier-bonus: u0 }
    (map-get? muscle-boosts { user: user, boost-type: boost-type })
  )
)

(define-read-only (is-boost-active (user principal) (boost-type (string-ascii 15)))
  (let (
    (boost-info (get-muscle-boost user boost-type))
  )
    (and 
      (get active boost-info)
      (> (get expires-at boost-info) stacks-block-height)
    )
  )
)

(define-read-only (calculate-leverage-fee (leveraged-amount uint))
  (/ (* leveraged-amount (var-get leverage-fee-rate)) u10000)
)

(define-read-only (get-contract-stats)
  {
    total-muscle-locked: (var-get total-muscle-locked),
    total-leveraged-volume: (var-get total-leveraged-volume),
    muscle-boost-fee: (var-get muscle-boost-fee),
    leverage-fee-rate: (var-get leverage-fee-rate),
    performance-bonus-pool: (var-get performance-bonus-pool),
    contract-paused: (var-get contract-paused)
  }
)

;; Private functions
(define-private (update-user-muscle-stats (user principal) (muscle-change int) (position-change int) (leverage-used uint))
  (let (
    (current-stats (get-user-muscle-stats user))
    (new-muscle-total (if (>= muscle-change 0)
                       (+ (get total-muscle-deployed current-stats) (to-uint muscle-change))
                       (- (get total-muscle-deployed current-stats) (to-uint (* muscle-change -1)))))
    (new-active-positions (if (>= position-change 0)
                           (+ (get active-muscle-positions current-stats) (to-uint position-change))
                           (- (get active-muscle-positions current-stats) (to-uint (* position-change -1)))))
    (new-tier-info (calculate-muscle-tier new-muscle-total))
  )
    (map-set user-muscle-stats
      { user: user }
      {
        total-muscle-deployed: new-muscle-total,
        active-muscle-positions: new-active-positions,
        muscle-tier: (get tier new-tier-info),
        last-boost-used: (get last-boost-used current-stats),
        total-leverage-used: (+ (get total-leverage-used current-stats) leverage-used),
        performance-score: (get performance-score current-stats),
        cooling-until: (get cooling-until current-stats)
      }
    )
    (ok true)
  )
)

(define-private (apply-cooling-period (user principal))
  (let (
    (current-stats (get-user-muscle-stats user))
    (cooling-until (+ stacks-block-height cooling-period))
  )
    (map-set user-muscle-stats
      { user: user }
      (merge current-stats { cooling-until: cooling-until })
    )
    (ok true)
  )
)

;; Public functions

;; Deploy muscle (lock STX for enhanced lending power)
(define-public (deploy-muscle (muscle-amount uint) (lock-duration uint))
  (let (
    (muscle-id (var-get next-muscle-id))
    (tier-info (calculate-muscle-tier muscle-amount))
    (locked-until (+ stacks-block-height lock-duration))
    (user-stats (get-user-muscle-stats tx-sender))
  )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (> muscle-amount u0) err-invalid-amount)
    (asserts! (>= lock-duration min-muscle-lock-duration) err-invalid-amount)
    (asserts! (<= lock-duration max-muscle-lock-duration) err-invalid-amount)
    (asserts! (>= stacks-block-height (get cooling-until user-stats)) err-cooling-down)

    ;; Transfer STX to contract
    (try! (stx-transfer? muscle-amount tx-sender (as-contract tx-sender)))

    ;; Create muscle position
    (map-set muscle-positions
      { muscle-id: muscle-id }
      {
        owner: tx-sender,
        muscle-amount: muscle-amount,
        locked-until: locked-until,
        muscle-tier: (get tier tier-info),
        leverage-multiplier: (get multiplier tier-info),
        created-at: stacks-block-height,
        boost-expires-at: u0,
        total-leveraged: u0,
        earnings: u0
      }
    )

    ;; Update statistics
    (unwrap! (update-user-muscle-stats tx-sender (to-int muscle-amount) 1 u0) err-payment-failed)
    (var-set next-muscle-id (+ muscle-id u1))
    (var-set total-muscle-locked (+ (var-get total-muscle-locked) muscle-amount))

    (ok muscle-id)
  )
)

;; Withdraw muscle (after lock period expires)
(define-public (withdraw-muscle (muscle-id uint))
  (let (
    (muscle-info (unwrap! (get-muscle-position muscle-id) err-not-found))
    (withdrawal-amount (get muscle-amount muscle-info))
  )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (is-eq tx-sender (get owner muscle-info)) err-unauthorized)
    (asserts! (<= (get locked-until muscle-info) stacks-block-height) err-muscle-locked)

    ;; Transfer muscle + earnings back to user
    (let (
      (total-withdrawal (+ withdrawal-amount (get earnings muscle-info)))
    )
      (try! (as-contract (stx-transfer? total-withdrawal tx-sender (get owner muscle-info))))
    )

    ;; Remove muscle position
    (map-delete muscle-positions { muscle-id: muscle-id })

    ;; Update statistics
    (unwrap! (update-user-muscle-stats tx-sender (* -1 (to-int withdrawal-amount)) -1 u0) err-payment-failed)
    (var-set total-muscle-locked (- (var-get total-muscle-locked) withdrawal-amount))

    (ok withdrawal-amount)
  )
)

;; Activate muscle boost (temporary leverage enhancement)
(define-public (activate-muscle-boost (muscle-id uint) (boost-type (string-ascii 15)))
  (let (
    (muscle-info (unwrap! (get-muscle-position muscle-id) err-not-found))
    (boost-fee (var-get muscle-boost-fee))
    (boost-expires (+ stacks-block-height muscle-boost-duration))
    (existing-boost (get-muscle-boost tx-sender boost-type))
  )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (is-eq tx-sender (get owner muscle-info)) err-unauthorized)
    (asserts! (not (get active existing-boost)) err-already-boosted)
    (asserts! (or (is-eq boost-type "power") (is-eq boost-type "velocity") (is-eq boost-type "endurance")) err-muscle-tier-invalid)

    ;; Pay boost fee
    (try! (stx-transfer? boost-fee tx-sender (as-contract tx-sender)))

    ;; Activate boost
    (map-set muscle-boosts
      { user: tx-sender, boost-type: boost-type }
      {
        active: true,
        expires-at: boost-expires,
        multiplier-bonus: u50 ;; 0.5x multiplier bonus
      }
    )

    ;; Update muscle position with boost
    (map-set muscle-positions
      { muscle-id: muscle-id }
      (merge muscle-info { boost-expires-at: boost-expires })
    )

    ;; Add fee to performance bonus pool
    (var-set performance-bonus-pool (+ (var-get performance-bonus-pool) boost-fee))

    (ok boost-type)
  )
)

;; Use leveraged lending power
(define-public (flex-muscle (muscle-id uint) (base-amount uint) (leverage-ratio uint))
  (let (
    (muscle-info (unwrap! (get-muscle-position muscle-id) err-not-found))
    (is-boosted (is-boost-active tx-sender "power"))
    (max-leverage (calculate-max-leverage (get muscle-amount muscle-info) is-boosted))
    (leveraged-amount (/ (* base-amount leverage-ratio) u100))
    (total-loan-amount (+ base-amount leveraged-amount))
    (leverage-fee (calculate-leverage-fee leveraged-amount))
    (net-amount (- total-loan-amount leverage-fee))
    (loan-id (var-get next-muscle-id))
  )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (is-eq tx-sender (get owner muscle-info)) err-unauthorized)
    (asserts! (> base-amount u0) err-invalid-amount)
    (asserts! (>= leverage-ratio u100) err-invalid-multiplier)
    (asserts! (<= leverage-ratio u500) err-max-leverage-exceeded) ;; Max 5x leverage
    (asserts! (<= leveraged-amount max-leverage) err-insufficient-muscle)

    ;; Transfer base amount from user
    (try! (stx-transfer? base-amount tx-sender (as-contract tx-sender)))

    ;; Transfer leveraged loan to user
    (try! (as-contract (stx-transfer? net-amount tx-sender (get owner muscle-info))))

    ;; Create leverage loan record
    (map-set leverage-loans
      { loan-id: loan-id }
      {
        borrower: tx-sender,
        muscle-id: muscle-id,
        base-amount: base-amount,
        leveraged-amount: leveraged-amount,
        total-debt: total-loan-amount,
        created-at: stacks-block-height,
        expires-at: (+ stacks-block-height u1440), ;; 1 day to repay
        status: "active"
      }
    )

    ;; Update muscle position
    (map-set muscle-positions
      { muscle-id: muscle-id }
      (merge muscle-info { total-leveraged: (+ (get total-leveraged muscle-info) leveraged-amount) })
    )

    ;; Update statistics and apply cooling period
    (unwrap! (update-user-muscle-stats tx-sender 0 0 leveraged-amount) err-payment-failed)
    (unwrap! (apply-cooling-period tx-sender) err-payment-failed)
    (var-set total-leveraged-volume (+ (var-get total-leveraged-volume) total-loan-amount))

    (ok loan-id)
  )
)

;; Repay leveraged loan
(define-public (repay-leverage (loan-id uint))
  (let (
    (loan-info (unwrap! (get-leverage-loan loan-id) err-not-found))
    (muscle-info (unwrap! (get-muscle-position (get muscle-id loan-info)) err-not-found))
  )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (is-eq tx-sender (get borrower loan-info)) err-unauthorized)
    (asserts! (is-eq (get status loan-info) "active") err-not-found)

    ;; Repay total debt
    (try! (stx-transfer? (get total-debt loan-info) tx-sender (as-contract tx-sender)))

    ;; Update loan status
    (map-set leverage-loans
      { loan-id: loan-id }
      (merge loan-info { status: "repaid" })
    )

    ;; Calculate and distribute earnings to muscle position
    (let (
      (earnings (- (get total-debt loan-info) (get base-amount loan-info) (get leveraged-amount loan-info)))
    )
      (map-set muscle-positions
        { muscle-id: (get muscle-id loan-info) }
        (merge muscle-info { earnings: (+ (get earnings muscle-info) earnings) })
      )
    )

    (ok loan-id)
  )
)

;; Emergency functions
(define-public (emergency-liquidate (loan-id uint))
  (let (
    (loan-info (unwrap! (get-leverage-loan loan-id) err-not-found))
  )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (is-eq (get status loan-info) "active") err-not-found)
    (asserts! (> stacks-block-height (get expires-at loan-info)) err-not-found)

    ;; Mark loan as liquidated
    (map-set leverage-loans
      { loan-id: loan-id }
      (merge loan-info { status: "liquidated" })
    )

    (ok loan-id)
  )
)

;; Admin functions
(define-public (set-muscle-boost-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set muscle-boost-fee new-fee)
    (ok new-fee)
  )
)

(define-public (set-leverage-fee-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-rate u1000) err-invalid-amount) ;; Max 10% fee
    (var-set leverage-fee-rate new-rate)
    (ok new-rate)
  )
)

(define-public (toggle-contract-pause)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set contract-paused (not (var-get contract-paused)))
    (ok (var-get contract-paused))
  )
)

(define-public (withdraw-performance-bonus)
  (let (
    (bonus-amount (var-get performance-bonus-pool))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> bonus-amount u0) err-insufficient-balance)

    (try! (as-contract (stx-transfer? bonus-amount tx-sender contract-owner)))
    (var-set performance-bonus-pool u0)
    (ok bonus-amount)
  )
)