;; Aqua Flow Network - Decentralized Hydro Resource Exchange Platform
;; This smart contract enables secure trading and management of water allocations on the blockchain
;; Empowering communities to efficiently share and distribute water resources

;; =============================================================================
;; CONFIGURATION SECTION - Contract Parameters and Settings
;; =============================================================================

;; Administrator configuration
(define-constant admin-principal tx-sender)
(define-constant admin-only-error (err u200))

;; Error code definitions
(define-constant error-insufficient-hydro (err u201))
(define-constant error-transaction-unsuccessful (err u202))
(define-constant error-invalid-trade-value (err u203))
(define-constant error-invalid-quantity (err u204))
(define-constant error-invalid-commission (err u205))
(define-constant error-compensation-failure (err u206))
(define-constant error-self-transaction (err u207))
(define-constant error-capacity-threshold-surpassed (err u208))
(define-constant error-invalid-capacity-threshold (err u209))
(define-constant error-cooldown-active (err u210))

;; System parameters
(define-data-var hydro-unit-value uint u100) ;; Value per hydro unit (cubic meter) in microstacks
(define-data-var participant-hydro-ceiling uint u10000) ;; Maximum hydro allocation per participant
(define-data-var platform-commission-rate uint u5) ;; Platform commission on transactions (%)
(define-data-var withdrawal-compensation-rate uint u90) ;; Withdrawal compensation rate (% of current value)
(define-data-var global-hydro-capacity uint u1000000) ;; Maximum system-wide hydro capacity
(define-data-var current-hydro-supply uint u0) ;; Current hydro supply in system

;; =============================================================================
;; DATA STORAGE - Maps for participant balances and market data
;; =============================================================================

;; Core data storage
(define-map participant-hydro-holdings principal uint)
(define-map participant-token-holdings principal uint)
(define-map participant-offering {participant: principal} {quantity: uint, trade-value: uint})

;; Security and monitoring maps
(define-map participant-withdrawal-timestamp principal uint)
(define-map scheduled-hydro-transfers {sender: principal, recipient: principal, id: uint} {quantity: uint, unlock-height: uint, executed: bool})
(define-map multi-sig-withdrawals {id: uint, user: principal} {quantity: uint, approver-1: principal, approver-2: principal, approver-1-signed: bool, approver-2-signed: bool, executed: bool})
(define-map participant-acquisition-constraints principal {cycle: uint, total-acquired: uint})
(define-map system-protection-history {timestamp: uint} {triggered-by: principal, state: bool, reason: uint, security-signature: (buff 32)})

;; Safety mechanisms
(define-data-var system-protection-engaged bool false)
(define-data-var emergency-compensation-active bool false)
(define-data-var emergency-compensation-rate uint u90)

;; =============================================================================
;; UTILITY FUNCTIONS - Internal contract operations
;; =============================================================================

;; Calculate platform commission for a transaction
(define-private (calculate-commission (quantity uint))
  (/ (* quantity (var-get platform-commission-rate)) u100))

;; Calculate compensation value for hydro returns
(define-private (calculate-compensation (quantity uint))
  (/ (* quantity (var-get hydro-unit-value) (var-get withdrawal-compensation-rate)) u100))

;; Update the system hydro supply tracking
(define-private (update-hydro-supply (quantity-change int))
  (let (
    (existing-supply (var-get current-hydro-supply))
    (adjusted-supply (if (< quantity-change 0)
                     (if (>= existing-supply (to-uint (- 0 quantity-change)))
                         (- existing-supply (to-uint (- 0 quantity-change)))
                         u0)
                     (+ existing-supply (to-uint quantity-change))))
  )
    (asserts! (<= adjusted-supply (var-get global-hydro-capacity)) error-capacity-threshold-surpassed)
    (var-set current-hydro-supply adjusted-supply)
    (ok true)))

;; =============================================================================
;; HYDRO MANAGEMENT - Core functions for hydro allocation operations
;; =============================================================================

;; Initialize participant's hydro holdings by purchasing with STX
(define-public (initialize-hydro-holdings (quantity uint))
  (let (
    (participant tx-sender)
    (current-holdings (default-to u0 (map-get? participant-hydro-holdings participant)))
    (purchase-cost (* quantity (var-get hydro-unit-value)))
    (participant-tokens (default-to u0 (map-get? participant-token-holdings participant)))
    (updated-holdings (+ current-holdings quantity))
    (updated-system-supply (+ (var-get current-hydro-supply) quantity))
  )
    (asserts! (> quantity u0) error-invalid-quantity) 
    (asserts! (<= updated-holdings (var-get participant-hydro-ceiling)) error-insufficient-hydro)
    (asserts! (<= updated-system-supply (var-get global-hydro-capacity)) error-capacity-threshold-surpassed)
    (asserts! (>= participant-tokens purchase-cost) error-transaction-unsuccessful)

    ;; Update participant and contract token balances
    (map-set participant-token-holdings participant (- participant-tokens purchase-cost))
    (map-set participant-token-holdings admin-principal (+ (default-to u0 (map-get? participant-token-holdings admin-principal)) purchase-cost))

    ;; Update participant hydro holdings
    (map-set participant-hydro-holdings participant updated-holdings)

    ;; Update system hydro supply
    (var-set current-hydro-supply updated-system-supply)

    (ok true)))

;; Request compensation for returning hydro allocations
(define-public (request-hydro-compensation (quantity uint))
  (let (
    (participant-holdings (default-to u0 (map-get? participant-hydro-holdings tx-sender)))
    (compensation-value (calculate-compensation quantity))
    (contract-token-balance (default-to u0 (map-get? participant-token-holdings admin-principal)))
  )
    (asserts! (> quantity u0) error-invalid-quantity)
    (asserts! (>= participant-holdings quantity) error-insufficient-hydro)
    (asserts! (>= contract-token-balance compensation-value) error-compensation-failure)

    ;; Update participant hydro holdings
    (map-set participant-hydro-holdings tx-sender (- participant-holdings quantity))

    ;; Transfer compensation to participant
    (map-set participant-token-holdings tx-sender (+ (default-to u0 (map-get? participant-token-holdings tx-sender)) compensation-value))
    (map-set participant-token-holdings admin-principal (- contract-token-balance compensation-value))

    (ok true)))

;; Set hydro allocation for trading on the platform
(define-public (list-hydro-allocation (quantity uint) (trade-value uint))
  (let (
    (current-holdings (default-to u0 (map-get? participant-hydro-holdings tx-sender)))
    (current-offering (get quantity (default-to {quantity: u0, trade-value: u0} (map-get? participant-offering {participant: tx-sender}))))
    (total-offered (+ quantity current-offering))
  )
    (asserts! (> quantity u0) error-invalid-quantity)
    (asserts! (> trade-value u0) error-invalid-trade-value)
    (asserts! (>= current-holdings total-offered) error-insufficient-hydro)
    (try! (update-hydro-supply (to-int quantity)))
    (map-set participant-offering {participant: tx-sender} {quantity: total-offered, trade-value: trade-value})
    (ok true)))

;; Remove hydro allocation from trading platform
(define-public (cancel-hydro-listing (quantity uint))
  (let (
    (current-offering (get quantity (default-to {quantity: u0, trade-value: u0} (map-get? participant-offering {participant: tx-sender}))))
  )
    (asserts! (>= current-offering quantity) error-insufficient-hydro)
    (try! (update-hydro-supply (to-int (- quantity))))
    (map-set participant-offering {participant: tx-sender} 
             {quantity: (- current-offering quantity), 
              trade-value: (get trade-value (default-to {quantity: u0, trade-value: u0} (map-get? participant-offering {participant: tx-sender})))})
    (ok true)))

;; =============================================================================
;; TRADING FUNCTIONS - Market operations for hydro allocation exchange
;; =============================================================================

;; Acquire hydro allocation from another participant
(define-public (acquire-hydro-from-participant (seller principal) (quantity uint))
  (let (
    (offering-data (default-to {quantity: u0, trade-value: u0} (map-get? participant-offering {participant: seller})))
    (hydro-cost (* quantity (get trade-value offering-data)))
    (platform-fee (calculate-commission hydro-cost))
    (total-transaction-cost (+ hydro-cost platform-fee))
    (seller-holdings (default-to u0 (map-get? participant-hydro-holdings seller)))
    (buyer-tokens (default-to u0 (map-get? participant-token-holdings tx-sender)))
    (seller-tokens (default-to u0 (map-get? participant-token-holdings seller)))
    (admin-tokens (default-to u0 (map-get? participant-token-holdings admin-principal)))
  )
    (asserts! (not (is-eq tx-sender seller)) error-self-transaction)
    (asserts! (> quantity u0) error-invalid-quantity)
    (asserts! (>= (get quantity offering-data) quantity) error-insufficient-hydro)
    (asserts! (>= seller-holdings quantity) error-insufficient-hydro)
    (asserts! (>= buyer-tokens total-transaction-cost) error-insufficient-hydro)

    ;; Update seller's hydro balance and offering
    (map-set participant-hydro-holdings seller (- seller-holdings quantity))
    (map-set participant-offering {participant: seller} 
             {quantity: (- (get quantity offering-data) quantity), trade-value: (get trade-value offering-data)})

    ;; Update participant token balances
    (map-set participant-token-holdings tx-sender (- buyer-tokens total-transaction-cost))
    (map-set participant-token-holdings seller (+ seller-tokens hydro-cost))
    (map-set participant-token-holdings admin-principal (+ admin-tokens platform-fee))

    ;; Update buyer's hydro holdings
    (map-set participant-hydro-holdings tx-sender (+ (default-to u0 (map-get? participant-hydro-holdings tx-sender)) quantity))

    (ok true)))

;; Rate-limited token withdrawal with cooling period
(define-public (withdraw-tokens-with-rate-limit (quantity uint))
  (let (
    (participant tx-sender)
    (participant-balance (default-to u0 (map-get? participant-token-holdings participant)))
    (previous-withdrawal (default-to u0 (map-get? participant-withdrawal-timestamp participant)))
    (current-block block-height)
    (cooling-duration u144) ;; ~24 hours on Stacks blockchain (10-minute blocks)
    (withdrawal-fee (/ (* quantity u1) u100)) ;; 1% withdrawal fee
    (net-withdrawal (- quantity withdrawal-fee))
    (admin-balance (default-to u0 (map-get? participant-token-holdings admin-principal)))
  )
    ;; Security validations
    (asserts! (> quantity u0) error-invalid-quantity)
    (asserts! (>= participant-balance quantity) error-insufficient-hydro)

    ;; Rate limiting enforcement
    (asserts! (> current-block (+ previous-withdrawal cooling-duration)) error-cooldown-active)

    ;; Process the token transfer
    (try! (as-contract (stx-transfer? net-withdrawal (as-contract tx-sender) participant)))

    ;; Update token balances
    (map-set participant-token-holdings participant (- participant-balance quantity))
    (map-set participant-token-holdings admin-principal (+ admin-balance withdrawal-fee))

    ;; Record withdrawal timestamp
    (map-set participant-withdrawal-timestamp participant current-block)

    (ok true)))

;; =============================================================================
;; SECURE TRANSFER FUNCTIONS - Enhanced security for allocation transfers
;; =============================================================================

;; Transfer hydro allocation with additional security checks
(define-public (secure-hydro-transfer (recipient principal) (quantity uint) (transfer-notes (optional (buff 34))))
  (let (
    (sender tx-sender)
    (sender-holdings (default-to u0 (map-get? participant-hydro-holdings sender)))
    (recipient-holdings (default-to u0 (map-get? participant-hydro-holdings recipient)))
    (recipient-updated-holdings (+ recipient-holdings quantity))
    (transfer-commission (calculate-commission quantity))
    (sender-token-balance (default-to u0 (map-get? participant-token-holdings sender)))
    (admin-token-balance (default-to u0 (map-get? participant-token-holdings admin-principal)))
  )
    ;; Security validations
    (asserts! (not (is-eq sender recipient)) error-self-transaction)
    (asserts! (> quantity u0) error-invalid-quantity)
    (asserts! (>= sender-holdings quantity) error-insufficient-hydro)
    (asserts! (<= recipient-updated-holdings (var-get participant-hydro-ceiling)) error-capacity-threshold-surpassed)
    (asserts! (>= sender-token-balance transfer-commission) error-transaction-unsuccessful)

    ;; Update hydro holdings
    (map-set participant-hydro-holdings sender (- sender-holdings quantity))
    (map-set participant-hydro-holdings recipient recipient-updated-holdings)

    ;; Process commission
    (map-set participant-token-holdings sender (- sender-token-balance transfer-commission))
    (map-set participant-token-holdings admin-principal (+ admin-token-balance transfer-commission))

    (ok true)))

;; Schedule a time-locked hydro transfer
(define-public (schedule-hydro-transfer (recipient principal) (quantity uint) (unlock-height uint))
  (let (
    (sender tx-sender)
    (sender-holdings (default-to u0 (map-get? participant-hydro-holdings sender)))
    (current-block-height block-height)
  )
    (asserts! (not (is-eq sender recipient)) error-self-transaction)
    (asserts! (> quantity u0) error-invalid-quantity)
    (asserts! (>= sender-holdings quantity) error-insufficient-hydro)
    (asserts! (> unlock-height current-block-height) error-invalid-quantity)

    ;; Lock the hydro by removing from sender's balance
    (map-set participant-hydro-holdings sender (- sender-holdings quantity))

    (ok true)))

;; Execute a previously scheduled hydro transfer that has matured
(define-public (execute-scheduled-transfer (original-sender principal) (transfer-id uint))
  (let (
    (recipient tx-sender)
    (transfer-data (default-to 
                    {quantity: u0, unlock-height: u0, executed: false} 
                    (map-get? scheduled-hydro-transfers {sender: original-sender, recipient: recipient, id: transfer-id})))
    (quantity (get quantity transfer-data))
    (unlock-height (get unlock-height transfer-data))
    (executed (get executed transfer-data))
    (recipient-holdings (default-to u0 (map-get? participant-hydro-holdings recipient)))
    (recipient-updated-holdings (+ recipient-holdings quantity))
  )
    (asserts! (not executed) error-transaction-unsuccessful)
    (asserts! (>= block-height unlock-height) error-transaction-unsuccessful)
    (asserts! (<= recipient-updated-holdings (var-get participant-hydro-ceiling)) error-capacity-threshold-surpassed)

    ;; Update recipient's hydro holdings
    (map-set participant-hydro-holdings recipient recipient-updated-holdings)

    (ok true)))

;; =============================================================================
;; ADMINISTRATIVE FUNCTIONS - System management operations
;; =============================================================================

;; Modify the global hydro capacity limit
(define-public (modify-hydro-capacity-limit (new-limit uint))
  (begin
    ;; Verify admin privileges
    (asserts! (is-eq tx-sender admin-principal) admin-only-error)
    ;; Verify valid limit
    (asserts! (> new-limit u0) error-invalid-capacity-threshold)
    ;; Ensure new limit accommodates current supply
    (asserts! (>= new-limit (var-get current-hydro-supply)) error-capacity-threshold-surpassed)
    ;; Update the system capacity limit
    (var-set global-hydro-capacity new-limit)
    (ok true)))

;; Emergency hydro reallocation between participants
(define-public (emergency-hydro-reallocation (from-participant principal) (to-participant principal) (quantity uint))
  (let (
    (from-holdings (default-to u0 (map-get? participant-hydro-holdings from-participant)))
    (to-holdings (default-to u0 (map-get? participant-hydro-holdings to-participant)))
  )
    ;; Verify admin privileges
    (asserts! (is-eq tx-sender admin-principal) admin-only-error)
    ;; Validate quantity
    (asserts! (> quantity u0) error-invalid-quantity)
    ;; Verify sufficient source holdings
    (asserts! (>= from-holdings quantity) error-insufficient-hydro)
    ;; Verify destination capacity
    (asserts! (<= (+ to-holdings quantity) (var-get participant-hydro-ceiling)) error-capacity-threshold-surpassed)

    ;; Update participant holdings
    (map-set participant-hydro-holdings from-participant (- from-holdings quantity))
    (map-set participant-hydro-holdings to-participant (+ to-holdings quantity))

    (ok true)))

;; =============================================================================
;; ANTI-ABUSE FUNCTIONS - Prevent system exploitation and ensure fairness
;; =============================================================================

;; Anti-gaming acquisition function with cycle-based limits
(define-public (acquire-hydro-with-cycle-limit (quantity uint))
  (let (
    (participant tx-sender)
    (hydro-cost (* quantity (var-get hydro-unit-value)))
    (participant-tokens (default-to u0 (map-get? participant-token-holdings participant)))
    (current-holdings (default-to u0 (map-get? participant-hydro-holdings participant)))
    (updated-holdings (+ current-holdings quantity))
    (current-cycle (/ block-height u144)) ;; Daily cycles using block height
    (participant-acquisition-history (default-to 
                           {cycle: u0, total-acquired: u0} 
                           (map-get? participant-acquisition-constraints participant)))
    (cycle-acquisitions (if (is-eq current-cycle (get cycle participant-acquisition-history))
                        (get total-acquired participant-acquisition-history)
                        u0))
    (updated-cycle-acquisitions (+ cycle-acquisitions quantity))
    (daily-ceiling (var-get participant-hydro-ceiling))
  )
    (asserts! (> quantity u0) error-invalid-quantity)
    (asserts! (<= updated-holdings (var-get participant-hydro-ceiling)) error-capacity-threshold-surpassed)
    (asserts! (<= updated-cycle-acquisitions daily-ceiling) error-capacity-threshold-surpassed)
    (asserts! (>= participant-tokens hydro-cost) error-transaction-unsuccessful)

    ;; Update acquisition tracking
    (map-set participant-acquisition-constraints participant 
             {cycle: current-cycle, total-acquired: updated-cycle-acquisitions})

    ;; Update token balances
    (map-set participant-token-holdings participant (- participant-tokens hydro-cost))
    (map-set participant-token-holdings admin-principal (+ (default-to u0 (map-get? participant-token-holdings admin-principal)) hydro-cost))

    ;; Update hydro holdings
    (map-set participant-hydro-holdings participant updated-holdings)

    ;; Update system supply
    (var-set current-hydro-supply (+ (var-get current-hydro-supply) quantity))

    (ok true)))

;; Standard withdraw tokens function (with direct STX transfer)
(define-public (withdraw-tokens (quantity uint))
  (let (
    (participant-balance (default-to u0 (map-get? participant-token-holdings tx-sender)))
  )
    (asserts! (> quantity u0) error-invalid-quantity)
    (asserts! (>= participant-balance quantity) error-insufficient-hydro)

    ;; Execute STX transfer from contract to participant
    (try! (as-contract (stx-transfer? quantity (as-contract tx-sender) tx-sender)))

    ;; Update participant's token balance
    (map-set participant-token-holdings tx-sender (- participant-balance quantity))

    (ok true)))

