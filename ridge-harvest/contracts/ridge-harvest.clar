;; Ridge Harvest - Decentralized Yield Aggregation Protocol
;; Implements dynamic liquidity redistribution through cross-chain staking derivatives

;; Error Constants
(define-constant ERR-NOT-AUTHORIZED (err u1000))
(define-constant ERR-INSUFFICIENT-BALANCE (err u1001))
(define-constant ERR-INVALID-AMOUNT (err u1002))
(define-constant ERR-PROTOCOL-PAUSED (err u1003))
(define-constant ERR-INVALID-PROTOCOL (err u1004))
(define-constant ERR-LOCK-PERIOD-INVALID (err u1005))
(define-constant ERR-INSUFFICIENT-LIQUIDITY (err u1006))
(define-constant ERR-REBALANCE-FAILED (err u1007))
(define-constant ERR-RISK-LIMIT-EXCEEDED (err u1008))
(define-constant ERR-BRIDGE-ERROR (err u1009))
(define-constant ERR-INVALID-CHAIN (err u1010))
(define-constant ERR-SLIPPAGE-TOO-HIGH (err u1011))
(define-constant ERR-COOLDOWN-ACTIVE (err u1012))
(define-constant ERR-INVALID-BATCH-SIZE (err u1013))
(define-constant ERR-OPERATION-FAILED (err u1014))
(define-constant ERR-INVALID-SIGNATURE (err u1015))

;; Contract Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant MAX-PROTOCOL-EXPOSURE u7000) ;; 70% max exposure to single protocol
(define-constant MIN-LOCK-PERIOD u144) ;; 1 day in blocks
(define-constant MAX-LOCK-PERIOD u52560) ;; 1 year in blocks
(define-constant PERFORMANCE-FEE u300) ;; 3%
(define-constant BRIDGE-FEE u50) ;; 0.5%
(define-constant REBALANCE-THRESHOLD u100) ;; 1% yield difference threshold
(define-constant MAX-BATCH-SIZE u50)
(define-constant COOLDOWN-PERIOD u144) ;; 1 day
(define-constant EMERGENCY-THRESHOLD u5) ;; Emergency votes needed
(define-constant BASIS-POINTS u10000) ;; For percentage calculations

;; Protocol State Variables
(define-data-var protocol-paused bool false)
(define-data-var total-rhusd-supply uint u0)
(define-data-var total-rhyield-supply uint u0)
(define-data-var total-veridge-supply uint u0)
(define-data-var insurance-fund-balance uint u0)
(define-data-var emergency-pause-votes uint u0)
(define-data-var last-rebalance-block uint u0)
(define-data-var yield-boost-multiplier uint u10000) ;; Base 10000 = 1x
(define-data-var protocol-version uint u1)
(define-data-var total-fees-collected uint u0)
(define-data-var governance-token-supply uint u1000000)
(define-data-var minimum-deposit uint u1000000) ;; 1 STX minimum

;; User Data Maps
(define-map user-rhusd-balance principal uint)
(define-map user-rhyield-balance principal uint)
(define-map user-veridge-balance principal uint)
(define-map user-lock-periods principal {amount: uint, unlock-block: uint, lock-duration: uint})
(define-map user-yield-earned principal uint)
(define-map user-last-claim-block principal uint)
(define-map user-risk-tolerance principal uint) ;; 1-10 scale
(define-map user-cooldowns principal uint)
(define-map user-referrals principal uint)
(define-map user-governance-power principal uint)

;; Protocol Data Maps
(define-map supported-protocols uint {
    name: (string-ascii 32),
    chain: (string-ascii 16),
    current-apy: uint,
    tvl: uint,
    risk-score: uint,
    is-active: bool,
    allocation-percentage: uint
})

(define-map chain-bridges (string-ascii 16) {
    bridge-address: principal,
    is-active: bool,
    total-bridged: uint,
    fees-collected: uint
})

(define-map yield-snapshots uint {
    block-height: uint,
    total-yield: uint,
    protocol-yields: (list 20 uint),
    rebalance-needed: bool
})

(define-map admin-permissions principal bool)
(define-map institutional-users principal {
    custom-risk-params: bool,
    priority-rebalancing: bool,
    fee-discount: uint
})

(define-map batch-operations uint {
    operator: principal,
    operation-type: (string-ascii 32),
    total-amount: uint,
    processed-count: uint,
    status: (string-ascii 16)
})

(define-map event-logs uint {
    event-type: (string-ascii 32),
    user: principal,
    amount: uint,
    block-height: uint,
    additional-data: (string-ascii 64)
})

(define-map security-parameters (string-ascii 32) uint)

;; Event counter for logging
(define-data-var event-counter uint u0)
(define-data-var batch-counter uint u0)

;; Authorization Functions
(define-private (is-contract-owner)
    (is-eq tx-sender CONTRACT-OWNER))

(define-private (is-admin)
    (or (is-contract-owner) 
        (default-to false (map-get? admin-permissions tx-sender))))

(define-private (check-protocol-not-paused)
    (begin
        (asserts! (not (var-get protocol-paused)) ERR-PROTOCOL-PAUSED)
        (ok true)))

(define-private (check-cooldown (user principal))
    (let ((last-action (default-to u0 (map-get? user-cooldowns user))))
        (begin
            (asserts! (>= block-height (+ last-action COOLDOWN-PERIOD)) ERR-COOLDOWN-ACTIVE)
            (ok true))))

(define-private (update-cooldown (user principal))
    (map-set user-cooldowns user block-height))

;; Event Logging Functions
(define-private (log-event (event-type (string-ascii 32)) (user principal) (amount uint) (additional-data (string-ascii 64)))
    (let ((event-id (var-get event-counter)))
        (map-set event-logs event-id {
            event-type: event-type,
            user: user,
            amount: amount,
            block-height: block-height,
            additional-data: additional-data
        })
        (var-set event-counter (+ event-id u1))
        event-id))

;; Helper Functions
(define-private (calculate-user-yield (user principal) (blocks uint))
    (let ((user-balance (default-to u0 (map-get? user-rhusd-balance user)))
          (risk-tolerance (default-to u5 (map-get? user-risk-tolerance user))))
        ;; Simple yield calculation: base yield * risk multiplier * time
        (/ (* (* user-balance risk-tolerance) blocks) u1000000)))

(define-private (apply-yield-boost (base-yield uint) (user principal))
    (let ((boost-multiplier (var-get yield-boost-multiplier))
          (veridge-balance (default-to u0 (map-get? user-veridge-balance user))))
        ;; Apply boost based on veRidge holdings
        (if (> veridge-balance u0)
            (/ (* base-yield (+ boost-multiplier u2000)) BASIS-POINTS) ;; 20% boost for veRidge holders
            (/ (* base-yield boost-multiplier) BASIS-POINTS))))

(define-private (get-user-fee-rate (user principal))
    (let ((institutional-data (map-get? institutional-users user)))
        (match institutional-data
            data (- PERFORMANCE-FEE (get fee-discount data))
            PERFORMANCE-FEE)))

(define-private (check-rebalance-needed)
    (let ((last-rebalance (var-get last-rebalance-block)))
        (if (>= (- block-height last-rebalance) u1440) ;; 10 days
            (trigger-rebalance)
            (ok true))))

(define-private (trigger-rebalance)
    (begin
        (var-set last-rebalance-block block-height)
        (log-event "rebalance-triggered" tx-sender u0 "automatic")
        (ok true)))

;; Security Functions
(define-private (initialize-security-params)
    (begin
        (map-set security-parameters "max-single-deposit" u50000000) ;; 50 STX
        (map-set security-parameters "max-daily-withdrawals" u100000000) ;; 100 STX
        (map-set security-parameters "slippage-tolerance" u500) ;; 5%
        true))

(define-private (check-security-limits (operation (string-ascii 32)) (amount uint))
    (let ((max-deposit (default-to u50000000 (map-get? security-parameters "max-single-deposit"))))
        (if (is-eq operation "deposit")
            (begin
                (asserts! (<= amount max-deposit) ERR-RISK-LIMIT-EXCEEDED)
                (ok true))
            (ok true))))

;; Admin Functions
(define-public (set-admin (admin principal) (status bool))
    (begin
        (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
        (map-set admin-permissions admin status)
        (log-event "admin-update" admin u0 "status-changed")
        (ok true)))

(define-public (emergency-pause)
    (begin
        (asserts! (is-admin) ERR-NOT-AUTHORIZED)
        (var-set protocol-paused true)
        (log-event "emergency-pause" tx-sender u0 "protocol-paused")
        (ok true)))

(define-public (resume-protocol)
    (begin
        (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
        (var-set protocol-paused false)
        (var-set emergency-pause-votes u0)
        (log-event "protocol-resume" tx-sender u0 "protocol-resumed")
        (ok true)))

(define-public (emergency-vote-pause)
    (begin
        (asserts! (is-admin) ERR-NOT-AUTHORIZED)
        (let ((current-votes (var-get emergency-pause-votes)))
            (var-set emergency-pause-votes (+ current-votes u1))
            (if (>= (+ current-votes u1) EMERGENCY-THRESHOLD)
                (begin
                    (var-set protocol-paused true)
                    (log-event "emergency-vote-pause" tx-sender current-votes "threshold-reached")
                    (ok true))
                (ok false)))))

(define-public (add-protocol (protocol-id uint) (name (string-ascii 32)) (chain (string-ascii 16)) (initial-apy uint) (risk-score uint))
    (begin
        (asserts! (is-admin) ERR-NOT-AUTHORIZED)
        (asserts! (< risk-score u11) ERR-INVALID-PROTOCOL)
        (map-set supported-protocols protocol-id {
            name: name,
            chain: chain,
            current-apy: initial-apy,
            tvl: u0,
            risk-score: risk-score,
            is-active: true,
            allocation-percentage: u0
        })
        (log-event "protocol-added" tx-sender protocol-id name)
        (ok true)))

(define-public (update-yield-boost (new-multiplier uint))
    (begin
        (asserts! (is-admin) ERR-NOT-AUTHORIZED)
        (asserts! (and (>= new-multiplier u5000) (<= new-multiplier u30000)) ERR-INVALID-AMOUNT)
        (var-set yield-boost-multiplier new-multiplier)
        (log-event "yield-boost-update" tx-sender new-multiplier "multiplier-changed")
        (ok true)))

(define-public (add-bridge (chain (string-ascii 16)) (bridge-addr principal))
    (begin
        (asserts! (is-admin) ERR-NOT-AUTHORIZED)
        (map-set chain-bridges chain {
            bridge-address: bridge-addr,
            is-active: true,
            total-bridged: u0,
            fees-collected: u0
        })
        (log-event "bridge-added" bridge-addr u0 chain)
        (ok true)))

(define-public (update-security-param (param (string-ascii 32)) (value uint))
    (begin
        (asserts! (is-admin) ERR-NOT-AUTHORIZED)
        (map-set security-parameters param value)
        (log-event "security-update" tx-sender value param)
        (ok true)))

;; Core Protocol Functions
(define-public (deposit-and-mint (amount uint) (risk-tolerance uint))
    (begin
        (try! (check-protocol-not-paused))
        (try! (check-cooldown tx-sender))
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        (asserts! (>= amount (var-get minimum-deposit)) ERR-INVALID-AMOUNT)
        (asserts! (and (>= risk-tolerance u1) (<= risk-tolerance u10)) ERR-INVALID-AMOUNT)
        (try! (check-security-limits "deposit" amount))
        
        ;; Update user balances
        (map-set user-rhusd-balance tx-sender 
            (+ (default-to u0 (map-get? user-rhusd-balance tx-sender)) amount))
        (map-set user-risk-tolerance tx-sender risk-tolerance)
        (map-set user-last-claim-block tx-sender block-height)
        (update-cooldown tx-sender)
        
        ;; Update total supply
        (var-set total-rhusd-supply (+ (var-get total-rhusd-supply) amount))
        
        ;; Calculate and assign governance power
        (let ((governance-power (/ (* amount u100) u1000000))) ;; 0.01% per STX
            (map-set user-governance-power tx-sender 
                (+ (default-to u0 (map-get? user-governance-power tx-sender)) governance-power)))
        
        ;; Log event
        (log-event "deposit" tx-sender amount "rhusd-minted")
        
        ;; Trigger rebalancing if needed
        (let ((rebalance-result (check-rebalance-needed)))
            (ok amount))))

(define-public (lock-rhyield-for-veridge (amount uint) (lock-duration uint))
    (begin
        (try! (check-protocol-not-paused))
        (try! (check-cooldown tx-sender))
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        (asserts! (>= lock-duration MIN-LOCK-PERIOD) ERR-LOCK-PERIOD-INVALID)
        (asserts! (<= lock-duration MAX-LOCK-PERIOD) ERR-LOCK-PERIOD-INVALID)
        
        (let ((user-rhyield (default-to u0 (map-get? user-rhyield-balance tx-sender)))
              (unlock-block (+ block-height lock-duration))
              (veridge-amount (* amount (/ lock-duration MIN-LOCK-PERIOD))))
            
            (asserts! (>= user-rhyield amount) ERR-INSUFFICIENT-BALANCE)
            
            ;; Update balances
            (map-set user-rhyield-balance tx-sender (- user-rhyield amount))
            (map-set user-veridge-balance tx-sender 
                (+ (default-to u0 (map-get? user-veridge-balance tx-sender)) veridge-amount))
            (map-set user-lock-periods tx-sender {
                amount: amount,
                unlock-block: unlock-block,
                lock-duration: lock-duration
            })
            (update-cooldown tx-sender)
            
            ;; Update total supplies
            (var-set total-rhyield-supply (- (var-get total-rhyield-supply) amount))
            (var-set total-veridge-supply (+ (var-get total-veridge-supply) veridge-amount))
            
            ;; Log event
            (log-event "lock-for-veridge" tx-sender amount "rhyield-locked")
            
            (ok veridge-amount))))

(define-public (claim-yield)
    (begin
        (try! (check-protocol-not-paused))
        
        (let ((user-balance (default-to u0 (map-get? user-rhusd-balance tx-sender)))
              (last-claim (default-to u0 (map-get? user-last-claim-block tx-sender)))
              (blocks-since-claim (- block-height last-claim))
              (base-yield (calculate-user-yield tx-sender blocks-since-claim))
              (boosted-yield (apply-yield-boost base-yield tx-sender)))
            
            (asserts! (> boosted-yield u0) ERR-INVALID-AMOUNT)
            (asserts! (> user-balance u0) ERR-INSUFFICIENT-BALANCE)
            
            ;; Apply performance fee with institutional discount
            (let ((fee-rate (get-user-fee-rate tx-sender))
                  (fee (/ (* boosted-yield fee-rate) BASIS-POINTS))
                  (net-yield (- boosted-yield fee)))
                
                ;; Update user balances
                (map-set user-rhyield-balance tx-sender 
                    (+ (default-to u0 (map-get? user-rhyield-balance tx-sender)) net-yield))
                (map-set user-yield-earned tx-sender 
                    (+ (default-to u0 (map-get? user-yield-earned tx-sender)) net-yield))
                (map-set user-last-claim-block tx-sender block-height)
                
                ;; Update protocol totals
                (var-set total-rhyield-supply (+ (var-get total-rhyield-supply) net-yield))
                (var-set total-fees-collected (+ (var-get total-fees-collected) fee))
                (var-set insurance-fund-balance (+ (var-get insurance-fund-balance) (/ fee u2)))
                
                ;; Log event
                (log-event "yield-claimed" tx-sender net-yield "rhyield-earned")
                
                (ok net-yield)))))

(define-public (withdraw-rhusd (amount uint))
    (begin
        (try! (check-protocol-not-paused))
        (try! (check-cooldown tx-sender))
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        
        (let ((user-balance (default-to u0 (map-get? user-rhusd-balance tx-sender))))
            (asserts! (>= user-balance amount) ERR-INSUFFICIENT-BALANCE)
            
            ;; Update balances
            (map-set user-rhusd-balance tx-sender (- user-balance amount))
            (var-set total-rhusd-supply (- (var-get total-rhusd-supply) amount))
            (update-cooldown tx-sender)
            
            ;; Log event
            (log-event "withdraw" tx-sender amount "rhusd-burned")
            
            (ok amount))))

(define-public (unlock-veridge)
    (begin
        (try! (check-protocol-not-paused))
        
        (let ((lock-data (map-get? user-lock-periods tx-sender)))
            (match lock-data
                data (begin
                    (asserts! (<= (get unlock-block data) block-height) ERR-LOCK-PERIOD-INVALID)
                    
                    (let ((locked-amount (get amount data))
                          (veridge-balance (default-to u0 (map-get? user-veridge-balance tx-sender))))
                        
                        ;; Return locked rhyield
                        (map-set user-rhyield-balance tx-sender 
                            (+ (default-to u0 (map-get? user-rhyield-balance tx-sender)) locked-amount))
                        
                        ;; Remove veridge tokens
                        (map-set user-veridge-balance tx-sender u0)
                        (map-delete user-lock-periods tx-sender)
                        
                        ;; Update totals
                        (var-set total-rhyield-supply (+ (var-get total-rhyield-supply) locked-amount))
                        (var-set total-veridge-supply (- (var-get total-veridge-supply) veridge-balance))
                        
                        ;; Log event
                        (log-event "veridge-unlocked" tx-sender locked-amount "rhyield-returned")
                        
                        (ok locked-amount)))
                ERR-INVALID-AMOUNT))))

;; Read-only functions
(define-read-only (get-user-balance (user principal))
    {
        rhusd: (default-to u0 (map-get? user-rhusd-balance user)),
        rhyield: (default-to u0 (map-get? user-rhyield-balance user)),
        veridge: (default-to u0 (map-get? user-veridge-balance user))
    })

(define-read-only (get-protocol-stats)
    {
        total-rhusd-supply: (var-get total-rhusd-supply),
        total-rhyield-supply: (var-get total-rhyield-supply),
        total-veridge-supply: (var-get total-veridge-supply),
        insurance-fund: (var-get insurance-fund-balance),
        fees-collected: (var-get total-fees-collected),
        protocol-paused: (var-get protocol-paused)
    })

(define-read-only (get-user-yield-earned (user principal))
    (default-to u0 (map-get? user-yield-earned user)))

(define-read-only (get-protocol-info (protocol-id uint))
    (map-get? supported-protocols protocol-id))

(define-read-only (is-user-admin (user principal))
    (or (is-eq user CONTRACT-OWNER) 
        (default-to false (map-get? admin-permissions user))))

;; Initialize contract
(initialize-security-params)