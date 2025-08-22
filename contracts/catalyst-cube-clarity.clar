;; Catalyst Cube - Dynamic Resource Scheduling Network
;;
;; Built on Clarity for transparent and trustless workspace collaboration and resource sharing.

;; ========================================================
;; PROTOCOL VARIABLES 
;; ========================================================

;; Time allocation pricing and parameters
(define-data-var time-credit-quantum uint u500)
(define-data-var artisan-time-quota uint u100)
(define-data-var protocol-contribution-rate uint u5)
(define-data-var time-reclamation-rate uint u90)
(define-data-var global-bandwidth-capacity uint u10000)
(define-data-var allocated-bandwidth uint u0)
(define-data-var system-hibernation bool false)

;; Maximum number of distribution recipients for bulk operations
(define-constant max-distribution-targets u20)

;; ========================================================
;; CONFIGURATION CONSTANTS
;; ========================================================

;; Protocol governance structure
(define-constant protocol-steward tx-sender)

;; Error codes - System administration
(define-constant e-unauthorized-access (err u100))
(define-constant e-bandwidth-capacity-reached (err u101))
(define-constant e-allocation-transaction-failure (err u102))
(define-constant e-invalid-quantum-value (err u103))
(define-constant e-invalid-timespan (err u104))
(define-constant e-invalid-proportion (err u105))
(define-constant e-reclamation-failure (err u106))

;; Error codes - User interactions
(define-constant e-circular-allocation (err u107))
(define-constant e-quota-breached (err u108))
(define-constant e-invalid-quota-parameter (err u109))
(define-constant e-active-session-exists (err u110))
(define-constant e-no-time-credits (err u111))
(define-constant e-no-active-session (err u112))
(define-constant e-early-termination-disabled (err u113))
(define-constant e-protocol-hibernation (err u116))
(define-constant e-already-hibernated (err u117))
(define-constant e-not-hibernated (err u118))
(define-constant e-malformed-distribution (err u119))
(define-constant e-distribution-failure (err u120))
(define-constant e-empty-distribution (err u121))
(define-constant e-recipient-limit-breach (err u122))


;; ========================================================
;; DATA STRUCTURES
;; ========================================================

;; Artisan time credit ledger
(define-map artisan-time-holdings principal uint)

;; Asset settlement ledger
(define-map artisan-token-holdings principal uint)

;; Time availability marketplace
(define-map time-marketplace {artisan: principal} {timespan: uint, quantum-value: uint})

;; Activity tracking for workspace utilization
(define-map workspace-session-log {artisan: principal} {epoch-start: uint, timespan: uint, session-active: bool})

;; ========================================================
;; INTERNAL UTILITY FUNCTIONS
;; ========================================================

;; Calculate protocol sustainability contribution
(define-private (compute-sustainability-contribution (quantum-amount uint))
  (/ (* quantum-amount (var-get protocol-contribution-rate)) u100))

;; Calculate time credit reclamation value
(define-private (compute-reclamation-value (timespan uint))
  (/ (* timespan (var-get time-credit-quantum) (var-get time-reclamation-rate)) u100))

;; Update global bandwidth allocation tracking
(define-private (adjust-bandwidth-allocation (timespan-delta int))
  (let (
    (current-allocation (var-get allocated-bandwidth))
    (new-allocation (if (< timespan-delta 0)
                        (if (>= current-allocation (to-uint (- 0 timespan-delta)))
                            (- current-allocation (to-uint (- 0 timespan-delta)))
                            u0)
                        (+ current-allocation (to-uint timespan-delta))))
  )
    (asserts! (<= new-allocation (var-get global-bandwidth-capacity)) e-quota-breached)
    (var-set allocated-bandwidth new-allocation)
    (ok true)))

;; Process individual time allocation in bulk operation
(define-private (allocate-to-individual (recipient principal) (timespan uint))
  (let (
    (sender-holdings (default-to u0 (map-get? artisan-time-holdings tx-sender)))
    (recipient-holdings (default-to u0 (map-get? artisan-time-holdings recipient)))
    (updated-recipient-holdings (+ recipient-holdings timespan))
  )
    ;; Prevent self-allocation
    (if (is-eq tx-sender recipient)
        (err e-circular-allocation)
        ;; Verify valid timespan
        (if (<= timespan u0)
            (err e-invalid-timespan)
            ;; Verify recipient quota compliance
            (if (> updated-recipient-holdings (var-get artisan-time-quota))
                (err e-quota-breached)
                ;; All checks passed, update the ledger
                (begin
                  (map-set artisan-time-holdings recipient updated-recipient-holdings)
                  (ok true)))))))

;; ========================================================
;; USER-FACING FUNCTIONS
;; ========================================================

;; Acquire time credits through token exchange
(define-public (acquire-time-credits (timespan uint))
  (let (
    (quantum-cost (* timespan (var-get time-credit-quantum)))
    (current-holdings (default-to u0 (map-get? artisan-time-holdings tx-sender)))
    (updated-holdings (+ current-holdings timespan))
    (protocol-treasury (default-to u0 (map-get? artisan-token-holdings protocol-steward)))
  )
    ;; System status check
    (asserts! (not (var-get system-hibernation)) e-protocol-hibernation)

    ;; Parameter validation
    (asserts! (> timespan u0) e-invalid-timespan)
    (asserts! (<= updated-holdings (var-get artisan-time-quota)) e-quota-breached)

    ;; Process token transfer and credit allocation
    (try! (stx-transfer? quantum-cost tx-sender protocol-steward))
    (try! (adjust-bandwidth-allocation (to-int timespan)))
    (map-set artisan-time-holdings tx-sender updated-holdings)
    (map-set artisan-token-holdings protocol-steward (+ protocol-treasury quantum-cost))

    (ok true)))

;; Publish time credits to the marketplace
(define-public (publish-available-time (timespan uint) (quantum-value uint))
  (let (
    (current-holdings (default-to u0 (map-get? artisan-time-holdings tx-sender)))
    (current-listed (get timespan (default-to {timespan: u0, quantum-value: u0} 
                                 (map-get? time-marketplace {artisan: tx-sender}))))
    (total-listing (+ timespan current-listed))
  )
    ;; System status check
    (asserts! (not (var-get system-hibernation)) e-protocol-hibernation)

    ;; Parameter validation
    (asserts! (> timespan u0) e-invalid-timespan)
    (asserts! (> quantum-value u0) e-invalid-quantum-value)
    (asserts! (>= current-holdings total-listing) e-bandwidth-capacity-reached)

    ;; Update global allocation tracking
    (try! (adjust-bandwidth-allocation (to-int timespan)))

    ;; Update marketplace listing
    (map-set time-marketplace {artisan: tx-sender} 
             {timespan: total-listing, quantum-value: quantum-value})

    (ok true)))

;; Withdraw time credits from the marketplace
(define-public (withdraw-marketplace-listing)
  (let (
    (listing-data (default-to {timespan: u0, quantum-value: u0} 
                           (map-get? time-marketplace {artisan: tx-sender})))
    (listed-timespan (get timespan listing-data))
    (current-holdings (default-to u0 (map-get? artisan-time-holdings tx-sender)))
  )
    ;; System status check
    (asserts! (not (var-get system-hibernation)) e-protocol-hibernation)

    ;; Verify listing exists
    (asserts! (> listed-timespan u0) e-bandwidth-capacity-reached)

    ;; Remove marketplace listing and update holdings
    (map-delete time-marketplace {artisan: tx-sender})
    (map-set artisan-time-holdings tx-sender (+ current-holdings listed-timespan))

    (ok true)))

;; Acquire time credits from another artisan's marketplace listing
(define-public (acquire-marketplace-time (provider principal) (timespan uint))
  (let (
    (listing-data (default-to {timespan: u0, quantum-value: u0} 
                           (map-get? time-marketplace {artisan: provider})))
    (quantum-value (get quantum-value listing-data))
    (listed-timespan (get timespan listing-data))
    (acquisition-cost (* timespan quantum-value))
    (sustainability-fee (compute-sustainability-contribution acquisition-cost))
    (total-cost (+ acquisition-cost sustainability-fee))
    (provider-holdings (default-to u0 (map-get? artisan-time-holdings provider)))
    (acquirer-tokens (default-to u0 (map-get? artisan-token-holdings tx-sender)))
    (provider-tokens (default-to u0 (map-get? artisan-token-holdings provider)))
    (steward-tokens (default-to u0 (map-get? artisan-token-holdings protocol-steward)))
  )
    ;; System status check
    (asserts! (not (var-get system-hibernation)) e-protocol-hibernation)

    ;; Validation checks
    (asserts! (not (is-eq tx-sender provider)) e-circular-allocation)
    (asserts! (> timespan u0) e-invalid-timespan)
    (asserts! (>= listed-timespan timespan) e-bandwidth-capacity-reached)
    (asserts! (>= provider-holdings timespan) e-bandwidth-capacity-reached)
    (asserts! (>= acquirer-tokens total-cost) e-bandwidth-capacity-reached)

    ;; Update provider's time credit balance and listing
    (map-set artisan-time-holdings provider (- provider-holdings timespan))
    (map-set time-marketplace {artisan: provider} 
             {timespan: (- listed-timespan timespan), quantum-value: quantum-value})

    ;; Update token balances for all parties
    (map-set artisan-token-holdings tx-sender (- acquirer-tokens total-cost))
    (map-set artisan-token-holdings provider (+ provider-tokens acquisition-cost))
    (map-set artisan-token-holdings protocol-steward (+ steward-tokens sustainability-fee))

    ;; Update acquirer's time credit balance
    (map-set artisan-time-holdings tx-sender 
             (+ (default-to u0 (map-get? artisan-time-holdings tx-sender)) timespan))

    (ok true)))

;; Reclaim time credits for token refund
(define-public (reclaim-time-credits (timespan uint))
  (let (
    (artisan-holdings (default-to u0 (map-get? artisan-time-holdings tx-sender)))
    (refund-amount (compute-reclamation-value timespan))
    (steward-tokens (default-to u0 (map-get? artisan-token-holdings protocol-steward)))
  )
    ;; System status check
    (asserts! (not (var-get system-hibernation)) e-protocol-hibernation)

    ;; Validation checks
    (asserts! (> timespan u0) e-invalid-timespan)
    (asserts! (>= artisan-holdings timespan) e-bandwidth-capacity-reached)
    (asserts! (>= steward-tokens refund-amount) e-reclamation-failure)

    ;; Update artisan's time credit balance
    (map-set artisan-time-holdings tx-sender (- artisan-holdings timespan))

    ;; Process token refund
    (map-set artisan-token-holdings tx-sender (+ refund-amount))

    (ok true)))

;; Transfer time credits to another artisan
(define-public (transfer-time-credits (recipient principal) (timespan uint))
  (let (
    (sender-holdings (default-to u0 (map-get? artisan-time-holdings tx-sender)))
    (recipient-holdings (default-to u0 (map-get? artisan-time-holdings recipient)))
    (updated-recipient-holdings (+ recipient-holdings timespan))
  )
    ;; System status check
    (asserts! (not (var-get system-hibernation)) e-protocol-hibernation)

    ;; Validation checks
    (asserts! (not (is-eq tx-sender recipient)) e-circular-allocation)
    (asserts! (> timespan u0) e-invalid-timespan)
    (asserts! (>= sender-holdings timespan) e-bandwidth-capacity-reached)
    (asserts! (<= updated-recipient-holdings (var-get artisan-time-quota)) e-quota-breached)

    ;; Update time credit balances
    (map-set artisan-time-holdings tx-sender (- sender-holdings timespan))
    (map-set artisan-time-holdings recipient updated-recipient-holdings)

    (ok true)))

;; Begin a workspace session
(define-public (initiate-workspace-session (timespan uint))
  (let (
    (current-epoch (unwrap-panic (get-block-info? time u0)))
    (artisan-holdings (default-to u0 (map-get? artisan-time-holdings tx-sender)))
    (active-session (default-to {epoch-start: u0, timespan: u0, session-active: false} 
                            (map-get? workspace-session-log {artisan: tx-sender})))
  )
    ;; System status check
    (asserts! (not (var-get system-hibernation)) e-protocol-hibernation)

    ;; Validation checks
    (asserts! (>= artisan-holdings timespan) e-bandwidth-capacity-reached)
    (asserts! (not (get session-active active-session)) e-active-session-exists)

    ;; Consume time credits
    (map-set artisan-time-holdings tx-sender (- artisan-holdings timespan))

    ;; Record session details
    (map-set workspace-session-log {artisan: tx-sender} 
             {epoch-start: current-epoch, timespan: timespan, session-active: true})

    (ok true)))

;; Complete a workspace session
(define-public (conclude-workspace-session (return-unused bool))
  (let (
    (current-epoch (unwrap-panic (get-block-info? time u0)))
    (active-session (default-to {epoch-start: u0, timespan: u0, session-active: false} 
                            (map-get? workspace-session-log {artisan: tx-sender})))
    (start-epoch (get epoch-start active-session))
    (allocated-timespan (get timespan active-session))
    (is-active (get session-active active-session))
    (epoch-delta-seconds (- current-epoch start-epoch))
    (consumed-timespan (/ epoch-delta-seconds u3600)) ;; Convert seconds to hours
    (unconsumed-timespan (if (< consumed-timespan allocated-timespan)
                            (- allocated-timespan consumed-timespan)
                            u0))
  )
    ;; System status check
    (asserts! (not (var-get system-hibernation)) e-protocol-hibernation)

    ;; Validation check
    (asserts! is-active e-no-active-session)

    ;; Clear session record
    (map-set workspace-session-log {artisan: tx-sender} 
             {epoch-start: u0, timespan: u0, session-active: false})

    ;; Return unused time if requested
    (if (and return-unused (> unconsumed-timespan u0))
        (let (
            (current-holdings (default-to u0 (map-get? artisan-time-holdings tx-sender)))
        )
          (map-set artisan-time-holdings tx-sender (+ current-holdings unconsumed-timespan))
          (ok unconsumed-timespan))
        (ok u0))
  ))

;; Withdraw tokens from protocol balance
(define-public (withdraw-token-balance (amount uint))
  (let (
    (artisan-balance (default-to u0 (map-get? artisan-token-holdings tx-sender)))
  )
    ;; System status check
    (asserts! (not (var-get system-hibernation)) e-protocol-hibernation)

    ;; Validation checks
    (asserts! (> amount u0) e-invalid-quantum-value)
    (asserts! (>= artisan-balance amount) e-bandwidth-capacity-reached)

    ;; Update token balance and process transfer
    (map-set artisan-token-holdings tx-sender (- artisan-balance amount))
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))

    (ok true)))

;; ========================================================
;; PROTOCOL ADMINISTRATION FUNCTIONS
;; ========================================================

;; Update protocol parameters
(define-public (reconfigure-protocol-parameters 
                (new-quantum (optional uint)) 
                (new-contribution-rate (optional uint))
                (new-reclamation-rate (optional uint))
                (new-artisan-quota (optional uint))
                (new-capacity-limit (optional uint)))
  (begin
    ;; Authorization check
    (asserts! (is-eq tx-sender protocol-steward) e-unauthorized-access)

    ;; Update time credit quantum if provided
    (if (is-some new-quantum)
        (let ((quantum-value (unwrap! new-quantum e-invalid-quantum-value)))
          (asserts! (> quantum-value u0) e-invalid-quantum-value)
          (var-set time-credit-quantum quantum-value))
        true)

    ;; Update protocol contribution rate if provided
    (if (is-some new-contribution-rate)
        (let ((rate (unwrap! new-contribution-rate e-invalid-proportion)))
          (asserts! (<= rate u20) e-invalid-proportion) ;; Cap at 20%
          (var-set protocol-contribution-rate rate))
        true)

    ;; Update time reclamation rate if provided
    (if (is-some new-reclamation-rate)
        (let ((rate (unwrap! new-reclamation-rate e-invalid-proportion)))
          (asserts! (<= rate u100) e-invalid-proportion) ;; Cap at 100%
          (var-set time-reclamation-rate rate))
        true)

    ;; Update artisan time quota if provided
    (if (is-some new-artisan-quota)
        (let ((quota (unwrap! new-artisan-quota e-invalid-quota-parameter)))
          (asserts! (> quota u0) e-invalid-quota-parameter)
          (var-set artisan-time-quota quota))
        true)

    ;; Update global bandwidth capacity if provided
    (if (is-some new-capacity-limit)
        (let ((capacity (unwrap! new-capacity-limit e-invalid-quota-parameter)))
          (asserts! (>= capacity (var-get allocated-bandwidth)) e-invalid-quota-parameter)
          (var-set global-bandwidth-capacity capacity))
        true)

    (ok true)))

;; Enable protocol hibernation mode
(define-public (enable-hibernation-mode)
  (begin
    ;; Authorization check
    (asserts! (is-eq tx-sender protocol-steward) e-unauthorized-access)

    ;; Verify protocol is not already hibernated
    (asserts! (not (var-get system-hibernation)) e-already-hibernated)

    ;; Set hibernation status
    (var-set system-hibernation true)

    (ok true)))

;; Disable protocol hibernation mode
(define-public (disable-hibernation-mode)
  (begin
    ;; Authorization check
    (asserts! (is-eq tx-sender protocol-steward) e-unauthorized-access)

    ;; Verify protocol is currently hibernated
    (asserts! (var-get system-hibernation) e-not-hibernated)

    ;; Clear hibernation status
    (var-set system-hibernation false)

    (ok true)))

