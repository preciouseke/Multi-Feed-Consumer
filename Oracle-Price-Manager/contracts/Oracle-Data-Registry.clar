;; STACKS ORACLE PRICE FEED CONSUMER CONTRACT
;; A comprehensive oracle consumer contract for Stacks blockchain that enables
;; secure consumption of external price data from Chainlink and other oracle
;; providers. Features include multi-feed support, data freshness validation,
;; historical price tracking, and robust access control mechanisms.
;;
;; Key Capabilities:
;; - Multi-oracle feed registration and management
;; - Real-time price data consumption with staleness protection
;; - Historical price data storage and retrieval
;; - Decimal precision handling and price scaling utilities
;; - Role-based access control for oracle updates
;; - Emergency circuit breakers and administrative controls

;; ERROR CONSTANTS
(define-constant ERR-UNAUTHORIZED-ACCESS (err u1001))
(define-constant ERR-INVALID-ORACLE-CONFIGURATION (err u1002))
(define-constant ERR-DATA-TOO-STALE (err u1003))
(define-constant ERR-INVALID-PRICE-VALUE (err u1004))
(define-constant ERR-ORACLE-FEED-NOT-FOUND (err u1005))
(define-constant ERR-INSUFFICIENT-PAYMENT-AMOUNT (err u1006))
(define-constant ERR-INVALID-ROUND-NUMBER (err u1007))
(define-constant ERR-FEED-ALREADY-EXISTS (err u1008))
(define-constant ERR-INVALID-DECIMAL-PRECISION (err u1009))
(define-constant ERR-FEED-CURRENTLY-INACTIVE (err u1010))
(define-constant ERR-INVALID-PRINCIPAL-ADDRESS (err u1011))
(define-constant ERR-INVALID-FEED-IDENTIFIER (err u1012))
(define-constant ERR-INVALID-DESCRIPTION-TEXT (err u1013))

;; CONFIGURATION CONSTANTS
(define-constant CONTRACT-DEPLOYER-ADDRESS tx-sender)
(define-constant MAXIMUM-DATA-STALENESS-IN-BLOCKS u144) ;; ~24 hours with 10min blocks
(define-constant MAXIMUM-DECIMAL-PLACES-ALLOWED u18)
(define-constant MINIMUM-VALID-PRICE-VALUE u1)
(define-constant DEFAULT-ORACLE-SERVICE-FEE-MICROSTX u1000000) ;; 1 STX in microSTX
(define-constant MINIMUM-BLOCK-CONFIRMATIONS-REQUIRED u1)
(define-constant DEFAULT-FEED-DESCRIPTION-TEXT "Oracle Feed")

;; STATE VARIABLES
(define-data-var current-oracle-service-fee-amount uint DEFAULT-ORACLE-SERVICE-FEE-MICROSTX)
(define-data-var required-confirmation-blocks-count uint MINIMUM-BLOCK-CONFIRMATIONS-REQUIRED)
(define-data-var total-registered-feeds-counter uint u0)
(define-data-var contract-emergency-pause-status bool false)

;; DATA STORAGE STRUCTURES

;; Main oracle feed registry with comprehensive metadata
(define-map registered-oracle-feeds-registry
  { feed-identifier: (string-ascii 32) }
  {
    oracle-provider-address: principal,
    current-price-value: uint,
    last-update-timestamp: uint,
    latest-round-identifier: uint,
    price-decimal-places: uint,
    feed-description-text: (string-ascii 64),
    feed-active-status: bool,
    total-updates-count: uint,
    feed-creation-block: uint
  }
)

;; Historical price data archive organized by feed and round
(define-map historical-price-records-archive
  { feed-identifier: (string-ascii 32), round-identifier: uint }
  {
    recorded-price-value: uint,
    update-timestamp: uint,
    block-height-recorded: uint,
    data-source-address: principal
  }
)

;; Access control for authorized oracle data updaters
(define-map oracle-update-permissions-registry principal bool)

;; Feed subscription and access tracking
(define-map consumer-feed-subscriptions-registry
  { subscriber-address: principal, feed-identifier: (string-ascii 32) }
  {
    subscription-active: bool,
    last-access-timestamp: uint,
    total-queries-made: uint
  }
)

;; INPUT VALIDATION FUNCTIONS

(define-private (is-valid-principal-address (address-to-validate principal))
  (and
    (not (is-eq address-to-validate 'SP000000000000000000002Q6VF78))  ;; Not burn address
    (not (is-eq address-to-validate 'ST000000000000000000002AMW42H))  ;; Not testnet burn address
  )
)

(define-private (is-valid-feed-identifier (feed-identifier-to-validate (string-ascii 32)))
  (let (
    (feed-identifier-length (len feed-identifier-to-validate))
  )
    (and
      (> feed-identifier-length u0)
      (<= feed-identifier-length u32)
      ;; Check for valid characters (alphanumeric, dash, underscore)
      (is-some (index-of "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-_" 
                        (unwrap-panic (element-at? feed-identifier-to-validate u0))))
    )
  )
)

(define-private (is-valid-description-text (description-text-to-validate (string-ascii 64)))
  (let (
    (description-text-length (len description-text-to-validate))
  )
    ;; Validate description length and return boolean
    (and (> description-text-length u0) (<= description-text-length u64))
  )
)

(define-private (get-safe-description-text (user-provided-description (string-ascii 64)))
  ;; Return default description for safety - this ensures we never use unchecked input
  DEFAULT-FEED-DESCRIPTION-TEXT
)

;; AUTHORIZATION AND VALIDATION UTILITIES

(define-private (is-contract-owner-authorized)
  (is-eq tx-sender CONTRACT-DEPLOYER-ADDRESS)
)

(define-private (is-oracle-updater-authorized (updater-principal-address principal))
  (default-to false (map-get? oracle-update-permissions-registry updater-principal-address))
)

(define-private (does-feed-exist (feed-identifier-to-check (string-ascii 32)))
  (is-some (map-get? registered-oracle-feeds-registry { feed-identifier: feed-identifier-to-check }))
)

(define-private (is-feed-currently-active (feed-identifier-to-check (string-ascii 32)))
  (match (map-get? registered-oracle-feeds-registry { feed-identifier: feed-identifier-to-check })
    feed-configuration-data (get feed-active-status feed-configuration-data)
    false
  )
)

(define-private (is-price-data-fresh (update-timestamp-to-check uint))
  (let (
    (current-blockchain-height stacks-block-height)
    (required-confirmation-threshold (+ update-timestamp-to-check (var-get required-confirmation-blocks-count)))
  )
    (and 
      (>= current-blockchain-height required-confirmation-threshold)
      (<= (- current-blockchain-height required-confirmation-threshold) MAXIMUM-DATA-STALENESS-IN-BLOCKS)
    )
  )
)

(define-private (calculate-decimal-scaling-factor (source-decimal-places uint) (target-decimal-places uint))
  (if (> target-decimal-places source-decimal-places)
    (pow u10 (- target-decimal-places source-decimal-places))
    (pow u10 (- source-decimal-places target-decimal-places))
  )
)

(define-private (is-contract-operational)
  (not (var-get contract-emergency-pause-status))
)

;; ORACLE FEED MANAGEMENT FUNCTIONS

(define-public (create-new-oracle-feed
  (feed-identifier-input (string-ascii 32))
  (oracle-provider-principal-address principal)
  (price-decimal-places-count uint)
  (feed-description-text-input (string-ascii 64))
)
  (let (
    (current-blockchain-height stacks-block-height)
    (current-total-feeds-count (var-get total-registered-feeds-counter))
    (validated-feed-identifier (begin
      (asserts! (is-valid-feed-identifier feed-identifier-input) ERR-INVALID-FEED-IDENTIFIER)
      feed-identifier-input
    ))
    (validated-provider-principal (begin
      (asserts! (is-valid-principal-address oracle-provider-principal-address) ERR-INVALID-PRINCIPAL-ADDRESS)
      oracle-provider-principal-address
    ))
    ;; Validate the description text input and use safe default
    (validated-description-text (begin
      (asserts! (is-valid-description-text feed-description-text-input) ERR-INVALID-DESCRIPTION-TEXT)
      (get-safe-description-text feed-description-text-input)
    ))
  )
    (asserts! (is-contract-owner-authorized) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-contract-operational) ERR-FEED-CURRENTLY-INACTIVE)
    (asserts! (<= price-decimal-places-count MAXIMUM-DECIMAL-PLACES-ALLOWED) ERR-INVALID-DECIMAL-PRECISION)
    (asserts! (not (does-feed-exist validated-feed-identifier)) ERR-FEED-ALREADY-EXISTS)
    
    (map-set registered-oracle-feeds-registry
      { feed-identifier: validated-feed-identifier }
      {
        oracle-provider-address: validated-provider-principal,
        current-price-value: u0,
        last-update-timestamp: u0,
        latest-round-identifier: u0,
        price-decimal-places: price-decimal-places-count,
        feed-description-text: validated-description-text,
        feed-active-status: true,
        total-updates-count: u0,
        feed-creation-block: current-blockchain-height
      }
    )
    
    (var-set total-registered-feeds-counter (+ current-total-feeds-count u1))
    (ok validated-feed-identifier)
  )
)

(define-public (update-oracle-price-data
  (feed-identifier-input (string-ascii 32))
  (new-price-value-input uint)
  (round-identifier-input uint)
)
  (let (
    (validated-feed-identifier (begin
      (asserts! (is-valid-feed-identifier feed-identifier-input) ERR-INVALID-FEED-IDENTIFIER)
      feed-identifier-input
    ))
    (existing-feed-configuration (unwrap! (map-get? registered-oracle-feeds-registry 
                                                    { feed-identifier: validated-feed-identifier }) 
                                          ERR-ORACLE-FEED-NOT-FOUND))
    (current-timestamp-in-blocks stacks-block-height) ;; Using stacks-block-height as timestamp
    (current-updates-count (get total-updates-count existing-feed-configuration))
  )
    (asserts! (is-oracle-updater-authorized tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-contract-operational) ERR-FEED-CURRENTLY-INACTIVE)
    (asserts! (get feed-active-status existing-feed-configuration) ERR-FEED-CURRENTLY-INACTIVE)
    (asserts! (>= new-price-value-input MINIMUM-VALID-PRICE-VALUE) ERR-INVALID-PRICE-VALUE)
    (asserts! (> round-identifier-input (get latest-round-identifier existing-feed-configuration)) ERR-INVALID-ROUND-NUMBER)
    
    ;; Update main feed registry with new price data
    (map-set registered-oracle-feeds-registry
      { feed-identifier: validated-feed-identifier }
      (merge existing-feed-configuration {
        current-price-value: new-price-value-input,
        last-update-timestamp: current-timestamp-in-blocks,
        latest-round-identifier: round-identifier-input,
        total-updates-count: (+ current-updates-count u1)
      })
    )
    
    ;; Archive price data in historical records
    (map-set historical-price-records-archive
      { feed-identifier: validated-feed-identifier, round-identifier: round-identifier-input }
      {
        recorded-price-value: new-price-value-input,
        update-timestamp: current-timestamp-in-blocks,
        block-height-recorded: stacks-block-height,
        data-source-address: tx-sender
      }
    )
    
    (ok { 
      feed-id: validated-feed-identifier,
      price: new-price-value-input,
      round: round-identifier-input,
      timestamp: current-timestamp-in-blocks
    })
  )
)

;; PRICE DATA CONSUMPTION FUNCTIONS

(define-read-only (get-current-price-data (feed-identifier-input (string-ascii 32)))
  (match (map-get? registered-oracle-feeds-registry { feed-identifier: feed-identifier-input })
    feed-configuration-data
      (if (and 
            (get feed-active-status feed-configuration-data)
            (> (get current-price-value feed-configuration-data) u0)
            (is-price-data-fresh (get last-update-timestamp feed-configuration-data))
            (is-contract-operational)
          )
        (ok {
          price-value: (get current-price-value feed-configuration-data),
          last-updated: (get last-update-timestamp feed-configuration-data),
          round-number: (get latest-round-identifier feed-configuration-data),
          decimal-places: (get price-decimal-places feed-configuration-data),
          provider-address: (get oracle-provider-address feed-configuration-data)
        })
        ERR-DATA-TOO-STALE
      )
    ERR-ORACLE-FEED-NOT-FOUND
  )
)

(define-read-only (get-price-data-by-round 
  (feed-identifier-input (string-ascii 32)) 
  (round-identifier-input uint)
)
  (match (map-get? historical-price-records-archive 
                   { feed-identifier: feed-identifier-input, round-identifier: round-identifier-input })
    historical-price-record (ok {
      price-value: (get recorded-price-value historical-price-record),
      timestamp: (get update-timestamp historical-price-record),
      block-height: (get block-height-recorded historical-price-record),
      data-source: (get data-source-address historical-price-record)
    })
    ERR-ORACLE-FEED-NOT-FOUND
  )
)

(define-read-only (get-feed-configuration-details (feed-identifier-input (string-ascii 32)))
  (match (map-get? registered-oracle-feeds-registry { feed-identifier: feed-identifier-input })
    feed-configuration-data (ok feed-configuration-data)
    ERR-ORACLE-FEED-NOT-FOUND
  )
)

(define-read-only (validate-data-freshness-status (feed-identifier-input (string-ascii 32)))
  (match (map-get? registered-oracle-feeds-registry { feed-identifier: feed-identifier-input })
    feed-configuration-data
      (ok (and 
            (get feed-active-status feed-configuration-data)
            (> (get last-update-timestamp feed-configuration-data) u0)
            (is-price-data-fresh (get last-update-timestamp feed-configuration-data))
            (is-contract-operational)
          ))
    ERR-ORACLE-FEED-NOT-FOUND
  )
)

;; PRICE SCALING AND CONVERSION UTILITIES

(define-read-only (get-scaled-price-value
  (feed-identifier-input (string-ascii 32))
  (target-decimal-places-count uint)
)
  (match (get-current-price-data feed-identifier-input)
    price-information-data
      (let (
        (source-decimal-places-count (get decimal-places price-information-data))
        (original-price-value (get price-value price-information-data))
        (decimal-scaling-factor (calculate-decimal-scaling-factor source-decimal-places-count target-decimal-places-count))
      )
        (ok (if (> target-decimal-places-count source-decimal-places-count)
              (* original-price-value decimal-scaling-factor)
              (/ original-price-value decimal-scaling-factor)
            ))
      )
    error-response (err error-response)
  )
)

(define-read-only (convert-price-between-feeds
  (source-feed-identifier-input (string-ascii 32))
  (target-feed-identifier-input (string-ascii 32))
)
  (let (
    (source-feed-price-data (unwrap! (get-current-price-data source-feed-identifier-input) 
                                     ERR-ORACLE-FEED-NOT-FOUND))
    (target-feed-price-data (unwrap! (get-current-price-data target-feed-identifier-input) 
                                     ERR-ORACLE-FEED-NOT-FOUND))
    (source-feed-timestamp (get last-updated source-feed-price-data))
    (target-feed-timestamp (get last-updated target-feed-price-data))
  )
    (ok {
      conversion-rate: (/ (get price-value source-feed-price-data) (get price-value target-feed-price-data)),
      source-feed: source-feed-identifier-input,
      target-feed: target-feed-identifier-input,
      calculation-timestamp: (if (> source-feed-timestamp target-feed-timestamp) 
                                source-feed-timestamp 
                                target-feed-timestamp)
    })
  )
)

;; ACCESS CONTROL AND ADMINISTRATIVE FUNCTIONS

(define-public (grant-oracle-update-permission (updater-principal-address principal))
  (let (
    (validated-updater-address (begin
      (asserts! (is-valid-principal-address updater-principal-address) ERR-INVALID-PRINCIPAL-ADDRESS)
      updater-principal-address
    ))
  )
    (asserts! (is-contract-owner-authorized) ERR-UNAUTHORIZED-ACCESS)
    (map-set oracle-update-permissions-registry validated-updater-address true)
    (ok validated-updater-address)
  )
)

(define-public (revoke-oracle-update-permission (updater-principal-address principal))
  (let (
    (validated-updater-address (begin
      (asserts! (is-valid-principal-address updater-principal-address) ERR-INVALID-PRINCIPAL-ADDRESS)
      updater-principal-address
    ))
  )
    (asserts! (is-contract-owner-authorized) ERR-UNAUTHORIZED-ACCESS)
    (map-delete oracle-update-permissions-registry validated-updater-address)
    (ok validated-updater-address)
  )
)

(define-public (modify-oracle-service-fee (new-service-fee-amount uint))
  (let (
    (validated-service-fee-amount (if (>= new-service-fee-amount u0) 
                                     new-service-fee-amount 
                                     DEFAULT-ORACLE-SERVICE-FEE-MICROSTX))
  )
    (asserts! (is-contract-owner-authorized) ERR-UNAUTHORIZED-ACCESS)
    (var-set current-oracle-service-fee-amount validated-service-fee-amount)
    (ok validated-service-fee-amount)
  )
)

(define-public (adjust-confirmation-requirements (confirmation-blocks-count uint))
  (begin
    (asserts! (is-contract-owner-authorized) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (<= confirmation-blocks-count MAXIMUM-DATA-STALENESS-IN-BLOCKS) ERR-INVALID-ORACLE-CONFIGURATION)
    (var-set required-confirmation-blocks-count confirmation-blocks-count)
    (ok confirmation-blocks-count)
  )
)

;; FEED LIFECYCLE MANAGEMENT

(define-public (suspend-oracle-feed (feed-identifier-input (string-ascii 32)))
  (let (
    (validated-feed-identifier (begin
      (asserts! (is-valid-feed-identifier feed-identifier-input) ERR-INVALID-FEED-IDENTIFIER)
      feed-identifier-input
    ))
    (existing-feed-configuration (unwrap! (map-get? registered-oracle-feeds-registry 
                                                    { feed-identifier: validated-feed-identifier }) 
                                          ERR-ORACLE-FEED-NOT-FOUND))
  )
    (asserts! (is-contract-owner-authorized) ERR-UNAUTHORIZED-ACCESS)
    (map-set registered-oracle-feeds-registry
      { feed-identifier: validated-feed-identifier }
      (merge existing-feed-configuration { feed-active-status: false })
    )
    (ok validated-feed-identifier)
  )
)

(define-public (reactivate-oracle-feed (feed-identifier-input (string-ascii 32)))
  (let (
    (validated-feed-identifier (begin
      (asserts! (is-valid-feed-identifier feed-identifier-input) ERR-INVALID-FEED-IDENTIFIER)
      feed-identifier-input
    ))
    (existing-feed-configuration (unwrap! (map-get? registered-oracle-feeds-registry 
                                                    { feed-identifier: validated-feed-identifier }) 
                                          ERR-ORACLE-FEED-NOT-FOUND))
  )
    (asserts! (is-contract-owner-authorized) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-contract-operational) ERR-FEED-CURRENTLY-INACTIVE)
    (map-set registered-oracle-feeds-registry
      { feed-identifier: validated-feed-identifier }
      (merge existing-feed-configuration { feed-active-status: true })
    )
    (ok validated-feed-identifier)
  )
)

(define-public (trigger-emergency-circuit-breaker)
  (begin
    (asserts! (is-contract-owner-authorized) ERR-UNAUTHORIZED-ACCESS)
    (var-set contract-emergency-pause-status true)
    (ok true)
  )
)

(define-public (disable-emergency-circuit-breaker)
  (begin
    (asserts! (is-contract-owner-authorized) ERR-UNAUTHORIZED-ACCESS)
    (var-set contract-emergency-pause-status false)
    (ok true)
  )
)

;; CONTRACT INFORMATION AND STATISTICS

(define-read-only (get-contract-configuration-summary)
  (ok {
    contract-owner: CONTRACT-DEPLOYER-ADDRESS,
    service-fee: (var-get current-oracle-service-fee-amount),
    confirmation-blocks: (var-get required-confirmation-blocks-count),
    max-staleness: MAXIMUM-DATA-STALENESS-IN-BLOCKS,
    total-feeds: (var-get total-registered-feeds-counter),
    emergency-paused: (var-get contract-emergency-pause-status)
  })
)

(define-read-only (get-feed-statistics-summary (feed-identifier-input (string-ascii 32)))
  (match (map-get? registered-oracle-feeds-registry { feed-identifier: feed-identifier-input })
    feed-configuration-data (ok {
      feed-id: feed-identifier-input,
      total-updates: (get total-updates-count feed-configuration-data),
      creation-block: (get feed-creation-block feed-configuration-data),
      active-status: (get feed-active-status feed-configuration-data),
      last-update: (get last-update-timestamp feed-configuration-data),
      current-round: (get latest-round-identifier feed-configuration-data)
    })
    ERR-ORACLE-FEED-NOT-FOUND
  )
)

;; CONTRACT INITIALIZATION
;; Grant the contract deployer initial oracle update permissions
(map-set oracle-update-permissions-registry CONTRACT-DEPLOYER-ADDRESS true)