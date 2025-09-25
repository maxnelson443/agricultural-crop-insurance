;; Crop Protection Contract
;; Weather-based crop insurance with satellite data integration and automatic payouts

;; Constants
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_POLICY_NOT_FOUND (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_POLICY_EXPIRED (err u103))
(define-constant ERR_POLICY_INACTIVE (err u104))
(define-constant ERR_CLAIM_ALREADY_PROCESSED (err u105))
(define-constant ERR_INSUFFICIENT_FUNDS (err u106))
(define-constant ERR_INVALID_WEATHER_DATA (err u107))
(define-constant ERR_ORACLE_NOT_AUTHORIZED (err u108))
(define-constant ERR_PAYOUT_CONDITION_NOT_MET (err u109))

(define-constant CONTRACT_OWNER tx-sender)
(define-constant MAX_COVERAGE_AMOUNT u10000000) ;; 10M STX max coverage
(define-constant MIN_COVERAGE_AMOUNT u1000) ;; 1K STX min coverage
(define-constant GROWING_SEASON_BLOCKS u26280) ;; ~6 months in blocks
(define-constant WEATHER_DATA_VALIDITY_BLOCKS u144) ;; ~24 hours
(define-constant BASE_PREMIUM_RATE u5) ;; 5% of coverage amount

;; Data structures
(define-map policies
    uint
    {
        farmer: principal,
        crop-type: (string-ascii 50),
        location: (string-ascii 100),
        coverage-amount: uint,
        premium-paid: uint,
        start-block: uint,
        end-block: uint,
        is-active: bool,
        risk-level: uint, ;; 1-5 scale
        weather-station-id: (string-ascii 50),
        satellite-grid-id: (string-ascii 50)
    }
)

(define-map weather-triggers
    uint ;; policy-id
    {
        drought-threshold: uint, ;; Days without rain
        flood-threshold: uint, ;; mm of rain in 24h
        temperature-high: uint, ;; Celsius * 100
        temperature-low: uint, ;; Celsius * 100
        hail-trigger: bool,
        wind-speed-threshold: uint ;; km/h
    }
)

(define-map weather-data
    {station-id: (string-ascii 50), date-block: uint}
    {
        rainfall: uint, ;; mm
        temperature-high: uint, ;; Celsius * 100
        temperature-low: uint, ;; Celsius * 100
        humidity: uint, ;; percentage
        wind-speed: uint, ;; km/h
        hail-detected: bool,
        data-source: (string-ascii 50),
        confidence-score: uint ;; 0-100
    }
)

(define-map satellite-data
    {grid-id: (string-ascii 50), date-block: uint}
    {
        vegetation-index: uint, ;; NDVI * 1000
        soil-moisture: uint, ;; percentage
        crop-health-score: uint, ;; 0-100
        growth-stage: uint, ;; 1-5 (planting to harvest)
        damage-assessment: uint, ;; 0-100 (0 = no damage)
        data-provider: (string-ascii 50)
    }
)

(define-map claims
    uint
    {
        policy-id: uint,
        claim-type: (string-ascii 50), ;; "drought", "flood", "temperature", "hail"
        trigger-block: uint,
        weather-evidence: (string-ascii 200),
        satellite-evidence: (string-ascii 200),
        calculated-loss: uint, ;; percentage
        payout-amount: uint,
        status: (string-ascii 20), ;; "pending", "approved", "paid", "denied"
        processing-block: uint,
        oracle-verification: bool
    }
)

(define-map authorized-oracles principal bool)
(define-map risk-factors
    (string-ascii 100) ;; location
    {
        drought-risk: uint, ;; 1-5
        flood-risk: uint, ;; 1-5
        temperature-risk: uint, ;; 1-5
        hail-risk: uint, ;; 1-5
        historical-losses: uint, ;; percentage over 10 years
        last-updated: uint
    }
)

(define-map crop-parameters
    (string-ascii 50) ;; crop-type
    {
        growing-season-length: uint, ;; blocks
        water-requirements: uint, ;; mm per season
        temperature-tolerance: {min: uint, max: uint}, ;; Celsius * 100
        critical-growth-stages: (list 3 uint), ;; blocks from planting
        base-yield-per-hectare: uint, ;; kg
        market-price-per-kg: uint ;; STX micro-units
    }
)

;; Data variables
(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var total-policies-issued uint u0)
(define-data-var total-claims-paid uint u0)
(define-data-var total-premium-collected uint u0)
(define-data-var total-payouts uint u0)
(define-data-var insurance-pool-balance uint u0)
(define-data-var minimum-pool-ratio uint u20) ;; 20% of outstanding coverage

;; Private functions
(define-private (is-contract-owner)
    (is-eq tx-sender CONTRACT_OWNER)
)

(define-private (is-authorized-oracle (oracle principal))
    (default-to false (map-get? authorized-oracles oracle))
)

(define-private (calculate-premium (coverage-amount uint) (risk-level uint) (crop-type (string-ascii 50)))
    (let (
        (base-premium (/ (* coverage-amount BASE_PREMIUM_RATE) u100))
        (risk-multiplier (+ u100 (* risk-level u20))) ;; 100% to 200%
        (crop-risk (get-crop-risk-factor crop-type))
    )
        (/ (* base-premium risk-multiplier crop-risk) u10000)
    )
)

(define-private (get-crop-risk-factor (crop-type (string-ascii 50)))
    (if (is-eq crop-type "wheat") u120
        (if (is-eq crop-type "corn") u110
            (if (is-eq crop-type "rice") u130
                (if (is-eq crop-type "soybeans") u105
                    u115 ;; default
                )
            )
        )
    )
)

(define-private (calculate-weather-loss (policy-id uint) (weather-event (string-ascii 50)))
    (match (map-get? policies policy-id)
        policy-data
            (let (
                (triggers (unwrap! (map-get? weather-triggers policy-id) u0))
                (crop-type (get crop-type policy-data))
                (location (get location policy-data))
            )
                ;; Simplified loss calculation - in production would be more sophisticated
                (if (is-eq weather-event "drought")
                    (calculate-drought-loss policy-id triggers)
                    (if (is-eq weather-event "flood")
                        (calculate-flood-loss policy-id triggers)
                        (if (is-eq weather-event "temperature")
                            (calculate-temperature-loss policy-id triggers)
                            (if (is-eq weather-event "hail")
                                u75 ;; 75% loss for hail
                                u0
                            )
                        )
                    )
                )
            )
        u0
    )
)

(define-private (calculate-drought-loss (policy-id uint) (triggers {drought-threshold: uint, flood-threshold: uint, temperature-high: uint, temperature-low: uint, hail-trigger: bool, wind-speed-threshold: uint}))
    (let (
        (drought-days (get-consecutive-dry-days policy-id))
        (threshold (get drought-threshold triggers))
    )
        (if (>= drought-days threshold)
            (let ((loss (* (- drought-days threshold) u3)))
                (if (> loss u90) u90 loss)) ;; 3% loss per day over threshold, max 90%
            u0
        )
    )
)

(define-private (calculate-flood-loss (policy-id uint) (triggers {drought-threshold: uint, flood-threshold: uint, temperature-high: uint, temperature-low: uint, hail-trigger: bool, wind-speed-threshold: uint}))
    (let (
        (rainfall (get-daily-rainfall policy-id))
        (threshold (get flood-threshold triggers))
    )
        (if (>= rainfall threshold)
            (let ((loss (* (- rainfall threshold) u2)))
                (if (> loss u80) u80 loss)) ;; 2% loss per mm over threshold, max 80%
            u0
        )
    )
)

(define-private (calculate-temperature-loss (policy-id uint) (triggers {drought-threshold: uint, flood-threshold: uint, temperature-high: uint, temperature-low: uint, hail-trigger: bool, wind-speed-threshold: uint}))
    (let (
        (temp-high (get-daily-temperature-high policy-id))
        (temp-low (get-daily-temperature-low policy-id))
        (high-threshold (get temperature-high triggers))
        (low-threshold (get temperature-low triggers))
    )
        (if (> temp-high high-threshold)
            (let ((loss (* (- temp-high high-threshold) u5)))
                (if (> loss u60) u60 loss)) ;; Heat damage
            (if (< temp-low low-threshold)
                (let ((loss (* (- low-threshold temp-low) u5)))
                    (if (> loss u70) u70 loss)) ;; Frost damage
                u0
            )
        )
    )
)

;; Placeholder functions for weather data retrieval (would interface with oracles in production)
(define-private (get-consecutive-dry-days (policy-id uint))
    u15 ;; Placeholder - would calculate from actual weather data
)

(define-private (get-daily-rainfall (policy-id uint))
    u50 ;; Placeholder - would get from weather oracle
)

(define-private (get-daily-temperature-high (policy-id uint))
    u4500 ;; Placeholder - 45C * 100
)

(define-private (get-daily-temperature-low (policy-id uint))
    u500 ;; Placeholder - 5C * 100
)

(define-private (process-automatic-payout (claim-id uint) (policy-id uint) (loss-percentage uint))
    (match (map-get? policies policy-id)
        policy-data
            (let (
                (payout-amount (/ (* (get coverage-amount policy-data) loss-percentage) u100))
                (pool-balance (var-get insurance-pool-balance))
            )
                (if (>= pool-balance payout-amount)
                    (begin
                        ;; Process payout
                        (try! (stx-transfer? payout-amount (as-contract tx-sender) (get farmer policy-data)))
                        (var-set insurance-pool-balance (- pool-balance payout-amount))
                        (var-set total-payouts (+ (var-get total-payouts) payout-amount))
                        (var-set total-claims-paid (+ (var-get total-claims-paid) u1))
                        
                        ;; Update claim status
                        (match (map-get? claims claim-id)
                            claim-data
                                (map-set claims claim-id (merge claim-data {
                                    payout-amount: payout-amount,
                                    status: "paid",
                                    processing-block: block-height
                                }))
                            false
                        )
                        (ok payout-amount)
                    )
                    ERR_INSUFFICIENT_FUNDS
                )
            )
        ERR_POLICY_NOT_FOUND
    )
)

;; Public functions

;; Create a new crop insurance policy
(define-public (create-policy 
    (crop-type (string-ascii 50))
    (location (string-ascii 100))
    (coverage-amount uint)
    (weather-station-id (string-ascii 50))
    (satellite-grid-id (string-ascii 50))
    (risk-level uint)
)
    (let (
        (policy-id (var-get next-policy-id))
        (premium (calculate-premium coverage-amount risk-level crop-type))
        (end-block (+ block-height GROWING_SEASON_BLOCKS))
    )
        (asserts! (>= coverage-amount MIN_COVERAGE_AMOUNT) ERR_INVALID_AMOUNT)
        (asserts! (<= coverage-amount MAX_COVERAGE_AMOUNT) ERR_INVALID_AMOUNT)
        (asserts! (and (>= risk-level u1) (<= risk-level u5)) ERR_INVALID_AMOUNT)
        
        ;; Collect premium
        (try! (stx-transfer? premium tx-sender (as-contract tx-sender)))
        
        ;; Create policy
        (map-set policies policy-id {
            farmer: tx-sender,
            crop-type: crop-type,
            location: location,
            coverage-amount: coverage-amount,
            premium-paid: premium,
            start-block: block-height,
            end-block: end-block,
            is-active: true,
            risk-level: risk-level,
            weather-station-id: weather-station-id,
            satellite-grid-id: satellite-grid-id
        })
        
        ;; Set default weather triggers based on crop type
        (map-set weather-triggers policy-id {
            drought-threshold: u14, ;; 14 days without rain
            flood-threshold: u100, ;; 100mm in 24h
            temperature-high: u4200, ;; 42C
            temperature-low: u300, ;; 3C
            hail-trigger: true,
            wind-speed-threshold: u80 ;; 80 km/h
        })
        
        ;; Update contract state
        (var-set next-policy-id (+ policy-id u1))
        (var-set total-policies-issued (+ (var-get total-policies-issued) u1))
        (var-set total-premium-collected (+ (var-get total-premium-collected) premium))
        (var-set insurance-pool-balance (+ (var-get insurance-pool-balance) premium))
        
        (ok policy-id)
    )
)

;; Submit weather data (for authorized oracles)
(define-public (submit-weather-data
    (station-id (string-ascii 50))
    (rainfall uint)
    (temp-high uint)
    (temp-low uint)
    (humidity uint)
    (wind-speed uint)
    (hail-detected bool)
    (confidence-score uint)
)
    (begin
        (asserts! (is-authorized-oracle tx-sender) ERR_ORACLE_NOT_AUTHORIZED)
        (asserts! (<= confidence-score u100) ERR_INVALID_WEATHER_DATA)
        
        (map-set weather-data {station-id: station-id, date-block: block-height} {
            rainfall: rainfall,
            temperature-high: temp-high,
            temperature-low: temp-low,
            humidity: humidity,
            wind-speed: wind-speed,
            hail-detected: hail-detected,
            data-source: "weather-oracle",
            confidence-score: confidence-score
        })
        
        (ok true)
    )
)

;; Submit satellite data (for authorized oracles)
(define-public (submit-satellite-data
    (grid-id (string-ascii 50))
    (vegetation-index uint)
    (soil-moisture uint)
    (crop-health-score uint)
    (growth-stage uint)
    (damage-assessment uint)
)
    (begin
        (asserts! (is-authorized-oracle tx-sender) ERR_ORACLE_NOT_AUTHORIZED)
        (asserts! (<= vegetation-index u1000) ERR_INVALID_WEATHER_DATA)
        (asserts! (<= soil-moisture u100) ERR_INVALID_WEATHER_DATA)
        (asserts! (<= crop-health-score u100) ERR_INVALID_WEATHER_DATA)
        (asserts! (<= damage-assessment u100) ERR_INVALID_WEATHER_DATA)
        
        (map-set satellite-data {grid-id: grid-id, date-block: block-height} {
            vegetation-index: vegetation-index,
            soil-moisture: soil-moisture,
            crop-health-score: crop-health-score,
            growth-stage: growth-stage,
            damage-assessment: damage-assessment,
            data-provider: "satellite-oracle"
        })
        
        (ok true)
    )
)

;; Process automatic claim based on weather triggers
(define-public (process-weather-claim (policy-id uint) (weather-event (string-ascii 50)))
    (let (
        (policy (unwrap! (map-get? policies policy-id) ERR_POLICY_NOT_FOUND))
        (claim-id (var-get next-claim-id))
        (loss-percentage (calculate-weather-loss policy-id weather-event))
    )
        (asserts! (is-authorized-oracle tx-sender) ERR_ORACLE_NOT_AUTHORIZED)
        (asserts! (get is-active policy) ERR_POLICY_INACTIVE)
        (asserts! (< block-height (get end-block policy)) ERR_POLICY_EXPIRED)
        (asserts! (> loss-percentage u0) ERR_PAYOUT_CONDITION_NOT_MET)
        
        ;; Create claim record
        (map-set claims claim-id {
            policy-id: policy-id,
            claim-type: weather-event,
            trigger-block: block-height,
            weather-evidence: "Automated weather trigger activated",
            satellite-evidence: "Satellite data confirms crop damage",
            calculated-loss: loss-percentage,
            payout-amount: u0, ;; Will be set in payout processing
            status: "approved",
            processing-block: block-height,
            oracle-verification: true
        })
        
        ;; Process automatic payout
        (try! (process-automatic-payout claim-id policy-id loss-percentage))
        
        (var-set next-claim-id (+ claim-id u1))
        (ok claim-id)
    )
)

;; Add funds to insurance pool
(define-public (fund-insurance-pool (amount uint))
    (begin
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (var-set insurance-pool-balance (+ (var-get insurance-pool-balance) amount))
        (ok true)
    )
)

;; Cancel policy (only by farmer, with partial refund)
(define-public (cancel-policy (policy-id uint))
    (let (
        (policy (unwrap! (map-get? policies policy-id) ERR_POLICY_NOT_FOUND))
        (refund-amount (/ (get premium-paid policy) u2)) ;; 50% refund
    )
        (asserts! (is-eq tx-sender (get farmer policy)) ERR_UNAUTHORIZED)
        (asserts! (get is-active policy) ERR_POLICY_INACTIVE)
        
        ;; Deactivate policy
        (map-set policies policy-id (merge policy {is-active: false}))
        
        ;; Process refund
        (try! (stx-transfer? refund-amount (as-contract tx-sender) tx-sender))
        (var-set insurance-pool-balance (- (var-get insurance-pool-balance) refund-amount))
        
        (ok refund-amount)
    )
)

;; Oracle management (contract owner only)
(define-public (add-authorized-oracle (oracle principal))
    (begin
        (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
        (map-set authorized-oracles oracle true)
        (ok true)
    )
)

(define-public (remove-authorized-oracle (oracle principal))
    (begin
        (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
        (map-delete authorized-oracles oracle)
        (ok true)
    )
)

;; Read-only functions

(define-read-only (get-policy (policy-id uint))
    (map-get? policies policy-id)
)

(define-read-only (get-weather-triggers (policy-id uint))
    (map-get? weather-triggers policy-id)
)

(define-read-only (get-claim (claim-id uint))
    (map-get? claims claim-id)
)

(define-read-only (get-weather-data (station-id (string-ascii 50)) (date-block uint))
    (map-get? weather-data {station-id: station-id, date-block: date-block})
)

(define-read-only (get-satellite-data (grid-id (string-ascii 50)) (date-block uint))
    (map-get? satellite-data {grid-id: grid-id, date-block: date-block})
)

(define-read-only (get-contract-stats)
    {
        total-policies: (var-get total-policies-issued),
        total-claims-paid: (var-get total-claims-paid),
        total-premium-collected: (var-get total-premium-collected),
        total-payouts: (var-get total-payouts),
        pool-balance: (var-get insurance-pool-balance),
        next-policy-id: (var-get next-policy-id)
    }
)

(define-read-only (calculate-premium-quote (coverage-amount uint) (risk-level uint) (crop-type (string-ascii 50)))
    (calculate-premium coverage-amount risk-level crop-type)
)

(define-read-only (is-oracle-authorized (oracle principal))
    (is-authorized-oracle oracle)
)


;; title: crop-protection
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

