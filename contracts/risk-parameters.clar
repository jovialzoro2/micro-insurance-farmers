;; Risk Parameters Smart Contract for Farmer Insurance
;; Manages risk assessment and premium calculation parameters

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u200))
(define-constant ERR-NOT-FOUND (err u201))
(define-constant ERR-INVALID-PARAMS (err u202))
(define-constant ERR-UNAUTHORIZED (err u203))
(define-constant ERR-ALREADY-EXISTS (err u204))
(define-constant MIN-RISK-SCORE u1)
(define-constant MAX-RISK-SCORE u100)
(define-constant MIN-PREMIUM-RATE u1) ;; 1%
(define-constant MAX-PREMIUM-RATE u50) ;; 50%
(define-constant DEFAULT-BASE-RATE u10) ;; 10%

;; Data Variables
(define-data-var global-base-rate uint DEFAULT-BASE-RATE)
(define-data-var risk-assessment-enabled bool true)
(define-data-var total-crop-types uint u0)
(define-data-var total-regions uint u0)
(define-data-var contract-version uint u1)

;; Data Maps

;; Crop risk parameters
(define-map crop-risk-factors
  { crop-type: (string-ascii 50) }
  {
    base-risk-score: uint,
    seasonal-multiplier: uint,
    drought-risk: uint,
    flood-risk: uint,
    pest-risk: uint,
    disease-risk: uint,
    market-volatility: uint,
    active: bool
  }
)

;; Regional risk factors
(define-map regional-risk-factors
  { region: (string-ascii 100) }
  {
    climate-risk: uint,
    natural-disaster-frequency: uint,
    infrastructure-quality: uint,
    market-access: uint,
    government-support: uint,
    historical-yield: uint,
    active: bool
  }
)

;; Premium rate calculations
(define-map premium-rates
  { crop-type: (string-ascii 50), region: (string-ascii 100) }
  {
    calculated-rate: uint,
    risk-score: uint,
    last-updated: uint,
    update-count: uint
  }
)

;; Weather risk patterns
(define-map weather-patterns
  { region: (string-ascii 100), season: (string-ascii 20) }
  {
    rainfall-risk: uint,
    temperature-risk: uint,
    storm-frequency: uint,
    drought-probability: uint,
    flood-probability: uint
  }
)

;; Historical claim data for risk assessment
(define-map historical-claims
  { crop-type: (string-ascii 50), region: (string-ascii 100), year: uint }
  {
    total-claims: uint,
    total-payouts: uint,
    claim-frequency: uint,
    average-loss: uint
  }
)

;; Public Functions

;; Add new crop risk parameters (owner only)
(define-public (add-crop-risk-factor 
    (crop-type (string-ascii 50))
    (base-risk-score uint)
    (seasonal-multiplier uint)
    (drought-risk uint)
    (flood-risk uint)
    (pest-risk uint)
    (disease-risk uint)
    (market-volatility uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (is-none (map-get? crop-risk-factors { crop-type: crop-type })) ERR-ALREADY-EXISTS)
    (asserts! (and (>= base-risk-score MIN-RISK-SCORE) (<= base-risk-score MAX-RISK-SCORE)) ERR-INVALID-PARAMS)
    (asserts! (> (len crop-type) u0) ERR-INVALID-PARAMS)
    
    (map-set crop-risk-factors
      { crop-type: crop-type }
      {
        base-risk-score: base-risk-score,
        seasonal-multiplier: seasonal-multiplier,
        drought-risk: drought-risk,
        flood-risk: flood-risk,
        pest-risk: pest-risk,
        disease-risk: disease-risk,
        market-volatility: market-volatility,
        active: true
      }
    )
    
    (var-set total-crop-types (+ (var-get total-crop-types) u1))
    (ok true)
  )
)

;; Add regional risk parameters (owner only)
(define-public (add-regional-risk-factor
    (region (string-ascii 100))
    (climate-risk uint)
    (natural-disaster-frequency uint)
    (infrastructure-quality uint)
    (market-access uint)
    (government-support uint)
    (historical-yield uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (is-none (map-get? regional-risk-factors { region: region })) ERR-ALREADY-EXISTS)
    (asserts! (> (len region) u0) ERR-INVALID-PARAMS)
    
    (map-set regional-risk-factors
      { region: region }
      {
        climate-risk: climate-risk,
        natural-disaster-frequency: natural-disaster-frequency,
        infrastructure-quality: infrastructure-quality,
        market-access: market-access,
        government-support: government-support,
        historical-yield: historical-yield,
        active: true
      }
    )
    
    (var-set total-regions (+ (var-get total-regions) u1))
    (ok true)
  )
)

;; Update crop risk parameters (owner only)
(define-public (update-crop-risk-factor
    (crop-type (string-ascii 50))
    (base-risk-score uint)
    (seasonal-multiplier uint)
    (drought-risk uint)
    (flood-risk uint)
    (pest-risk uint)
    (disease-risk uint)
    (market-volatility uint))
  (let
    (
      (existing-factor (unwrap! (map-get? crop-risk-factors { crop-type: crop-type }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (and (>= base-risk-score MIN-RISK-SCORE) (<= base-risk-score MAX-RISK-SCORE)) ERR-INVALID-PARAMS)
    
    (map-set crop-risk-factors
      { crop-type: crop-type }
      {
        base-risk-score: base-risk-score,
        seasonal-multiplier: seasonal-multiplier,
        drought-risk: drought-risk,
        flood-risk: flood-risk,
        pest-risk: pest-risk,
        disease-risk: disease-risk,
        market-volatility: market-volatility,
        active: (get active existing-factor)
      }
    )
    
    (ok true)
  )
)

;; Calculate premium rate for crop and region combination
(define-public (calculate-premium-rate (crop-type (string-ascii 50)) (region (string-ascii 100)))
  (let
    (
      (crop-factors (unwrap! (map-get? crop-risk-factors { crop-type: crop-type }) ERR-NOT-FOUND))
      (regional-factors (unwrap! (map-get? regional-risk-factors { region: region }) ERR-NOT-FOUND))
      (base-rate (var-get global-base-rate))
      (risk-score (calculate-combined-risk-score crop-factors regional-factors))
      (calculated-rate (+ base-rate (/ (* risk-score u2) u10))) ;; Risk adjustment
    )
    (asserts! (get active crop-factors) ERR-INVALID-PARAMS)
    (asserts! (get active regional-factors) ERR-INVALID-PARAMS)
    
    ;; Store calculated rate
    (map-set premium-rates
      { crop-type: crop-type, region: region }
      {
        calculated-rate: calculated-rate,
        risk-score: risk-score,
        last-updated: stacks-block-height,
        update-count: u1
      }
    )
    
    (ok calculated-rate)
  )
)

;; Add weather pattern data (owner only)
(define-public (add-weather-pattern
    (region (string-ascii 100))
    (season (string-ascii 20))
    (rainfall-risk uint)
    (temperature-risk uint)
    (storm-frequency uint)
    (drought-probability uint)
    (flood-probability uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (> (len region) u0) ERR-INVALID-PARAMS)
    (asserts! (> (len season) u0) ERR-INVALID-PARAMS)
    
    (map-set weather-patterns
      { region: region, season: season }
      {
        rainfall-risk: rainfall-risk,
        temperature-risk: temperature-risk,
        storm-frequency: storm-frequency,
        drought-probability: drought-probability,
        flood-probability: flood-probability
      }
    )
    
    (ok true)
  )
)

;; Record historical claim data (owner only)
(define-public (record-historical-claims
    (crop-type (string-ascii 50))
    (region (string-ascii 100))
    (year uint)
    (total-claims uint)
    (total-payouts uint)
    (claim-frequency uint)
    (average-loss uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    
    (map-set historical-claims
      { crop-type: crop-type, region: region, year: year }
      {
        total-claims: total-claims,
        total-payouts: total-payouts,
        claim-frequency: claim-frequency,
        average-loss: average-loss
      }
    )
    
    (ok true)
  )
)

;; Update global base rate (owner only)
(define-public (update-global-base-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (and (>= new-rate MIN-PREMIUM-RATE) (<= new-rate MAX-PREMIUM-RATE)) ERR-INVALID-PARAMS)
    
    (var-set global-base-rate new-rate)
    (ok true)
  )
)

;; Toggle risk assessment (owner only)
(define-public (toggle-risk-assessment (enabled bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (var-set risk-assessment-enabled enabled)
    (ok true)
  )
)

;; Read-only Functions

;; Get crop risk factors
(define-read-only (get-crop-risk-factors (crop-type (string-ascii 50)))
  (map-get? crop-risk-factors { crop-type: crop-type })
)

;; Get regional risk factors
(define-read-only (get-regional-risk-factors (region (string-ascii 100)))
  (map-get? regional-risk-factors { region: region })
)

;; Get calculated premium rate
(define-read-only (get-premium-rate (crop-type (string-ascii 50)) (region (string-ascii 100)))
  (map-get? premium-rates { crop-type: crop-type, region: region })
)

;; Get weather pattern data
(define-read-only (get-weather-pattern (region (string-ascii 100)) (season (string-ascii 20)))
  (map-get? weather-patterns { region: region, season: season })
)

;; Get historical claims data
(define-read-only (get-historical-claims (crop-type (string-ascii 50)) (region (string-ascii 100)) (year uint))
  (map-get? historical-claims { crop-type: crop-type, region: region, year: year })
)

;; Get global parameters
(define-read-only (get-global-parameters)
  {
    global-base-rate: (var-get global-base-rate),
    risk-assessment-enabled: (var-get risk-assessment-enabled),
    total-crop-types: (var-get total-crop-types),
    total-regions: (var-get total-regions),
    contract-version: (var-get contract-version)
  }
)

;; Get risk assessment for specific combination
(define-read-only (assess-risk (crop-type (string-ascii 50)) (region (string-ascii 100)))
  (let
    (
      (crop-factors (map-get? crop-risk-factors { crop-type: crop-type }))
      (regional-factors (map-get? regional-risk-factors { region: region }))
    )
(match crop-factors
      crop-data (match regional-factors
        region-data (some {
          crop-risk-score: (get base-risk-score crop-data),
          regional-risk-score: (get climate-risk region-data),
          combined-score: (calculate-combined-risk-score crop-data region-data),
          recommended-rate: (+ (var-get global-base-rate) 
            (/ (* (calculate-combined-risk-score crop-data region-data) u2) u10))
        })
        none
      )
      none
    )
  )
)

;; Private Functions

;; Calculate combined risk score from crop and regional factors
(define-private (calculate-combined-risk-score (crop-factors (tuple (base-risk-score uint) (seasonal-multiplier uint) (drought-risk uint) (flood-risk uint) (pest-risk uint) (disease-risk uint) (market-volatility uint) (active bool))) (regional-factors (tuple (climate-risk uint) (natural-disaster-frequency uint) (infrastructure-quality uint) (market-access uint) (government-support uint) (historical-yield uint) (active bool))))
  (let
    (
      (crop-score (get base-risk-score crop-factors))
      (climate-score (get climate-risk regional-factors))
      (disaster-score (get natural-disaster-frequency regional-factors))
      (infrastructure-score (get infrastructure-quality regional-factors))
      (combined-raw (+ crop-score climate-score disaster-score))
      (infrastructure-adjustment (/ combined-raw (if (> infrastructure-score u0) infrastructure-score u1)))
    )
    (if (< infrastructure-adjustment MIN-RISK-SCORE) MIN-RISK-SCORE
      (if (> infrastructure-adjustment MAX-RISK-SCORE) MAX-RISK-SCORE infrastructure-adjustment))
  )
)

;; Validate risk score range
(define-private (is-valid-risk-score (score uint))
  (and (>= score MIN-RISK-SCORE) (<= score MAX-RISK-SCORE))
)

