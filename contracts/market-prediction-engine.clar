
;; Constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-INVALID-DATA (err u101))
(define-constant ERR-NOT-FOUND (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))
(define-constant FORECAST-BULLISH u1)
(define-constant FORECAST-NEUTRAL u0)
(define-constant FORECAST-BEARISH u255)

;; Data Variables
(define-data-var analyst-counter uint u0)
(define-data-var market-counter uint u0)
(define-data-var forecast-counter uint u0)
(define-data-var scenario-counter uint u0)
(define-data-var admin principal tx-sender)

;; Data Maps
(define-map MarketAnalysts
  {analyst-id: uint}
  {
    analyst-address: principal,
    analyst-name: (string-ascii 128),
    accuracy-score: uint,
    forecasts-made: uint,
    registered-at: uint
  }
)

(define-map MarketData
  {market-id: uint}
  {
    market-name: (string-ascii 128),
    region: (string-ascii 64),
    property-type: (string-ascii 64),
    current-price-index: uint,
    trend: uint,
    last-updated: uint
  }
)

(define-map EconomicIndicators
  {indicator-id: uint}
  {
    indicator-name: (string-ascii 128),
    indicator-value: uint,
    impact-on-market: uint,
    recorded-at: uint
  }
)

(define-map MarketForecasts
  {forecast-id: uint}
  {
    analyst-id: uint,
    market-id: uint,
    forecast-direction: uint,
    confidence-level: uint,
    price-target: uint,
    forecast-horizon: uint,
    created-at: uint
  }
)

(define-map ScenarioPlans
  {scenario-id: uint}
  {
    market-id: uint,
    scenario-name: (string-ascii 128),
    base-case-price: uint,
    bull-case-price: uint,
    bear-case-price: uint,
    probability: uint,
    description: (string-ascii 256)
  }
)

(define-map InvestmentGuidance
  {guidance-id: uint}
  {
    analyst-id: uint,
    recommendation: (string-ascii 256),
    target-return: uint,
    risk-level: uint,
    investment-horizon: uint,
    issued-at: uint
  }
)

;; Public Functions

(define-public (register-analyst (analyst-name (string-ascii 128)))
  (let
    (
      (analyst-id (var-get analyst-counter))
    )
    (asserts! (is-none (map-get? MarketAnalysts {analyst-id: analyst-id})) ERR-ALREADY-EXISTS)
    (map-set MarketAnalysts
      {analyst-id: analyst-id}
      {
        analyst-address: tx-sender,
        analyst-name: analyst-name,
        accuracy-score: u50,
        forecasts-made: u0,
        registered-at: u0
      }
    )
    (var-set analyst-counter (+ analyst-id u1))
    (ok analyst-id)
  )
)

(define-public (initialize-market (market-name (string-ascii 128)) (region (string-ascii 64)) (prop-type (string-ascii 64)) (base-price uint))
  (let
    (
      (market-id (var-get market-counter))
    )
    (asserts! (is-none (map-get? MarketData {market-id: market-id})) ERR-ALREADY-EXISTS)
    (map-set MarketData
      {market-id: market-id}
      {
        market-name: market-name,
        region: region,
        property-type: prop-type,
        current-price-index: base-price,
        trend: FORECAST-NEUTRAL,
        last-updated: u0
      }
    )
    (var-set market-counter (+ market-id u1))
    (ok market-id)
  )
)

(define-public (record-economic-indicator (indicator-name (string-ascii 128)) (indicator-value uint) (market-impact uint))
  (let
    (
      (indicator-id (var-get forecast-counter))
    )
    (asserts! (and (>= indicator-value u0) (<= indicator-value u1000)) ERR-INVALID-DATA)
    (map-set EconomicIndicators
      {indicator-id: indicator-id}
      {
        indicator-name: indicator-name,
        indicator-value: indicator-value,
        impact-on-market: market-impact,
        recorded-at: u0
      }
    )
    (var-set forecast-counter (+ indicator-id u1))
    (ok indicator-id)
  )
)

(define-public (submit-market-forecast (analyst-id uint) (market-id uint) (direction uint) (confidence uint) (price-target uint) (horizon uint))
  (let
    (
      (forecast-id (var-get forecast-counter))
      (analyst (map-get? MarketAnalysts {analyst-id: analyst-id}))
      (market (map-get? MarketData {market-id: market-id}))
    )
    (asserts! (is-some analyst) ERR-NOT-FOUND)
    (asserts! (is-some market) ERR-NOT-FOUND)
    (asserts! (and (>= confidence u0) (<= confidence u100)) ERR-INVALID-DATA)
    (map-set MarketForecasts
      {forecast-id: forecast-id}
      {
        analyst-id: analyst-id,
        market-id: market-id,
        forecast-direction: direction,
        confidence-level: confidence,
        price-target: price-target,
        forecast-horizon: horizon,
        created-at: u0
      }
    )
    (var-set forecast-counter (+ forecast-id u1))
    (ok forecast-id)
  )
)

(define-public (create-scenario-plan (market-id uint) (scenario-name (string-ascii 128)) (base-price uint) (bull-price uint) (bear-price uint) (prob uint) (desc (string-ascii 256)))
  (let
    (
      (scenario-id (var-get scenario-counter))
      (market (map-get? MarketData {market-id: market-id}))
    )
    (asserts! (is-some market) ERR-NOT-FOUND)
    (asserts! (and (> bull-price base-price) (< bear-price base-price)) ERR-INVALID-DATA)
    (map-set ScenarioPlans
      {scenario-id: scenario-id}
      {
        market-id: market-id,
        scenario-name: scenario-name,
        base-case-price: base-price,
        bull-case-price: bull-price,
        bear-case-price: bear-price,
        probability: prob,
        description: desc
      }
    )
    (var-set scenario-counter (+ scenario-id u1))
    (ok scenario-id)
  )
)

(define-public (provide-investment-guidance (analyst-id uint) (recommendation (string-ascii 256)) (target-return uint) (risk uint) (horizon uint))
  (let
    (
      (guidance-id (var-get forecast-counter))
      (analyst (map-get? MarketAnalysts {analyst-id: analyst-id}))
    )
    (asserts! (is-some analyst) ERR-NOT-FOUND)
    (map-set InvestmentGuidance
      {guidance-id: guidance-id}
      {
        analyst-id: analyst-id,
        recommendation: recommendation,
        target-return: target-return,
        risk-level: risk,
        investment-horizon: horizon,
        issued-at: u0
      }
    )
    (var-set forecast-counter (+ guidance-id u1))
    (ok guidance-id)
  )
)

;; Read-Only Functions

(define-read-only (get-analyst (analyst-id uint))
  (map-get? MarketAnalysts {analyst-id: analyst-id})
)

(define-read-only (get-market-data (market-id uint))
  (map-get? MarketData {market-id: market-id})
)

(define-read-only (get-economic-indicator (indicator-id uint))
  (map-get? EconomicIndicators {indicator-id: indicator-id})
)

(define-read-only (get-market-forecast (forecast-id uint))
  (map-get? MarketForecasts {forecast-id: forecast-id})
)

(define-read-only (get-scenario-plan (scenario-id uint))
  (map-get? ScenarioPlans {scenario-id: scenario-id})
)

(define-read-only (get-investment-guidance (guidance-id uint))
  (map-get? InvestmentGuidance {guidance-id: guidance-id})
)

(define-read-only (get-total-analysts)
  (var-get analyst-counter)
)

(define-read-only (get-total-markets)
  (var-get market-counter)
)

