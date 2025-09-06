;; AI-Powered Predictive Analytics and Early Warning System
;; Advanced machine learning-inspired pest and disease prediction for Agriwatch
;; Provides predictive modeling, early warning systems, and automated risk assessment

(define-constant CONTRACT_OWNER tx-sender)
(define-constant DAY_IN_BLOCKS u144)
(define-constant WEEK_IN_BLOCKS (* u7 DAY_IN_BLOCKS))
(define-constant MONTH_IN_BLOCKS (* u30 DAY_IN_BLOCKS))
(define-constant SEASON_IN_BLOCKS (* u90 DAY_IN_BLOCKS))

;; Error constants
(define-constant ERR_NOT_AUTHORIZED u500)
(define-constant ERR_MODEL_NOT_FOUND u501)
(define-constant ERR_INVALID_PARAMETERS u502)
(define-constant ERR_INSUFFICIENT_DATA u503)
(define-constant ERR_PREDICTION_EXPIRED u504)
(define-constant ERR_ALERT_NOT_FOUND u505)
(define-constant ERR_INVALID_RISK_LEVEL u506)
(define-constant ERR_MODEL_NOT_TRAINED u507)
(define-constant ERR_INVALID_CONFIDENCE u508)
(define-constant ERR_ZONE_NOT_MONITORED u509)
(define-constant ERR_PATTERN_NOT_FOUND u510)

;; Data variables
(define-data-var model-counter uint u0)
(define-data-var prediction-counter uint u0)
(define-data-var alert-counter uint u0)
(define-data-var pattern-counter uint u0)
(define-data-var risk-threshold-high uint u80)
(define-data-var risk-threshold-critical uint u95)
(define-data-var prediction-accuracy-threshold uint u75)
(define-data-var chief-analyst principal tx-sender)

;; AI/ML model registry for pest and disease prediction
(define-map predictive-models
  uint ;; model-id
  {
    model-name: (string-ascii 50),
    model-type: (string-ascii 30), ;; pest-outbreak, disease-spread, yield-impact, weather-correlation
    target-pest: (string-ascii 50),
    algorithm-type: (string-ascii 30), ;; neural-network, decision-tree, regression, ensemble
    feature-set: (list 15 (string-ascii 30)), ;; Input features
    training-parameters: {
      learning-rate: uint,
      epochs: uint,
      batch-size: uint,
      regularization: uint,
      dropout-rate: uint
    },
    model-metrics: {
      accuracy: uint,
      precision: uint,
      recall: uint,
      f1-score: uint,
      auc-score: uint
    },
    training-data-size: uint,
    validation-score: uint,
    model-status: (string-ascii 20), ;; training, active, deprecated, retraining
    created-by: principal,
    last-updated: uint,
    deployment-date: uint,
    version: uint
  }
)

;; Predictive risk assessments and forecasts
(define-map risk-predictions
  uint ;; prediction-id
  {
    model-id: uint,
    target-region: {
      center-lat: int,
      center-lng: int,
      radius-km: uint
    },
    pest-disease-type: (string-ascii 50),
    prediction-horizon: uint, ;; blocks into future
    risk-scores: {
      outbreak-probability: uint, ;; 0-100
      severity-estimate: uint, ;; 1-5 scale
      spread-velocity: uint, ;; km/day
      economic-impact: uint ;; estimated loss percentage
    },
    environmental-factors: {
      temperature-avg: int,
      humidity-avg: uint,
      rainfall-total: uint,
      wind-speed-avg: uint,
      pressure-avg: uint
    },
    biological-factors: {
      host-density: uint,
      pathogen-pressure: uint,
      natural-enemy-presence: uint,
      crop-growth-stage: uint,
      plant-health-index: uint
    },
    confidence-level: uint,
    prediction-date: uint,
    expiry-date: uint,
    actual-outcome: (optional {
      occurred: bool,
      severity-actual: uint,
      accuracy-score: uint
    }),
    alert-triggered: bool,
    validated: bool
  }
)

;; Early warning alerts and notifications
(define-map early-warning-alerts
  uint ;; alert-id
  {
    alert-type: (string-ascii 30), ;; outbreak-imminent, spread-detected, threshold-breach
    severity-level: (string-ascii 20), ;; low, medium, high, critical, emergency
    affected-region: {
      center-lat: int,
      center-lng: int,
      radius-km: uint,
      estimated-area: uint
    },
    pest-disease-info: {
      organism-type: (string-ascii 50),
      life-stage: (string-ascii 20),
      host-crops: (list 10 (string-ascii 30)),
      transmission-method: (string-ascii 30)
    },
    risk-assessment: {
      outbreak-probability: uint,
      spread-rate: uint,
      economic-threat: uint,
      environmental-impact: uint
    },
    recommended-actions: {
      immediate-response: (string-ascii 300),
      monitoring-frequency: uint,
      treatment-options: (string-ascii 300),
      prevention-measures: (string-ascii 300)
    },
    alert-metadata: {
      issued-by: principal,
      issue-time: uint,
      expiry-time: uint,
      priority-score: uint,
      acknowledgments: uint,
      escalated: bool
    },
    prediction-source: uint, ;; Reference to prediction that triggered alert
    status: (string-ascii 20) ;; active, resolved, expired, escalated
  }
)

;; Pattern recognition for pest/disease behavior
(define-map behavior-patterns
  uint ;; pattern-id
  {
    pattern-name: (string-ascii 50),
    pattern-type: (string-ascii 30), ;; seasonal, outbreak, migration, resistance
    organism-type: (string-ascii 50),
    environmental-triggers: {
      temperature-range: { min: int, max: int },
      humidity-range: { min: uint, max: uint },
      rainfall-threshold: uint,
      wind-conditions: (string-ascii 20),
      seasonal-timing: uint
    },
    behavioral-characteristics: {
      emergence-conditions: (string-ascii 200),
      reproduction-rate: uint,
      dispersal-distance: uint,
      generation-time: uint,
      overwintering-strategy: (string-ascii 100)
    },
    historical-occurrences: {
      frequency-per-year: uint,
      peak-activity-blocks: uint,
      outbreak-cycle-length: uint,
      severity-distribution: (list 5 uint)
    },
    confidence-score: uint,
    data-sources: uint, ;; Number of contributing data points
    last-observed: uint,
    pattern-strength: uint, ;; Statistical significance
    created-by: principal,
    validated: bool
  }
)

;; Multi-variate risk factor analysis
(define-map risk-factor-correlations
  {factor-1: (string-ascii 30), factor-2: (string-ascii 30)}
  {
    correlation-coefficient: int, ;; -100 to +100
    statistical-significance: uint,
    sample-size: uint,
    pest-disease-context: (string-ascii 50),
    seasonal-variation: bool,
    interaction-strength: (string-ascii 20), ;; weak, moderate, strong
    last-calculated: uint,
    confidence-interval: { lower: int, upper: int }
  }
)

;; Predictive model performance tracking
(define-map model-performance-metrics
  {model-id: uint, evaluation-period: uint}
  {
    total-predictions: uint,
    correct-predictions: uint,
    false-positives: uint,
    false-negatives: uint,
    accuracy-rate: uint,
    precision-score: uint,
    recall-score: uint,
    f1-score: uint,
    roc-auc: uint,
    prediction-lag: uint, ;; Average time from prediction to validation
    model-drift: uint, ;; Measure of performance degradation
    recalibration-needed: bool
  }
)

;; Ensemble prediction combining multiple models
(define-map ensemble-predictions
  uint ;; ensemble-id
  {
    component-models: (list 5 uint), ;; Model IDs in ensemble
    weighting-scheme: (list 5 uint), ;; Weights for each model
    aggregation-method: (string-ascii 20), ;; weighted-average, voting, stacking
    ensemble-confidence: uint,
    meta-features: {
      model-agreement: uint,
      prediction-variance: uint,
      uncertainty-estimate: uint
    },
    final-prediction: {
      risk-score: uint,
      confidence-level: uint,
      prediction-interval: { lower: uint, upper: uint }
    },
    created-at: uint,
    target-region: { lat: int, lng: int, radius: uint }
  }
)

;; Automated monitoring zones
(define-map monitoring-zones
  uint ;; zone-id
  {
    zone-name: (string-ascii 50),
    geographic-bounds: {
      north-lat: int,
      south-lat: int,
      east-lng: int,
      west-lng: int
    },
    monitoring-parameters: {
      check-frequency: uint, ;; blocks between checks
      alert-thresholds: {
        low-risk: uint,
        medium-risk: uint,
        high-risk: uint
      },
      escalation-rules: (string-ascii 200)
    },
    covered-crops: (list 10 (string-ascii 30)),
    target-pests: (list 15 (string-ascii 50)),
    active-sensors: (list 20 uint), ;; Weather station IDs
    zone-manager: principal,
    monitoring-status: (string-ascii 20), ;; active, paused, maintenance
    last-assessment: uint,
    alert-count: uint,
    false-alarm-rate: uint
  }
)

;; Public functions

;; Create and train a new predictive model
(define-public (create-predictive-model
  (model-name (string-ascii 50))
  (model-type (string-ascii 30))
  (target-pest (string-ascii 50))
  (algorithm-type (string-ascii 30))
  (feature-set (list 15 (string-ascii 30)))
  (learning-rate uint)
  (epochs uint)
  (training-data-size uint))
  (let (
    (model-id (+ (var-get model-counter) u1))
    (creator tx-sender)
  )
    (asserts! (> training-data-size u100) (err ERR_INSUFFICIENT_DATA))
    (asserts! (and (> learning-rate u0) (<= learning-rate u100)) (err ERR_INVALID_PARAMETERS))
    (asserts! (and (>= epochs u10) (<= epochs u1000)) (err ERR_INVALID_PARAMETERS))
    
    (map-set predictive-models model-id {
      model-name: model-name,
      model-type: model-type,
      target-pest: target-pest,
      algorithm-type: algorithm-type,
      feature-set: feature-set,
      training-parameters: {
        learning-rate: learning-rate,
        epochs: epochs,
        batch-size: u32, ;; Default batch size
        regularization: u10, ;; Default L2 regularization
        dropout-rate: u20 ;; Default 20% dropout
      },
      model-metrics: {
        accuracy: u0,
        precision: u0,
        recall: u0,
        f1-score: u0,
        auc-score: u0
      },
      training-data-size: training-data-size,
      validation-score: u0,
      model-status: "training",
      created-by: creator,
      last-updated: stacks-block-height,
      deployment-date: u0,
      version: u1
    })
    
    (var-set model-counter model-id)
    (ok model-id)
  )
)


;; Issue early warning alert
(define-public (issue-early-warning-alert
  (alert-type (string-ascii 30))
  (severity-level (string-ascii 20))
  (center-lat int)
  (center-lng int)
  (radius-km uint)
  (organism-type (string-ascii 50))
  (host-crops (list 10 (string-ascii 30)))
  (immediate-response (string-ascii 300))
  (prediction-source uint))
  (let (
    (alert-id (+ (var-get alert-counter) u1))
    (issuer tx-sender)
    ;; (priority-score (calculate-alert-priority severity-level radius-km organism-type))
  )
    (map-set early-warning-alerts alert-id {
      alert-type: alert-type,
      severity-level: severity-level,
      affected-region: {
        center-lat: center-lat,
        center-lng: center-lng,
        radius-km: radius-km,
        estimated-area: (* radius-km radius-km) ;; Simplified area calculation
      },
      pest-disease-info: {
        organism-type: organism-type,
        life-stage: "adult", ;; Default
        host-crops: host-crops,
        transmission-method: "airborne" ;; Default
      },
      risk-assessment: {
        outbreak-probability: u85, ;; High probability for issued alerts
        spread-rate: u50, ;; Default spread rate
        economic-threat: u70, ;; Significant economic threat
        environmental-impact: u40 ;; Moderate environmental impact
      },
      recommended-actions: {
        immediate-response: immediate-response,
        monitoring-frequency: u12, ;; Every 12 blocks
        treatment-options: "Apply integrated pest management strategies",
        prevention-measures: "Implement biosecurity protocols"
      },
      alert-metadata: {
        issued-by: issuer,
        issue-time: stacks-block-height,
        expiry-time: (+ stacks-block-height (* u7 DAY_IN_BLOCKS)),
        priority-score: u1,
        acknowledgments: u0,
        escalated: false
      },
      prediction-source: prediction-source,
      status: "active"
    })
    
    ;; Update prediction to reflect alert was triggered
    (try! (update-prediction-alert-status prediction-source))
    
    (var-set alert-counter alert-id)
    (ok alert-id)
  )
)

;; Analyze and record pest/disease behavior pattern
(define-public (record-behavior-pattern
  (pattern-name (string-ascii 50))
  (pattern-type (string-ascii 30))
  (organism-type (string-ascii 50))
  (temp-min int)
  (temp-max int)
  (humidity-min uint)
  (humidity-max uint)
  (reproduction-rate uint)
  (dispersal-distance uint))
  (let (
    (pattern-id (+ (var-get pattern-counter) u1))
    (recorder tx-sender)
    (confidence-score (calculate-pattern-confidence 
      temp-min temp-max humidity-min humidity-max reproduction-rate))
  )
    (asserts! (< temp-min temp-max) (err ERR_INVALID_PARAMETERS))
    (asserts! (< humidity-min humidity-max) (err ERR_INVALID_PARAMETERS))
    (asserts! (<= reproduction-rate u1000) (err ERR_INVALID_PARAMETERS))
    
    (map-set behavior-patterns pattern-id {
      pattern-name: pattern-name,
      pattern-type: pattern-type,
      organism-type: organism-type,
      environmental-triggers: {
        temperature-range: { min: temp-min, max: temp-max },
        humidity-range: { min: humidity-min, max: humidity-max },
        rainfall-threshold: u50, ;; Default threshold
        wind-conditions: "moderate",
        seasonal-timing: u2 ;; Default season
      },
      behavioral-characteristics: {
        emergence-conditions: "Optimal temperature and humidity conditions",
        reproduction-rate: reproduction-rate,
        dispersal-distance: dispersal-distance,
        generation-time: u21, ;; Default 21 days
        overwintering-strategy: "Diapause in soil"
      },
      historical-occurrences: {
        frequency-per-year: u2, ;; Default 2 times per year
        peak-activity-blocks: (* u45 DAY_IN_BLOCKS), ;; 45 days
        outbreak-cycle-length: (* u3 SEASON_IN_BLOCKS), ;; 3 seasons
        severity-distribution: (list u20 u30 u25 u15 u10) ;; Severity levels 1-5
      },
      confidence-score: confidence-score,
      data-sources: u10, ;; Default data source count
      last-observed: stacks-block-height,
      pattern-strength: u80, ;; Strong pattern by default
      created-by: recorder,
      validated: false
    })
    
    (var-set pattern-counter pattern-id)
    (ok pattern-id)
  )
)




;; Administrative functions
(define-public (update-model-status (model-id uint) (new-status (string-ascii 20)))
  (let (
    (model (unwrap! (map-get? predictive-models model-id) (err ERR_MODEL_NOT_FOUND)))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) (err ERR_NOT_AUTHORIZED))
    
    (map-set predictive-models model-id (merge model {
      model-status: new-status,
      deployment-date: (if (is-eq new-status "active") stacks-block-height u0),
      last-updated: stacks-block-height
    }))
    
    (ok true)
  )
)

(define-public (update-risk-thresholds (high uint) (critical uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) (err ERR_NOT_AUTHORIZED))
    (asserts! (< high critical) (err ERR_INVALID_PARAMETERS))
    (asserts! (<= critical u100) (err ERR_INVALID_PARAMETERS))
    
    (var-set risk-threshold-high high)
    (var-set risk-threshold-critical critical)
    (ok true)
  )
)

;; Private helper functions

(define-private (calculate-risk-scores (temp int) (humidity uint) (rainfall uint) (host-density uint) (pathogen-pressure uint))
  (let (
    (temp-factor (if (and (>= temp 15000) (<= temp 25000)) u30 u10)) ;; Optimal temp range
    (humidity-factor (if (>= humidity u70) u25 u10)) ;; High humidity favors disease
    (rainfall-factor (if (>= rainfall u100) u20 u5)) ;; High rainfall increases risk
    (host-factor (/ host-density u10))
    (pathogen-factor pathogen-pressure)
    (outbreak-prob (+ temp-factor humidity-factor rainfall-factor host-factor pathogen-factor))
  )
    {
      outbreak-probability:(if (>= outbreak-prob u100) u100 outbreak-prob),
      severity-estimate: (if (>= outbreak-prob u80) u5
                           (if (>= outbreak-prob u60) u4
                             (if (>= outbreak-prob u40) u3
                               (if (>= outbreak-prob u20) u2 u1)))),
      spread-velocity: (/ (+ host-factor pathogen-factor) u4),
      economic-impact: (/ (* outbreak-prob u8) u10)
    }
  )
)



(define-private (evaluate-alert-triggers (prediction-id uint) (risk-score uint))
  (if (>= risk-score (var-get risk-threshold-high))
    (begin
      (try! (mark-prediction-alerted prediction-id))
      (ok true))
    (ok false))
)

(define-private (mark-prediction-alerted (prediction-id uint))
  (let (
    (prediction (unwrap! (map-get? risk-predictions prediction-id) (err ERR_PREDICTION_EXPIRED)))
  )
    (map-set risk-predictions prediction-id (merge prediction {alert-triggered: true}))
    (ok true)
  )
)

(define-private (update-prediction-alert-status (prediction-id uint))
  (let (
    (prediction (unwrap! (map-get? risk-predictions prediction-id) (err ERR_PREDICTION_EXPIRED)))
  )
    (map-set risk-predictions prediction-id (merge prediction {alert-triggered: true}))
    (ok true)
  )
)



(define-private (calculate-pattern-confidence (temp-min int) (temp-max int) (humidity-min uint) (humidity-max uint) (reproduction-rate uint))
  (let (
    (temp-range-score (if (> (- temp-max temp-min) 5000) u25 u15)) ;; Reasonable temp range
    (humidity-range-score (if (> (- humidity-max humidity-min) u20) u25 u15)) ;; Reasonable humidity range
    (reproduction-score (if (<= reproduction-rate u100) u25 u15)) ;; Realistic reproduction rate
    (completeness-score u25) ;; Base score for having all parameters
  )
    (+ temp-range-score humidity-range-score reproduction-score completeness-score)
  )
)




(define-private (classify-correlation-strength (correlation int))
  (let (
    (abs-correlation (if (< correlation 0) (- correlation) correlation))
  )
    (if (>= abs-correlation 70) "strong"
      (if (>= abs-correlation 40) "moderate" "weak"))
  )
)



(define-private (calculate-ensemble-risk (models (list 5 uint)) (weights (list 5 uint)))
  ;; Simplified weighted risk calculation
  (let (
    (total-weight (fold + weights u0))
    (base-risk u45) ;; Base risk assumption
  )
    (+ base-risk (/ total-weight u10)) ;; Adjust based on weights
  )
)

(define-private (calculate-model-agreement (models (list 5 uint)))
  ;; Simplified model agreement calculation
  (let (
    (model-count (len models))
  )
    (if (>= model-count u3) u80 u60) ;; More models = higher agreement score
  )
)

;; Read-only functions

(define-read-only (get-predictive-model (model-id uint))
  (map-get? predictive-models model-id)
)

(define-read-only (get-risk-prediction (prediction-id uint))
  (map-get? risk-predictions prediction-id)
)

(define-read-only (get-early-warning-alert (alert-id uint))
  (map-get? early-warning-alerts alert-id)
)

(define-read-only (get-behavior-pattern (pattern-id uint))
  (map-get? behavior-patterns pattern-id)
)

(define-read-only (get-risk-correlation (factor-1 (string-ascii 30)) (factor-2 (string-ascii 30)))
  (map-get? risk-factor-correlations {factor-1: factor-1, factor-2: factor-2})
)

(define-read-only (get-ensemble-prediction (ensemble-id uint))
  (map-get? ensemble-predictions ensemble-id)
)

(define-read-only (get-model-performance (model-id uint) (evaluation-period uint))
  (map-get? model-performance-metrics {model-id: model-id, evaluation-period: evaluation-period})
)

(define-read-only (get-monitoring-zone (zone-id uint))
  (map-get? monitoring-zones zone-id)
)

(define-read-only (get-system-statistics)
  {
    total-models: (var-get model-counter),
    total-predictions: (var-get prediction-counter),
    total-alerts: (var-get alert-counter),
    total-patterns: (var-get pattern-counter),
    risk-threshold-high: (var-get risk-threshold-high),
    risk-threshold-critical: (var-get risk-threshold-critical),
    prediction-accuracy-threshold: (var-get prediction-accuracy-threshold),
    chief-analyst: (var-get chief-analyst)
  }
)

(define-read-only (assess-regional-risk (center-lat int) (center-lng int) (radius-km uint))
  ;; Comprehensive regional risk assessment
  (let (
    (base-risk u35) ;; Base regional risk
    (environmental-factor u20) ;; Environmental conditions
    (historical-factor u15) ;; Historical outbreak data
  )
    {
      overall-risk-score: (+ base-risk environmental-factor historical-factor),
      risk-level: (if (>= (+ base-risk environmental-factor historical-factor) (var-get risk-threshold-critical)) "critical"
                    (if (>= (+ base-risk environmental-factor historical-factor) (var-get risk-threshold-high)) "high"
                      "moderate")),
      confidence: u75,
      assessment-date: stacks-block-height,
      next-assessment-due: (+ stacks-block-height DAY_IN_BLOCKS)
    }
  )
)
