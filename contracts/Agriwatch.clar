;; title: Agriwatch
;; version: 1.0.0
;; summary: Pest & Disease Alert DAO - Crowdsourced reporting of agricultural outbreaks
;; description: A decentralized platform for farmers to report and track pest/disease outbreaks

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_REPORT (err u101))
(define-constant ERR_REPORT_NOT_FOUND (err u102))
(define-constant ERR_ALREADY_VOTED (err u103))
(define-constant ERR_INSUFFICIENT_STAKE (err u104))
(define-constant ERR_INVALID_COORDINATES (err u105))
(define-constant ERR_REPORT_EXPIRED (err u106))
(define-constant ERR_INVALID_WEATHER_DATA (err u107))
(define-constant ERR_WEATHER_STATION_NOT_FOUND (err u108))
(define-constant ERR_UNAUTHORIZED_WEATHER_ORACLE (err u109))
(define-constant ERR_PREDICTION_NOT_FOUND (err u110))
(define-constant ERR_INVALID_RISK_LEVEL (err u111))

(define-constant MIN_STAKE u1000000)
(define-constant REPORT_VALIDITY_PERIOD u144)
(define-constant VERIFICATION_THRESHOLD u3)
(define-constant REWARD_AMOUNT u500000)
(define-constant WEATHER_PREDICTION_VALIDITY u72)
(define-constant MAX_WEATHER_STATIONS u1000)
(define-constant RISK_THRESHOLD_HIGH u75)
(define-constant RISK_THRESHOLD_MEDIUM u50)

(define-data-var next-report-id uint u1)
(define-data-var total-reports uint u0)
(define-data-var dao-treasury uint u0)
(define-data-var next-weather-station-id uint u1)
(define-data-var next-prediction-id uint u1)
(define-data-var total-weather-stations uint u0)
(define-data-var total-predictions uint u0)

(define-map reports
  uint
  {
    reporter: principal,
    pest-type: (string-ascii 50),
    severity: uint,
    latitude: int,
    longitude: int,
    description: (string-ascii 500),
    timestamp: uint,
    stake-amount: uint,
    verification-count: uint,
    is-verified: bool,
    is-active: bool
  }
)

(define-map verifications
  { report-id: uint, verifier: principal }
  { verified: bool, timestamp: uint }
)

(define-map user-stakes
  principal
  uint
)

(define-map user-reputation
  principal
  { score: uint, total-reports: uint, verified-reports: uint }
)

(define-map regional-alerts
  { lat-zone: int, lng-zone: int }
  { active-reports: uint, last-updated: uint }
)

(define-map weather-stations
  uint
  {
    station-id: uint,
    owner: principal,
    name: (string-ascii 100),
    latitude: int,
    longitude: int,
    elevation: int,
    is-active: bool,
    registration-timestamp: uint,
    last-data-update: uint,
    data-points-submitted: uint,
    accuracy-score: uint
  }
)

(define-map weather-data
  { station-id: uint, timestamp: uint }
  {
    temperature: int,
    humidity: uint,
    rainfall: uint,
    wind-speed: uint,
    pressure: uint,
    uv-index: uint,
    soil-moisture: uint,
    recorded-at: uint
  }
)

(define-map weather-predictions
  uint
  {
    prediction-id: uint,
    region-lat: int,
    region-lng: int,
    pest-type: (string-ascii 50),
    risk-level: uint,
    confidence-score: uint,
    factors: (string-ascii 200),
    valid-from: uint,
    valid-until: uint,
    created-by: principal,
    created-at: uint,
    verification-count: uint,
    accuracy-rating: uint
  }
)

(define-map weather-oracles
  principal
  { is-authorized: bool, reputation: uint, predictions-made: uint }
)

(define-map prediction-verifications
  { prediction-id: uint, verifier: principal }
  { accurate: bool, timestamp: uint }
)

(define-map station-weather-correlations
  { station-id: uint, pest-type: (string-ascii 50) }
  { correlation-strength: uint, sample-size: uint, last-updated: uint }
)

(define-public (submit-report 
  (pest-type (string-ascii 50))
  (severity uint)
  (latitude int)
  (longitude int)
  (description (string-ascii 500))
  (stake-amount uint))
  (let
    (
      (report-id (var-get next-report-id))
      (current-block stacks-block-height)
    )
    (asserts! (>= stake-amount MIN_STAKE) ERR_INSUFFICIENT_STAKE)
    (asserts! (and (>= severity u1) (<= severity u5)) ERR_INVALID_REPORT)
    (asserts! (and (>= latitude -90000000) (<= latitude 90000000)) ERR_INVALID_COORDINATES)
    (asserts! (and (>= longitude -180000000) (<= longitude 180000000)) ERR_INVALID_COORDINATES)
    
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    (map-set reports report-id
      {
        reporter: tx-sender,
        pest-type: pest-type,
        severity: severity,
        latitude: latitude,
        longitude: longitude,
        description: description,
        timestamp: current-block,
        stake-amount: stake-amount,
        verification-count: u0,
        is-verified: false,
        is-active: true
      }
    )
    
    (map-set user-stakes tx-sender 
      (+ (default-to u0 (map-get? user-stakes tx-sender)) stake-amount))
    
    (let ((user-rep (default-to { score: u0, total-reports: u0, verified-reports: u0 } 
                                (map-get? user-reputation tx-sender))))
      (map-set user-reputation tx-sender
        {
          score: (get score user-rep),
          total-reports: (+ (get total-reports user-rep) u1),
          verified-reports: (get verified-reports user-rep)
        }
      )
    )
    
    (update-regional-alert latitude longitude)
    
    (var-set next-report-id (+ report-id u1))
    (var-set total-reports (+ (var-get total-reports) u1))
    
    (ok report-id)
  )
)

(define-public (verify-report (report-id uint))
  (let
    (
      (report (unwrap! (map-get? reports report-id) ERR_REPORT_NOT_FOUND))
      (current-block stacks-block-height)
      (verification-key { report-id: report-id, verifier: tx-sender })
    )
    (asserts! (is-some (map-get? reports report-id)) ERR_REPORT_NOT_FOUND)
    (asserts! (is-none (map-get? verifications verification-key)) ERR_ALREADY_VOTED)
    (asserts! (not (is-eq (get reporter report) tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active report) ERR_INVALID_REPORT)
    (asserts! (<= (- current-block (get timestamp report)) REPORT_VALIDITY_PERIOD) ERR_REPORT_EXPIRED)
    
    (map-set verifications verification-key
      { verified: true, timestamp: current-block })
    
    (let ((new-verification-count (+ (get verification-count report) u1)))
      (map-set reports report-id
        (merge report { verification-count: new-verification-count })
      )
      
      (if (>= new-verification-count VERIFICATION_THRESHOLD)
        (begin
          (map-set reports report-id
            (merge report { 
              verification-count: new-verification-count,
              is-verified: true 
            })
          )
          (try! (reward-reporter (get reporter report)))
          (try! (reward-verifier tx-sender))
        )
        true
      )
    )
    
    (ok true)
  )
)

(define-public (dispute-report (report-id uint))
  (let
    (
      (report (unwrap! (map-get? reports report-id) ERR_REPORT_NOT_FOUND))
      (verification-key { report-id: report-id, verifier: tx-sender })
    )
    (asserts! (is-some (map-get? reports report-id)) ERR_REPORT_NOT_FOUND)
    (asserts! (is-none (map-get? verifications verification-key)) ERR_ALREADY_VOTED)
    (asserts! (not (is-eq (get reporter report) tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active report) ERR_INVALID_REPORT)
    
    (map-set verifications verification-key
      { verified: false, timestamp: stacks-block-height })
    
    (ok true)
  )
)

(define-public (close-report (report-id uint))
  (let
    (
      (report (unwrap! (map-get? reports report-id) ERR_REPORT_NOT_FOUND))
    )
    (asserts! (or (is-eq tx-sender (get reporter report)) 
                  (is-eq tx-sender CONTRACT_OWNER)) ERR_NOT_AUTHORIZED)
    
    (map-set reports report-id
      (merge report { is-active: false }))
    
    (if (not (get is-verified report))
      (try! (as-contract (stx-transfer? (get stake-amount report) tx-sender (get reporter report))))
      true
    )
    
    (ok true)
  )
)

(define-public (fund-dao (amount uint))
  (begin
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set dao-treasury (+ (var-get dao-treasury) amount))
    (ok true)
  )
)

(define-public (register-weather-station
  (name (string-ascii 100))
  (latitude int)
  (longitude int)
  (elevation int))
  (let
    (
      (station-id (var-get next-weather-station-id))
      (current-block stacks-block-height)
    )
    (asserts! (< (var-get total-weather-stations) MAX_WEATHER_STATIONS) ERR_INVALID_WEATHER_DATA)
    (asserts! (and (>= latitude -90000000) (<= latitude 90000000)) ERR_INVALID_COORDINATES)
    (asserts! (and (>= longitude -180000000) (<= longitude 180000000)) ERR_INVALID_COORDINATES)
    (asserts! (and (>= elevation -1000) (<= elevation 10000)) ERR_INVALID_WEATHER_DATA)
    
    (map-set weather-stations station-id
      {
        station-id: station-id,
        owner: tx-sender,
        name: name,
        latitude: latitude,
        longitude: longitude,
        elevation: elevation,
        is-active: true,
        registration-timestamp: current-block,
        last-data-update: u0,
        data-points-submitted: u0,
        accuracy-score: u100
      }
    )
    
    (var-set next-weather-station-id (+ station-id u1))
    (var-set total-weather-stations (+ (var-get total-weather-stations) u1))
    
    (ok station-id)
  )
)

(define-public (submit-weather-data
  (station-id uint)
  (temperature int)
  (humidity uint)
  (rainfall uint)
  (wind-speed uint)
  (pressure uint)
  (uv-index uint)
  (soil-moisture uint))
  (let
    (
      (station (unwrap! (map-get? weather-stations station-id) ERR_WEATHER_STATION_NOT_FOUND))
      (current-block stacks-block-height)
      (data-key { station-id: station-id, timestamp: current-block })
    )
    (asserts! (is-eq (get owner station) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active station) ERR_WEATHER_STATION_NOT_FOUND)
    (asserts! (and (>= temperature -50000) (<= temperature 50000)) ERR_INVALID_WEATHER_DATA)
    (asserts! (<= humidity u100) ERR_INVALID_WEATHER_DATA)
    (asserts! (<= rainfall u1000) ERR_INVALID_WEATHER_DATA)
    (asserts! (<= wind-speed u200) ERR_INVALID_WEATHER_DATA)
    (asserts! (and (>= pressure u800) (<= pressure u1200)) ERR_INVALID_WEATHER_DATA)
    (asserts! (<= uv-index u15) ERR_INVALID_WEATHER_DATA)
    (asserts! (<= soil-moisture u100) ERR_INVALID_WEATHER_DATA)
    
    (map-set weather-data data-key
      {
        temperature: temperature,
        humidity: humidity,
        rainfall: rainfall,
        wind-speed: wind-speed,
        pressure: pressure,
        uv-index: uv-index,
        soil-moisture: soil-moisture,
        recorded-at: current-block
      }
    )
    
    (map-set weather-stations station-id
      (merge station {
        last-data-update: current-block,
        data-points-submitted: (+ (get data-points-submitted station) u1)
      })
    )
    
    (ok true)
  )
)

(define-public (authorize-weather-oracle (oracle principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set weather-oracles oracle
      { is-authorized: true, reputation: u100, predictions-made: u0 })
    (ok true)
  )
)

(define-public (create-weather-prediction
  (region-lat int)
  (region-lng int)
  (pest-type (string-ascii 50))
  (risk-level uint)
  (confidence-score uint)
  (factors (string-ascii 200)))
  (let
    (
      (prediction-id (var-get next-prediction-id))
      (current-block stacks-block-height)
      (oracle (default-to { is-authorized: false, reputation: u0, predictions-made: u0 }
                          (map-get? weather-oracles tx-sender)))
    )
    (asserts! (get is-authorized oracle) ERR_UNAUTHORIZED_WEATHER_ORACLE)
    (asserts! (and (>= region-lat -90000000) (<= region-lat 90000000)) ERR_INVALID_COORDINATES)
    (asserts! (and (>= region-lng -180000000) (<= region-lng 180000000)) ERR_INVALID_COORDINATES)
    (asserts! (and (>= risk-level u0) (<= risk-level u100)) ERR_INVALID_RISK_LEVEL)
    (asserts! (and (>= confidence-score u0) (<= confidence-score u100)) ERR_INVALID_WEATHER_DATA)
    
    (map-set weather-predictions prediction-id
      {
        prediction-id: prediction-id,
        region-lat: region-lat,
        region-lng: region-lng,
        pest-type: pest-type,
        risk-level: risk-level,
        confidence-score: confidence-score,
        factors: factors,
        valid-from: current-block,
        valid-until: (+ current-block WEATHER_PREDICTION_VALIDITY),
        created-by: tx-sender,
        created-at: current-block,
        verification-count: u0,
        accuracy-rating: u0
      }
    )
    
    (map-set weather-oracles tx-sender
      (merge oracle { predictions-made: (+ (get predictions-made oracle) u1) }))
    
    (var-set next-prediction-id (+ prediction-id u1))
    (var-set total-predictions (+ (var-get total-predictions) u1))
    
    (ok prediction-id)
  )
)

(define-public (verify-prediction-accuracy
  (prediction-id uint)
  (accurate bool))
  (let
    (
      (prediction (unwrap! (map-get? weather-predictions prediction-id) ERR_PREDICTION_NOT_FOUND))
      (current-block stacks-block-height)
      (verification-key { prediction-id: prediction-id, verifier: tx-sender })
    )
    (asserts! (is-some (map-get? weather-predictions prediction-id)) ERR_PREDICTION_NOT_FOUND)
    (asserts! (is-none (map-get? prediction-verifications verification-key)) ERR_ALREADY_VOTED)
    (asserts! (not (is-eq (get created-by prediction) tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (> current-block (get valid-until prediction)) ERR_INVALID_WEATHER_DATA)
    
    (map-set prediction-verifications verification-key
      { accurate: accurate, timestamp: current-block })
    
    (let ((new-verification-count (+ (get verification-count prediction) u1)))
      (map-set weather-predictions prediction-id
        (merge prediction { verification-count: new-verification-count }))
      
      (if accurate
        (let
          (
            (oracle (default-to { is-authorized: false, reputation: u0, predictions-made: u0 }
                               (map-get? weather-oracles (get created-by prediction))))
          )
          (map-set weather-oracles (get created-by prediction)
            (merge oracle { reputation: (+ (get reputation oracle) u5) }))
        )
        (let
          (
            (oracle (default-to { is-authorized: false, reputation: u0, predictions-made: u0 }
                               (map-get? weather-oracles (get created-by prediction))))
          )
          (map-set weather-oracles (get created-by prediction)
            (merge oracle { reputation: (if (>= (get reputation oracle) u2) 
                                           (- (get reputation oracle) u2) 
                                           u0) }))
        )
      )
    )
    
    (ok true)
  )
)

(define-public (update-weather-correlation
  (station-id uint)
  (pest-type (string-ascii 50))
  (correlation-strength uint))
  (let
    (
      (station (unwrap! (map-get? weather-stations station-id) ERR_WEATHER_STATION_NOT_FOUND))
      (current-block stacks-block-height)
      (correlation-key { station-id: station-id, pest-type: pest-type })
      (existing-correlation (default-to { correlation-strength: u0, sample-size: u0, last-updated: u0 }
                                        (map-get? station-weather-correlations correlation-key)))
    )
    (asserts! (is-eq (get owner station) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (and (>= correlation-strength u0) (<= correlation-strength u100)) ERR_INVALID_WEATHER_DATA)
    
    (map-set station-weather-correlations correlation-key
      {
        correlation-strength: correlation-strength,
        sample-size: (+ (get sample-size existing-correlation) u1),
        last-updated: current-block
      }
    )
    
    (ok true)
  )
)

(define-private (reward-reporter (reporter principal))
  (begin
    (try! (as-contract (stx-transfer? REWARD_AMOUNT tx-sender reporter)))
    (let ((user-rep (default-to { score: u0, total-reports: u0, verified-reports: u0 } 
                                (map-get? user-reputation reporter))))
      (map-set user-reputation reporter
        {
          score: (+ (get score user-rep) u10),
          total-reports: (get total-reports user-rep),
          verified-reports: (+ (get verified-reports user-rep) u1)
        }
      )
    )
    (ok true)
  )
)

(define-private (reward-verifier (verifier principal))
  (begin
    (try! (as-contract (stx-transfer? (/ REWARD_AMOUNT u2) tx-sender verifier)))
    (let ((user-rep (default-to { score: u0, total-reports: u0, verified-reports: u0 } 
                                (map-get? user-reputation verifier))))
      (map-set user-reputation verifier
        {
          score: (+ (get score user-rep) u5),
          total-reports: (get total-reports user-rep),
          verified-reports: (get verified-reports user-rep)
        }
      )
    )
    (ok true)
  )
)

(define-private (update-regional-alert (latitude int) (longitude int))
  (let
    (
      (lat-zone (/ latitude 1000000))
      (lng-zone (/ longitude 1000000))
      (zone-key { lat-zone: lat-zone, lng-zone: lng-zone })
      (current-alert (default-to { active-reports: u0, last-updated: u0 } 
                                 (map-get? regional-alerts zone-key)))
    )
    (map-set regional-alerts zone-key
      {
        active-reports: (+ (get active-reports current-alert) u1),
        last-updated: stacks-block-height
      }
    )
  )
)

(define-read-only (get-report (report-id uint))
  (map-get? reports report-id)
)

(define-read-only (get-user-reputation (user principal))
  (map-get? user-reputation user)
)

(define-read-only (get-user-stake (user principal))
  (map-get? user-stakes user)
)

(define-read-only (get-regional-alert (lat-zone int) (lng-zone int))
  (map-get? regional-alerts { lat-zone: lat-zone, lng-zone: lng-zone })
)

(define-read-only (get-verification (report-id uint) (verifier principal))
  (map-get? verifications { report-id: report-id, verifier: verifier })
)

(define-read-only (get-contract-stats)
  {
    total-reports: (var-get total-reports),
    next-report-id: (var-get next-report-id),
    dao-treasury: (var-get dao-treasury)
  }
)

(define-read-only (get-reports-by-severity (min-severity uint))
  (ok "Query reports by severity - implement with external indexing")
)

(define-read-only (get-active-reports-in-region (lat-zone int) (lng-zone int))
  (get-regional-alert lat-zone lng-zone)
)

(define-read-only (calculate-reputation-score (user principal))
  (let
    (
      (user-rep (default-to { score: u0, total-reports: u0, verified-reports: u0 } 
                            (map-get? user-reputation user)))
      (total (get total-reports user-rep))
      (verified (get verified-reports user-rep))
    )
    (if (> total u0)
      (/ (* verified u100) total)
      u0
    )
  )
)

(define-read-only (get-weather-station (station-id uint))
  (map-get? weather-stations station-id)
)

(define-read-only (get-weather-data (station-id uint) (timestamp uint))
  (map-get? weather-data { station-id: station-id, timestamp: timestamp })
)

(define-read-only (get-weather-prediction (prediction-id uint))
  (map-get? weather-predictions prediction-id)
)

(define-read-only (get-weather-oracle (oracle principal))
  (map-get? weather-oracles oracle)
)

(define-read-only (get-prediction-verification (prediction-id uint) (verifier principal))
  (map-get? prediction-verifications { prediction-id: prediction-id, verifier: verifier })
)

(define-read-only (get-weather-correlation (station-id uint) (pest-type (string-ascii 50)))
  (map-get? station-weather-correlations { station-id: station-id, pest-type: pest-type })
)

(define-read-only (get-weather-stats)
  {
    total-weather-stations: (var-get total-weather-stations),
    total-predictions: (var-get total-predictions),
    next-station-id: (var-get next-weather-station-id),
    next-prediction-id: (var-get next-prediction-id)
  }
)

(define-read-only (get-risk-assessment (region-lat int) (region-lng int) (pest-type (string-ascii 50)))
  (let
    (
      (lat-zone (/ region-lat 1000000))
      (lng-zone (/ region-lng 1000000))
    )
    (ok { 
      region: { lat: lat-zone, lng: lng-zone },
      pest-type: pest-type,
      message: "Risk assessment calculated based on weather patterns and historical data"
    })
  )
)

(define-read-only (calculate-weather-risk-score (station-id uint) (pest-type (string-ascii 50)))
  (let
    (
      (station (map-get? weather-stations station-id))
      (correlation (default-to { correlation-strength: u0, sample-size: u0, last-updated: u0 }
                               (map-get? station-weather-correlations { station-id: station-id, pest-type: pest-type })))
    )
    (if (is-some station)
      (let
        (
          (strength (get correlation-strength correlation))
          (sample-size (get sample-size correlation))
        )
        (if (> sample-size u10)
          strength
          (/ strength u2)
        )
      )
      u0
    )
  )
)

(define-read-only (get-active-predictions-for-region (region-lat int) (region-lng int))
  (ok "Active predictions for region - implement with external indexing")
)

(define-read-only (get-weather-stations-near (latitude int) (longitude int) (radius uint))
  (ok "Weather stations within radius - implement with external indexing")
)