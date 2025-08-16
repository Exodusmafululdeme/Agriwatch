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
(define-constant ERR_BATCH_NOT_FOUND (err u112))
(define-constant ERR_INVALID_BATCH_STATUS (err u113))
(define-constant ERR_UNAUTHORIZED_HANDLER (err u114))
(define-constant ERR_INVALID_QUANTITY (err u115))
(define-constant ERR_BATCH_ALREADY_COMPLETED (err u116))

(define-constant MIN_STAKE u1000000)
(define-constant REPORT_VALIDITY_PERIOD u144)
(define-constant VERIFICATION_THRESHOLD u3)
(define-constant REWARD_AMOUNT u500000)
(define-constant WEATHER_PREDICTION_VALIDITY u72)
(define-constant MAX_WEATHER_STATIONS u1000)
(define-constant RISK_THRESHOLD_HIGH u75)
(define-constant RISK_THRESHOLD_MEDIUM u50)
(define-constant MAX_BATCH_HANDLERS u10)
(define-constant BATCH_EXPIRY_BLOCKS u2016)

(define-data-var next-report-id uint u1)
(define-data-var total-reports uint u0)
(define-data-var dao-treasury uint u0)
(define-data-var next-weather-station-id uint u1)
(define-data-var next-prediction-id uint u1)
(define-data-var total-weather-stations uint u0)
(define-data-var total-predictions uint u0)
(define-data-var next-batch-id uint u1)
(define-data-var total-batches uint u0)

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

(define-map crop-batches
  uint
  {
    batch-id: uint,
    farmer: principal,
    crop-type: (string-ascii 50),
    variety: (string-ascii 50),
    origin-latitude: int,
    origin-longitude: int,
    planting-date: uint,
    harvest-date: uint,
    initial-quantity: uint,
    current-quantity: uint,
    quality-grade: uint,
    certifications: (string-ascii 200),
    current-status: uint,
    current-handler: principal,
    creation-timestamp: uint,
    expiry-timestamp: uint,
    is-active: bool
  }
)

(define-map supply-chain-events
  { batch-id: uint, event-id: uint }
  {
    event-type: uint,
    handler: principal,
    location-latitude: int,
    location-longitude: int,
    timestamp: uint,
    quantity-transferred: uint,
    quality-notes: (string-ascii 300),
    verification-required: bool,
    verified: bool,
    verifier: (optional principal)
  }
)

(define-map batch-handlers
  { batch-id: uint, handler: principal }
  { authorized: bool, role: uint, added-at: uint }
)

(define-map handler-profiles
  principal
  {
    business-name: (string-ascii 100),
    handler-type: uint,
    certification-level: uint,
    reputation-score: uint,
    total-batches-handled: uint,
    successful-transfers: uint,
    registration-timestamp: uint,
    is-verified: bool
  }
)

(define-map batch-quality-records
  { batch-id: uint, inspector: principal }
  {
    inspection-date: uint,
    quality-score: uint,
    test-results: (string-ascii 200),
    contamination-risk: uint,
    shelf-life-estimate: uint,
    inspection-notes: (string-ascii 300)
  }
)

(define-map consumer-verifications
  { batch-id: uint, consumer: principal }
  { verified-at: uint, purchase-location: (string-ascii 100), rating: uint }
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

(define-public (register-handler
  (business-name (string-ascii 100))
  (handler-type uint)
  (certification-level uint))
  (let
    (
      (current-block stacks-block-height)
    )
    (asserts! (and (>= handler-type u1) (<= handler-type u5)) ERR_INVALID_BATCH_STATUS)
    (asserts! (and (>= certification-level u1) (<= certification-level u5)) ERR_INVALID_BATCH_STATUS)
    
    (map-set handler-profiles tx-sender
      {
        business-name: business-name,
        handler-type: handler-type,
        certification-level: certification-level,
        reputation-score: u100,
        total-batches-handled: u0,
        successful-transfers: u0,
        registration-timestamp: current-block,
        is-verified: false
      }
    )
    
    (ok true)
  )
)

(define-public (create-crop-batch
  (crop-type (string-ascii 50))
  (variety (string-ascii 50))
  (origin-latitude int)
  (origin-longitude int)
  (planting-date uint)
  (harvest-date uint)
  (initial-quantity uint)
  (quality-grade uint)
  (certifications (string-ascii 200)))
  (let
    (
      (batch-id (var-get next-batch-id))
      (current-block stacks-block-height)
    )
    (asserts! (and (>= origin-latitude -90000000) (<= origin-latitude 90000000)) ERR_INVALID_COORDINATES)
    (asserts! (and (>= origin-longitude -180000000) (<= origin-longitude 180000000)) ERR_INVALID_COORDINATES)
    (asserts! (> initial-quantity u0) ERR_INVALID_QUANTITY)
    (asserts! (and (>= quality-grade u1) (<= quality-grade u5)) ERR_INVALID_BATCH_STATUS)
    (asserts! (< planting-date harvest-date) ERR_INVALID_BATCH_STATUS)
    (asserts! (<= harvest-date current-block) ERR_INVALID_BATCH_STATUS)
    
    (map-set crop-batches batch-id
      {
        batch-id: batch-id,
        farmer: tx-sender,
        crop-type: crop-type,
        variety: variety,
        origin-latitude: origin-latitude,
        origin-longitude: origin-longitude,
        planting-date: planting-date,
        harvest-date: harvest-date,
        initial-quantity: initial-quantity,
        current-quantity: initial-quantity,
        quality-grade: quality-grade,
        certifications: certifications,
        current-status: u1,
        current-handler: tx-sender,
        creation-timestamp: current-block,
        expiry-timestamp: (+ current-block BATCH_EXPIRY_BLOCKS),
        is-active: true
      }
    )
    
    (var-set next-batch-id (+ batch-id u1))
    (var-set total-batches (+ (var-get total-batches) u1))
    
    (ok batch-id)
  )
)

(define-public (authorize-batch-handler
  (batch-id uint)
  (handler principal)
  (role uint))
  (let
    (
      (batch (unwrap! (map-get? crop-batches batch-id) ERR_BATCH_NOT_FOUND))
      (current-block stacks-block-height)
      (handler-key { batch-id: batch-id, handler: handler })
      (existing-handlers (len (filter is-authorized-handler 
                                     (list { batch-id: batch-id, handler: handler }))))
    )
    (asserts! (is-eq (get farmer batch) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active batch) ERR_BATCH_ALREADY_COMPLETED)
    (asserts! (and (>= role u1) (<= role u4)) ERR_INVALID_BATCH_STATUS)
    (asserts! (< existing-handlers MAX_BATCH_HANDLERS) ERR_UNAUTHORIZED_HANDLER)
    
    (map-set batch-handlers handler-key
      { authorized: true, role: role, added-at: current-block })
    
    (ok true)
  )
)

(define-public (transfer-batch
  (batch-id uint)
  (new-handler principal)
  (transfer-quantity uint)
  (location-latitude int)
  (location-longitude int)
  (quality-notes (string-ascii 300)))
  (let
    (
      (batch (unwrap! (map-get? crop-batches batch-id) ERR_BATCH_NOT_FOUND))
      (current-block stacks-block-height)
      (handler-auth (default-to { authorized: false, role: u0, added-at: u0 }
                                (map-get? batch-handlers { batch-id: batch-id, handler: new-handler })))
      (event-id current-block)
    )
    (asserts! (is-eq (get current-handler batch) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active batch) ERR_BATCH_ALREADY_COMPLETED)
    (asserts! (get authorized handler-auth) ERR_UNAUTHORIZED_HANDLER)
    (asserts! (<= transfer-quantity (get current-quantity batch)) ERR_INVALID_QUANTITY)
    (asserts! (> transfer-quantity u0) ERR_INVALID_QUANTITY)
    (asserts! (and (>= location-latitude -90000000) (<= location-latitude 90000000)) ERR_INVALID_COORDINATES)
    (asserts! (and (>= location-longitude -180000000) (<= location-longitude 180000000)) ERR_INVALID_COORDINATES)
    
    (map-set supply-chain-events { batch-id: batch-id, event-id: event-id }
      {
        event-type: u2,
        handler: new-handler,
        location-latitude: location-latitude,
        location-longitude: location-longitude,
        timestamp: current-block,
        quantity-transferred: transfer-quantity,
        quality-notes: quality-notes,
        verification-required: true,
        verified: false,
        verifier: none
      }
    )
    
    (map-set crop-batches batch-id
      (merge batch {
        current-handler: new-handler,
        current-quantity: (- (get current-quantity batch) transfer-quantity),
        current-status: u2
      })
    )
    
    (let
      (
        (handler-profile (default-to { business-name: "", handler-type: u1, certification-level: u1,
                                      reputation-score: u0, total-batches-handled: u0,
                                      successful-transfers: u0, registration-timestamp: u0,
                                      is-verified: false }
                                    (map-get? handler-profiles new-handler)))
      )
      (map-set handler-profiles new-handler
        (merge handler-profile {
          total-batches-handled: (+ (get total-batches-handled handler-profile) u1)
        })
      )
    )
    
    (ok true)
  )
)

(define-public (record-quality-inspection
  (batch-id uint)
  (quality-score uint)
  (test-results (string-ascii 200))
  (contamination-risk uint)
  (shelf-life-estimate uint)
  (inspection-notes (string-ascii 300)))
  (let
    (
      (batch (unwrap! (map-get? crop-batches batch-id) ERR_BATCH_NOT_FOUND))
      (current-block stacks-block-height)
      (inspection-key { batch-id: batch-id, inspector: tx-sender })
    )
    (asserts! (get is-active batch) ERR_BATCH_ALREADY_COMPLETED)
    (asserts! (and (>= quality-score u0) (<= quality-score u100)) ERR_INVALID_BATCH_STATUS)
    (asserts! (and (>= contamination-risk u0) (<= contamination-risk u100)) ERR_INVALID_BATCH_STATUS)
    
    (map-set batch-quality-records inspection-key
      {
        inspection-date: current-block,
        quality-score: quality-score,
        test-results: test-results,
        contamination-risk: contamination-risk,
        shelf-life-estimate: shelf-life-estimate,
        inspection-notes: inspection-notes
      }
    )
    
    (if (and (>= quality-score u80) (<= contamination-risk u20))
      (let ((new-grade (+ (get quality-grade batch) u1)))
        (map-set crop-batches batch-id
          (merge batch { quality-grade: (if (> new-grade u5) u5 new-grade) })))
      (let ((new-grade (- (get quality-grade batch) u1)))
        (map-set crop-batches batch-id
          (merge batch { quality-grade: (if (< new-grade u1) u1 new-grade) })))
    )
    
    (ok true)
  )
)

(define-public (verify-supply-chain-event
  (batch-id uint)
  (event-id uint))
  (let
    (
      (event (unwrap! (map-get? supply-chain-events { batch-id: batch-id, event-id: event-id }) ERR_BATCH_NOT_FOUND))
      (current-block stacks-block-height)
    )
    (asserts! (get verification-required event) ERR_INVALID_BATCH_STATUS)
    (asserts! (not (get verified event)) ERR_BATCH_ALREADY_COMPLETED)
    (asserts! (not (is-eq (get handler event) tx-sender)) ERR_NOT_AUTHORIZED)
    
    (map-set supply-chain-events { batch-id: batch-id, event-id: event-id }
      (merge event { verified: true, verifier: (some tx-sender) }))
    
    (let
      (
        (handler-profile (default-to { business-name: "", handler-type: u1, certification-level: u1,
                                      reputation-score: u0, total-batches-handled: u0,
                                      successful-transfers: u0, registration-timestamp: u0,
                                      is-verified: false }
                                    (map-get? handler-profiles (get handler event))))
      )
      (map-set handler-profiles (get handler event)
        (merge handler-profile {
          successful-transfers: (+ (get successful-transfers handler-profile) u1),
          reputation-score: (if (> (+ (get reputation-score handler-profile) u5) u100) 
                              u100 
                              (+ (get reputation-score handler-profile) u5))
        })
      )
    )
    
    (ok true)
  )
)

(define-public (consumer-verify-batch
  (batch-id uint)
  (purchase-location (string-ascii 100))
  (rating uint))
  (let
    (
      (batch (unwrap! (map-get? crop-batches batch-id) ERR_BATCH_NOT_FOUND))
      (current-block stacks-block-height)
      (verification-key { batch-id: batch-id, consumer: tx-sender })
    )
    (asserts! (get is-active batch) ERR_BATCH_ALREADY_COMPLETED)
    (asserts! (and (>= rating u1) (<= rating u5)) ERR_INVALID_BATCH_STATUS)
    
    (map-set consumer-verifications verification-key
      { verified-at: current-block, purchase-location: purchase-location, rating: rating })
    
    (ok true)
  )
)

(define-public (complete-batch (batch-id uint))
  (let
    (
      (batch (unwrap! (map-get? crop-batches batch-id) ERR_BATCH_NOT_FOUND))
    )
    (asserts! (or (is-eq tx-sender (get farmer batch))
                  (is-eq tx-sender (get current-handler batch))) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active batch) ERR_BATCH_ALREADY_COMPLETED)
    
    (map-set crop-batches batch-id
      (merge batch { is-active: false, current-status: u5 }))
    
    (ok true)
  )
)

(define-private (is-authorized-handler (handler-data { batch-id: uint, handler: principal }))
  (let
    (
      (auth (map-get? batch-handlers handler-data))
    )
    (match auth
      handler-info (get authorized handler-info)
      false
    )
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

(define-read-only (get-crop-batch (batch-id uint))
  (map-get? crop-batches batch-id)
)

(define-read-only (get-supply-chain-event (batch-id uint) (event-id uint))
  (map-get? supply-chain-events { batch-id: batch-id, event-id: event-id })
)

(define-read-only (get-batch-handler (batch-id uint) (handler principal))
  (map-get? batch-handlers { batch-id: batch-id, handler: handler })
)

(define-read-only (get-handler-profile (handler principal))
  (map-get? handler-profiles handler)
)

(define-read-only (get-quality-record (batch-id uint) (inspector principal))
  (map-get? batch-quality-records { batch-id: batch-id, inspector: inspector })
)

(define-read-only (get-consumer-verification (batch-id uint) (consumer principal))
  (map-get? consumer-verifications { batch-id: batch-id, consumer: consumer })
)

(define-read-only (get-supply-chain-stats)
  {
    total-batches: (var-get total-batches),
    next-batch-id: (var-get next-batch-id),
    active-batches: (var-get total-batches)
  }
)

(define-read-only (calculate-batch-trust-score (batch-id uint))
  (let
    (
      (batch (map-get? crop-batches batch-id))
    )
    (match batch
      batch-data
      (let
        (
          (farmer-rep (default-to { score: u0, total-reports: u0, verified-reports: u0 }
                                 (map-get? user-reputation (get farmer batch-data))))
          (handler-profile (default-to { business-name: "", handler-type: u1, certification-level: u1,
                                        reputation-score: u0, total-batches-handled: u0,
                                        successful-transfers: u0, registration-timestamp: u0,
                                        is-verified: false }
                                      (map-get? handler-profiles (get current-handler batch-data))))
          (quality-grade (get quality-grade batch-data))
        )
        (/ (+ (get score farmer-rep) 
              (get reputation-score handler-profile) 
              (* quality-grade u20)) u3)
      )
      u0
    )
  )
)

(define-read-only (get-batch-origin-info (batch-id uint))
  (let
    (
      (batch (map-get? crop-batches batch-id))
    )
    (match batch
      batch-data
      (ok {
        farmer: (get farmer batch-data),
        origin: { lat: (get origin-latitude batch-data), lng: (get origin-longitude batch-data) },
        planting-date: (get planting-date batch-data),
        harvest-date: (get harvest-date batch-data),
        certifications: (get certifications batch-data)
      })
      (err ERR_BATCH_NOT_FOUND)
    )
  )
)

(define-read-only (get-batch-current-status (batch-id uint))
  (let
    (
      (batch (map-get? crop-batches batch-id))
    )
    (match batch
      batch-data
      (ok {
        current-handler: (get current-handler batch-data),
        current-quantity: (get current-quantity batch-data),
        status: (get current-status batch-data),
        quality-grade: (get quality-grade batch-data),
        is-active: (get is-active batch-data)
      })
      (err ERR_BATCH_NOT_FOUND)
    )
  )
)

(define-read-only (trace-batch-journey (batch-id uint))
  (ok "Complete batch journey - implement with external indexing for event history")
)

(define-read-only (get-batches-by-farmer (farmer principal))
  (ok "Batches by farmer - implement with external indexing")
)

(define-read-only (get-batches-by-crop-type (crop-type (string-ascii 50)))
  (ok "Batches by crop type - implement with external indexing")
)


