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

(define-constant MIN_STAKE u1000000)
(define-constant REPORT_VALIDITY_PERIOD u144)
(define-constant VERIFICATION_THRESHOLD u3)
(define-constant REWARD_AMOUNT u500000)

(define-data-var next-report-id uint u1)
(define-data-var total-reports uint u0)
(define-data-var dao-treasury uint u0)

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