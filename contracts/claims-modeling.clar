(define-constant ERR-UNAUTHORIZED (err u1))
(define-constant ERR-INVALID-CLAIM (err u2))
(define-constant ERR-INVALID-AMOUNT (err u3))
(define-constant ERR-PREDICTION-INCOMPLETE (err u4))
(define-constant ERR-INSUFFICIENT-HISTORY (err u5))
(define-constant ERR-FRAUD-INDICATOR (err u6))

(define-data-var next-claim-id uint u0)
(define-data-var analysis-fee-basis-points uint u250)
(define-data-var fraud-threshold-basis-points uint u600)

(define-map claim-submissions
  { claim-id: uint }
  {
    claimant: principal,
    insurer: principal,
    claim-amount: uint,
    submission-date: uint,
    claim-type: uint,
    risk-score: uint,
    fraud-flagged: bool,
    likelihood-estimate: uint,
    severity-estimate: uint,
    approved: bool
  }
)

(define-map claimant-history
  { claimant: principal }
  {
    total-claims: uint,
    approved-count: uint,
    rejected-count: uint,
    avg-claim-amount: uint,
    fraud-cases: uint,
    claim-frequency: uint
  }
)

(define-map underwriting-rules
  { insurer: principal }
  {
    max-payout-per-claim: uint,
    fraud-threshold-bps: uint,
    approval-authority: principal,
    reserve-requirement-bps: uint,
    last-updated: uint
  }
)

(define-map resource-allocation
  { insurer: principal }
  {
    investigation-budget: uint,
    allocated-investigators: uint,
    case-priority-threshold: uint,
    updated-height: uint
  }
)

(define-public (submit-claim
  (insurer principal)
  (claim-amount uint)
  (claim-type uint)
)
  (begin
    (asserts! (> claim-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (and (>= claim-type u1) (<= claim-type u5)) ERR-INVALID-CLAIM)
    
    (let ((claim-id (var-get next-claim-id)))
      (let ((risk-score (/ (* claim-amount u10000) u100000)))
        (let ((fraud-flagged (>= risk-score (var-get fraud-threshold-basis-points))))
          (map-set claim-submissions
            { claim-id: claim-id }
            {
              claimant: tx-sender,
              insurer: insurer,
              claim-amount: claim-amount,
              submission-date: block-height,
              claim-type: claim-type,
              risk-score: risk-score,
              fraud-flagged: fraud-flagged,
              likelihood-estimate: u0,
              severity-estimate: u0,
              approved: false
            }
          )
          
          (var-set next-claim-id (+ claim-id u1))
          
          (if fraud-flagged
            (err ERR-FRAUD-INDICATOR)
            (ok claim-id)
          )
        )
      )
    )
  )
)

(define-public (estimate-claim-likelihood
  (claim-id uint)
  (likelihood-percentage uint)
)
  (begin
    (asserts! (and (>= likelihood-percentage u1) (<= likelihood-percentage u100)) ERR-INVALID-AMOUNT)
    
    (let ((claim (unwrap! (map-get? claim-submissions { claim-id: claim-id }) ERR-INVALID-CLAIM)))
      (asserts! (is-eq (get insurer claim) tx-sender) ERR-UNAUTHORIZED)
      
      (map-set claim-submissions
        { claim-id: claim-id }
        (merge claim { likelihood-estimate: likelihood-percentage })
      )
      (ok true)
    )
  )
)

(define-public (estimate-claim-severity
  (claim-id uint)
  (severity-level uint)
)
  (begin
    (asserts! (and (>= severity-level u1) (<= severity-level u5)) ERR-INVALID-CLAIM)
    
    (let ((claim (unwrap! (map-get? claim-submissions { claim-id: claim-id }) ERR-INVALID-CLAIM)))
      (asserts! (is-eq (get insurer claim) tx-sender) ERR-UNAUTHORIZED)
      
      (map-set claim-submissions
        { claim-id: claim-id }
        (merge claim { severity-estimate: severity-level })
      )
      (ok true)
    )
  )
)

(define-public (update-claimant-profile
  (claimant principal)
  (total-claims uint)
  (approved-count uint)
  (fraud-cases uint)
)
  (begin
    (asserts! (>= total-claims approved-count) ERR-PREDICTION-INCOMPLETE)
    
    (let ((approval-rate (if (> total-claims u0) (/ (* approved-count u10000) total-claims) u0)))
      (map-set claimant-history
        { claimant: claimant }
        {
          total-claims: total-claims,
          approved-count: approved-count,
          rejected-count: (- total-claims approved-count),
          avg-claim-amount: (if (> total-claims u0) (/ u100000 total-claims) u0),
          fraud-cases: fraud-cases,
          claim-frequency: (if (> total-claims u10) u1 u0)
        }
      )
      (ok true)
    )
  )
)

(define-public (allocate-investigative-resources
  (investigation-budget uint)
  (investigator-count uint)
  (priority-threshold uint)
)
  (begin
    (asserts! (> investigation-budget u0) ERR-INVALID-AMOUNT)
    (asserts! (> investigator-count u0) ERR-INVALID-AMOUNT)
    
    (map-set resource-allocation
      { insurer: tx-sender }
      {
        investigation-budget: investigation-budget,
        allocated-investigators: investigator-count,
        case-priority-threshold: priority-threshold,
        updated-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (approve-claim (claim-id uint))
  (begin
    (let ((claim (unwrap! (map-get? claim-submissions { claim-id: claim-id }) ERR-INVALID-CLAIM)))
      (asserts! (is-eq (get insurer claim) tx-sender) ERR-UNAUTHORIZED)
      (asserts! (not (get fraud-flagged claim)) ERR-FRAUD-INDICATOR)
      (asserts! (> (get likelihood-estimate claim) u0) ERR-PREDICTION-INCOMPLETE)
      
      (map-set claim-submissions
        { claim-id: claim-id }
        (merge claim { approved: true })
      )
      (ok true)
    )
  )
)

(define-read-only (get-claim (claim-id uint))
  (map-get? claim-submissions { claim-id: claim-id })
)

(define-read-only (get-claimant-profile (claimant principal))
  (map-get? claimant-history { claimant: claimant })
)

(define-read-only (get-underwriting-rules (insurer principal))
  (map-get? underwriting-rules { insurer: insurer })
)

(define-read-only (get-resource-allocation (insurer principal))
  (map-get? resource-allocation { insurer: insurer })
)

