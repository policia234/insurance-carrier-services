(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-insufficient-funds (err u104))

(define-data-var treaty-nonce uint u0)
(define-data-var claim-nonce uint u0)

(define-map treaties
  { treaty-id: uint }
  {
    ceding-company: principal,
    reinsurer: principal,
    coverage-limit: uint,
    premium: uint,
    start-date: uint,
    end-date: uint,
    status: (string-ascii 20),
    claims-paid: uint
  }
)

(define-map claims
  { claim-id: uint }
  {
    treaty-id: uint,
    claimant: principal,
    amount: uint,
    filed-date: uint,
    status: (string-ascii 20),
    description: (string-ascii 200),
    payment-date: (optional uint)
  }
)

(define-map accounting-records
  { treaty-id: uint, period: uint }
  {
    premiums-collected: uint,
    claims-paid: uint,
    reserves: uint,
    commission: uint
  }
)

(define-map regulatory-reports
  { treaty-id: uint, report-id: uint }
  {
    report-type: (string-ascii 50),
    filing-date: uint,
    report-hash: (string-ascii 64),
    approved: bool
  }
)

(define-public (create-treaty (reinsurer principal) (coverage-limit uint) (premium uint) (start-date uint) (end-date uint))
  (let
    (
      (treaty-id (+ (var-get treaty-nonce) u1))
    )
    (asserts! (> coverage-limit u0) err-invalid-status)
    (asserts! (< start-date end-date) err-invalid-status)
    (map-set treaties
      { treaty-id: treaty-id }
      {
        ceding-company: tx-sender,
        reinsurer: reinsurer,
        coverage-limit: coverage-limit,
        premium: premium,
        start-date: start-date,
        end-date: end-date,
        status: "active",
        claims-paid: u0
      }
    )
    (var-set treaty-nonce treaty-id)
    (ok treaty-id)
  )
)

(define-public (file-claim (treaty-id uint) (amount uint) (description (string-ascii 200)))
  (let
    (
      (treaty (unwrap! (map-get? treaties { treaty-id: treaty-id }) err-not-found))
      (claim-id (+ (var-get claim-nonce) u1))
    )
    (asserts! (is-eq (get status treaty) "active") err-invalid-status)
    (asserts! (<= (+ (get claims-paid treaty) amount) (get coverage-limit treaty)) err-insufficient-funds)
    (map-set claims
      { claim-id: claim-id }
      {
        treaty-id: treaty-id,
        claimant: tx-sender,
        amount: amount,
        filed-date: stacks-block-height,
        status: "pending",
        description: description,
        payment-date: none
      }
    )
    (var-set claim-nonce claim-id)
    (ok claim-id)
  )
)

(define-public (approve-claim (claim-id uint))
  (let
    (
      (claim (unwrap! (map-get? claims { claim-id: claim-id }) err-not-found))
      (treaty (unwrap! (map-get? treaties { treaty-id: (get treaty-id claim) }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get reinsurer treaty)) err-unauthorized)
    (asserts! (is-eq (get status claim) "pending") err-invalid-status)
    (map-set claims
      { claim-id: claim-id }
      (merge claim { status: "approved", payment-date: (some stacks-block-height) })
    )
    (map-set treaties
      { treaty-id: (get treaty-id claim) }
      (merge treaty { claims-paid: (+ (get claims-paid treaty) (get amount claim)) })
    )
    (ok true)
  )
)

(define-public (record-accounting (treaty-id uint) (period uint) (premiums uint) (claims-amount uint) (reserves uint) (commission uint))
  (let
    (
      (treaty (unwrap! (map-get? treaties { treaty-id: treaty-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get ceding-company treaty)) (is-eq tx-sender (get reinsurer treaty))) err-unauthorized)
    (map-set accounting-records
      { treaty-id: treaty-id, period: period }
      {
        premiums-collected: premiums,
        claims-paid: claims-amount,
        reserves: reserves,
        commission: commission
      }
    )
    (ok true)
  )
)

(define-public (submit-regulatory-report (treaty-id uint) (report-id uint) (report-type (string-ascii 50)) (report-hash (string-ascii 64)))
  (let
    (
      (treaty (unwrap! (map-get? treaties { treaty-id: treaty-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get ceding-company treaty)) err-unauthorized)
    (map-set regulatory-reports
      { treaty-id: treaty-id, report-id: report-id }
      {
        report-type: report-type,
        filing-date: stacks-block-height,
        report-hash: report-hash,
        approved: false
      }
    )
    (ok true)
  )
)

(define-public (terminate-treaty (treaty-id uint))
  (let
    (
      (treaty (unwrap! (map-get? treaties { treaty-id: treaty-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get ceding-company treaty)) err-unauthorized)
    (map-set treaties
      { treaty-id: treaty-id }
      (merge treaty { status: "terminated" })
    )
    (ok true)
  )
)

(define-read-only (get-treaty (treaty-id uint))
  (ok (map-get? treaties { treaty-id: treaty-id }))
)

(define-read-only (get-claim (claim-id uint))
  (ok (map-get? claims { claim-id: claim-id }))
)

(define-read-only (get-accounting (treaty-id uint) (period uint))
  (ok (map-get? accounting-records { treaty-id: treaty-id, period: period }))
)

(define-read-only (get-regulatory-report (treaty-id uint) (report-id uint))
  (ok (map-get? regulatory-reports { treaty-id: treaty-id, report-id: report-id }))
)

(define-read-only (get-treaty-count)
  (ok (var-get treaty-nonce))
)

(define-read-only (get-claim-count)
  (ok (var-get claim-nonce))
)
