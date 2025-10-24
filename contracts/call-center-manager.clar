(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))

(define-data-var inquiry-nonce uint u0)
(define-data-var agent-nonce uint u0)
(define-data-var claim-intake-nonce uint u0)

(define-map agents
  { agent-id: uint }
  {
    address: principal,
    name: (string-ascii 50),
    active: bool,
    calls-handled: uint,
    quality-score: uint
  }
)

(define-map inquiries
  { inquiry-id: uint }
  {
    customer: principal,
    agent-id: (optional uint),
    inquiry-type: (string-ascii 50),
    created-at: uint,
    resolved-at: (optional uint),
    status: (string-ascii 20),
    notes: (string-ascii 200)
  }
)

(define-map policy-services
  { policy-number: (string-ascii 50) }
  {
    policyholder: principal,
    last-service-date: uint,
    service-type: (string-ascii 50),
    agent-id: uint,
    notes: (string-ascii 200)
  }
)

(define-map claim-intakes
  { intake-id: uint }
  {
    claimant: principal,
    policy-number: (string-ascii 50),
    incident-date: uint,
    intake-date: uint,
    agent-id: uint,
    claim-type: (string-ascii 50),
    description: (string-ascii 200)
  }
)

(define-map quality-metrics
  { agent-id: uint, period: uint }
  {
    calls-handled: uint,
    average-handle-time: uint,
    customer-satisfaction: uint,
    resolution-rate: uint
  }
)

(define-public (register-agent (name (string-ascii 50)))
  (let
    (
      (agent-id (+ (var-get agent-nonce) u1))
    )
    (map-set agents
      { agent-id: agent-id }
      {
        address: tx-sender,
        name: name,
        active: true,
        calls-handled: u0,
        quality-score: u100
      }
    )
    (var-set agent-nonce agent-id)
    (ok agent-id)
  )
)

(define-public (create-inquiry (inquiry-type (string-ascii 50)) (notes (string-ascii 200)))
  (let
    (
      (inquiry-id (+ (var-get inquiry-nonce) u1))
    )
    (map-set inquiries
      { inquiry-id: inquiry-id }
      {
        customer: tx-sender,
        agent-id: none,
        inquiry-type: inquiry-type,
        created-at: stacks-block-height,
        resolved-at: none,
        status: "open",
        notes: notes
      }
    )
    (var-set inquiry-nonce inquiry-id)
    (ok inquiry-id)
  )
)

(define-public (assign-inquiry (inquiry-id uint) (agent-id uint))
  (let
    (
      (inquiry (unwrap! (map-get? inquiries { inquiry-id: inquiry-id }) err-not-found))
      (agent (unwrap! (map-get? agents { agent-id: agent-id }) err-not-found))
    )
    (asserts! (get active agent) err-invalid-status)
    (asserts! (is-eq (get status inquiry) "open") err-invalid-status)
    (map-set inquiries
      { inquiry-id: inquiry-id }
      (merge inquiry { agent-id: (some agent-id), status: "assigned" })
    )
    (ok true)
  )
)

(define-public (resolve-inquiry (inquiry-id uint))
  (let
    (
      (inquiry (unwrap! (map-get? inquiries { inquiry-id: inquiry-id }) err-not-found))
      (agent-id (unwrap! (get agent-id inquiry) err-invalid-status))
      (agent (unwrap! (map-get? agents { agent-id: agent-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get address agent)) err-unauthorized)
    (map-set inquiries
      { inquiry-id: inquiry-id }
      (merge inquiry { status: "resolved", resolved-at: (some stacks-block-height) })
    )
    (map-set agents
      { agent-id: agent-id }
      (merge agent { calls-handled: (+ (get calls-handled agent) u1) })
    )
    (ok true)
  )
)

(define-public (service-policy (policy-number (string-ascii 50)) (service-type (string-ascii 50)) (agent-id uint) (notes (string-ascii 200)))
  (let
    (
      (agent (unwrap! (map-get? agents { agent-id: agent-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get address agent)) err-unauthorized)
    (map-set policy-services
      { policy-number: policy-number }
      {
        policyholder: tx-sender,
        last-service-date: stacks-block-height,
        service-type: service-type,
        agent-id: agent-id,
        notes: notes
      }
    )
    (ok true)
  )
)

(define-public (intake-claim (policy-number (string-ascii 50)) (incident-date uint) (agent-id uint) (claim-type (string-ascii 50)) (description (string-ascii 200)))
  (let
    (
      (intake-id (+ (var-get claim-intake-nonce) u1))
      (agent (unwrap! (map-get? agents { agent-id: agent-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get address agent)) err-unauthorized)
    (map-set claim-intakes
      { intake-id: intake-id }
      {
        claimant: tx-sender,
        policy-number: policy-number,
        incident-date: incident-date,
        intake-date: stacks-block-height,
        agent-id: agent-id,
        claim-type: claim-type,
        description: description
      }
    )
    (var-set claim-intake-nonce intake-id)
    (ok intake-id)
  )
)

(define-public (record-quality-metrics (agent-id uint) (period uint) (calls uint) (avg-handle-time uint) (satisfaction uint) (resolution-rate uint))
  (let
    (
      (agent (unwrap! (map-get? agents { agent-id: agent-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set quality-metrics
      { agent-id: agent-id, period: period }
      {
        calls-handled: calls,
        average-handle-time: avg-handle-time,
        customer-satisfaction: satisfaction,
        resolution-rate: resolution-rate
      }
    )
    (ok true)
  )
)

(define-public (update-agent-status (agent-id uint) (active bool))
  (let
    (
      (agent (unwrap! (map-get? agents { agent-id: agent-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set agents
      { agent-id: agent-id }
      (merge agent { active: active })
    )
    (ok true)
  )
)

(define-read-only (get-agent (agent-id uint))
  (ok (map-get? agents { agent-id: agent-id }))
)

(define-read-only (get-inquiry (inquiry-id uint))
  (ok (map-get? inquiries { inquiry-id: inquiry-id }))
)

(define-read-only (get-policy-service (policy-number (string-ascii 50)))
  (ok (map-get? policy-services { policy-number: policy-number }))
)

(define-read-only (get-claim-intake (intake-id uint))
  (ok (map-get? claim-intakes { intake-id: intake-id }))
)

(define-read-only (get-quality-metrics (agent-id uint) (period uint))
  (ok (map-get? quality-metrics { agent-id: agent-id, period: period }))
)

(define-read-only (get-inquiry-count)
  (ok (var-get inquiry-nonce))
)
