;; Contract Negotiation Facilitator
;; Facilitate vendor contract negotiations and terms, manage pricing discussions,
;; coordinate service agreements, track contract compliance, and optimize vendor relationships

(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-CONTRACT-NOT-FOUND (err u201))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u202))
(define-constant ERR-INVALID-PARAM (err u203))
(define-constant ERR-ALREADY-FINAL (err u204))

(define-data-var owner principal tx-sender)

;; Counters
(define-data-var contract-counter uint u0)
(define-data-var proposal-counter uint u0)
(define-data-var amendment-counter uint u0)

;; Core contract record
(define-map contracts
  { id: uint }
  {
    buyer: principal,
    vendor: principal,
    title: (string-ascii 120),
    description: (string-ascii 600),
    category: (string-ascii 50),
    base-price: uint,
    currency: (string-ascii 10),
    sla-target: uint,          ;; e.g., uptime or on-time %
    penalty-rate: uint,        ;; % penalty per breach
    incentive-rate: uint,      ;; % bonus for exceeding SLA
    status: (string-ascii 20), ;; draft|negotiation|active|suspended|terminated
    created-at: uint,
    updated-at: uint
  }
)

;; A negotiation proposal snapshot
(define-map proposals
  { id: uint }
  {
    contract-id: uint,
    proposer: principal,
    price: uint,
    currency: (string-ascii 10),
    sla-target: uint,
    penalty-rate: uint,
    incentive-rate: uint,
    message: (string-ascii 400),
    created-at: uint,
    accepted: (optional bool)
  }
)

;; Amendments after contract activation
(define-map amendments
  { id: uint }
  {
    contract-id: uint,
    proposer: principal,
    field: (string-ascii 40),
    old-value: (string-ascii 200),
    new-value: (string-ascii 200),
    reason: (string-ascii 300),
    created-at: uint,
    applied: bool
  }
)

;; Access helpers
(define-private (is-owner (p principal)) (is-eq p (var-get owner)))

(define-read-only (get-owner) (var-get owner))

;; Create a draft contract (buyer perspective)
(define-public (create-draft
  (vendor principal)
  (title (string-ascii 120))
  (description (string-ascii 600))
  (category (string-ascii 50))
  (base-price uint)
  (currency (string-ascii 10))
  (sla-target uint)
  (penalty-rate uint)
  (incentive-rate uint)
)
  (begin
    (asserts! (> (len title) u0) ERR-INVALID-PARAM)
    (asserts! (> (len category) u0) ERR-INVALID-PARAM)
    (asserts! (<= penalty-rate u100) ERR-INVALID-PARAM)
    (asserts! (<= incentive-rate u100) ERR-INVALID-PARAM)
    (let ((id (+ (var-get contract-counter) u1)))
      (map-set contracts { id: id }
        {
          buyer: tx-sender,
          vendor: vendor,
          title: title,
          description: description,
          category: category,
          base-price: base-price,
          currency: currency,
          sla-target: sla-target,
          penalty-rate: penalty-rate,
          incentive-rate: incentive-rate,
          status: "draft",
          created-at: stacks-block-height,
          updated-at: stacks-block-height
        }
      )
      (var-set contract-counter id)
      (ok id)
    )
  )
)

;; Submit a proposal (either party)
(define-public (submit-proposal
  (contract-id uint)
  (price uint)
  (currency (string-ascii 10))
  (sla-target uint)
  (penalty-rate uint)
  (incentive-rate uint)
  (message (string-ascii 400))
)
  (let ((c (unwrap! (map-get? contracts { id: contract-id }) ERR-CONTRACT-NOT-FOUND)))
    (asserts! (or (is-eq tx-sender (get buyer c)) (is-eq tx-sender (get vendor c))) ERR-NOT-AUTHORIZED)
    (asserts! (not (is-eq (get status c) "terminated")) ERR-ALREADY-FINAL)
    (let ((pid (+ (var-get proposal-counter) u1)))
      (map-set proposals { id: pid }
        {
          contract-id: contract-id,
          proposer: tx-sender,
          price: price,
          currency: currency,
          sla-target: sla-target,
          penalty-rate: penalty-rate,
          incentive-rate: incentive-rate,
          message: message,
          created-at: stacks-block-height,
          accepted: none
        }
      )
      (var-set proposal-counter pid)
      ;; move status to negotiation
      (map-set contracts { id: contract-id } (merge c { status: "negotiation", updated-at: stacks-block-height }))
      (ok pid)
    )
  )
)

;; Accept a proposal and update the contract terms
(define-public (accept-proposal (proposal-id uint))
  (let ((p (unwrap! (map-get? proposals { id: proposal-id }) ERR-PROPOSAL-NOT-FOUND)))
    (let ((c (unwrap! (map-get? contracts { id: (get contract-id p) }) ERR-CONTRACT-NOT-FOUND)))
      (asserts! (or (is-eq tx-sender (get buyer c)) (is-eq tx-sender (get vendor c))) ERR-NOT-AUTHORIZED)
      (asserts! (not (is-eq (get status c) "terminated")) ERR-ALREADY-FINAL)
      (map-set proposals { id: proposal-id } (merge p { accepted: (some true) }))
      (map-set contracts { id: (get contract-id p) }
        (merge c {
          base-price: (get price p),
          currency: (get currency p),
          sla-target: (get sla-target p),
          penalty-rate: (get penalty-rate p),
          incentive-rate: (get incentive-rate p),
          status: "active",
          updated-at: stacks-block-height
        })
      )
      (ok true)
    )
  )
)

;; Propose an amendment to an active contract
(define-public (propose-amendment
  (contract-id uint)
  (field (string-ascii 40))
  (old-value (string-ascii 200))
  (new-value (string-ascii 200))
  (reason (string-ascii 300))
)
  (let ((c (unwrap! (map-get? contracts { id: contract-id }) ERR-CONTRACT-NOT-FOUND)))
    (asserts! (or (is-eq tx-sender (get buyer c)) (is-eq tx-sender (get vendor c))) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status c) "active") ERR-INVALID-PARAM)
    (let ((aid (+ (var-get amendment-counter) u1)))
      (map-set amendments { id: aid }
        {
          contract-id: contract-id,
          proposer: tx-sender,
          field: field,
          old-value: old-value,
          new-value: new-value,
          reason: reason,
          created-at: stacks-block-height,
          applied: false
        }
      )
      (var-set amendment-counter aid)
      (ok aid)
    )
  )
)

;; Apply an amendment (requires the other party to apply)
(define-public (apply-amendment (amendment-id uint))
  (let ((a (unwrap! (map-get? amendments { id: amendment-id }) ERR-PROPOSAL-NOT-FOUND)))
    (let ((c (unwrap! (map-get? contracts { id: (get contract-id a) }) ERR-CONTRACT-NOT-FOUND)))
      ;; Only the counterparty (not the proposer) may apply
      (asserts! (not (is-eq tx-sender (get proposer a))) ERR-NOT-AUTHORIZED)
      (asserts! (is-eq (get status c) "active") ERR-INVALID-PARAM)
      (map-set amendments { id: amendment-id } (merge a { applied: true }))
      ;; Apply amendment as an auditable record and touch updated-at (values can be operationalized off-chain)
      (map-set contracts { id: (get contract-id a) } (merge c { updated-at: stacks-block-height }))
      (ok true)
    )
  )
)

;; Read-only accessors
(define-read-only (get-contract (id uint)) (map-get? contracts { id: id }))
(define-read-only (get-proposal (id uint)) (map-get? proposals { id: id }))
(define-read-only (get-amendment (id uint)) (map-get? amendments { id: id }))
