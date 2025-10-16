;; Vendor Performance Evaluator
;; Evaluate vendor performance and service quality, track delivery metrics,
;; assess reliability scores, manage performance reviews, and identify improvement opportunities

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-VENDOR-EXISTS (err u101))
(define-constant ERR-VENDOR-NOT-FOUND (err u102))
(define-constant ERR-INVALID-PARAM (err u103))
(define-constant ERR-REVIEW-NOT-FOUND (err u104))

;; Owner (set at deploy time to contract deployer)
(define-data-var owner principal tx-sender)

;; Global thresholds
(define-data-var min-on-time-rate uint u70)
(define-data-var min-quality-score uint u70)

;; Counters
(define-data-var vendor-counter uint u0)
(define-data-var review-counter uint u0)

;; Vendor core profile
(define-map vendors
  { id: uint }
  {
    address: principal,
    name: (string-ascii 100),
    category: (string-ascii 50),
    registered-at: uint,
    active: bool,
    on-time-rate: uint,          ;; 0..100
    quality-score: uint,         ;; 0..100
    reliability-score: uint,     ;; 0..100
    composite-score: uint,       ;; 0..100
    total-deliveries: uint,
    delayed-deliveries: uint,
    returns-count: uint
  }
)

;; Reverse lookup to prevent duplicates
(define-map vendor-by-address principal uint)

;; Performance reviews per vendor
(define-map performance-reviews
  { review-id: uint }
  {
    vendor-id: uint,
    reviewer: principal,
    review-period: (string-ascii 20),
    on-time-rate: uint,
    quality-score: uint,
    reliability-score: uint,
    notes: (string-ascii 500),
    created-at: uint
  }
)

;; Improvement recommendations per vendor
(define-map improvement-recommendations
  { vendor-id: uint, rec-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 400),
    priority: uint,                ;; 1..5
    created-at: uint,
    resolved: bool,
    resolved-at: uint
  }
)

;; Access control helpers
(define-read-only (get-owner)
  (var-get owner)
)

(define-private (is-owner (who principal))
  (is-eq who (var-get owner))
)

;; Register a new vendor
(define-public (register-vendor (name (string-ascii 100)) (category (string-ascii 50)))
  (begin
    (asserts! (> (len name) u0) ERR-INVALID-PARAM)
    (asserts! (> (len category) u0) ERR-INVALID-PARAM)
    (match (map-get? vendor-by-address tx-sender)
      existing (err u999) ;; vendor already registered from this principal
      (let (
        (next-id (+ (var-get vendor-counter) u1))
      )
        (map-set vendors { id: next-id }
          {
            address: tx-sender,
            name: name,
            category: category,
            registered-at: stacks-block-height,
            active: true,
            on-time-rate: u100,
            quality-score: u100,
            reliability-score: u100,
            composite-score: u100,
            total-deliveries: u0,
            delayed-deliveries: u0,
            returns-count: u0
          }
        )
        (map-set vendor-by-address tx-sender next-id)
        (var-set vendor-counter next-id)
        (ok next-id)
      )
    )
  )
)

;; Record delivery outcome to update simple KPIs
(define-public (record-delivery (vendor-id uint) (delivered-on-time bool) (returned bool))
  (let (
    (v (unwrap! (map-get? vendors { id: vendor-id }) ERR-VENDOR-NOT-FOUND))
    (new-total (+ (get total-deliveries v) u1))
    (new-delays (+ (get delayed-deliveries v) (if delivered-on-time u0 u1)))
    (new-returns (+ (get returns-count v) (if returned u1 u0)))
    (on-time (/ (* (- new-total new-delays) u100) new-total))
    (quality (/ (* (- u100 (* new-returns u5)) u1) u1)) ;; crude heuristic
    (reliability (/ (+ on-time quality) u2))
    (composite (/ (+ on-time quality reliability) u3))
  )
    (map-set vendors { id: vendor-id }
      (merge v {
        total-deliveries: new-total,
        delayed-deliveries: new-delays,
        returns-count: new-returns,
        on-time-rate: on-time,
        quality-score: quality,
        reliability-score: reliability,
        composite-score: composite
      })
    )
    (ok composite)
  )
)

;; Submit a structured performance review
(define-public (submit-review
  (vendor-id uint)
  (review-period (string-ascii 20))
  (on-time-rate uint)
  (quality-score uint)
  (reliability-score uint)
  (notes (string-ascii 500))
)
  (let (
    (v (unwrap! (map-get? vendors { id: vendor-id }) ERR-VENDOR-NOT-FOUND))
  )
    (asserts! (<= on-time-rate u100) ERR-INVALID-PARAM)
    (asserts! (<= quality-score u100) ERR-INVALID-PARAM)
    (asserts! (<= reliability-score u100) ERR-INVALID-PARAM)
    (let (
      (rid (+ (var-get review-counter) u1))
      (composite (/ (+ on-time-rate quality-score reliability-score) u3))
    )
      (map-set performance-reviews { review-id: rid }
        {
          vendor-id: vendor-id,
          reviewer: tx-sender,
          review-period: review-period,
          on-time-rate: on-time-rate,
          quality-score: quality-score,
          reliability-score: reliability-score,
          notes: notes,
          created-at: stacks-block-height
        }
      )
      (var-set review-counter rid)
      ;; update vendor rolling scores with simple average of last and new
      (let (
        (new-on (/ (+ (get on-time-rate v) on-time-rate) u2))
        (new-qs (/ (+ (get quality-score v) quality-score) u2))
        (new-rs (/ (+ (get reliability-score v) reliability-score) u2))
        (new-comp (/ (+ (get composite-score v) composite) u2))
      )
        (map-set vendors { id: vendor-id }
          (merge v {
            on-time-rate: new-on,
            quality-score: new-qs,
            reliability-score: new-rs,
            composite-score: new-comp
          })
        )
      )
      (ok rid)
    )
  )
)

;; Add an improvement recommendation
(define-public (add-recommendation
  (vendor-id uint)
  (rec-id uint)
  (title (string-ascii 100))
  (description (string-ascii 400))
  (priority uint)
)
  (let (
    (v (unwrap! (map-get? vendors { id: vendor-id }) ERR-VENDOR-NOT-FOUND))
  )
    (asserts! (and (> (len title) u0) (> (len description) u0)) ERR-INVALID-PARAM)
    (asserts! (and (>= priority u1) (<= priority u5)) ERR-INVALID-PARAM)
    (map-set improvement-recommendations { vendor-id: vendor-id, rec-id: rec-id }
      {
        title: title,
        description: description,
        priority: priority,
        created-at: stacks-block-height,
        resolved: false,
        resolved-at: u0
      }
    )
    (ok true)
  )
)

;; Mark recommendation resolved
(define-public (resolve-recommendation (vendor-id uint) (rec-id uint))
  (let (
    (rec (map-get? improvement-recommendations { vendor-id: vendor-id, rec-id: rec-id }))
  )
    (match rec
      r (begin
          (map-set improvement-recommendations { vendor-id: vendor-id, rec-id: rec-id }
            (merge r { resolved: true, resolved-at: stacks-block-height })
          )
          (ok true)
        )
      (err ERR-REVIEW-NOT-FOUND)
    )
  )
)

;; Compute compliance health for a vendor
(define-read-only (get-compliance-health (vendor-id uint))
  (let (
    (v (map-get? vendors { id: vendor-id }))
  )
    (match v
      vendor
        (let (
          (meets-on (>= (get on-time-rate vendor) (var-get min-on-time-rate)))
          (meets-qs (>= (get quality-score vendor) (var-get min-quality-score)))
          (score (get composite-score vendor))
        )
          (some { meets-on-time: meets-on, meets-quality: meets-qs, composite-score: score })
        )
      none
    )
  )
)

;; Get vendor data
(define-read-only (get-vendor (vendor-id uint))
  (map-get? vendors { id: vendor-id })
)

;; Get vendor id by address
(define-read-only (get-vendor-id (addr principal))
  (map-get? vendor-by-address addr)
)

;; Get review
(define-read-only (get-review (review-id uint))
  (map-get? performance-reviews { review-id: review-id })
)

;; Get recommendation
(define-read-only (get-recommendation (vendor-id uint) (rec-id uint))
  (map-get? improvement-recommendations { vendor-id: vendor-id, rec-id: rec-id })
)
