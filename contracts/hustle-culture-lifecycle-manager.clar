;; hustle-culture-lifecycle-manager
;; Seamlessly transitions your side hustles into full-time anxiety sources

;; Error constants
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-phase (err u103))
(define-constant err-insufficient-stress (err u104))
(define-constant err-transition-blocked (err u105))
(define-constant err-invalid-amount (err u106))
(define-constant err-unauthorized (err u107))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var hobby-counter uint u0)
(define-data-var total-stress-generated uint u0)

;; Phase constants for hobby lifecycle
(define-constant phase-hobby u1)
(define-constant phase-side-hustle u2)
(define-constant phase-anxiety-source u3)
(define-constant phase-burnout u4)

;; Minimum stress levels for phase transitions
(define-constant min-stress-for-hustle u50)
(define-constant min-stress-for-anxiety u150)
(define-constant max-stress-threshold u500)

;; Data structure for hobby/hustle tracking
(define-map hobby-registry
  { hobby-id: uint }
  {
    owner: principal,
    name: (string-ascii 64),
    description: (string-ascii 256),
    phase: uint,
    stress-level: uint,
    revenue-potential: uint,
    time-invested: uint,
    passion-decay: uint,
    created-at: uint,
    last-updated: uint
  }
)

;; Stress tracking per user
(define-map user-stress-metrics
  { user: principal }
  {
    total-stress: uint,
    active-hustles: uint,
    anxiety-sources: uint,
    burnout-count: uint,
    productivity-guilt: uint,
    last-assessment: uint
  }
)

;; Revenue tracking for monetized activities
(define-map revenue-tracker
  { hobby-id: uint, month: uint }
  {
    projected-income: uint,
    actual-income: uint,
    expenses: uint,
    stress-cost: uint,
    roi-anxiety: uint
  }
)

;; Passion decay formula coefficients
(define-map passion-decay-factors
  { activity-type: (string-ascii 32) }
  {
    base-decay-rate: uint,
    monetization-multiplier: uint,
    pressure-coefficient: uint
  }
)

;; Read-only functions
(define-read-only (get-hobby (hobby-id uint))
  (map-get? hobby-registry { hobby-id: hobby-id }))

(define-read-only (get-user-stress (user principal))
  (default-to
    { total-stress: u0, active-hustles: u0, anxiety-sources: u0, 
      burnout-count: u0, productivity-guilt: u0, last-assessment: u0 }
    (map-get? user-stress-metrics { user: user })))

(define-read-only (get-revenue-data (hobby-id uint) (month uint))
  (map-get? revenue-tracker { hobby-id: hobby-id, month: month }))

;; Public functions
(define-public (register-hobby (name (string-ascii 64)) (description (string-ascii 256)) (activity-type (string-ascii 32)))
  (let ((hobby-id (+ (var-get hobby-counter) u1)))
    (map-set hobby-registry
      { hobby-id: hobby-id }
      {
        owner: tx-sender,
        name: name,
        description: description,
        phase: phase-hobby,
        stress-level: u10,
        revenue-potential: u0,
        time-invested: u0,
        passion-decay: u0,
        created-at: u1,
        last-updated: u1
      })
    (var-set hobby-counter hobby-id)
    (ok hobby-id)))

(define-public (upgrade-to-hustle (hobby-id uint) (revenue-target uint))
  (match (map-get? hobby-registry { hobby-id: hobby-id })
    hobby-data
    (if (is-eq (get owner hobby-data) tx-sender)
      (let ((current-stress (get stress-level hobby-data))
            (new-stress (+ current-stress u40)))
        (if (>= current-stress min-stress-for-hustle)
          (begin
            (map-set hobby-registry
              { hobby-id: hobby-id }
              (merge hobby-data {
                phase: phase-side-hustle,
                stress-level: new-stress,
                revenue-potential: revenue-target,
                last-updated: u1
              }))
            (var-set total-stress-generated 
              (+ (var-get total-stress-generated) new-stress))
            (ok hobby-id))
          (err err-insufficient-stress)))
      (err err-unauthorized))
    (err err-not-found)))

(define-public (promote-to-anxiety (hobby-id uint) (monthly-pressure uint))
  (match (map-get? hobby-registry { hobby-id: hobby-id })
    hobby-data
    (if (is-eq (get owner hobby-data) tx-sender)
      (let ((current-stress (get stress-level hobby-data))
            (anxiety-boost (* monthly-pressure u3))
            (new-stress (+ current-stress anxiety-boost)))
        (if (>= current-stress min-stress-for-anxiety)
          (begin
            (map-set hobby-registry
              { hobby-id: hobby-id }
              (merge hobby-data {
                phase: phase-anxiety-source,
                stress-level: new-stress,
                last-updated: u1
              }))
            (map-set revenue-tracker
              { hobby-id: hobby-id, month: u1 }
              {
                projected-income: monthly-pressure,
                actual-income: u0,
                expenses: (/ monthly-pressure u4),
                stress-cost: new-stress,
                roi-anxiety: (/ (* new-stress u100) monthly-pressure)
              })
            (var-set total-stress-generated 
              (+ (var-get total-stress-generated) anxiety-boost))
            (ok hobby-id))
          (err err-insufficient-stress)))
      (err err-unauthorized))
    (err err-not-found)))

(define-public (record-burnout (hobby-id uint))
  (match (map-get? hobby-registry { hobby-id: hobby-id })
    hobby-data
    (if (is-eq (get owner hobby-data) tx-sender)
      (let ((current-stress (get stress-level hobby-data)))
        (if (>= current-stress max-stress-threshold)
          (begin
            (map-set hobby-registry
              { hobby-id: hobby-id }
              (merge hobby-data {
                phase: phase-burnout,
                stress-level: (/ current-stress u2),
                last-updated: u1
              }))
            (ok "Burnout recorded - time to find a new hobby to monetize!"))
          (err err-invalid-phase)))
      (err err-unauthorized))
    (err err-not-found)))

(define-public (update-time-investment (hobby-id uint) (hours uint))
  (match (map-get? hobby-registry { hobby-id: hobby-id })
    hobby-data
    (if (is-eq (get owner hobby-data) tx-sender)
      (let ((new-time (+ (get time-invested hobby-data) hours))
            (stress-increase (/ hours u4)))
        (map-set hobby-registry
          { hobby-id: hobby-id }
          (merge hobby-data {
            time-invested: new-time,
            stress-level: (+ (get stress-level hobby-data) stress-increase),
            last-updated: u1
          }))
        (ok new-time))
      (err err-unauthorized))
    (err err-not-found)))

;; Helper function to update user stress metrics
(define-private (update-user-stress (user principal) (stress-delta uint) (hustle-delta uint))
  (let ((current-data (get-user-stress user)))
    (map-set user-stress-metrics
      { user: user }
      {
        total-stress: (+ (get total-stress current-data) stress-delta),
        active-hustles: (+ (get active-hustles current-data) hustle-delta),
        anxiety-sources: (get anxiety-sources current-data),
        burnout-count: (get burnout-count current-data),
        productivity-guilt: (+ (get productivity-guilt current-data) (/ stress-delta u10)),
        last-assessment: u1
      })))

(define-private (update-anxiety-sources (user principal))
  (let ((current-data (get-user-stress user)))
    (map-set user-stress-metrics
      { user: user }
      (merge current-data {
        anxiety-sources: (+ (get anxiety-sources current-data) u1),
        last-assessment: u1
      }))))

(define-private (increment-burnout-count (user principal))
  (let ((current-data (get-user-stress user)))
    (map-set user-stress-metrics
      { user: user }
      (merge current-data {
        burnout-count: (+ (get burnout-count current-data) u1),
        last-assessment: u1
      }))))