;; relaxation-performance-tracker
;; Gamifies rest time with KPIs, OKRs, and quarterly leisure reviews

;; Error constants
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-already-exists (err u202))
(define-constant err-invalid-session (err u203))
(define-constant err-insufficient-rest (err u204))
(define-constant err-performance-declined (err u205))
(define-constant err-invalid-metrics (err u206))
(define-constant err-unauthorized (err u207))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var session-counter uint u0)
(define-data-var total-rest-hours uint u0)
(define-data-var global-efficiency-standard uint u80)

;; Rest quality levels
(define-constant quality-poor u1)
(define-constant quality-average u2)
(define-constant quality-good u3)
(define-constant quality-excellent u4)
(define-constant quality-transcendent u5)

;; Performance thresholds
(define-constant min-efficiency-threshold u60)
(define-constant max-efficiency-threshold u100)
(define-constant optimization-target u85)

;; Relaxation session tracking
(define-map relaxation-sessions
  { session-id: uint }
  {
    user: principal,
    activity-type: (string-ascii 64),
    duration-minutes: uint,
    quality-score: uint,
    efficiency-rating: uint,
    stress-reduction: uint,
    productivity-guilt: uint,
    relaxation-roi: uint,
    session-start: uint,
    session-end: uint,
    notes: (string-ascii 256)
  }
)

;; User leisure performance metrics
(define-map user-leisure-metrics
  { user: principal }
  {
    total-sessions: uint,
    average-efficiency: uint,
    total-rest-time: uint,
    rest-consistency: uint,
    optimization-score: uint,
    quarterly-goal: uint,
    current-streak: uint,
    best-streak: uint,
    guilt-accumulation: uint,
    last-review-date: uint
  }
)

;; OKRs for leisure
(define-map leisure-okrs
  { user: principal, quarter: uint }
  {
    relaxation-objective: (string-ascii 128),
    key-result-1: (string-ascii 128),
    key-result-2: (string-ascii 128),
    key-result-3: (string-ascii 128),
    target-efficiency: uint,
    target-hours: uint,
    progress-tracking: uint,
    performance-grade: (string-ascii 8),
    improvement-areas: (string-ascii 256)
  }
)

;; Activity performance benchmarks
(define-map activity-benchmarks
  { activity-type: (string-ascii 64) }
  {
    base-efficiency: uint,
    optimal-duration: uint,
    stress-relief-coefficient: uint,
    guilt-generation-rate: uint,
    improvement-potential: uint
  }
)

;; Wellness reports and analytics
(define-map wellness-reports
  { user: principal, report-id: uint }
  {
    report-period: uint,
    total-relaxation-time: uint,
    efficiency-trend: int,
    performance-variance: uint,
    optimization-recommendations: (string-ascii 512),
    stress-level-improvement: uint,
    productivity-correlation: uint,
    next-review-date: uint
  }
)

;; Read-only functions
(define-read-only (get-session (session-id uint))
  (map-get? relaxation-sessions { session-id: session-id }))

(define-read-only (get-user-metrics (user principal))
  (default-to
    { total-sessions: u0, average-efficiency: u0, total-rest-time: u0,
      rest-consistency: u0, optimization-score: u0, quarterly-goal: u0,
      current-streak: u0, best-streak: u0, guilt-accumulation: u0, 
      last-review-date: u0 }
    (map-get? user-leisure-metrics { user: user })))

(define-read-only (get-leisure-okrs (user principal) (quarter uint))
  (map-get? leisure-okrs { user: user, quarter: quarter }))

(define-read-only (get-wellness-report (user principal) (report-id uint))
  (map-get? wellness-reports { user: user, report-id: report-id }))

;; Public functions
(define-public (log-relaxation-session 
                (activity-type (string-ascii 64))
                (duration-minutes uint) 
                (quality-score uint)
                (notes (string-ascii 256)))
  (let ((session-id (+ (var-get session-counter) u1))
        (efficiency (+ u50 (* quality-score u15)))
        (stress-reduction (* quality-score u15))
        (roi (* duration-minutes quality-score))
        (guilt (+ u20 (/ duration-minutes u60))))
    
    (if (and (<= quality-score quality-transcendent) (> duration-minutes u0))
      (begin
        (map-set relaxation-sessions
          { session-id: session-id }
          {
            user: tx-sender,
            activity-type: activity-type,
            duration-minutes: duration-minutes,
            quality-score: quality-score,
            efficiency-rating: efficiency,
            stress-reduction: stress-reduction,
            productivity-guilt: guilt,
            relaxation-roi: roi,
            session-start: u1,
            session-end: u1,
            notes: notes
          })
        
        (var-set session-counter session-id)
        (var-set total-rest-hours 
          (+ (var-get total-rest-hours) (/ duration-minutes u60)))
        
        (ok session-id))
      (err err-invalid-session))))

(define-public (set-leisure-okrs 
                (quarter uint)
                (objective (string-ascii 128))
                (kr1 (string-ascii 128))
                (kr2 (string-ascii 128))
                (kr3 (string-ascii 128))
                (target-efficiency uint)
                (target-hours uint))
  (begin
    (map-set leisure-okrs
      { user: tx-sender, quarter: quarter }
      {
        relaxation-objective: objective,
        key-result-1: kr1,
        key-result-2: kr2,
        key-result-3: kr3,
        target-efficiency: target-efficiency,
        target-hours: target-hours,
        progress-tracking: u0,
        performance-grade: "TBD",
        improvement-areas: ""
      })
    (ok quarter)))

(define-public (generate-wellness-report (report-id uint))
  (let ((user-data (get-user-metrics tx-sender))
        (recommendations "Optimize your relaxation efficiency"))
    
    (map-set wellness-reports
      { user: tx-sender, report-id: report-id }
      {
        report-period: u2160,
        total-relaxation-time: (get total-rest-time user-data),
        efficiency-trend: 1,
        performance-variance: u20,
        optimization-recommendations: recommendations,
        stress-level-improvement: (get average-efficiency user-data),
        productivity-correlation: u75,
        next-review-date: u2161
      })
    (ok report-id)))

(define-public (optimize-rest-efficiency (activity-type (string-ascii 64)) (target-improvement uint))
  (let ((current-metrics (get-user-metrics tx-sender)))
    
    (map-set activity-benchmarks
      { activity-type: activity-type }
      {
        base-efficiency: (+ u70 target-improvement),
        optimal-duration: u90,
        stress-relief-coefficient: u75,
        guilt-generation-rate: u25,
        improvement-potential: target-improvement
      })
    
    (map-set user-leisure-metrics
      { user: tx-sender }
      (merge current-metrics {
        quarterly-goal: (+ u80 target-improvement),
        last-review-date: u1
      }))
    
    (ok target-improvement)))

(define-public (update-activity-benchmark 
                (activity-type (string-ascii 64))
                (efficiency uint)
                (optimal-duration uint)
                (stress-coefficient uint))
  (begin
    (map-set activity-benchmarks
      { activity-type: activity-type }
      {
        base-efficiency: efficiency,
        optimal-duration: optimal-duration,
        stress-relief-coefficient: stress-coefficient,
        guilt-generation-rate: (- u100 efficiency),
        improvement-potential: (if (< efficiency u90) (- u90 efficiency) u0)
      })
    (ok true)))

;; Private helper functions
(define-private (calculate-relaxation-roi (duration uint) (quality uint) (stress-reduction uint))
  (let ((base-value (* duration quality))
        (efficiency-multiplier (+ u100 (* stress-reduction u10))))
    (/ (* base-value efficiency-multiplier) u100)))

(define-private (generate-productivity-guilt (session-duration uint) (efficiency uint))
  (let ((baseline-guilt u20)
        (duration-factor (/ session-duration u60))
        (efficiency-reduction (if (< efficiency optimization-target)
                               (- optimization-target efficiency)
                               u0)))
    (+ baseline-guilt (* duration-factor u5) efficiency-reduction)))

;; Admin functions
(define-public (update-efficiency-standard (new-standard uint))
  (if (is-eq tx-sender (var-get contract-owner))
    (begin
      (var-set global-efficiency-standard new-standard)
      (ok new-standard))
    (err err-owner-only)))