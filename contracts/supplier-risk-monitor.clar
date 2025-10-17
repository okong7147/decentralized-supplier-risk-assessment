;; Supplier Risk Monitor
;; Monitors supplier risk factors and financial health, tracks operational performance,
;; assesses compliance status, identifies risk indicators, and provides early warning alerts

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u500))
(define-constant ERR_SUPPLIER_NOT_FOUND (err u501))
(define-constant ERR_INVALID_DATA (err u502))
(define-constant ERR_RISK_ASSESSMENT_EXISTS (err u503))
(define-constant ERR_INVALID_SCORE (err u504))
(define-constant ERR_ASSESSMENT_LOCKED (err u505))
(define-constant ERR_INVALID_STATUS (err u506))
(define-constant ERR_THRESHOLD_EXCEEDED (err u507))
(define-constant ERR_INSUFFICIENT_DATA (err u508))

;; Data Variables
(define-data-var supplier-counter uint u0)
(define-data-var assessment-counter uint u0)
(define-data-var high-risk-suppliers uint u0)
(define-data-var total-risk-score uint u0)

;; Data Maps
(define-map supplier-registry
    { supplier-id: uint }
    {
        company-name: (string-ascii 100),
        business-address: (string-ascii 200),
        registration-number: (string-ascii 50),
        industry-sector: (string-ascii 50),
        company-size: (string-ascii 20),
        years-in-business: uint,
        primary-contact: principal,
        certification-status: (string-ascii 30),
        compliance-score: uint,
        current-risk-level: (string-ascii 20),
        last-assessment: uint,
        status: (string-ascii 20),
        registered-at: uint
    }
)

(define-map financial-metrics
    { supplier-id: uint }
    {
        annual-revenue: uint,
        profit-margin: uint,
        debt-to-equity-ratio: uint,
        current-ratio: uint,
        cash-flow-status: (string-ascii 20),
        credit-rating: (string-ascii 10),
        payment-history-score: uint,
        financial-stability-score: uint,
        bankruptcy-risk-score: uint,
        last-financial-update: uint
    }
)

(define-map operational-metrics
    { supplier-id: uint }
    {
        production-capacity: uint,
        capacity-utilization: uint,
        quality-score: uint,
        delivery-performance: uint,
        defect-rate: uint,
        on-time-delivery-rate: uint,
        order-fulfillment-rate: uint,
        customer-satisfaction-score: uint,
        operational-risk-score: uint,
        last-operational-update: uint
    }
)

(define-map risk-assessments
    { assessment-id: uint }
    {
        supplier-id: uint,
        assessor: principal,
        assessment-date: uint,
        financial-risk-score: uint,
        operational-risk-score: uint,
        compliance-risk-score: uint,
        geographic-risk-score: uint,
        overall-risk-score: uint,
        risk-level: (string-ascii 20),
        risk-factors: (string-ascii 300),
        recommendations: (string-ascii 400),
        next-review-date: uint,
        status: (string-ascii 20)
    }
)

(define-map compliance-tracking
    { supplier-id: uint }
    {
        regulatory-compliance: uint,
        environmental-compliance: uint,
        safety-compliance: uint,
        quality-certifications: uint,
        audit-score: uint,
        violations-count: uint,
        corrective-actions: uint,
        compliance-trend: (string-ascii 20),
        last-audit-date: uint,
        next-audit-date: uint
    }
)

(define-map early-warning-alerts
    { alert-id: uint }
    {
        supplier-id: uint,
        alert-type: (string-ascii 30),
        severity-level: (string-ascii 20),
        description: (string-ascii 300),
        triggered-by: (string-ascii 50),
        alert-date: uint,
        acknowledged: bool,
        resolved: bool,
        resolution-notes: (string-ascii 200)
    }
)

;; Authorization Functions
(define-private (is-authorized (user principal))
    (is-eq user CONTRACT_OWNER)
)

(define-private (is-supplier-contact (supplier-id uint) (user principal))
    (match (map-get? supplier-registry { supplier-id: supplier-id })
        supplier (is-eq (get primary-contact supplier) user)
        false
    )
)

;; Utility Functions
(define-private (calculate-overall-risk-score (financial uint) (operational uint) (compliance uint) (geographic uint))
    (/ (+ (* financial u30) (* operational u30) (* compliance u25) (* geographic u15)) u100)
)

(define-private (determine-risk-level (score uint))
    (if (<= score u30)
        "low"
        (if (<= score u60)
            "medium"
            (if (<= score u80)
                "high"
                "critical"
            )
        )
    )
)

(define-private (should-trigger-alert (risk-score uint) (previous-score uint))
    (or (> risk-score u80) (> (- risk-score previous-score) u20))
)

;; Public Functions

;; Register a new supplier
(define-public (register-supplier
    (company-name (string-ascii 100))
    (business-address (string-ascii 200))
    (registration-number (string-ascii 50))
    (industry-sector (string-ascii 50))
    (company-size (string-ascii 20))
    (years-in-business uint)
    )
    (let (
        (supplier-id (+ (var-get supplier-counter) u1))
    )
        (asserts! (> years-in-business u0) ERR_INVALID_DATA)
        
        (var-set supplier-counter supplier-id)
        
        (map-set supplier-registry
            { supplier-id: supplier-id }
            {
                company-name: company-name,
                business-address: business-address,
                registration-number: registration-number,
                industry-sector: industry-sector,
                company-size: company-size,
                years-in-business: years-in-business,
                primary-contact: tx-sender,
                certification-status: "pending-verification",
                compliance-score: u50,
                current-risk-level: "medium",
                last-assessment: u0,
                status: "active",
                registered-at: block-height
            }
        )
        
        ;; Initialize basic financial metrics
        (map-set financial-metrics
            { supplier-id: supplier-id }
            {
                annual-revenue: u0,
                profit-margin: u0,
                debt-to-equity-ratio: u0,
                current-ratio: u100,
                cash-flow-status: "stable",
                credit-rating: "B",
                payment-history-score: u70,
                financial-stability-score: u60,
                bankruptcy-risk-score: u20,
                last-financial-update: block-height
            }
        )
        
        (print { event: "supplier-registered", supplier-id: supplier-id, company-name: company-name })
        (ok supplier-id)
    )
)

;; Update financial metrics
(define-public (update-financial-metrics
    (supplier-id uint)
    (annual-revenue uint)
    (profit-margin uint)
    (debt-to-equity-ratio uint)
    (current-ratio uint)
    (credit-rating (string-ascii 10))
    )
    (let (
        (supplier (unwrap! (map-get? supplier-registry { supplier-id: supplier-id }) ERR_SUPPLIER_NOT_FOUND))
        (stability-score (if (and (> profit-margin u10) (< debt-to-equity-ratio u50)) u80 u40))
        (bankruptcy-risk (if (< current-ratio u50) u80 u20))
    )
        (asserts! (or (is-supplier-contact supplier-id tx-sender) (is-authorized tx-sender)) ERR_UNAUTHORIZED)
        (asserts! (> annual-revenue u0) ERR_INVALID_DATA)
        
        (map-set financial-metrics
            { supplier-id: supplier-id }
            {
                annual-revenue: annual-revenue,
                profit-margin: profit-margin,
                debt-to-equity-ratio: debt-to-equity-ratio,
                current-ratio: current-ratio,
                cash-flow-status: (if (> current-ratio u100) "positive" "negative"),
                credit-rating: credit-rating,
                payment-history-score: u70,
                financial-stability-score: stability-score,
                bankruptcy-risk-score: bankruptcy-risk,
                last-financial-update: block-height
            }
        )
        
        (print { event: "financial-metrics-updated", supplier-id: supplier-id, stability-score: stability-score })
        (ok true)
    )
)

;; Update operational metrics
(define-public (update-operational-metrics
    (supplier-id uint)
    (production-capacity uint)
    (capacity-utilization uint)
    (quality-score uint)
    (delivery-performance uint)
    (defect-rate uint)
    )
    (let (
        (supplier (unwrap! (map-get? supplier-registry { supplier-id: supplier-id }) ERR_SUPPLIER_NOT_FOUND))
        (operational-risk (if (and (> quality-score u80) (< defect-rate u5)) u20 u70))
    )
        (asserts! (or (is-supplier-contact supplier-id tx-sender) (is-authorized tx-sender)) ERR_UNAUTHORIZED)
        (asserts! (and (<= capacity-utilization u100) (<= quality-score u100)) ERR_INVALID_DATA)
        
        (map-set operational-metrics
            { supplier-id: supplier-id }
            {
                production-capacity: production-capacity,
                capacity-utilization: capacity-utilization,
                quality-score: quality-score,
                delivery-performance: delivery-performance,
                defect-rate: defect-rate,
                on-time-delivery-rate: delivery-performance,
                order-fulfillment-rate: (if (> capacity-utilization u80) u90 u70),
                customer-satisfaction-score: quality-score,
                operational-risk-score: operational-risk,
                last-operational-update: block-height
            }
        )
        
        (print { event: "operational-metrics-updated", supplier-id: supplier-id, operational-risk: operational-risk })
        (ok true)
    )
)

;; Conduct risk assessment
(define-public (conduct-risk-assessment
    (supplier-id uint)
    (financial-risk-score uint)
    (operational-risk-score uint)
    (compliance-risk-score uint)
    (geographic-risk-score uint)
    )
    (let (
        (assessment-id (+ (var-get assessment-counter) u1))
        (supplier (unwrap! (map-get? supplier-registry { supplier-id: supplier-id }) ERR_SUPPLIER_NOT_FOUND))
        (overall-score (calculate-overall-risk-score financial-risk-score operational-risk-score compliance-risk-score geographic-risk-score))
        (risk-level (determine-risk-level overall-score))
    )
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        (asserts! (and (<= financial-risk-score u100) (<= operational-risk-score u100)) ERR_INVALID_SCORE)
        
        (var-set assessment-counter assessment-id)
        (var-set total-risk-score (+ (var-get total-risk-score) overall-score))
        
        (if (> overall-score u70)
            (var-set high-risk-suppliers (+ (var-get high-risk-suppliers) u1))
            true
        )
        
        (map-set risk-assessments
            { assessment-id: assessment-id }
            {
                supplier-id: supplier-id,
                assessor: tx-sender,
                assessment-date: block-height,
                financial-risk-score: financial-risk-score,
                operational-risk-score: operational-risk-score,
                compliance-risk-score: compliance-risk-score,
                geographic-risk-score: geographic-risk-score,
                overall-risk-score: overall-score,
                risk-level: risk-level,
                risk-factors: "Multi-factor risk analysis completed",
                recommendations: "Monitor high-risk areas and implement mitigation strategies",
                next-review-date: (+ block-height u30),
                status: "completed"
            }
        )
        
        ;; Update supplier registry with current risk level
        (map-set supplier-registry
            { supplier-id: supplier-id }
            (merge supplier { current-risk-level: risk-level, last-assessment: block-height })
        )
        
        ;; Check if alert should be triggered
        (if (should-trigger-alert overall-score u50)
            (begin
                (unwrap-panic (trigger-early-warning-alert supplier-id "high-risk-detected" "high" "Elevated risk score detected"))
                true
            )
            true
        )
        
        (print { event: "risk-assessment-completed", assessment-id: assessment-id, supplier-id: supplier-id, overall-score: overall-score })
        (ok assessment-id)
    )
)

;; Trigger early warning alert
(define-public (trigger-early-warning-alert
    (supplier-id uint)
    (alert-type (string-ascii 30))
    (severity-level (string-ascii 20))
    (description (string-ascii 300))
    )
    (let (
        (alert-id (+ (var-get assessment-counter) u5000))
        (supplier (unwrap! (map-get? supplier-registry { supplier-id: supplier-id }) ERR_SUPPLIER_NOT_FOUND))
    )
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        
        (map-set early-warning-alerts
            { alert-id: alert-id }
            {
                supplier-id: supplier-id,
                alert-type: alert-type,
                severity-level: severity-level,
                description: description,
                triggered-by: "risk-assessment",
                alert-date: block-height,
                acknowledged: false,
                resolved: false,
                resolution-notes: ""
            }
        )
        
        (print { event: "early-warning-triggered", alert-id: alert-id, supplier-id: supplier-id, severity: severity-level })
        (ok alert-id)
    )
)

;; Update compliance tracking
(define-public (update-compliance-tracking
    (supplier-id uint)
    (regulatory-compliance uint)
    (environmental-compliance uint)
    (safety-compliance uint)
    (violations-count uint)
    )
    (let (
        (supplier (unwrap! (map-get? supplier-registry { supplier-id: supplier-id }) ERR_SUPPLIER_NOT_FOUND))
        (audit-score (/ (+ regulatory-compliance environmental-compliance safety-compliance) u3))
    )
        (asserts! (or (is-supplier-contact supplier-id tx-sender) (is-authorized tx-sender)) ERR_UNAUTHORIZED)
        (asserts! (and (<= regulatory-compliance u100) (<= environmental-compliance u100)) ERR_INVALID_DATA)
        
        (map-set compliance-tracking
            { supplier-id: supplier-id }
            {
                regulatory-compliance: regulatory-compliance,
                environmental-compliance: environmental-compliance,
                safety-compliance: safety-compliance,
                quality-certifications: u5,
                audit-score: audit-score,
                violations-count: violations-count,
                corrective-actions: (if (> violations-count u0) violations-count u0),
                compliance-trend: (if (> audit-score u70) "improving" "declining"),
                last-audit-date: block-height,
                next-audit-date: (+ block-height u90)
            }
        )
        
        (print { event: "compliance-updated", supplier-id: supplier-id, audit-score: audit-score })
        (ok true)
    )
)

;; Acknowledge alert
(define-public (acknowledge-alert (alert-id uint) (resolution-notes (string-ascii 200)))
    (let (
        (alert (unwrap! (map-get? early-warning-alerts { alert-id: alert-id }) ERR_INVALID_DATA))
    )
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        
        (map-set early-warning-alerts
            { alert-id: alert-id }
            (merge alert { acknowledged: true, resolved: true, resolution-notes: resolution-notes })
        )
        
        (print { event: "alert-acknowledged", alert-id: alert-id })
        (ok true)
    )
)

;; Read-only functions

(define-read-only (get-supplier (supplier-id uint))
    (map-get? supplier-registry { supplier-id: supplier-id })
)

(define-read-only (get-financial-metrics (supplier-id uint))
    (map-get? financial-metrics { supplier-id: supplier-id })
)

(define-read-only (get-operational-metrics (supplier-id uint))
    (map-get? operational-metrics { supplier-id: supplier-id })
)

(define-read-only (get-risk-assessment (assessment-id uint))
    (map-get? risk-assessments { assessment-id: assessment-id })
)

(define-read-only (get-compliance-tracking (supplier-id uint))
    (map-get? compliance-tracking { supplier-id: supplier-id })
)

(define-read-only (get-early-warning-alert (alert-id uint))
    (map-get? early-warning-alerts { alert-id: alert-id })
)

(define-read-only (get-total-suppliers)
    (var-get supplier-counter)
)

(define-read-only (get-high-risk-suppliers)
    (var-get high-risk-suppliers)
)

(define-read-only (get-average-risk-score)
    (if (> (var-get assessment-counter) u0)
        (/ (var-get total-risk-score) (var-get assessment-counter))
        u0
    )
)
