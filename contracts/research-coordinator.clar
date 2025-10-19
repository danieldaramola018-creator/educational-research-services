;; Educational Research Coordination Platform
;; Manages study design, data collection, statistical analysis, and report writing

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-study-not-found (err u101))
(define-constant err-unauthorized-access (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-insufficient-data (err u104))
(define-constant err-analysis-incomplete (err u105))

;; Data Variables
(define-data-var study-counter uint u0)
(define-data-var dataset-counter uint u0)
(define-data-var analysis-counter uint u0)

;; Data Maps
(define-map research-studies
    { study-id: uint }
    {
        title: (string-ascii 200),
        principal-investigator: principal,
        research-type: (string-ascii 50),
        methodology: (string-ascii 100),
        sample-size: uint,
        status: (string-ascii 20),
        start-date: uint,
        completion-date: uint,
        ethics-approval: bool,
        budget-allocated: uint
    }
)

(define-map datasets
    { dataset-id: uint }
    {
        study-id: uint,
        data-type: (string-ascii 50),
        collection-method: (string-ascii 100),
        sample-count: uint,
        variables-count: uint,
        quality-score: uint,
        collection-date: uint,
        validated: bool
    }
)

(define-map statistical-analyses
    { analysis-id: uint }
    {
        study-id: uint,
        analysis-type: (string-ascii 100),
        statistical-method: (string-ascii 100),
        significance-level: uint,
        effect-size: uint,
        p-value: uint,
        confidence-interval: uint,
        analyst: principal,
        completed: bool
    }
)

(define-map research-reports
    { study-id: uint }
    {
        report-title: (string-ascii 300),
        abstract: (string-ascii 500),
        conclusions: (string-ascii 400),
        recommendations: uint,
        peer-reviewed: bool,
        publication-status: (string-ascii 30),
        report-date: uint
    }
)

(define-map collaborator-permissions
    { user: principal, study-id: uint }
    { role: (string-ascii 30), access-level: uint }
)

;; Public Functions
(define-public (create-research-study (title (string-ascii 200)) (research-type (string-ascii 50)) 
                                     (methodology (string-ascii 100)) (sample-size uint) (budget uint))
    (let
        (
            (study-id (+ (var-get study-counter) u1))
        )
        (map-set research-studies
            { study-id: study-id }
            {
                title: title,
                principal-investigator: tx-sender,
                research-type: research-type,
                methodology: methodology,
                sample-size: sample-size,
                status: "design",
                start-date: stacks-block-height,
                completion-date: u0,
                ethics-approval: false,
                budget-allocated: budget
            }
        )
        
        ;; Grant PI full access
        (map-set collaborator-permissions
            { user: tx-sender, study-id: study-id }
            { role: "principal-investigator", access-level: u100 }
        )
        
        (var-set study-counter study-id)
        (ok study-id)
    )
)

(define-public (approve-ethics (study-id uint))
    (let
        (
            (study (unwrap! (map-get? research-studies { study-id: study-id }) err-study-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set research-studies
            { study-id: study-id }
            (merge study { 
                ethics-approval: true,
                status: "approved"
            })
        )
        
        (ok true)
    )
)

(define-public (collect-data (study-id uint) (data-type (string-ascii 50)) 
                            (collection-method (string-ascii 100)) (sample-count uint) (variables-count uint))
    (let
        (
            (study (unwrap! (map-get? research-studies { study-id: study-id }) err-study-not-found))
            (dataset-id (+ (var-get dataset-counter) u1))
            (user-access (map-get? collaborator-permissions { user: tx-sender, study-id: study-id }))
        )
        (asserts! (or (is-eq (get principal-investigator study) tx-sender)
                     (is-some user-access)) err-unauthorized-access)
        (asserts! (get ethics-approval study) err-invalid-status)
        
        (map-set datasets
            { dataset-id: dataset-id }
            {
                study-id: study-id,
                data-type: data-type,
                collection-method: collection-method,
                sample-count: sample-count,
                variables-count: variables-count,
                quality-score: u0,
                collection-date: stacks-block-height,
                validated: false
            }
        )
        
        ;; Update study status
        (map-set research-studies
            { study-id: study-id }
            (merge study { status: "data-collection" })
        )
        
        (var-set dataset-counter dataset-id)
        (ok dataset-id)
    )
)

(define-public (perform-statistical-analysis (study-id uint) (analysis-type (string-ascii 100)) 
                                            (statistical-method (string-ascii 100)) (significance-level uint))
    (let
        (
            (study (unwrap! (map-get? research-studies { study-id: study-id }) err-study-not-found))
            (analysis-id (+ (var-get analysis-counter) u1))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set statistical-analyses
            { analysis-id: analysis-id }
            {
                study-id: study-id,
                analysis-type: analysis-type,
                statistical-method: statistical-method,
                significance-level: significance-level,
                effect-size: u0,
                p-value: u0,
                confidence-interval: u95,
                analyst: tx-sender,
                completed: false
            }
        )
        
        ;; Update study status
        (map-set research-studies
            { study-id: study-id }
            (merge study { status: "analysis" })
        )
        
        (var-set analysis-counter analysis-id)
        (ok analysis-id)
    )
)

(define-public (complete-analysis (analysis-id uint) (effect-size uint) (p-value uint))
    (let
        (
            (analysis (unwrap! (map-get? statistical-analyses { analysis-id: analysis-id }) err-analysis-incomplete))
        )
        (asserts! (is-eq (get analyst analysis) tx-sender) err-unauthorized-access)
        
        (map-set statistical-analyses
            { analysis-id: analysis-id }
            (merge analysis {
                effect-size: effect-size,
                p-value: p-value,
                completed: true
            })
        )
        
        (ok true)
    )
)

(define-public (generate-research-report (study-id uint) (report-title (string-ascii 300)) 
                                        (abstract (string-ascii 500)) (conclusions (string-ascii 400)) 
                                        (recommendations uint))
    (let
        (
            (study (unwrap! (map-get? research-studies { study-id: study-id }) err-study-not-found))
        )
        (asserts! (is-eq (get principal-investigator study) tx-sender) err-unauthorized-access)
        
        (map-set research-reports
            { study-id: study-id }
            {
                report-title: report-title,
                abstract: abstract,
                conclusions: conclusions,
                recommendations: recommendations,
                peer-reviewed: false,
                publication-status: "draft",
                report-date: stacks-block-height
            }
        )
        
        ;; Update study status
        (map-set research-studies
            { study-id: study-id }
            (merge study { 
                status: "completed",
                completion-date: stacks-block-height
            })
        )
        
        (ok true)
    )
)

(define-public (add-collaborator (study-id uint) (collaborator principal) (role (string-ascii 30)) (access-level uint))
    (let
        (
            (study (unwrap! (map-get? research-studies { study-id: study-id }) err-study-not-found))
        )
        (asserts! (is-eq (get principal-investigator study) tx-sender) err-unauthorized-access)
        
        (map-set collaborator-permissions
            { user: collaborator, study-id: study-id }
            { role: role, access-level: access-level }
        )
        
        (ok true)
    )
)

;; Read-only Functions
(define-read-only (get-research-study (study-id uint))
    (map-get? research-studies { study-id: study-id })
)

(define-read-only (get-dataset (dataset-id uint))
    (map-get? datasets { dataset-id: dataset-id })
)

(define-read-only (get-statistical-analysis (analysis-id uint))
    (map-get? statistical-analyses { analysis-id: analysis-id })
)

(define-read-only (get-research-report (study-id uint))
    (map-get? research-reports { study-id: study-id })
)

(define-read-only (get-collaborator-access (user principal) (study-id uint))
    (map-get? collaborator-permissions { user: user, study-id: study-id })
)

(define-read-only (get-study-counter)
    (var-get study-counter)
)
