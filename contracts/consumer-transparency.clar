;; consumer-transparency
;; Consumer access to seafood history, sustainability info, mercury warnings, and fraud reporting

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u800))
(define-constant err-not-found (err u801))
(define-constant err-unauthorized (err u802))
(define-constant err-invalid-data (err u803))

;; Data Variables
(define-data-var trace-request-nonce uint u0)
(define-data-var report-nonce uint u0)
(define-data-var alert-nonce uint u0)

;; Mercury levels
(define-constant mercury-low u0)
(define-constant mercury-moderate u1)
(define-constant mercury-high u2)

;; Report severity
(define-constant severity-low u0)
(define-constant severity-medium u1)
(define-constant severity-high u2)
(define-constant severity-critical u3)

;; Data Maps
(define-map trace-requests
    { request-id: uint }
    {
        consumer: principal,
        catch-id: uint,
        requested-at: uint,
        trace-data: (optional (string-ascii 500))
    }
)

(define-map species-info
    { species: (string-ascii 100) }
    {
        common-name: (string-ascii 100),
        scientific-name: (string-ascii 100),
        stock-status: (string-ascii 50),
        mercury-level: uint,
        consumption-warning: (optional (string-ascii 300)),
        seasonal-availability: (string-ascii 200),
        recommended-serving: (string-ascii 100)
    }
)

(define-map sustainability-info
    { catch-id: uint }
    {
        fishing-method: (string-ascii 100),
        bycatch-info: (string-ascii 200),
        ecosystem-impact: (string-ascii 300),
        certification: (optional (string-ascii 100)),
        stock-healthy: bool,
        overfished: bool
    }
)

(define-map consumer-education
    { education-id: uint }
    {
        topic: (string-ascii 100),
        content: (string-ascii 500),
        resource-link: (string-ascii 200),
        created-at: uint
    }
)

(define-map illegal-fishing-reports
    { report-id: uint }
    {
        catch-id: uint,
        reporter: principal,
        violation-type: (string-ascii 100),
        description: (string-ascii 500),
        severity: uint,
        investigated: bool,
        confirmed: bool,
        reported-at: uint
    }
)

(define-map fisher-profiles
    { vessel-id: (string-ascii 50) }
    {
        fisher-name: (string-ascii 100),
        location: (string-ascii 100),
        story: (string-ascii 500),
        certifications: (string-ascii 200),
        contact-available: bool
    }
)

(define-map consumer-alerts
    { alert-id: uint }
    {
        alert-type: (string-ascii 50),
        species: (string-ascii 100),
        message: (string-ascii 500),
        severity: uint,
        active: bool,
        created-at: uint
    }
)

(define-map seasonal-recommendations
    { species: (string-ascii 100), season: uint }
    {
        available: bool,
        reason: (string-ascii 200),
        alternative-species: (optional (string-ascii 100))
    }
)

;; Read-only functions
(define-read-only (get-trace-request (request-id uint))
    (map-get? trace-requests { request-id: request-id })
)

(define-read-only (get-species-info (species (string-ascii 100)))
    (map-get? species-info { species: species })
)

(define-read-only (get-sustainability-info (catch-id uint))
    (map-get? sustainability-info { catch-id: catch-id })
)

(define-read-only (get-fisher-profile (vessel-id (string-ascii 50)))
    (map-get? fisher-profiles { vessel-id: vessel-id })
)

(define-read-only (get-illegal-report (report-id uint))
    (map-get? illegal-fishing-reports { report-id: report-id })
)

(define-read-only (get-consumer-alert (alert-id uint))
    (map-get? consumer-alerts { alert-id: alert-id })
)

;; Public functions

;; Request catch trace
(define-public (request-trace (catch-id uint))
    (let
        (
            (request-id (var-get trace-request-nonce))
        )
        (map-set trace-requests
            { request-id: request-id }
            {
                consumer: tx-sender,
                catch-id: catch-id,
                requested-at: stacks-block-height,
                trace-data: none
            }
        )
        (var-set trace-request-nonce (+ request-id u1))
        (ok request-id)
    )
)

;; Add species information
(define-public (add-species-info
    (species (string-ascii 100))
    (common-name (string-ascii 100))
    (scientific-name (string-ascii 100))
    (stock-status (string-ascii 50))
    (mercury-level uint)
    (consumption-warning (optional (string-ascii 300)))
    (seasonal-availability (string-ascii 200))
    (recommended-serving (string-ascii 100)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= mercury-level u2) err-invalid-data)
        
        (map-set species-info
            { species: species }
            {
                common-name: common-name,
                scientific-name: scientific-name,
                stock-status: stock-status,
                mercury-level: mercury-level,
                consumption-warning: consumption-warning,
                seasonal-availability: seasonal-availability,
                recommended-serving: recommended-serving
            }
        )
        (ok true)
    )
)

;; Add sustainability information
(define-public (add-sustainability-info
    (catch-id uint)
    (fishing-method (string-ascii 100))
    (bycatch-info (string-ascii 200))
    (ecosystem-impact (string-ascii 300))
    (certification (optional (string-ascii 100)))
    (stock-healthy bool)
    (overfished bool))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set sustainability-info
            { catch-id: catch-id }
            {
                fishing-method: fishing-method,
                bycatch-info: bycatch-info,
                ecosystem-impact: ecosystem-impact,
                certification: certification,
                stock-healthy: stock-healthy,
                overfished: overfished
            }
        )
        (ok true)
    )
)

;; Report illegal fishing
(define-public (report-illegal-fishing
    (catch-id uint)
    (violation-type (string-ascii 100))
    (description (string-ascii 500))
    (severity uint))
    (let
        (
            (report-id (var-get report-nonce))
        )
        (asserts! (<= severity u3) err-invalid-data)
        
        (map-set illegal-fishing-reports
            { report-id: report-id }
            {
                catch-id: catch-id,
                reporter: tx-sender,
                violation-type: violation-type,
                description: description,
                severity: severity,
                investigated: false,
                confirmed: false,
                reported-at: stacks-block-height
            }
        )
        (var-set report-nonce (+ report-id u1))
        (ok report-id)
    )
)

;; Investigate report
(define-public (investigate-report (report-id uint) (confirmed bool))
    (let
        (
            (report (unwrap! (get-illegal-report report-id) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set illegal-fishing-reports
            { report-id: report-id }
            (merge report {
                investigated: true,
                confirmed: confirmed
            })
        )
        (ok true)
    )
)

;; Create fisher profile
(define-public (create-fisher-profile
    (vessel-id (string-ascii 50))
    (fisher-name (string-ascii 100))
    (location (string-ascii 100))
    (story (string-ascii 500))
    (certifications (string-ascii 200))
    (contact-available bool))
    (begin
        (map-set fisher-profiles
            { vessel-id: vessel-id }
            {
                fisher-name: fisher-name,
                location: location,
                story: story,
                certifications: certifications,
                contact-available: contact-available
            }
        )
        (ok true)
    )
)

;; Create consumer alert
(define-public (create-alert
    (alert-type (string-ascii 50))
    (species (string-ascii 100))
    (message (string-ascii 500))
    (severity uint))
    (let
        (
            (alert-id (var-get alert-nonce))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= severity u3) err-invalid-data)
        
        (map-set consumer-alerts
            { alert-id: alert-id }
            {
                alert-type: alert-type,
                species: species,
                message: message,
                severity: severity,
                active: true,
                created-at: stacks-block-height
            }
        )
        (var-set alert-nonce (+ alert-id u1))
        (ok alert-id)
    )
)

;; Deactivate alert
(define-public (deactivate-alert (alert-id uint))
    (let
        (
            (alert (unwrap! (get-consumer-alert alert-id) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set consumer-alerts
            { alert-id: alert-id }
            (merge alert { active: false })
        )
        (ok true)
    )
)

;; Set seasonal recommendation
(define-public (set-seasonal-recommendation
    (species (string-ascii 100))
    (season uint)
    (available bool)
    (reason (string-ascii 200))
    (alternative-species (optional (string-ascii 100))))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set seasonal-recommendations
            { species: species, season: season }
            {
                available: available,
                reason: reason,
                alternative-species: alternative-species
            }
        )
        (ok true)
    )
)
