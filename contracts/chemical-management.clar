(define-data-var contract-owner principal tx-sender)

(define-map application-plans
    { plan-id: uint }
    {
        applicator: principal,
        farm-location: (string-ascii 100),
        chemical-type: (string-ascii 50),
        application-rate: uint,
        target-area: uint,
        scheduled-date: uint,
        weather-conditions: (string-ascii 50),
        status: (string-ascii 20)
    }
)

(define-map safety-compliance
    { compliance-id: uint, plan-id: uint }
    {
        ppe-requirements: (list 5 (string-ascii 50)),
        safety-protocols: (list 8 (string-ascii 100)),
        training-completed: bool,
        certification-valid: bool,
        compliance-officer: principal,
        verified-at: uint
    }
)

(define-map residue-tests
    { test-id: uint, plan-id: uint }
    {
        sample-location: (string-ascii 100),
        test-date: uint,
        residue-level: uint,
        maximum-allowed: uint,
        test-passed: bool,
        laboratory: principal,
        certification: (string-ascii 100)
    }
)

(define-map environmental-monitoring
    { monitor-id: uint, plan-id: uint }
    {
        monitoring-type: (string-ascii 50),
        baseline-reading: uint,
        current-reading: uint,
        impact-threshold: uint,
        environmental-impact: bool,
        mitigation-required: bool,
        monitored-at: uint
    }
)

(define-data-var next-plan-id uint u1)
(define-data-var next-compliance-id uint u1)
(define-data-var next-test-id uint u1)
(define-data-var next-monitor-id uint u1)

(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-PLAN-NOT-FOUND (err u404))
(define-constant ERR-INVALID-DATA (err u400))
(define-constant ERR-COMPLIANCE-FAILED (err u403))

(define-public (create-application-plan (farm-location (string-ascii 100))
                                       (chemical-type (string-ascii 50))
                                       (application-rate uint)
                                       (target-area uint)
                                       (scheduled-date uint)
                                       (weather-conditions (string-ascii 50)))
    (let ((plan-id (var-get next-plan-id)))
        (map-set application-plans
            { plan-id: plan-id }
            {
                applicator: tx-sender,
                farm-location: farm-location,
                chemical-type: chemical-type,
                application-rate: application-rate,
                target-area: target-area,
                scheduled-date: scheduled-date,
                weather-conditions: weather-conditions,
                status: "pending"
            }
        )
        (var-set next-plan-id (+ plan-id u1))
        (ok plan-id)
    )
)

(define-public (verify-safety-compliance (plan-id uint)
                                        (ppe-requirements (list 5 (string-ascii 50)))
                                        (safety-protocols (list 8 (string-ascii 100)))
                                        (training-completed bool)
                                        (certification-valid bool))
    (let ((compliance-id (var-get next-compliance-id)))
        (match (map-get? application-plans { plan-id: plan-id })
            plan-data
            (begin
                (map-set safety-compliance
                    { compliance-id: compliance-id, plan-id: plan-id }
                    {
                        ppe-requirements: ppe-requirements,
                        safety-protocols: safety-protocols,
                        training-completed: training-completed,
                        certification-valid: certification-valid,
                        compliance-officer: tx-sender,
                        verified-at: stacks-block-height
                    }
                )
                (var-set next-compliance-id (+ compliance-id u1))
                (ok compliance-id)
            )
            ERR-PLAN-NOT-FOUND
        )
    )
)

(define-public (conduct-residue-test (plan-id uint)
                                   (sample-location (string-ascii 100))
                                   (residue-level uint)
                                   (maximum-allowed uint)
                                   (laboratory principal)
                                   (certification (string-ascii 100)))
    (let ((test-id (var-get next-test-id)))
        (match (map-get? application-plans { plan-id: plan-id })
            plan-data
            (begin
                (map-set residue-tests
                    { test-id: test-id, plan-id: plan-id }
                    {
                        sample-location: sample-location,
                        test-date: stacks-block-height,
                        residue-level: residue-level,
                        maximum-allowed: maximum-allowed,
                        test-passed: (<= residue-level maximum-allowed),
                        laboratory: laboratory,
                        certification: certification
                    }
                )
                (var-set next-test-id (+ test-id u1))
                (ok test-id)
            )
            ERR-PLAN-NOT-FOUND
        )
    )
)

(define-public (monitor-environmental-impact (plan-id uint)
                                           (monitoring-type (string-ascii 50))
                                           (baseline-reading uint)
                                           (current-reading uint)
                                           (impact-threshold uint))
    (let ((monitor-id (var-get next-monitor-id)))
        (match (map-get? application-plans { plan-id: plan-id })
            plan-data
            (begin
                (map-set environmental-monitoring
                    { monitor-id: monitor-id, plan-id: plan-id }
                    {
                        monitoring-type: monitoring-type,
                        baseline-reading: baseline-reading,
                        current-reading: current-reading,
                        impact-threshold: impact-threshold,
                        environmental-impact: (> (if (>= current-reading baseline-reading)
                                                    (- current-reading baseline-reading)
                                                    (- baseline-reading current-reading))
                                                 impact-threshold),
                        mitigation-required: (> current-reading (+ baseline-reading impact-threshold)),
                        monitored-at: stacks-block-height
                    }
                )
                (var-set next-monitor-id (+ monitor-id u1))
                (ok monitor-id)
            )
            ERR-PLAN-NOT-FOUND
        )
    )
)

(define-public (approve-application-plan (plan-id uint))
    (if (is-eq tx-sender (var-get contract-owner))
        (match (map-get? application-plans { plan-id: plan-id })
            plan-data
            (begin
                (map-set application-plans
                    { plan-id: plan-id }
                    (merge plan-data { status: "approved" })
                )
                (ok true)
            )
            ERR-PLAN-NOT-FOUND
        )
        ERR-NOT-AUTHORIZED
    )
)

(define-public (complete-application (plan-id uint))
    (match (map-get? application-plans { plan-id: plan-id })
        plan-data
        (if (is-eq (get applicator plan-data) tx-sender)
            (begin
                (map-set application-plans
                    { plan-id: plan-id }
                    (merge plan-data { status: "completed" })
                )
                (ok true)
            )
            ERR-NOT-AUTHORIZED
        )
        ERR-PLAN-NOT-FOUND
    )
)

(define-read-only (get-application-plan (plan-id uint))
    (map-get? application-plans { plan-id: plan-id })
)

(define-read-only (get-safety-compliance (compliance-id uint) (plan-id uint))
    (map-get? safety-compliance { compliance-id: compliance-id, plan-id: plan-id })
)

(define-read-only (get-residue-test (test-id uint) (plan-id uint))
    (map-get? residue-tests { test-id: test-id, plan-id: plan-id })
)

(define-read-only (get-environmental-monitoring (monitor-id uint) (plan-id uint))
    (map-get? environmental-monitoring { monitor-id: monitor-id, plan-id: plan-id })
)

(define-read-only (get-contract-owner)
    (var-get contract-owner)
)
