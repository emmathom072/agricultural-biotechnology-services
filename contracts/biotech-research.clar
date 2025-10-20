(define-data-var contract-owner principal tx-sender)

(define-map research-projects
    { project-id: uint }
    {
        researcher: principal,
        crop-type: (string-ascii 50),
        traits: (list 10 (string-ascii 30)),
        status: (string-ascii 20),
        compliance-status: bool,
        funding-amount: uint,
        created-at: uint
    }
)

(define-map field-trials
    { trial-id: uint, project-id: uint }
    {
        location: (string-ascii 100),
        start-date: uint,
        duration-months: uint,
        success-rate: uint,
        regulatory-approved: bool
    }
)

(define-map genetic-tests
    { test-id: uint, project-id: uint }
    {
        test-type: (string-ascii 50),
        results: (string-ascii 200),
        verification-status: bool,
        conducted-by: principal
    }
)

(define-data-var next-project-id uint u1)
(define-data-var next-trial-id uint u1)
(define-data-var next-test-id uint u1)

(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-PROJECT-NOT-FOUND (err u404))
(define-constant ERR-INVALID-AMOUNT (err u400))
(define-constant ERR-TRIAL-EXISTS (err u409))

(define-public (create-research-project (crop-type (string-ascii 50)) 
                                       (traits (list 10 (string-ascii 30)))
                                       (funding-amount uint))
    (let ((project-id (var-get next-project-id)))
        (map-set research-projects
            { project-id: project-id }
            {
                researcher: tx-sender,
                crop-type: crop-type,
                traits: traits,
                status: "initiated",
                compliance-status: false,
                funding-amount: funding-amount,
                created-at: stacks-block-height
            }
        )
        (var-set next-project-id (+ project-id u1))
        (ok project-id)
    )
)

(define-public (conduct-genetic-test (project-id uint)
                                   (test-type (string-ascii 50))
                                   (results (string-ascii 200)))
    (let ((test-id (var-get next-test-id)))
        (match (map-get? research-projects { project-id: project-id })
            project-data 
            (begin
                (map-set genetic-tests
                    { test-id: test-id, project-id: project-id }
                    {
                        test-type: test-type,
                        results: results,
                        verification-status: false,
                        conducted-by: tx-sender
                    }
                )
                (var-set next-test-id (+ test-id u1))
                (ok test-id)
            )
            ERR-PROJECT-NOT-FOUND
        )
    )
)

(define-public (initiate-field-trial (project-id uint)
                                   (location (string-ascii 100))
                                   (duration-months uint))
    (let ((trial-id (var-get next-trial-id)))
        (match (map-get? research-projects { project-id: project-id })
            project-data
            (if (is-eq (get researcher project-data) tx-sender)
                (begin
                    (map-set field-trials
                        { trial-id: trial-id, project-id: project-id }
                        {
                            location: location,
                            start-date: stacks-block-height,
                            duration-months: duration-months,
                            success-rate: u0,
                            regulatory-approved: false
                        }
                    )
                    (var-set next-trial-id (+ trial-id u1))
                    (ok trial-id)
                )
                ERR-NOT-AUTHORIZED
            )
            ERR-PROJECT-NOT-FOUND
        )
    )
)

(define-public (update-compliance-status (project-id uint) (status bool))
    (if (is-eq tx-sender (var-get contract-owner))
        (match (map-get? research-projects { project-id: project-id })
            project-data
            (begin
                (map-set research-projects
                    { project-id: project-id }
                    (merge project-data { compliance-status: status })
                )
                (ok true)
            )
            ERR-PROJECT-NOT-FOUND
        )
        ERR-NOT-AUTHORIZED
    )
)

(define-public (update-trial-results (trial-id uint) (project-id uint) (success-rate uint))
    (match (map-get? field-trials { trial-id: trial-id, project-id: project-id })
        trial-data
        (match (map-get? research-projects { project-id: project-id })
            project-data
            (if (is-eq (get researcher project-data) tx-sender)
                (begin
                    (map-set field-trials
                        { trial-id: trial-id, project-id: project-id }
                        (merge trial-data { success-rate: success-rate })
                    )
                    (ok true)
                )
                ERR-NOT-AUTHORIZED
            )
            ERR-PROJECT-NOT-FOUND
        )
        ERR-PROJECT-NOT-FOUND
    )
)

(define-read-only (get-project-info (project-id uint))
    (map-get? research-projects { project-id: project-id })
)

(define-read-only (get-trial-info (trial-id uint) (project-id uint))
    (map-get? field-trials { trial-id: trial-id, project-id: project-id })
)

(define-read-only (get-test-results (test-id uint) (project-id uint))
    (map-get? genetic-tests { test-id: test-id, project-id: project-id })
)

(define-read-only (get-contract-owner)
    (var-get contract-owner)
)
