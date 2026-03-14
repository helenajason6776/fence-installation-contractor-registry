;; title: fence_installation_contractor_registry
;; version: 1.0.0
;; summary: Smart contract for Fence Installation Contractor Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-REGISTERED u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var next-contractor-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-map contractors
  { contractor-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    specialization: (string-ascii 50),
    hourly-rate: uint,
    rating: uint,
    total-jobs: uint,
    created-at: uint,
    active: bool
  }
)

(define-map contractor-by-owner
  { owner: principal }
  { contractor-id: uint }
)

(define-map job-records
  { job-id: uint }
  {
    contractor-id: uint,
    client: principal,
    fence-type: (string-ascii 50),
    location: (string-ascii 100),
    amount: uint,
    status: (string-ascii 20),
    completed-at: uint
  }
)

(define-data-var next-job-id uint u1)

(define-public (register-contractor (name (string-ascii 100)) (license (string-ascii 50)) (specialization (string-ascii 50)) (rate uint))
  (let ((contractor-id (var-get next-contractor-id)))
    (if (is-some (map-get? contractor-by-owner { owner: tx-sender }))
      (err ERR-ALREADY-REGISTERED)
      (begin
        (map-set contractors
          { contractor-id: contractor-id }
          {
            owner: tx-sender,
            name: name,
            license-number: license,
            specialization: specialization,
            hourly-rate: rate,
            rating: u0,
            total-jobs: u0,
            created-at: burn-block-height,
            active: true
          }
        )
        (map-set contractor-by-owner { owner: tx-sender } { contractor-id: contractor-id })
        (var-set next-contractor-id (+ contractor-id u1))
        (ok contractor-id)
      )
    )
  )
)

(define-public (update-contractor-rating (contractor-id uint) (new-rating uint))
  (let ((contractor (map-get? contractors { contractor-id: contractor-id })))
    (match contractor
      contractor-data
        (if (is-eq (get owner contractor-data) tx-sender)
          (if (and (>= new-rating u0) (<= new-rating u5))
            (begin
              (map-set contractors
                { contractor-id: contractor-id }
                (merge contractor-data { rating: new-rating })
              )
              (ok true)
            )
            (err ERR-INVALID-INPUT)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (record-completed-job (contractor-id uint) (client principal) (fence-type (string-ascii 50)) (location (string-ascii 100)) (amount uint))
  (let ((contractor (map-get? contractors { contractor-id: contractor-id })) (job-id (var-get next-job-id)))
    (match contractor
      contractor-data
        (if (is-eq (get owner contractor-data) tx-sender)
          (begin
            (map-set job-records
              { job-id: job-id }
              {
                contractor-id: contractor-id,
                client: client,
                fence-type: fence-type,
                location: location,
                amount: amount,
                status: "completed",
                completed-at: burn-block-height
              }
            )
            (map-set contractors
              { contractor-id: contractor-id }
              (merge contractor-data { total-jobs: (+ (get total-jobs contractor-data) u1) })
            )
            (var-set next-job-id (+ job-id u1))
            (ok job-id)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-contractor (contractor-id uint))
  (let ((contractor (map-get? contractors { contractor-id: contractor-id })))
    (match contractor
      contractor-data
        (if (is-eq (get owner contractor-data) tx-sender)
          (begin
            (map-set contractors
              { contractor-id: contractor-id }
              (merge contractor-data { active: false })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-contractor (contractor-id uint))
  (map-get? contractors { contractor-id: contractor-id })
)

(define-read-only (get-contractor-by-owner (owner principal))
  (map-get? contractor-by-owner { owner: owner })
)

(define-read-only (get-job-record (job-id uint))
  (map-get? job-records { job-id: job-id })
)
