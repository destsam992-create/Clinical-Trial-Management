;; Trial Data Coordinator
;; Clinical trial data management with patient consent and compliance

(define-constant err-not-authorized (err u101))
(define-constant err-not-found (err u102))

(define-data-var trial-counter uint u0)

(define-map trials
  uint
  { investigator: principal, protocol-id: (string-ascii 50), start-date: uint, status: (string-ascii 20) }
)

(define-map patient-consent
  { trial-id: uint, patient-id: (string-ascii 50) }
  { consented: bool, timestamp: uint, withdrawn: bool }
)

(define-map adverse-events
  { trial-id: uint, event-id: uint }
  { severity: (string-ascii 20), description: (string-utf8 200), reported-date: uint }
)

(define-map trial-data
  { trial-id: uint, data-point-id: uint }
  { value: (string-utf8 500), timestamp: uint, verified: bool }
)

(define-read-only (get-trial (trial-id uint))
  (map-get? trials trial-id)
)

(define-read-only (get-consent (trial-id uint) (patient-id (string-ascii 50)))
  (map-get? patient-consent { trial-id: trial-id, patient-id: patient-id })
)

(define-public (register-trial (protocol-id (string-ascii 50)))
  (let ((trial-id (+ (var-get trial-counter) u1)))
    (map-set trials trial-id {
      investigator: tx-sender,
      protocol-id: protocol-id,
      start-date: stacks-block-height,
      status: "active"
    })
    (var-set trial-counter trial-id)
    (ok trial-id)
  )
)

(define-public (record-consent (trial-id uint) (patient-id (string-ascii 50)))
  (let ((trial (unwrap! (map-get? trials trial-id) err-not-found)))
    (asserts! (is-eq (get investigator trial) tx-sender) err-not-authorized)
    (map-set patient-consent
      { trial-id: trial-id, patient-id: patient-id }
      { consented: true, timestamp: stacks-block-height, withdrawn: false }
    )
    (ok true)
  )
)

(define-public (record-adverse-event (trial-id uint) (event-id uint) (severity (string-ascii 20)) (description (string-utf8 200)))
  (let ((trial (unwrap! (map-get? trials trial-id) err-not-found)))
    (asserts! (is-eq (get investigator trial) tx-sender) err-not-authorized)
    (map-set adverse-events
      { trial-id: trial-id, event-id: event-id }
      { severity: severity, description: description, reported-date: stacks-block-height }
    )
    (ok true)
  )
)

(define-public (record-data (trial-id uint) (data-point-id uint) (value (string-utf8 500)))
  (let ((trial (unwrap! (map-get? trials trial-id) err-not-found)))
    (asserts! (is-eq (get investigator trial) tx-sender) err-not-authorized)
    (map-set trial-data
      { trial-id: trial-id, data-point-id: data-point-id }
      { value: value, timestamp: stacks-block-height, verified: false }
    )
    (ok true)
  )
)

(define-public (verify-data (trial-id uint) (data-point-id uint))
  (let ((trial (unwrap! (map-get? trials trial-id) err-not-found)))
    (asserts! (is-eq (get investigator trial) tx-sender) err-not-authorized)
    (match (map-get? trial-data { trial-id: trial-id, data-point-id: data-point-id })
      data-entry
        (begin
          (map-set trial-data
            { trial-id: trial-id, data-point-id: data-point-id }
            (merge data-entry { verified: true })
          )
          (ok true)
        )
      err-not-found
    )
  )
)

(define-public (withdraw-consent (trial-id uint) (patient-id (string-ascii 50)))
  (match (map-get? patient-consent { trial-id: trial-id, patient-id: patient-id })
    consent
      (begin
        (map-set patient-consent
          { trial-id: trial-id, patient-id: patient-id }
          (merge consent { withdrawn: true })
        )
        (ok true)
      )
    err-not-found
  )
)
