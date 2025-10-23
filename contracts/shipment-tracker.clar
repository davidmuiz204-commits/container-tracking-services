;; Container Shipment Tracking System
;; GPS monitoring, status updates, exception alerts, and documentation

(define-map containers
  { container-id: (string-ascii 50) }
  {
    owner: principal,
    origin: (string-ascii 100),
    destination: (string-ascii 100),
    status: (string-ascii 30),
    created-at: uint
  }
)

(define-map tracking-updates
  { container-id: (string-ascii 50), update-id: uint }
  {
    location: (string-ascii 100),
    gps-lat: int,
    gps-lon: int,
    status: (string-ascii 30),
    timestamp: uint,
    updated-by: principal
  }
)

(define-map exceptions
  { container-id: (string-ascii 50), exception-id: uint }
  {
    exception-type: (string-ascii 50),
    description: (string-utf8 200),
    severity: (string-ascii 20),
    reported-at: uint,
    resolved: bool
  }
)

(define-map container-documents
  { container-id: (string-ascii 50), doc-id: uint }
  {
    doc-type: (string-ascii 50),
    doc-hash: (string-ascii 64),
    uploaded-by: principal,
    uploaded-at: uint
  }
)

(define-map update-counters
  { container-id: (string-ascii 50) }
  { update-count: uint, exception-count: uint, doc-count: uint }
)

(define-constant err-not-authorized (err u100))
(define-constant err-container-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-coordinates (err u103))

(define-public (register-container 
  (container-id (string-ascii 50))
  (origin (string-ascii 100))
  (destination (string-ascii 100)))
  (begin
    (asserts! (is-none (map-get? containers { container-id: container-id })) err-already-exists)
    (map-set containers
      { container-id: container-id }
      {
        owner: tx-sender,
        origin: origin,
        destination: destination,
        status: "registered",
        created-at: stacks-block-height
      }
    )
    (map-set update-counters
      { container-id: container-id }
      { update-count: u0, exception-count: u0, doc-count: u0 }
    )
    (ok true)
  )
)

(define-public (update-location
  (container-id (string-ascii 50))
  (location (string-ascii 100))
  (gps-lat int)
  (gps-lon int)
  (status (string-ascii 30)))
  (let
    (
      (container (unwrap! (map-get? containers { container-id: container-id }) err-container-not-found))
      (counters (unwrap! (map-get? update-counters { container-id: container-id }) err-container-not-found))
      (new-update-id (+ (get update-count counters) u1))
    )
    (asserts! (is-eq tx-sender (get owner container)) err-not-authorized)
    (map-set tracking-updates
      { container-id: container-id, update-id: new-update-id }
      {
        location: location,
        gps-lat: gps-lat,
        gps-lon: gps-lon,
        status: status,
        timestamp: stacks-block-height,
        updated-by: tx-sender
      }
    )
    (map-set containers
      { container-id: container-id }
      (merge container { status: status })
    )
    (map-set update-counters
      { container-id: container-id }
      (merge counters { update-count: new-update-id })
    )
    (ok new-update-id)
  )
)

(define-public (report-exception
  (container-id (string-ascii 50))
  (exception-type (string-ascii 50))
  (description (string-utf8 200))
  (severity (string-ascii 20)))
  (let
    (
      (container (unwrap! (map-get? containers { container-id: container-id }) err-container-not-found))
      (counters (unwrap! (map-get? update-counters { container-id: container-id }) err-container-not-found))
      (new-exception-id (+ (get exception-count counters) u1))
    )
    (asserts! (is-eq tx-sender (get owner container)) err-not-authorized)
    (map-set exceptions
      { container-id: container-id, exception-id: new-exception-id }
      {
        exception-type: exception-type,
        description: description,
        severity: severity,
        reported-at: stacks-block-height,
        resolved: false
      }
    )
    (map-set update-counters
      { container-id: container-id }
      (merge counters { exception-count: new-exception-id })
    )
    (ok new-exception-id)
  )
)

(define-public (upload-document
  (container-id (string-ascii 50))
  (doc-type (string-ascii 50))
  (doc-hash (string-ascii 64)))
  (let
    (
      (container (unwrap! (map-get? containers { container-id: container-id }) err-container-not-found))
      (counters (unwrap! (map-get? update-counters { container-id: container-id }) err-container-not-found))
      (new-doc-id (+ (get doc-count counters) u1))
    )
    (asserts! (is-eq tx-sender (get owner container)) err-not-authorized)
    (map-set container-documents
      { container-id: container-id, doc-id: new-doc-id }
      {
        doc-type: doc-type,
        doc-hash: doc-hash,
        uploaded-by: tx-sender,
        uploaded-at: stacks-block-height
      }
    )
    (map-set update-counters
      { container-id: container-id }
      (merge counters { doc-count: new-doc-id })
    )
    (ok new-doc-id)
  )
)

(define-public (resolve-exception (container-id (string-ascii 50)) (exception-id uint))
  (let
    (
      (container (unwrap! (map-get? containers { container-id: container-id }) err-container-not-found))
      (exception (unwrap! (map-get? exceptions { container-id: container-id, exception-id: exception-id }) err-container-not-found))
    )
    (asserts! (is-eq tx-sender (get owner container)) err-not-authorized)
    (map-set exceptions
      { container-id: container-id, exception-id: exception-id }
      (merge exception { resolved: true })
    )
    (ok true)
  )
)

(define-read-only (get-container (container-id (string-ascii 50)))
  (map-get? containers { container-id: container-id })
)

(define-read-only (get-tracking-update (container-id (string-ascii 50)) (update-id uint))
  (map-get? tracking-updates { container-id: container-id, update-id: update-id })
)

(define-read-only (get-exception (container-id (string-ascii 50)) (exception-id uint))
  (map-get? exceptions { container-id: container-id, exception-id: exception-id })
)

(define-read-only (get-document (container-id (string-ascii 50)) (doc-id uint))
  (map-get? container-documents { container-id: container-id, doc-id: doc-id })
)

(define-read-only (get-counters (container-id (string-ascii 50)))
  (map-get? update-counters { container-id: container-id })
)

