;; Medical Device Repair Service Management

(define-map repair-requests
  { request-id: uint }
  {
    client: principal,
    device-name: (string-ascii 100),
    device-model: (string-ascii 50),
    issue-description: (string-ascii 300),
    request-date: uint,
    priority-level: uint,
    status: (string-ascii 20),
    assigned-technician: (optional principal)
  }
)

(define-map diagnostic-reports
  { request-id: uint }
  {
    technician: principal,
    diagnosis: (string-ascii 300),
    estimated-cost: uint,
    estimated-time: uint,
    parts-needed: (string-ascii 200),
    diagnostic-date: uint
  }
)

(define-map parts-procurement
  { procurement-id: uint }
  {
    request-id: uint,
    part-name: (string-ascii 100),
    quantity: uint,
    supplier: (string-ascii 100),
    order-date: uint,
    delivery-status: (string-ascii 20),
    received: bool
  }
)

(define-map repair-completion
  { request-id: uint }
  {
    completion-date: uint,
    final-cost: uint,
    work-performed: (string-ascii 300),
    testing-results: (string-ascii 200),
    verified: bool
  }
)

(define-data-var request-counter uint u0)
(define-data-var procurement-counter uint u0)

(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-status (err u102))
(define-constant err-already-assigned (err u103))

(define-public (submit-repair-request
  (device-name (string-ascii 100))
  (device-model (string-ascii 50))
  (issue-description (string-ascii 300))
  (request-date uint)
  (priority-level uint))
  (let
    (
      (new-id (+ (var-get request-counter) u1))
    )
    (map-set repair-requests
      { request-id: new-id }
      {
        client: tx-sender,
        device-name: device-name,
        device-model: device-model,
        issue-description: issue-description,
        request-date: request-date,
        priority-level: priority-level,
        status: "pending",
        assigned-technician: none
      }
    )
    (var-set request-counter new-id)
    (ok new-id)
  )
)

(define-public (assign-technician
  (request-id uint)
  (technician principal))
  (let
    (
      (request (unwrap! (map-get? repair-requests { request-id: request-id }) err-not-found))
    )
    (asserts! (is-none (get assigned-technician request)) err-already-assigned)
    (map-set repair-requests
      { request-id: request-id }
      (merge request { assigned-technician: (some technician), status: "assigned" })
    )
    (ok true)
  )
)

(define-public (submit-diagnostic
  (request-id uint)
  (diagnosis (string-ascii 300))
  (estimated-cost uint)
  (estimated-time uint)
  (parts-needed (string-ascii 200))
  (diagnostic-date uint))
  (let
    (
      (request (unwrap! (map-get? repair-requests { request-id: request-id }) err-not-found))
    )
    (asserts! (is-some (get assigned-technician request)) err-invalid-status)
    (map-set diagnostic-reports
      { request-id: request-id }
      {
        technician: tx-sender,
        diagnosis: diagnosis,
        estimated-cost: estimated-cost,
        estimated-time: estimated-time,
        parts-needed: parts-needed,
        diagnostic-date: diagnostic-date
      }
    )
    (map-set repair-requests
      { request-id: request-id }
      (merge request { status: "diagnosed" })
    )
    (ok true)
  )
)

(define-public (order-parts
  (request-id uint)
  (part-name (string-ascii 100))
  (quantity uint)
  (supplier (string-ascii 100))
  (order-date uint))
  (let
    (
      (request (unwrap! (map-get? repair-requests { request-id: request-id }) err-not-found))
      (new-procurement-id (+ (var-get procurement-counter) u1))
    )
    (map-set parts-procurement
      { procurement-id: new-procurement-id }
      {
        request-id: request-id,
        part-name: part-name,
        quantity: quantity,
        supplier: supplier,
        order-date: order-date,
        delivery-status: "ordered",
        received: false
      }
    )
    (var-set procurement-counter new-procurement-id)
    (ok new-procurement-id)
  )
)

(define-public (mark-parts-received
  (procurement-id uint))
  (let
    (
      (procurement (unwrap! (map-get? parts-procurement { procurement-id: procurement-id }) err-not-found))
    )
    (map-set parts-procurement
      { procurement-id: procurement-id }
      (merge procurement { received: true, delivery-status: "received" })
    )
    (ok true)
  )
)

(define-public (complete-repair
  (request-id uint)
  (completion-date uint)
  (final-cost uint)
  (work-performed (string-ascii 300))
  (testing-results (string-ascii 200)))
  (let
    (
      (request (unwrap! (map-get? repair-requests { request-id: request-id }) err-not-found))
    )
    (map-set repair-completion
      { request-id: request-id }
      {
        completion-date: completion-date,
        final-cost: final-cost,
        work-performed: work-performed,
        testing-results: testing-results,
        verified: false
      }
    )
    (map-set repair-requests
      { request-id: request-id }
      (merge request { status: "completed" })
    )
    (ok true)
  )
)

(define-public (verify-repair
  (request-id uint))
  (let
    (
      (request (unwrap! (map-get? repair-requests { request-id: request-id }) err-not-found))
      (completion (unwrap! (map-get? repair-completion { request-id: request-id }) err-not-found))
    )
    (asserts! (is-eq (get client request) tx-sender) err-unauthorized)
    (map-set repair-completion
      { request-id: request-id }
      (merge completion { verified: true })
    )
    (map-set repair-requests
      { request-id: request-id }
      (merge request { status: "verified" })
    )
    (ok true)
  )
)

(define-read-only (get-repair-request (request-id uint))
  (map-get? repair-requests { request-id: request-id })
)

(define-read-only (get-diagnostic (request-id uint))
  (map-get? diagnostic-reports { request-id: request-id })
)

(define-read-only (get-procurement (procurement-id uint))
  (map-get? parts-procurement { procurement-id: procurement-id })
)

(define-read-only (get-completion (request-id uint))
  (map-get? repair-completion { request-id: request-id })
)


;; title: device-repair
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

