;; Maritime Port Management
;; A comprehensive system for managing port operations including berth allocation,
;; vessel scheduling, and cargo handling coordination.

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-berth (err u103))
(define-constant err-berth-occupied (err u104))
(define-constant err-vessel-not-found (err u105))
(define-constant err-invalid-schedule (err u106))
(define-constant err-cargo-not-found (err u107))
(define-constant err-invalid-status (err u108))

;; data maps and vars
(define-map berths uint {
  berth-id: uint,
  capacity: uint,
  is-occupied: bool,
  current-vessel: (optional uint)
})

(define-map vessels uint {
  vessel-id: uint,
  name: (string-ascii 50),
  size: uint,
  captain: principal,
  assigned-berth: (optional uint),
  arrival-time: uint,
  departure-time: (optional uint),
  status: (string-ascii 20)
})

(define-map cargo uint {
  cargo-id: uint,
  vessel-id: uint,
  cargo-type: (string-ascii 30),
  weight: uint,
  status: (string-ascii 20),
  handler: (optional principal)
})

(define-data-var next-berth-id uint u1)
(define-data-var next-vessel-id uint u1)
(define-data-var next-cargo-id uint u1)
(define-data-var total-berths uint u0)
(define-data-var total-vessels uint u0)
(define-data-var total-cargo uint u0)

;; private functions
(define-private (is-owner)
  (is-eq tx-sender contract-owner))

(define-private (get-next-berth-id)
  (let ((current-id (var-get next-berth-id)))
    (var-set next-berth-id (+ current-id u1))
    current-id))

(define-private (get-next-vessel-id)
  (let ((current-id (var-get next-vessel-id)))
    (var-set next-vessel-id (+ current-id u1))
    current-id))

(define-private (get-next-cargo-id)
  (let ((current-id (var-get next-cargo-id)))
    (var-set next-cargo-id (+ current-id u1))
    current-id))

;; public functions
;; Berth Management
(define-public (create-berth (capacity uint))
  (let ((berth-id (get-next-berth-id)))
    (if (is-owner)
      (begin
        (map-set berths berth-id {
          berth-id: berth-id,
          capacity: capacity,
          is-occupied: false,
          current-vessel: none
        })
        (var-set total-berths (+ (var-get total-berths) u1))
        (ok berth-id))
      err-owner-only)))

(define-public (allocate-berth (berth-id uint) (vessel-id uint))
  (match (map-get? berths berth-id)
    berth-data
    (if (get is-occupied berth-data)
      err-berth-occupied
      (match (map-get? vessels vessel-id)
        vessel-data
        (let ((vessel-size (get size vessel-data)))
          (if (<= vessel-size (get capacity berth-data))
            (begin
              (map-set berths berth-id (merge berth-data {
                is-occupied: true,
                current-vessel: (some vessel-id)
              }))
              (map-set vessels vessel-id (merge vessel-data {
                assigned-berth: (some berth-id),
                status: "docked"
              }))
              (ok true))
            err-invalid-berth))
        err-vessel-not-found))
    err-not-found))

(define-public (release-berth (berth-id uint))
  (match (map-get? berths berth-id)
    berth-data
    (match (get current-vessel berth-data)
      vessel-id
      (begin
        (map-set berths berth-id (merge berth-data {
          is-occupied: false,
          current-vessel: none
        }))
        (match (map-get? vessels vessel-id)
          vessel-data
          (map-set vessels vessel-id (merge vessel-data {
            assigned-berth: none,
            status: "departed",
            departure-time: (some stacks-block-height)
          }))
          true)
        (ok true))
      (ok false))
    err-not-found))

;; Vessel Management
(define-public (register-vessel (name (string-ascii 50)) (size uint) (captain principal))
  (let ((vessel-id (get-next-vessel-id)))
    (map-set vessels vessel-id {
      vessel-id: vessel-id,
      name: name,
      size: size,
      captain: captain,
      assigned-berth: none,
      arrival-time: stacks-block-height,
      departure-time: none,
      status: "arriving"
    })
    (var-set total-vessels (+ (var-get total-vessels) u1))
    (ok vessel-id)))

(define-public (update-vessel-status (vessel-id uint) (new-status (string-ascii 20)))
  (match (map-get? vessels vessel-id)
    vessel-data
    (if (or (is-owner) (is-eq tx-sender (get captain vessel-data)))
      (begin
        (map-set vessels vessel-id (merge vessel-data {
          status: new-status
        }))
        (ok true))
      err-owner-only)
    err-vessel-not-found))

;; Cargo Management
(define-public (register-cargo (vessel-id uint) (cargo-type (string-ascii 30)) (weight uint))
  (match (map-get? vessels vessel-id)
    vessel-data
    (let ((cargo-id (get-next-cargo-id)))
      (map-set cargo cargo-id {
        cargo-id: cargo-id,
        vessel-id: vessel-id,
        cargo-type: cargo-type,
        weight: weight,
        status: "pending",
        handler: none
      })
      (var-set total-cargo (+ (var-get total-cargo) u1))
      (ok cargo-id))
    err-vessel-not-found))

(define-public (assign-cargo-handler (cargo-id uint) (handler principal))
  (match (map-get? cargo cargo-id)
    cargo-data
    (if (is-owner)
      (begin
        (map-set cargo cargo-id (merge cargo-data {
          handler: (some handler),
          status: "assigned"
        }))
        (ok true))
      err-owner-only)
    err-cargo-not-found))

(define-public (update-cargo-status (cargo-id uint) (new-status (string-ascii 20)))
  (match (map-get? cargo cargo-id)
    cargo-data
    (if (or (is-owner) 
            (match (get handler cargo-data)
              handler (is-eq tx-sender handler)
              false))
      (begin
        (map-set cargo cargo-id (merge cargo-data {
          status: new-status
        }))
        (ok true))
      err-owner-only)
    err-cargo-not-found))

;; Read-only functions
(define-read-only (get-berth (berth-id uint))
  (map-get? berths berth-id))

(define-read-only (get-vessel (vessel-id uint))
  (map-get? vessels vessel-id))

(define-read-only (get-cargo (cargo-id uint))
  (map-get? cargo cargo-id))

(define-read-only (get-port-stats)
  {
    total-berths: (var-get total-berths),
    total-vessels: (var-get total-vessels),
    total-cargo: (var-get total-cargo)
  })

(define-read-only (get-available-berths)
  (var-get total-berths)) ;; Simplified - in production would iterate through berths

(define-read-only (is-berth-available (berth-id uint))
  (match (map-get? berths berth-id)
    berth-data (not (get is-occupied berth-data))
    false))

