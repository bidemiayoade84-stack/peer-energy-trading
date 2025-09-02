
;; title: energy-registry
;; version: 1.0.0
;; summary: Registry for energy producers and consumers
;; description: Manages registration and profiles of energy market participants

;; constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-REGISTERED (err u101))
(define-constant ERR-NOT-REGISTERED (err u102))
(define-constant ERR-INVALID-CAPACITY (err u103))

(define-constant CONTRACT-OWNER tx-sender)

;; data vars
(define-data-var next-participant-id uint u1)

;; data maps
(define-map participants principal {
  id: uint,
  participant-type: (string-ascii 10), ;; "producer" or "consumer"
  energy-capacity: uint, ;; in kWh
  location: (string-ascii 50),
  is-active: bool,
  registration-block: uint
})

(define-map participant-ids uint principal)

;; public functions
(define-public (register-participant (participant-type (string-ascii 10)) (energy-capacity uint) (location (string-ascii 50)))
  (let ((participant tx-sender)
        (current-id (var-get next-participant-id)))
    (asserts! (> energy-capacity u0) ERR-INVALID-CAPACITY)
    (asserts! (is-none (map-get? participants participant)) ERR-ALREADY-REGISTERED)
    
    (map-set participants participant {
      id: current-id,
      participant-type: participant-type,
      energy-capacity: energy-capacity,
      location: location,
      is-active: true,
      registration-block: stacks-block-height
    })
    
    (map-set participant-ids current-id participant)
    (var-set next-participant-id (+ current-id u1))
    
    (ok current-id)))

(define-public (update-participant-status (participant principal) (is-active bool))
  (let ((participant-data (unwrap! (map-get? participants participant) ERR-NOT-REGISTERED)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (map-set participants participant 
      (merge participant-data { is-active: is-active }))
    
    (ok true)))

(define-public (update-energy-capacity (new-capacity uint))
  (let ((participant-data (unwrap! (map-get? participants tx-sender) ERR-NOT-REGISTERED)))
    (asserts! (> new-capacity u0) ERR-INVALID-CAPACITY)
    
    (map-set participants tx-sender 
      (merge participant-data { energy-capacity: new-capacity }))
    
    (ok true)))

;; read only functions
(define-read-only (get-participant (participant principal))
  (map-get? participants participant))

(define-read-only (get-participant-by-id (id uint))
  (match (map-get? participant-ids id)
    participant (map-get? participants participant)
    none))

(define-read-only (is-registered (participant principal))
  (is-some (map-get? participants participant)))

(define-read-only (is-active-participant (participant principal))
  (match (map-get? participants participant)
    participant-data (get is-active participant-data)
    false))

(define-read-only (get-total-participants)
  (- (var-get next-participant-id) u1))

