(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))

(define-map service-providers principal
  {
    company-name: (string-ascii 100),
    active: bool,
    camera-installations: uint,
    total-storage-gb: uint
  }
)

(define-map fleet-installations uint
  {
    fleet-owner: principal,
    provider: principal,
    vehicle-count: uint,
    cameras-installed: uint,
    storage-allocated-gb: uint,
    installation-block: uint
  }
)

(define-map video-incidents uint
  {
    installation-id: uint,
    vehicle-id: uint,
    incident-block: uint,
    reviewed: bool,
    coaching-required: bool
  }
)

(define-data-var installation-nonce uint u0)
(define-data-var incident-nonce uint u0)

(define-read-only (get-service-provider (provider principal))
  (map-get? service-providers provider)
)

(define-read-only (get-installation (installation-id uint))
  (map-get? fleet-installations installation-id)
)

(define-read-only (get-incident (incident-id uint))
  (map-get? video-incidents incident-id)
)

(define-public (register-provider (company-name (string-ascii 100)))
  (let ((provider tx-sender))
    (asserts! (is-none (map-get? service-providers provider)) err-already-exists)
    (ok (map-set service-providers provider
      {
        company-name: company-name,
        active: true,
        camera-installations: u0,
        total-storage-gb: u0
      }
    ))
  )
)

(define-public (create-installation (fleet-owner principal) (vehicle-count uint) (cameras-per-vehicle uint) (storage-gb uint))
  (let
    (
      (provider tx-sender)
      (installation-id (+ (var-get installation-nonce) u1))
      (total-cameras (* vehicle-count cameras-per-vehicle))
      (provider-data (unwrap! (map-get? service-providers provider) err-not-found))
    )
    (asserts! (get active provider-data) err-unauthorized)
    (map-set fleet-installations installation-id
      {
        fleet-owner: fleet-owner,
        provider: provider,
        vehicle-count: vehicle-count,
        cameras-installed: total-cameras,
        storage-allocated-gb: storage-gb,
        installation-block: stacks-block-height
      }
    )
    (map-set service-providers provider
      (merge provider-data {
        camera-installations: (+ (get camera-installations provider-data) u1),
        total-storage-gb: (+ (get total-storage-gb provider-data) storage-gb)
      })
    )
    (var-set installation-nonce installation-id)
    (ok installation-id)
  )
)

(define-public (log-incident (installation-id uint) (vehicle-id uint))
  (let
    (
      (installation (unwrap! (map-get? fleet-installations installation-id) err-not-found))
      (incident-id (+ (var-get incident-nonce) u1))
    )
    (asserts! (or (is-eq tx-sender (get provider installation)) (is-eq tx-sender (get fleet-owner installation))) err-unauthorized)
    (map-set video-incidents incident-id
      {
        installation-id: installation-id,
        vehicle-id: vehicle-id,
        incident-block: stacks-block-height,
        reviewed: false,
        coaching-required: false
      }
    )
    (var-set incident-nonce incident-id)
    (ok incident-id)
  )
)

(define-public (review-incident (incident-id uint) (requires-coaching bool))
  (let
    (
      (incident (unwrap! (map-get? video-incidents incident-id) err-not-found))
      (installation (unwrap! (map-get? fleet-installations (get installation-id incident)) err-not-found))
    )
    (asserts! (is-eq tx-sender (get provider installation)) err-unauthorized)
    (ok (map-set video-incidents incident-id
      (merge incident {
        reviewed: true,
        coaching-required: requires-coaching
      })
    ))
  )
)

(define-public (deactivate-provider)
  (let
    (
      (provider tx-sender)
      (provider-data (unwrap! (map-get? service-providers provider) err-not-found))
    )
    (ok (map-set service-providers provider
      (merge provider-data { active: false })
    ))
  )
)


;; title: fleet-camera-service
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

