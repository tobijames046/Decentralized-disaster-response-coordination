;; Disaster Resource Allocator Contract
;; Tracks resources, optimizes routing, coordinates deployment, and verifies delivery

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-params (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-insufficient-resources (err u105))

;; Status constants
(define-constant resource-status-available u1)
(define-constant resource-status-allocated u2)
(define-constant resource-status-deployed u3)

(define-constant deployment-status-pending u1)
(define-constant deployment-status-in-transit u2)
(define-constant deployment-status-delivered u3)
(define-constant deployment-status-verified u4)

;; Data Variables
(define-data-var resource-nonce uint u0)
(define-data-var need-nonce uint u0)
(define-data-var deployment-nonce uint u0)
(define-data-var contribution-nonce uint u0)

;; Data Maps

;; Resource Providers
(define-map providers
  principal
  {
    organization-name: (string-ascii 100),
    total-resources-provided: uint,
    total-deployments: uint,
    reputation-score: uint,
    registered-at: uint
  }
)

;; Available Resources
(define-map resources
  uint
  {
    provider: principal,
    resource-type: (string-ascii 100),
    quantity: uint,
    remaining-quantity: uint,
    location: (string-ascii 100),
    status: uint,
    priority-level: uint,
    registered-at: uint
  }
)

;; Disaster Needs
(define-map needs
  uint
  {
    requester: principal,
    disaster-type: (string-ascii 100),
    location: (string-ascii 100),
    required-resources: (string-ascii 200),
    urgency-level: uint,
    fulfilled: bool,
    requested-at: uint
  }
)

;; Resource Deployments
(define-map deployments
  uint
  {
    resource-id: uint,
    need-id: uint,
    provider: principal,
    recipient: principal,
    quantity: uint,
    destination: (string-ascii 100),
    route: (string-ascii 200),
    status: uint,
    deployed-at: uint,
    delivered-at: (optional uint),
    verified-at: (optional uint)
  }
)

;; Contributions Tracking
(define-map contributions
  uint
  {
    contributor: principal,
    contribution-type: (string-ascii 100),
    amount: uint,
    deployment-id: (optional uint),
    contributed-at: uint
  }
)

;; Routing Optimization Data
(define-map route-metrics
  { from-location: (string-ascii 100), to-location: (string-ascii 100) }
  {
    estimated-time: uint,
    distance: uint,
    reliability-score: uint,
    last-updated: uint
  }
)

;; Read-only functions

(define-read-only (get-provider (provider principal))
  (map-get? providers provider)
)

(define-read-only (get-resource (resource-id uint))
  (map-get? resources resource-id)
)

(define-read-only (get-need (need-id uint))
  (map-get? needs need-id)
)

(define-read-only (get-deployment (deployment-id uint))
  (map-get? deployments deployment-id)
)

(define-read-only (get-contribution (contribution-id uint))
  (map-get? contributions contribution-id)
)

(define-read-only (get-route-metrics (from-location (string-ascii 100)) (to-location (string-ascii 100)))
  (map-get? route-metrics { from-location: from-location, to-location: to-location })
)

(define-read-only (get-coordination-stats)
  (ok {
    total-resources: (var-get resource-nonce),
    total-needs: (var-get need-nonce),
    total-deployments: (var-get deployment-nonce),
    total-contributions: (var-get contribution-nonce)
  })
)

;; Public functions

;; Register as resource provider
(define-public (register-provider (organization-name (string-ascii 100)))
  (begin
    (asserts! (is-none (map-get? providers tx-sender)) (err u103))
    (ok (map-set providers tx-sender {
      organization-name: organization-name,
      total-resources-provided: u0,
      total-deployments: u0,
      reputation-score: u100,
      registered-at: block-height
    }))
  )
)

;; Register available resource
(define-public (register-resource
  (resource-type (string-ascii 100))
  (quantity uint)
  (location (string-ascii 100))
  (priority-level uint))
  (let
    (
      (resource-id (+ (var-get resource-nonce) u1))
    )
    (asserts! (is-some (map-get? providers tx-sender)) err-unauthorized)
    (asserts! (> quantity u0) err-invalid-params)
    (asserts! (<= priority-level u10) err-invalid-params)
    
    (map-set resources resource-id {
      provider: tx-sender,
      resource-type: resource-type,
      quantity: quantity,
      remaining-quantity: quantity,
      location: location,
      status: resource-status-available,
      priority-level: priority-level,
      registered-at: block-height
    })
    
    ;; Update provider stats
    (match (map-get? providers tx-sender)
      provider-data
        (map-set providers tx-sender (merge provider-data {
          total-resources-provided: (+ (get total-resources-provided provider-data) quantity)
        }))
      false
    )
    
    (var-set resource-nonce resource-id)
    (ok resource-id)
  )
)

;; Report disaster need
(define-public (report-need
  (disaster-type (string-ascii 100))
  (location (string-ascii 100))
  (required-resources (string-ascii 200))
  (urgency-level uint))
  (let
    (
      (need-id (+ (var-get need-nonce) u1))
    )
    (asserts! (<= urgency-level u10) err-invalid-params)
    (map-set needs need-id {
      requester: tx-sender,
      disaster-type: disaster-type,
      location: location,
      required-resources: required-resources,
      urgency-level: urgency-level,
      fulfilled: false,
      requested-at: block-height
    })
    (var-set need-nonce need-id)
    (ok need-id)
  )
)

;; Deploy resource to need
(define-public (deploy-resource
  (resource-id uint)
  (need-id uint)
  (quantity uint)
  (route (string-ascii 200)))
  (let
    (
      (resource (unwrap! (map-get? resources resource-id) err-not-found))
      (need (unwrap! (map-get? needs need-id) err-not-found))
      (deployment-id (+ (var-get deployment-nonce) u1))
    )
    (asserts! (is-eq tx-sender (get provider resource)) err-unauthorized)
    (asserts! (is-eq (get status resource) resource-status-available) err-invalid-status)
    (asserts! (<= quantity (get remaining-quantity resource)) err-insufficient-resources)
    (asserts! (> quantity u0) err-invalid-params)
    
    ;; Create deployment
    (map-set deployments deployment-id {
      resource-id: resource-id,
      need-id: need-id,
      provider: tx-sender,
      recipient: (get requester need),
      quantity: quantity,
      destination: (get location need),
      route: route,
      status: deployment-status-pending,
      deployed-at: block-height,
      delivered-at: none,
      verified-at: none
    })
    
    ;; Update resource
    (map-set resources resource-id (merge resource {
      remaining-quantity: (- (get remaining-quantity resource) quantity),
      status: (if (is-eq (- (get remaining-quantity resource) quantity) u0)
                resource-status-allocated
                resource-status-available)
    }))
    
    ;; Update provider stats
    (match (map-get? providers tx-sender)
      provider-data
        (map-set providers tx-sender (merge provider-data {
          total-deployments: (+ (get total-deployments provider-data) u1)
        }))
      false
    )
    
    (var-set deployment-nonce deployment-id)
    (ok deployment-id)
  )
)

;; Update deployment status
(define-public (update-deployment-status (deployment-id uint) (new-status uint))
  (let
    (
      (deployment (unwrap! (map-get? deployments deployment-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get provider deployment)) err-unauthorized)
    (ok (map-set deployments deployment-id (merge deployment {
      status: new-status
    })))
  )
)

;; Mark deployment as delivered
(define-public (mark-delivered (deployment-id uint))
  (let
    (
      (deployment (unwrap! (map-get? deployments deployment-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get provider deployment)) err-unauthorized)
    (ok (map-set deployments deployment-id (merge deployment {
      status: deployment-status-delivered,
      delivered-at: (some block-height)
    })))
  )
)

;; Verify delivery (recipient confirms)
(define-public (verify-delivery (deployment-id uint))
  (let
    (
      (deployment (unwrap! (map-get? deployments deployment-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get recipient deployment)) err-unauthorized)
    (asserts! (is-eq (get status deployment) deployment-status-delivered) err-invalid-status)
    (ok (map-set deployments deployment-id (merge deployment {
      status: deployment-status-verified,
      verified-at: (some block-height)
    })))
  )
)

;; Record contribution
(define-public (record-contribution
  (contribution-type (string-ascii 100))
  (amount uint)
  (deployment-id (optional uint)))
  (let
    (
      (contribution-id (+ (var-get contribution-nonce) u1))
    )
    (asserts! (> amount u0) err-invalid-params)
    (map-set contributions contribution-id {
      contributor: tx-sender,
      contribution-type: contribution-type,
      amount: amount,
      deployment-id: deployment-id,
      contributed-at: block-height
    })
    (var-set contribution-nonce contribution-id)
    (ok contribution-id)
  )
)

;; Update route metrics
(define-public (update-route-metrics
  (from-location (string-ascii 100))
  (to-location (string-ascii 100))
  (estimated-time uint)
  (distance uint)
  (reliability-score uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= reliability-score u100) err-invalid-params)
    (ok (map-set route-metrics
      { from-location: from-location, to-location: to-location }
      {
        estimated-time: estimated-time,
        distance: distance,
        reliability-score: reliability-score,
        last-updated: block-height
      }
    ))
  )
)

;; Mark need as fulfilled
(define-public (mark-need-fulfilled (need-id uint))
  (let
    (
      (need (unwrap! (map-get? needs need-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get requester need)) err-unauthorized)
    (ok (map-set needs need-id (merge need { fulfilled: true })))
  )
)

;; Get optimal route
(define-read-only (get-optimal-route (from-location (string-ascii 100)) (to-location (string-ascii 100)))
  (match (map-get? route-metrics { from-location: from-location, to-location: to-location })
    metrics (ok metrics)
    err-not-found
  )
)

;; Calculate deployment efficiency
(define-read-only (calculate-deployment-efficiency (deployment-id uint))
  (match (map-get? deployments deployment-id)
    deployment
      (ok {
        deployment-time: (match (get delivered-at deployment)
          delivered-time (- delivered-time (get deployed-at deployment))
          u0
        ),
        verified: (is-eq (get status deployment) deployment-status-verified)
      })
    err-not-found
  )
)


;; title: disaster-resource-allocator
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

