;; Digital Apartment Maintenance System
;; A comprehensive tenant request system for reporting and tracking repair issues
;; Features: Issue submission, priority levels, contractor assignment, and status tracking

;; Contract owner and access control
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_ISSUE (err u101))
(define-constant ERR_ISSUE_NOT_FOUND (err u102))
(define-constant ERR_INVALID_STATUS (err u103))
(define-constant ERR_INVALID_PRIORITY (err u104))
(define-constant ERR_ALREADY_ASSIGNED (err u105))
(define-constant ERR_NOT_ASSIGNED (err u106))

;; Issue priorities
(define-constant PRIORITY_LOW u1)
(define-constant PRIORITY_MEDIUM u2)
(define-constant PRIORITY_HIGH u3)
(define-constant PRIORITY_EMERGENCY u4)

;; Issue status constants
(define-constant STATUS_SUBMITTED u1)
(define-constant STATUS_ASSIGNED u2)
(define-constant STATUS_IN_PROGRESS u3)
(define-constant STATUS_COMPLETED u4)
(define-constant STATUS_CANCELLED u5)

;; Data structures
(define-map maintenance-issues
  { issue-id: uint }
  {
    tenant: principal,
    apartment-unit: (string-ascii 20),
    title: (string-ascii 100),
    description: (string-ascii 500),
    priority: uint,
    status: uint,
    contractor: (optional principal),
    created-at: uint,
    updated-at: uint,
    completion-date: (optional uint)
  }
)

(define-map contractors
  { contractor: principal }
  {
    name: (string-ascii 50),
    specialties: (list 10 (string-ascii 30)),
    is-active: bool,
    total-jobs: uint,
    completed-jobs: uint
  }
)

(define-map tenant-apartments
  { tenant: principal }
  { apartment-unit: (string-ascii 20) }
)

;; Counters
(define-data-var issue-counter uint u0)
(define-data-var total-active-issues uint u0)

;; Property management authorization
(define-map property-managers { manager: principal } { authorized: bool })

;; Initialize contract owner as property manager
(map-set property-managers { manager: CONTRACT_OWNER } { authorized: true })

;; Helper functions
(define-private (is-property-manager (user principal))
  (default-to false (get authorized (map-get? property-managers { manager: user })))
)

(define-private (is-valid-priority (priority uint))
  (and (>= priority PRIORITY_LOW) (<= priority PRIORITY_EMERGENCY))
)

(define-private (is-valid-status (status uint))
  (and (>= status STATUS_SUBMITTED) (<= status STATUS_CANCELLED))
)

(define-private (increment-issue-counter)
  (let ((current-counter (var-get issue-counter)))
    (var-set issue-counter (+ current-counter u1))
    (+ current-counter u1)
  )
)

;; Property management functions
(define-public (add-property-manager (manager principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-set property-managers { manager: manager } { authorized: true })
    (ok true)
  )
)

(define-public (register-tenant (tenant principal) (apartment-unit (string-ascii 20)))
  (begin
    (asserts! (is-property-manager tx-sender) ERR_UNAUTHORIZED)
    (map-set tenant-apartments { tenant: tenant } { apartment-unit: apartment-unit })
    (ok true)
  )
)

(define-public (register-contractor
  (contractor principal)
  (name (string-ascii 50))
  (specialties (list 10 (string-ascii 30))))
  (begin
    (asserts! (is-property-manager tx-sender) ERR_UNAUTHORIZED)
    (map-set contractors
      { contractor: contractor }
      {
        name: name,
        specialties: specialties,
        is-active: true,
        total-jobs: u0,
        completed-jobs: u0
      }
    )
    (ok true)
  )
)

;; Tenant functions
(define-public (submit-maintenance-request
  (title (string-ascii 100))
  (description (string-ascii 500))
  (priority uint))
  (let
    (
      (issue-id (increment-issue-counter))
      (tenant-info (map-get? tenant-apartments { tenant: tx-sender }))
      (current-block burn-block-height)
    )
    (asserts! (is-some tenant-info) ERR_UNAUTHORIZED)
    (asserts! (is-valid-priority priority) ERR_INVALID_PRIORITY)
    (asserts! (> (len title) u0) ERR_INVALID_ISSUE)
    (asserts! (> (len description) u0) ERR_INVALID_ISSUE)

    (map-set maintenance-issues
      { issue-id: issue-id }
      {
        tenant: tx-sender,
        apartment-unit: (get apartment-unit (unwrap-panic tenant-info)),
        title: title,
        description: description,
        priority: priority,
        status: STATUS_SUBMITTED,
        contractor: none,
        created-at: current-block,
        updated-at: current-block,
        completion-date: none
      }
    )

    (var-set total-active-issues (+ (var-get total-active-issues) u1))
    (ok issue-id)
  )
)

;; Property manager functions
(define-public (assign-contractor (issue-id uint) (contractor principal))
  (let
    (
      (issue (map-get? maintenance-issues { issue-id: issue-id }))
      (contractor-info (map-get? contractors { contractor: contractor }))
      (current-block burn-block-height)
    )
    (asserts! (is-property-manager tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-some issue) ERR_ISSUE_NOT_FOUND)
    (asserts! (is-some contractor-info) ERR_UNAUTHORIZED)
    (asserts! (get is-active (unwrap-panic contractor-info)) ERR_UNAUTHORIZED)

    (let ((issue-data (unwrap-panic issue)))
      (asserts! (is-none (get contractor issue-data)) ERR_ALREADY_ASSIGNED)
      (asserts! (is-eq (get status issue-data) STATUS_SUBMITTED) ERR_INVALID_STATUS)

      (map-set maintenance-issues
        { issue-id: issue-id }
        (merge issue-data {
          contractor: (some contractor),
          status: STATUS_ASSIGNED,
          updated-at: current-block
        })
      )

      ;; Update contractor stats
      (let ((current-contractor-info (unwrap-panic contractor-info)))
        (map-set contractors
          { contractor: contractor }
          (merge current-contractor-info {
            total-jobs: (+ (get total-jobs current-contractor-info) u1)
          })
        )
      )

      (ok true)
    )
  )
)

(define-public (update-issue-status (issue-id uint) (new-status uint))
  (let
    (
      (issue (map-get? maintenance-issues { issue-id: issue-id }))
      (current-block burn-block-height)
    )
    (asserts! (is-some issue) ERR_ISSUE_NOT_FOUND)
    (asserts! (is-valid-status new-status) ERR_INVALID_STATUS)

    (let ((issue-data (unwrap-panic issue)))
      ;; Check authorization: property manager or assigned contractor
      (asserts!
        (or
          (is-property-manager tx-sender)
          (is-eq (some tx-sender) (get contractor issue-data))
        )
        ERR_UNAUTHORIZED
      )

      (let
        (
          (updated-issue (merge issue-data {
            status: new-status,
            updated-at: current-block,
            completion-date: (if (is-eq new-status STATUS_COMPLETED) (some current-block) (get completion-date issue-data))
          }))
        )
        (map-set maintenance-issues { issue-id: issue-id } updated-issue)

        ;; Update contractor completed jobs if status is completed
        (if (and (is-eq new-status STATUS_COMPLETED) (is-some (get contractor issue-data)))
          (let
            (
              (contractor (unwrap-panic (get contractor issue-data)))
              (contractor-info (unwrap-panic (map-get? contractors { contractor: contractor })))
            )
            (map-set contractors
              { contractor: contractor }
              (merge contractor-info {
                completed-jobs: (+ (get completed-jobs contractor-info) u1)
              })
            )
          )
          true
        )

        ;; Update active issues counter
        (if (or (is-eq new-status STATUS_COMPLETED) (is-eq new-status STATUS_CANCELLED))
          (var-set total-active-issues (- (var-get total-active-issues) u1))
          true
        )

        (ok true)
      )
    )
  )
)

;; Read-only functions
(define-read-only (get-issue (issue-id uint))
  (map-get? maintenance-issues { issue-id: issue-id })
)

(define-read-only (get-contractor-info (contractor principal))
  (map-get? contractors { contractor: contractor })
)

(define-read-only (get-tenant-apartment (tenant principal))
  (map-get? tenant-apartments { tenant: tenant })
)

(define-read-only (get-total-issues)
  (var-get issue-counter)
)

(define-read-only (get-active-issues-count)
  (var-get total-active-issues)
)

(define-read-only (is-authorized-manager (user principal))
  (is-property-manager user)
)

;; Emergency override function (contract owner only)
(define-public (emergency-close-issue (issue-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (is-some (map-get? maintenance-issues { issue-id: issue-id })) ERR_ISSUE_NOT_FOUND)
    (update-issue-status issue-id STATUS_CANCELLED)
  )
)
