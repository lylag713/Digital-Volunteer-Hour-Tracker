;; Digital Volunteer Hour Tracker
;; A comprehensive community service logging system for schools and organizations
;; Features: Hour recording, activity categories, verification system, and analytics

;; Constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-INPUT (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))
(define-constant ERR-INSUFFICIENT-PERMISSIONS (err u104))
(define-constant ERR-INVALID-STATUS (err u105))
(define-constant ERR-EXPIRED (err u106))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Data structures
(define-map organizations
  { org-id: uint }
  {
    name: (string-ascii 100),
    admin: principal,
    active: bool,
    created-at: uint
  }
)

(define-map organization-members
  { org-id: uint, member: principal }
  {
    role: (string-ascii 20), ;; "admin", "verifier", "volunteer"
    joined-at: uint,
    active: bool
  }
)

(define-map activity-categories
  { org-id: uint, category-id: uint }
  {
    name: (string-ascii 50),
    description: (string-ascii 200),
    requires-verification: bool,
    active: bool
  }
)

(define-map volunteer-logs
  { log-id: uint }
  {
    volunteer: principal,
    org-id: uint,
    category-id: uint,
    hours: uint, ;; in minutes for precision
    description: (string-ascii 500),
    date: uint,
    status: (string-ascii 20), ;; "pending", "verified", "rejected"
    verifier: (optional principal),
    verified-at: (optional uint),
    created-at: uint
  }
)

(define-map volunteer-totals
  { volunteer: principal, org-id: uint }
  {
    total-hours: uint, ;; in minutes
    verified-hours: uint, ;; in minutes
    total-logs: uint,
    verified-logs: uint
  }
)

;; Counters
(define-data-var next-org-id uint u1)
(define-data-var next-category-id uint u1)
(define-data-var next-log-id uint u1)

;; Organization management
(define-public (create-organization (name (string-ascii 100)))
  (let
    (
      (org-id (var-get next-org-id))
    )
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)

    (map-set organizations
      { org-id: org-id }
      {
        name: name,
        admin: tx-sender,
        active: true,
        created-at: stacks-block-height
      }
    )

    (map-set organization-members
      { org-id: org-id, member: tx-sender }
      {
        role: "admin",
        joined-at: stacks-block-height,
        active: true
      }
    )

    (var-set next-org-id (+ org-id u1))
    (ok org-id)
  )
)

(define-public (add-organization-member
  (org-id uint)
  (member principal)
  (role (string-ascii 20))
)
  (let
    (
      (org (unwrap! (map-get? organizations { org-id: org-id }) ERR-NOT-FOUND))
      (caller-membership (unwrap! (map-get? organization-members { org-id: org-id, member: tx-sender }) ERR-UNAUTHORIZED))
    )
    (asserts! (get active org) ERR-INVALID-INPUT)
    (asserts! (or
      (is-eq (get admin org) tx-sender)
      (is-eq (get role caller-membership) "admin")
    ) ERR-UNAUTHORIZED)
    (asserts! (or
      (is-eq role "admin")
      (is-eq role "verifier")
      (is-eq role "volunteer")
    ) ERR-INVALID-INPUT)

    (map-set organization-members
      { org-id: org-id, member: member }
      {
        role: role,
        joined-at: stacks-block-height,
        active: true
      }
    )

    (ok true)
  )
)

;; Activity category management
(define-public (create-activity-category
  (org-id uint)
  (name (string-ascii 50))
  (description (string-ascii 200))
  (requires-verification bool)
)
  (let
    (
      (category-id (var-get next-category-id))
      (org (unwrap! (map-get? organizations { org-id: org-id }) ERR-NOT-FOUND))
      (membership (unwrap! (map-get? organization-members { org-id: org-id, member: tx-sender }) ERR-UNAUTHORIZED))
    )
    (asserts! (get active org) ERR-INVALID-INPUT)
    (asserts! (or
      (is-eq (get admin org) tx-sender)
      (is-eq (get role membership) "admin")
    ) ERR-UNAUTHORIZED)
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)

    (map-set activity-categories
      { org-id: org-id, category-id: category-id }
      {
        name: name,
        description: description,
        requires-verification: requires-verification,
        active: true
      }
    )

    (var-set next-category-id (+ category-id u1))
    (ok category-id)
  )
)

;; Volunteer hour logging
(define-public (log-volunteer-hours
  (org-id uint)
  (category-id uint)
  (hours uint) ;; in minutes
  (description (string-ascii 500))
  (date uint)
)
  (let
    (
      (log-id (var-get next-log-id))
      (org (unwrap! (map-get? organizations { org-id: org-id }) ERR-NOT-FOUND))
      (category (unwrap! (map-get? activity-categories { org-id: org-id, category-id: category-id }) ERR-NOT-FOUND))
      (membership (unwrap! (map-get? organization-members { org-id: org-id, member: tx-sender }) ERR-UNAUTHORIZED))
      (current-totals (default-to
        { total-hours: u0, verified-hours: u0, total-logs: u0, verified-logs: u0 }
        (map-get? volunteer-totals { volunteer: tx-sender, org-id: org-id })
      ))
      (initial-status (if (get requires-verification category) "pending" "verified"))
    )
    (asserts! (get active org) ERR-INVALID-INPUT)
    (asserts! (get active category) ERR-INVALID-INPUT)
    (asserts! (get active membership) ERR-UNAUTHORIZED)
    (asserts! (> hours u0) ERR-INVALID-INPUT)
    (asserts! (> (len description) u0) ERR-INVALID-INPUT)

    (map-set volunteer-logs
      { log-id: log-id }
      {
        volunteer: tx-sender,
        org-id: org-id,
        category-id: category-id,
        hours: hours,
        description: description,
        date: date,
        status: initial-status,
        verifier: none,
        verified-at: none,
        created-at: stacks-block-height
      }
    )

    ;; Update totals
    (map-set volunteer-totals
      { volunteer: tx-sender, org-id: org-id }
      {
        total-hours: (+ (get total-hours current-totals) hours),
        verified-hours: (+ (get verified-hours current-totals)
          (if (is-eq initial-status "verified") hours u0)),
        total-logs: (+ (get total-logs current-totals) u1),
        verified-logs: (+ (get verified-logs current-totals)
          (if (is-eq initial-status "verified") u1 u0))
      }
    )

    (var-set next-log-id (+ log-id u1))
    (ok log-id)
  )
)

;; Hour verification system
(define-public (verify-volunteer-hours (log-id uint) (approved bool))
  (let
    (
      (log (unwrap! (map-get? volunteer-logs { log-id: log-id }) ERR-NOT-FOUND))
      (org-id (get org-id log))
      (volunteer (get volunteer log))
      (hours (get hours log))
      (membership (unwrap! (map-get? organization-members { org-id: org-id, member: tx-sender }) ERR-UNAUTHORIZED))
      (current-totals (unwrap! (map-get? volunteer-totals { volunteer: volunteer, org-id: org-id }) ERR-NOT-FOUND))
      (new-status (if approved "verified" "rejected"))
    )
    (asserts! (is-eq (get status log) "pending") ERR-INVALID-STATUS)
    (asserts! (or
      (is-eq (get role membership) "admin")
      (is-eq (get role membership) "verifier")
    ) ERR-UNAUTHORIZED)

    ;; Update log status
    (map-set volunteer-logs
      { log-id: log-id }
      (merge log {
        status: new-status,
        verifier: (some tx-sender),
        verified-at: (some stacks-block-height)
      })
    )

    ;; Update volunteer totals if approved
    (if approved
      (map-set volunteer-totals
        { volunteer: volunteer, org-id: org-id }
        (merge current-totals {
          verified-hours: (+ (get verified-hours current-totals) hours),
          verified-logs: (+ (get verified-logs current-totals) u1)
        })
      )
      true
    )

    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-organization (org-id uint))
  (map-get? organizations { org-id: org-id })
)

(define-read-only (get-organization-member (org-id uint) (member principal))
  (map-get? organization-members { org-id: org-id, member: member })
)

(define-read-only (get-activity-category (org-id uint) (category-id uint))
  (map-get? activity-categories { org-id: org-id, category-id: category-id })
)

(define-read-only (get-volunteer-log (log-id uint))
  (map-get? volunteer-logs { log-id: log-id })
)

(define-read-only (get-volunteer-totals (volunteer principal) (org-id uint))
  (map-get? volunteer-totals { volunteer: volunteer, org-id: org-id })
)

(define-read-only (get-volunteer-verified-hours (volunteer principal) (org-id uint))
  (match (map-get? volunteer-totals { volunteer: volunteer, org-id: org-id })
    totals (get verified-hours totals)
    u0
  )
)

(define-read-only (is-organization-admin (org-id uint) (user principal))
  (match (map-get? organizations { org-id: org-id })
    org (or
      (is-eq (get admin org) user)
      (match (map-get? organization-members { org-id: org-id, member: user })
        membership (is-eq (get role membership) "admin")
        false
      )
    )
    false
  )
)

(define-read-only (can-verify-hours (org-id uint) (user principal))
  (match (map-get? organization-members { org-id: org-id, member: user })
    membership (or
      (is-eq (get role membership) "admin")
      (is-eq (get role membership) "verifier")
    )
    false
  )
)

;; Analytics functions
(define-read-only (get-organization-stats (org-id uint))
  (let
    (
      (org (unwrap! (map-get? organizations { org-id: org-id }) (err "Organization not found")))
    )
    (ok {
      organization: org,
      next-log-id: (var-get next-log-id),
      current-block: stacks-block-height
    })
  )
)
