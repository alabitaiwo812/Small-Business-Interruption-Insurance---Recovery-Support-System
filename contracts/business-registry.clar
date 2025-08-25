;; Business Registry Contract
;; Manages business registration, profiles, and operational baselines

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-INPUT (err u101))
(define-constant ERR-BUSINESS-NOT-FOUND (err u102))
(define-constant ERR-BUSINESS-ALREADY-EXISTS (err u103))
(define-constant ERR-INVALID-VERIFICATION-LEVEL (err u104))
(define-constant ERR-INVALID-STATUS (err u105))

;; Contract owner
(define-data-var contract-owner principal tx-sender)
(define-data-var next-business-id uint u1)

;; Business profile structure
(define-map business-profiles uint {
  owner: principal,
  name: (string-ascii 100),
  industry: (string-ascii 50),
  baseline-revenue: uint,
  baseline-operations: uint,
  verification-level: uint,
  status: (string-ascii 20),
  registration-date: uint,
  last-updated: uint
})

;; Business owner lookup
(define-map owner-to-business principal uint)

;; Verification levels: 1=Basic, 2=Standard, 3=Premium, 4=Enterprise
(define-map verification-requirements uint {
  min-revenue: uint,
  min-operations: uint,
  required-docs: uint
})

;; Valid business statuses
(define-map valid-statuses (string-ascii 20) bool)

;; Initialize verification levels and valid statuses
(map-set verification-requirements u1 {min-revenue: u0, min-operations: u0, required-docs: u1})
(map-set verification-requirements u2 {min-revenue: u50000, min-operations: u50, required-docs: u3})
(map-set verification-requirements u3 {min-revenue: u200000, min-operations: u75, required-docs: u5})
(map-set verification-requirements u4 {min-revenue: u1000000, min-operations: u90, required-docs: u10})

(map-set valid-statuses "active" true)
(map-set valid-statuses "inactive" true)
(map-set valid-statuses "suspended" true)
(map-set valid-statuses "pending" true)

;; Private helper functions
(define-private (is-valid-verification-level (level uint))
  (and (>= level u1) (<= level u4)))

(define-private (is-valid-status (status (string-ascii 20)))
  (default-to false (map-get? valid-statuses status)))

(define-private (meets-verification-requirements (revenue uint) (operations uint) (level uint))
  (match (map-get? verification-requirements level)
    requirements (and
      (>= revenue (get min-revenue requirements))
      (>= operations (get min-operations requirements)))
    false))

(define-private (is-contract-owner)
  (is-eq tx-sender (var-get contract-owner)))

(define-private (is-business-owner (business-id uint))
  (match (map-get? business-profiles business-id)
    profile (is-eq tx-sender (get owner profile))
    false))

;; Public functions

;; Register a new business
(define-public (register-business
  (name (string-ascii 100))
  (industry (string-ascii 50))
  (baseline-revenue uint)
  (baseline-operations uint))
  (let ((business-id (var-get next-business-id))
        (current-time (unwrap-panic (get-block-info? time (- block-height u1)))))

    ;; Validate inputs
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    (asserts! (> (len industry) u0) ERR-INVALID-INPUT)
    (asserts! (> baseline-revenue u0) ERR-INVALID-INPUT)
    (asserts! (and (>= baseline-operations u0) (<= baseline-operations u100)) ERR-INVALID-INPUT)

    ;; Check if owner already has a business
    (asserts! (is-none (map-get? owner-to-business tx-sender)) ERR-BUSINESS-ALREADY-EXISTS)

    ;; Determine initial verification level
    (let ((verification-level
      (if (meets-verification-requirements baseline-revenue baseline-operations u4) u4
        (if (meets-verification-requirements baseline-revenue baseline-operations u3) u3
          (if (meets-verification-requirements baseline-revenue baseline-operations u2) u2
            u1)))))

      ;; Create business profile
      (map-set business-profiles business-id {
        owner: tx-sender,
        name: name,
        industry: industry,
        baseline-revenue: baseline-revenue,
        baseline-operations: baseline-operations,
        verification-level: verification-level,
        status: "pending",
        registration-date: current-time,
        last-updated: current-time
      })

      ;; Set owner mapping
      (map-set owner-to-business tx-sender business-id)

      ;; Increment next business ID
      (var-set next-business-id (+ business-id u1))

      (ok business-id))))

;; Update business profile
(define-public (update-business-profile
  (business-id uint)
  (name (string-ascii 100))
  (industry (string-ascii 50))
  (baseline-revenue uint)
  (baseline-operations uint))
  (let ((current-time (unwrap-panic (get-block-info? time (- block-height u1)))))

    ;; Validate authorization
    (asserts! (is-business-owner business-id) ERR-NOT-AUTHORIZED)

    ;; Validate inputs
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    (asserts! (> (len industry) u0) ERR-INVALID-INPUT)
    (asserts! (> baseline-revenue u0) ERR-INVALID-INPUT)
    (asserts! (and (>= baseline-operations u0) (<= baseline-operations u100)) ERR-INVALID-INPUT)

    ;; Get existing profile
    (match (map-get? business-profiles business-id)
      existing-profile
      (let ((new-verification-level
        (if (meets-verification-requirements baseline-revenue baseline-operations u4) u4
          (if (meets-verification-requirements baseline-revenue baseline-operations u3) u3
            (if (meets-verification-requirements baseline-revenue baseline-operations u2) u2
              u1)))))

        ;; Update profile
        (map-set business-profiles business-id (merge existing-profile {
          name: name,
          industry: industry,
          baseline-revenue: baseline-revenue,
          baseline-operations: baseline-operations,
          verification-level: new-verification-level,
          last-updated: current-time
        }))

        (ok true))
      ERR-BUSINESS-NOT-FOUND)))

;; Update business status (admin only)
(define-public (update-business-status (business-id uint) (new-status (string-ascii 20)))
  (let ((current-time (unwrap-panic (get-block-info? time (- block-height u1)))))

    ;; Validate authorization
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)

    ;; Validate status
    (asserts! (is-valid-status new-status) ERR-INVALID-INPUT)

    ;; Get existing profile
    (match (map-get? business-profiles business-id)
      existing-profile
      (begin
        ;; Update status
        (map-set business-profiles business-id (merge existing-profile {
          status: new-status,
          last-updated: current-time
        }))

        (ok true))
      ERR-BUSINESS-NOT-FOUND)))

;; Upgrade verification level (admin only)
(define-public (upgrade-verification-level (business-id uint) (new-level uint))
  (let ((current-time (unwrap-panic (get-block-info? time (- block-height u1)))))

    ;; Validate authorization
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)

    ;; Validate verification level
    (asserts! (is-valid-verification-level new-level) ERR-INVALID-VERIFICATION-LEVEL)

    ;; Get existing profile
    (match (map-get? business-profiles business-id)
      existing-profile
      (begin
        ;; Check if upgrade is valid (can only upgrade, not downgrade)
        (asserts! (> new-level (get verification-level existing-profile)) ERR-INVALID-INPUT)

        ;; Update verification level
        (map-set business-profiles business-id (merge existing-profile {
          verification-level: new-level,
          last-updated: current-time
        }))

        (ok true))
      ERR-BUSINESS-NOT-FOUND)))

;; Transfer business ownership
(define-public (transfer-ownership (business-id uint) (new-owner principal))
  (let ((current-time (unwrap-panic (get-block-info? time (- block-height u1)))))

    ;; Validate authorization
    (asserts! (is-business-owner business-id) ERR-NOT-AUTHORIZED)

    ;; Validate new owner doesn't already have a business
    (asserts! (is-none (map-get? owner-to-business new-owner)) ERR-BUSINESS-ALREADY-EXISTS)

    ;; Get existing profile
    (match (map-get? business-profiles business-id)
      existing-profile
      (begin
        ;; Remove old owner mapping
        (map-delete owner-to-business tx-sender)

        ;; Set new owner mapping
        (map-set owner-to-business new-owner business-id)

        ;; Update profile
        (map-set business-profiles business-id (merge existing-profile {
          owner: new-owner,
          last-updated: current-time
        }))

        (ok true))
      ERR-BUSINESS-NOT-FOUND)))

;; Read-only functions

;; Get business profile
(define-read-only (get-business-profile (business-id uint))
  (map-get? business-profiles business-id))

;; Get business by owner
(define-read-only (get-business-by-owner (owner principal))
  (match (map-get? owner-to-business owner)
    business-id (map-get? business-profiles business-id)
    none))

;; Get verification requirements
(define-read-only (get-verification-requirements (level uint))
  (map-get? verification-requirements level))

;; Check if business meets verification level
(define-read-only (check-verification-eligibility (business-id uint) (target-level uint))
  (match (map-get? business-profiles business-id)
    profile (meets-verification-requirements
      (get baseline-revenue profile)
      (get baseline-operations profile)
      target-level)
    false))

;; Get business count
(define-read-only (get-business-count)
  (- (var-get next-business-id) u1))

;; Get contract owner
(define-read-only (get-contract-owner)
  (var-get contract-owner))

;; Check if address is business owner
(define-read-only (is-owner-of-business (address principal) (business-id uint))
  (match (map-get? business-profiles business-id)
    profile (is-eq address (get owner profile))
    false))

;; Admin functions

;; Update contract owner
(define-public (set-contract-owner (new-owner principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (var-set contract-owner new-owner)
    (ok true)))

;; Add new verification level
(define-public (add-verification-level
  (level uint)
  (min-revenue uint)
  (min-operations uint)
  (required-docs uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (> level u0) ERR-INVALID-INPUT)
    (map-set verification-requirements level {
      min-revenue: min-revenue,
      min-operations: min-operations,
      required-docs: required-docs
    })
    (ok true)))

;; Add valid status
(define-public (add-valid-status (status (string-ascii 20)))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (> (len status) u0) ERR-INVALID-INPUT)
    (map-set valid-statuses status true)
    (ok true)))
