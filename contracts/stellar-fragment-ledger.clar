;; Stellar Fragment Ledger Contract
;; Manages research discoveries and fragment analysis
;; within distributed knowledge networks

;; =========================================
;; System Configuration Parameters
;; =========================================
(define-constant PRIMARY-COORDINATOR tx-sender)

;; Error Response Definitions
(define-constant ERR-ACCESS-DENIED-NO-CLEARANCE (err u308))
(define-constant ERR-FRAGMENT-RECORD-MISSING (err u301))
(define-constant ERR-DUPLICATE-FRAGMENT-ID (err u302))
(define-constant ERR-INVALID-FRAGMENT-SPECS (err u304))
(define-constant ERR-RESEARCHER-NOT-AUTHORIZED (err u305))
(define-constant ERR-TARGET-RECIPIENT-INVALID (err u306))
(define-constant ERR-COORDINATOR-PRIVILEGE-REQUIRED (err u307))
(define-constant ERR-FRAGMENT-IDENTIFIER-CORRUPT (err u303))

;; =========================================
;; Contract State Variables and Maps
;; =========================================
(define-data-var total-fragments-registered uint u0)

(define-map fragment-access-registry
  { fragment-id: uint, researcher: principal }
  { access-granted: bool }
)

(define-map stellar-fragments-database
  { fragment-id: uint }
  {
    fragment-name: (string-ascii 64),
    lead-researcher: principal,
    research-priority: uint,
    timestamp-recorded: uint,
    research-summary: (string-ascii 128),
    study-categories: (list 10 (string-ascii 32))
  }
)

;; =========================================
;; Internal Validation Functions
;; =========================================
(define-private (check-fragment-registration (fragment-id uint))
  (is-some (map-get? stellar-fragments-database { fragment-id: fragment-id }))
)

(define-private (confirm-researcher-authority (fragment-id uint) (researcher principal))
  (match (map-get? stellar-fragments-database { fragment-id: fragment-id })
    fragment-data (is-eq (get lead-researcher fragment-data) researcher)
    false
  )
)

(define-private (verify-string-parameters (input-text (string-ascii 64)) (minimum-chars uint) (maximum-chars uint))
  (and 
    (>= (len input-text) minimum-chars)
    (<= (len input-text) maximum-chars)
  )
)

(define-private (advance-fragment-counter)
  (let ((current-count (var-get total-fragments-registered)))
    (var-set total-fragments-registered (+ current-count u1))
    (ok current-count)
  )
)

(define-private (extract-priority-level (fragment-id uint))
  (default-to u0 
    (get research-priority 
      (map-get? stellar-fragments-database { fragment-id: fragment-id })
    )
  )
)

(define-private (validate-study-category? (category (string-ascii 32)))
  (and 
    (> (len category) u0)
    (< (len category) u33)
  )
)

(define-private (validate-complete-category-list? (categories (list 10 (string-ascii 32))))
  (and
    (> (len categories) u0)
    (<= (len categories) u10)
    (is-eq (len (filter validate-study-category? categories)) (len categories))
  )
)

;; =========================================
;; Public Interface Functions
;; =========================================
(define-public (register-stellar-fragment (fragment-name (string-ascii 64)) (research-priority uint) (research-summary (string-ascii 128)) (study-categories (list 10 (string-ascii 32))))
  (let
    (
      (assigned-fragment-id (+ (var-get total-fragments-registered) u1))
    )
    (asserts! (and (> (len fragment-name) u0) (< (len fragment-name) u65)) ERR-FRAGMENT-IDENTIFIER-CORRUPT)
    (asserts! (and (> research-priority u0) (< research-priority u1000000000)) ERR-INVALID-FRAGMENT-SPECS)
    (asserts! (and (> (len research-summary) u0) (< (len research-summary) u129)) ERR-FRAGMENT-IDENTIFIER-CORRUPT)
    (asserts! (validate-complete-category-list? study-categories) ERR-FRAGMENT-IDENTIFIER-CORRUPT)

    (map-insert stellar-fragments-database
      { fragment-id: assigned-fragment-id }
      {
        fragment-name: fragment-name,
        lead-researcher: tx-sender,
        research-priority: research-priority,
        timestamp-recorded: block-height,
        research-summary: research-summary,
        study-categories: study-categories
      }
    )

    (map-insert fragment-access-registry
      { fragment-id: assigned-fragment-id, researcher: tx-sender }
      { access-granted: true }
    )

    (var-set total-fragments-registered assigned-fragment-id)
    (ok assigned-fragment-id)
  )
)

(define-public (retrieve-research-summary (fragment-id uint))
  (let
    (
      (fragment-data (unwrap! (map-get? stellar-fragments-database { fragment-id: fragment-id }) ERR-FRAGMENT-RECORD-MISSING))
    )
    (ok (get research-summary fragment-data))
  )
)

(define-public (check-researcher-authorization (fragment-id uint) (researcher principal))
  (let
    (
      (access-status (map-get? fragment-access-registry { fragment-id: fragment-id, researcher: researcher }))
    )
    (ok (is-some access-status))
  )
)

(define-public (calculate-category-count (fragment-id uint))
  (let
    (
      (fragment-data (unwrap! (map-get? stellar-fragments-database { fragment-id: fragment-id }) ERR-FRAGMENT-RECORD-MISSING))
    )
    (ok (len (get study-categories fragment-data)))
  )
)

(define-public (validate-fragment-naming (fragment-name (string-ascii 64)))
  (ok (and (> (len fragment-name) u0) (<= (len fragment-name) u64)))
)

(define-public (reassign-research-leadership (fragment-id uint) (successor-researcher principal))
  (let
    (
      (fragment-data (unwrap! (map-get? stellar-fragments-database { fragment-id: fragment-id }) ERR-FRAGMENT-RECORD-MISSING))
    )
    (asserts! (check-fragment-registration fragment-id) ERR-FRAGMENT-RECORD-MISSING)
    (asserts! (is-eq (get lead-researcher fragment-data) tx-sender) ERR-RESEARCHER-NOT-AUTHORIZED)

    (map-set stellar-fragments-database
      { fragment-id: fragment-id }
      (merge fragment-data { lead-researcher: successor-researcher })
    )
    (ok true)
  )
)

(define-public (modify-fragment-metadata (fragment-id uint) (updated-name (string-ascii 64)) (updated-priority uint) (updated-summary (string-ascii 128)) (updated-categories (list 10 (string-ascii 32))))
  (let
    (
      (fragment-data (unwrap! (map-get? stellar-fragments-database { fragment-id: fragment-id }) ERR-FRAGMENT-RECORD-MISSING))
    )
    (asserts! (check-fragment-registration fragment-id) ERR-FRAGMENT-RECORD-MISSING)
    (asserts! (is-eq (get lead-researcher fragment-data) tx-sender) ERR-RESEARCHER-NOT-AUTHORIZED)
    (asserts! (and (> (len updated-name) u0) (< (len updated-name) u65)) ERR-FRAGMENT-IDENTIFIER-CORRUPT)
    (asserts! (and (> updated-priority u0) (< updated-priority u1000000000)) ERR-INVALID-FRAGMENT-SPECS)
    (asserts! (and (> (len updated-summary) u0) (< (len updated-summary) u129)) ERR-FRAGMENT-IDENTIFIER-CORRUPT)
    (asserts! (validate-complete-category-list? updated-categories) ERR-FRAGMENT-IDENTIFIER-CORRUPT)

    (map-set stellar-fragments-database
      { fragment-id: fragment-id }
      (merge fragment-data { 
        fragment-name: updated-name, 
        research-priority: updated-priority, 
        research-summary: updated-summary, 
        study-categories: updated-categories 
      })
    )
    (ok true)
  )
)

(define-public (remove-fragment-from-ledger (fragment-id uint))
  (let
    (
      (fragment-data (unwrap! (map-get? stellar-fragments-database { fragment-id: fragment-id }) ERR-FRAGMENT-RECORD-MISSING))
    )
    (asserts! (check-fragment-registration fragment-id) ERR-FRAGMENT-RECORD-MISSING)
    (asserts! (is-eq (get lead-researcher fragment-data) tx-sender) ERR-RESEARCHER-NOT-AUTHORIZED)

    (map-delete stellar-fragments-database { fragment-id: fragment-id })
    (ok true)
  )
)

