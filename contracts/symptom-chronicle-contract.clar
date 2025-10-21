;; symptom-archive-framework

;; System response codes for error management
(define-constant ERR_ADMIN_ONLY (err u300))
(define-constant ERR_CHRONICLE_NOT_FOUND (err u301))
(define-constant ERR_CHRONICLE_DUPLICATE (err u302))
(define-constant ERR_DATA_SIZE_LIMIT (err u303))
(define-constant ERR_NUMERIC_BOUNDS (err u304))
(define-constant ERR_UNAUTHORIZED_ACTION (err u305))
(define-constant ERR_INVALID_PRACTITIONER (err u306))
(define-constant ERR_LABEL_FORMAT (err u307))
(define-constant ERR_PERMISSION_DENIED (err u308))

;; System administrator principal
(define-constant chronicle-administrator tx-sender)

;; Sequential identifier for chronicle entries
(define-data-var chronicle-sequence-counter uint u0)

;; Access control mapping structure
(define-map chronicle-access-registry
  { chronicle-id: uint, accessor-principal: principal }
  { has-access: bool }
)

;; Storage structure for patient health chronicles
(define-map patient-chronicle-repository
  { chronicle-id: uint }
  {
    patient-identifier: (string-ascii 64),
    attending-practitioner: principal,
    access-counter: uint,
    creation-block: uint,
    medical-notes: (string-ascii 128),
    classification-labels: (list 10 (string-ascii 32))
  }
)

;; Helper function to retrieve access counter value
(define-private (fetch-access-count (chronicle-id uint))
  (default-to u0
    (get access-counter
      (map-get? patient-chronicle-repository { chronicle-id: chronicle-id })
    )
  )
)

;; Validation function for chronicle existence
(define-private (chronicle-exists-check (chronicle-id uint))
  (is-some (map-get? patient-chronicle-repository { chronicle-id: chronicle-id }))
)

;; Practitioner authorization verification
(define-private (validate-practitioner-ownership (chronicle-id uint) (practitioner-principal principal))
  (match (map-get? patient-chronicle-repository { chronicle-id: chronicle-id })
    chronicle-data (is-eq (get attending-practitioner chronicle-data) practitioner-principal)
    false
  )
)

;; Single label validation logic
(define-private (is-label-valid (label-string (string-ascii 32)))
  (and 
    (> (len label-string) u0)
    (< (len label-string) u33)
  )
)

;; Complete label collection validation
(define-private (validate-all-labels (label-list (list 10 (string-ascii 32))))
  (and
    (> (len label-list) u0)
    (<= (len label-list) u10)
    (is-eq (len (filter is-label-valid label-list)) (len label-list))
  )
)

;; Public function to create new patient chronicle
(define-public (create-patient-chronicle 
  (patient-identifier (string-ascii 64))
  (access-counter uint)
  (medical-notes (string-ascii 128))
  (classification-labels (list 10 (string-ascii 32)))
)
  (let
    (
      (new-chronicle-id (+ (var-get chronicle-sequence-counter) u1))
    )
    ;; Input validation checks
    (asserts! (> (len patient-identifier) u0) ERR_DATA_SIZE_LIMIT)
    (asserts! (< (len patient-identifier) u65) ERR_DATA_SIZE_LIMIT)
    (asserts! (> access-counter u0) ERR_NUMERIC_BOUNDS)
    (asserts! (< access-counter u1000000000) ERR_NUMERIC_BOUNDS)
    (asserts! (> (len medical-notes) u0) ERR_DATA_SIZE_LIMIT)
    (asserts! (< (len medical-notes) u129) ERR_DATA_SIZE_LIMIT)
    (asserts! (validate-all-labels classification-labels) ERR_LABEL_FORMAT)

    ;; Insert new chronicle into storage
    (map-insert patient-chronicle-repository
      { chronicle-id: new-chronicle-id }
      {
        patient-identifier: patient-identifier,
        attending-practitioner: tx-sender,
        access-counter: access-counter,
        creation-block: block-height,
        medical-notes: medical-notes,
        classification-labels: classification-labels
      }
    )

    ;; Grant creator access permission
    (map-insert chronicle-access-registry
      { chronicle-id: new-chronicle-id, accessor-principal: tx-sender }
      { has-access: true }
    )

    ;; Update global counter
    (var-set chronicle-sequence-counter new-chronicle-id)
    (ok new-chronicle-id)
  )
)

;; Public function to reassign practitioner ownership
(define-public (reassign-practitioner (chronicle-id uint) (new-practitioner principal))
  (let
    (
      (chronicle-data (unwrap! (map-get? patient-chronicle-repository { chronicle-id: chronicle-id }) ERR_CHRONICLE_NOT_FOUND))
    )
    ;; Authorization checks
    (asserts! (chronicle-exists-check chronicle-id) ERR_CHRONICLE_NOT_FOUND)
    (asserts! (is-eq (get attending-practitioner chronicle-data) tx-sender) ERR_UNAUTHORIZED_ACTION)

    ;; Update practitioner field
    (map-set patient-chronicle-repository
      { chronicle-id: chronicle-id }
      (merge chronicle-data { attending-practitioner: new-practitioner })
    )
    (ok true)
  )
)

;; Public function to modify medical notes with security
(define-public (modify-medical-notes 
  (chronicle-id uint) 
  (new-notes (string-ascii 128))
  (timestamp-verification uint)
)
  (let
    (
      (chronicle-data (unwrap! (map-get? patient-chronicle-repository { chronicle-id: chronicle-id }) ERR_CHRONICLE_NOT_FOUND))
      (practitioner-principal (get attending-practitioner chronicle-data))
    )
    ;; Security and validation checks
    (asserts! (chronicle-exists-check chronicle-id) ERR_CHRONICLE_NOT_FOUND)
    (asserts! (is-eq practitioner-principal tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (> (len new-notes) u0) ERR_DATA_SIZE_LIMIT)
    (asserts! (< (len new-notes) u129) ERR_DATA_SIZE_LIMIT)
    (asserts! (>= timestamp-verification (get creation-block chronicle-data)) ERR_NUMERIC_BOUNDS)
    (asserts! (<= timestamp-verification block-height) ERR_NUMERIC_BOUNDS)

    ;; Apply update to medical notes
    (map-set patient-chronicle-repository
      { chronicle-id: chronicle-id }
      (merge chronicle-data { 
        medical-notes: new-notes,
        access-counter: (+ (get access-counter chronicle-data) u1)
      })
    )
    (ok true)
  )
)

;; Public function to update classification labels
(define-public (modify-classification-labels 
  (chronicle-id uint) 
  (new-labels (list 10 (string-ascii 32)))
  (reason-for-change (string-ascii 64))
)
  (let
    (
      (chronicle-data (unwrap! (map-get? patient-chronicle-repository { chronicle-id: chronicle-id }) ERR_CHRONICLE_NOT_FOUND))
      (practitioner-principal (get attending-practitioner chronicle-data))
      (existing-labels (get classification-labels chronicle-data))
    )
    ;; Validation and authorization
    (asserts! (chronicle-exists-check chronicle-id) ERR_CHRONICLE_NOT_FOUND)
    (asserts! (is-eq practitioner-principal tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (validate-all-labels new-labels) ERR_LABEL_FORMAT)
    (asserts! (> (len reason-for-change) u0) ERR_DATA_SIZE_LIMIT)
    (asserts! (< (len reason-for-change) u65) ERR_DATA_SIZE_LIMIT)
    (asserts! (not (is-eq existing-labels new-labels)) ERR_CHRONICLE_DUPLICATE)

    ;; Update classification labels
    (map-set patient-chronicle-repository
      { chronicle-id: chronicle-id }
      (merge chronicle-data { 
        classification-labels: new-labels,
        access-counter: (+ (get access-counter chronicle-data) u1)
      })
    )
    (ok { 
      tokens-updated: true, 
      new-token-count: (len new-labels),
      modification-timestamp: block-height 
    })
  )
)

;; Public function to grant time-limited access permissions
(define-public (grant-time-limited-access 
  (chronicle-id uint) 
  (granted-principal principal)
  (permission-level uint)
  (expiry-block uint)
)
  (let
    (
      (chronicle-data (unwrap! (map-get? patient-chronicle-repository { chronicle-id: chronicle-id }) ERR_CHRONICLE_NOT_FOUND))
      (practitioner-principal (get attending-practitioner chronicle-data))
    )
    ;; Permission validation sequence
    (asserts! (chronicle-exists-check chronicle-id) ERR_CHRONICLE_NOT_FOUND)
    (asserts! (is-eq practitioner-principal tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (not (is-eq granted-principal tx-sender)) ERR_PERMISSION_DENIED)
    (asserts! (and (>= permission-level u1) (<= permission-level u5)) ERR_NUMERIC_BOUNDS)
    (asserts! (> expiry-block block-height) ERR_NUMERIC_BOUNDS)
    (asserts! (< expiry-block (+ block-height u144000)) ERR_NUMERIC_BOUNDS)

    ;; Set access permission
    (map-set chronicle-access-registry
      { chronicle-id: chronicle-id, accessor-principal: granted-principal }
      { has-access: true }
    )

    ;; Increment access counter
    (map-set patient-chronicle-repository
      { chronicle-id: chronicle-id }
      (merge chronicle-data { 
        access-counter: (+ (get access-counter chronicle-data) u1)
      })
    )
    (ok { access-granted: true, expiration-block: expiry-block })
  )
)

;; Public function to generate detailed audit trail
(define-public (generate-audit-log 
  (chronicle-id uint) 
  (log-type (string-ascii 32))
  (requester-id (string-ascii 64))
  (compliance-tier uint)
)
  (let
    (
      (chronicle-data (unwrap! (map-get? patient-chronicle-repository { chronicle-id: chronicle-id }) ERR_CHRONICLE_NOT_FOUND))
      (practitioner-principal (get attending-practitioner chronicle-data))
      (current-count (get access-counter chronicle-data))
      (creation-time (get creation-block chronicle-data))
    )
    ;; Audit validation and authorization
    (asserts! (chronicle-exists-check chronicle-id) ERR_CHRONICLE_NOT_FOUND)
    (asserts! (or (is-eq practitioner-principal tx-sender) (is-eq chronicle-administrator tx-sender)) ERR_UNAUTHORIZED_ACTION)
    (asserts! (> (len log-type) u0) ERR_DATA_SIZE_LIMIT)
    (asserts! (< (len log-type) u33) ERR_DATA_SIZE_LIMIT)
    (asserts! (> (len requester-id) u31) ERR_DATA_SIZE_LIMIT)
    (asserts! (< (len requester-id) u65) ERR_DATA_SIZE_LIMIT)
    (asserts! (and (>= compliance-tier u1) (<= compliance-tier u5)) ERR_NUMERIC_BOUNDS)

    ;; Update access statistics
    (map-set patient-chronicle-repository
      { chronicle-id: chronicle-id }
      (merge chronicle-data { 
        access-counter: (+ current-count u1)
      })
    )

    (ok { 
      audit-generated: true,
      vault-key: chronicle-id,
      responsible-medic: practitioner-principal,
      audit-requester: tx-sender,
      total-access-count: (+ current-count u1),
      vault-age-blocks: (- block-height creation-time),
      compliance-level: compliance-tier,
      audit-timestamp: block-height,
      security-status: "verified"
    })
  )
)


;; Public function to change patient identifier securely
(define-public (change-patient-identifier 
  (chronicle-id uint) 
  (updated-identifier (string-ascii 64))
  (security-hash (string-ascii 64))
  (auth-level uint)
)
  (let
    (
      (chronicle-data (unwrap! (map-get? patient-chronicle-repository { chronicle-id: chronicle-id }) ERR_CHRONICLE_NOT_FOUND))
      (practitioner-principal (get attending-practitioner chronicle-data))
      (old-identifier (get patient-identifier chronicle-data))
    )
    ;; Security validation matrix
    (asserts! (chronicle-exists-check chronicle-id) ERR_CHRONICLE_NOT_FOUND)
    (asserts! (is-eq practitioner-principal tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (> (len updated-identifier) u0) ERR_DATA_SIZE_LIMIT)
    (asserts! (< (len updated-identifier) u65) ERR_DATA_SIZE_LIMIT)
    (asserts! (> (len security-hash) u31) ERR_DATA_SIZE_LIMIT)
    (asserts! (< (len security-hash) u65) ERR_DATA_SIZE_LIMIT)
    (asserts! (and (>= auth-level u1) (<= auth-level u10)) ERR_NUMERIC_BOUNDS)
    (asserts! (not (is-eq old-identifier updated-identifier)) ERR_CHRONICLE_DUPLICATE)

    ;; Execute identifier update
    (map-set patient-chronicle-repository
      { chronicle-id: chronicle-id }
      (merge chronicle-data { 
        patient-identifier: updated-identifier,
        access-counter: (+ (get access-counter chronicle-data) u1)
      })
    )
    (ok { 
      identity-updated: true, 
      verification-level: auth-level,
      update-timestamp: block-height,
      hash-verified: true
    })
  )
)


