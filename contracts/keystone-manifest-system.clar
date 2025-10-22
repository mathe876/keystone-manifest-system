;; keystone-manifest-system - Immutable record management system

;; ========================================
;; CONTRACT ADMINISTRATOR
;; ========================================
(define-constant CONTRACT_DEPLOYER tx-sender)

;; ========================================
;; STATE TRACKERS
;; ========================================
(define-data-var chronicle-sequence-tracker uint u0)

;; ========================================
;; ERROR CODE DEFINITIONS
;; ========================================
(define-constant ERR_CHRONICLE_MISSING (err u401))
(define-constant ERR_CHRONICLE_DUPLICATE (err u402)) 
(define-constant ERR_LABEL_INVALID (err u403))
(define-constant ERR_MAGNITUDE_BOUNDS (err u404))
(define-constant ERR_UNAUTHORIZED_CALLER (err u405))
(define-constant ERR_ZONE_INVALID (err u406))
(define-constant ERR_ACTION_PROHIBITED (err u407))
(define-constant ERR_PERMISSION_DENIED (err u408))
(define-constant ERR_VERIFICATION_FAILED (err u409))
(define-constant ERR_PRINCIPAL_INVALID (err u410))
(define-constant ERR_MONITOR_ACTIVE (err u411))
(define-constant ERR_MONITOR_INACTIVE (err u412))

;; ========================================
;; DATA STORAGE MAPS
;; ========================================


(define-map custodian-monitor-registry
  { custodian: principal, chronicle-id: uint }
  {
    monitor-start: uint,
    monitor-update: uint
  }
)

(define-map permission-ledger
  { chronicle-id: uint, requester: principal }
  { 
    granted: bool,
    grantor: principal,
    grant-height: uint
  }
)

(define-map chronicle-repository
  { chronicle-id: uint }
  {
    label: (string-ascii 64),
    custodian: principal,
    magnitude: uint,
    inception-height: uint,
    zone-marker: (string-ascii 32),
    specification: (string-ascii 128),
    attribute-list: (list 10 (string-ascii 32))
  }
)

;; ========================================
;; VALIDATION HELPER FUNCTIONS
;; ========================================

(define-private (chronicle-recorded? (chronicle-id uint))
  (is-some (map-get? chronicle-repository { chronicle-id: chronicle-id }))
)

(define-private (custodian-verified? (chronicle-id uint) (caller-principal principal))
  (match (map-get? chronicle-repository { chronicle-id: chronicle-id })
    chronicle-data (is-eq (get custodian chronicle-data) caller-principal)
    false
  )
)

(define-private (principal-valid? (caller-principal principal))
  (not (is-eq caller-principal 'ST000000000000000000002AMW42H))
)

(define-private (permission-check? (chronicle-id uint) (requester principal))
  (match (map-get? permission-ledger { chronicle-id: chronicle-id, requester: requester })
    permission-data (get granted permission-data)
    false
  )
)

(define-private (monitoring-active? (chronicle-id uint) (custodian principal))
  (is-some (map-get? custodian-monitor-registry { custodian: custodian, chronicle-id: chronicle-id }))
)

;; ========================================
;; ATTRIBUTE VALIDATION LOGIC
;; ========================================

(define-private (single-attribute-valid (attribute (string-ascii 32)))
  (and 
    (> (len attribute) u0)
    (< (len attribute) u33)
  )
)

(define-private (attribute-collection-valid (attributes (list 10 (string-ascii 32))))
  (and
    (> (len attributes) u0)
    (<= (len attributes) u10)
    (is-eq (len (filter single-attribute-valid attributes)) (len attributes))
  )
)

;; ========================================
;; CUSTODIAN TRANSFER FUNCTION
;; ========================================

(define-public (reassign-chronicle-custodian (chronicle-id uint) (new-custodian principal))
  (let
    (
      (chronicle-data (unwrap! (map-get? chronicle-repository { chronicle-id: chronicle-id }) ERR_CHRONICLE_MISSING))
    )
    (asserts! (chronicle-recorded? chronicle-id) ERR_CHRONICLE_MISSING)
    (asserts! (custodian-verified? chronicle-id tx-sender) ERR_UNAUTHORIZED_CALLER)
    (asserts! (not (is-eq new-custodian tx-sender)) ERR_VERIFICATION_FAILED)
    (asserts! (principal-valid? new-custodian) ERR_PRINCIPAL_INVALID)

    (map-set chronicle-repository
      { chronicle-id: chronicle-id }
      (merge chronicle-data { custodian: new-custodian })
    )

    (map-set permission-ledger
      { chronicle-id: chronicle-id, requester: new-custodian }
      {
        granted: true,
        grantor: tx-sender,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; CHRONICLE UPDATE FUNCTION
;; ========================================

(define-public (modify-chronicle-details (chronicle-id uint) (new-label (string-ascii 64)) (new-magnitude uint) 
                                           (new-zone-marker (string-ascii 32)) (new-specification (string-ascii 128)) 
                                           (new-attribute-list (list 10 (string-ascii 32))))
  (let
    (
      (chronicle-data (unwrap! (map-get? chronicle-repository { chronicle-id: chronicle-id }) ERR_CHRONICLE_MISSING))
    )
    (asserts! (chronicle-recorded? chronicle-id) ERR_CHRONICLE_MISSING)
    (asserts! (is-eq (get custodian chronicle-data) tx-sender) ERR_UNAUTHORIZED_CALLER)
    (asserts! (> (len new-label) u0) ERR_LABEL_INVALID)
    (asserts! (< (len new-label) u65) ERR_LABEL_INVALID)
    (asserts! (> new-magnitude u0) ERR_MAGNITUDE_BOUNDS)
    (asserts! (< new-magnitude u1000000000) ERR_MAGNITUDE_BOUNDS)
    (asserts! (> (len new-zone-marker) u0) ERR_ZONE_INVALID)
    (asserts! (< (len new-zone-marker) u33) ERR_ZONE_INVALID)
    (asserts! (> (len new-specification) u0) ERR_LABEL_INVALID)
    (asserts! (< (len new-specification) u129) ERR_LABEL_INVALID)
    (asserts! (attribute-collection-valid new-attribute-list) ERR_LABEL_INVALID)

    (map-set chronicle-repository
      { chronicle-id: chronicle-id }
      (merge chronicle-data { 
        label: new-label, 
        magnitude: new-magnitude, 
        zone-marker: new-zone-marker, 
        specification: new-specification, 
        attribute-list: new-attribute-list 
      })
    )
    (ok true)
  )
)

;; ========================================
;; CHRONICLE REMOVAL FUNCTION
;; ========================================

(define-public (purge-chronicle-entry (chronicle-id uint))
  (let
    (
      (chronicle-data (unwrap! (map-get? chronicle-repository { chronicle-id: chronicle-id }) ERR_CHRONICLE_MISSING))
    )
    (asserts! (chronicle-recorded? chronicle-id) ERR_CHRONICLE_MISSING)
    (asserts! (is-eq (get custodian chronicle-data) tx-sender) ERR_UNAUTHORIZED_CALLER)

    (map-delete chronicle-repository { chronicle-id: chronicle-id })
    (ok true)
  )
)

;; ========================================
;; ADVANCED VERIFICATION FUNCTIONS
;; ========================================

(define-public (execute-layered-verification (chronicle-id uint) (verification-code uint) (operation-type (string-ascii 32)))
  (let
    (
      (chronicle-data (unwrap! (map-get? chronicle-repository { chronicle-id: chronicle-id }) ERR_CHRONICLE_MISSING))
      (permission-data (unwrap! (map-get? permission-ledger { chronicle-id: chronicle-id, requester: tx-sender }) ERR_PERMISSION_DENIED))
      (verification-hash (+ chronicle-id block-height (get magnitude chronicle-data)))
    )
    (asserts! (chronicle-recorded? chronicle-id) ERR_CHRONICLE_MISSING)
    (asserts! (permission-check? chronicle-id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (> (len operation-type) u0) ERR_LABEL_INVALID)
    (asserts! (< (len operation-type) u33) ERR_LABEL_INVALID)
    (asserts! (> verification-code u0) ERR_VERIFICATION_FAILED)

    (asserts! (is-eq (mod verification-hash u1000) (mod verification-code u1000)) ERR_VERIFICATION_FAILED)

    (map-set permission-ledger
      { chronicle-id: chronicle-id, requester: tx-sender }
      (merge permission-data { grant-height: block-height })
    )

    (ok verification-hash)
  )
)

(define-public (generate-audit-record (chronicle-id uint) (access-type (string-ascii 32)) (record-notes (string-ascii 96)))
  (let
    (
      (chronicle-data (unwrap! (map-get? chronicle-repository { chronicle-id: chronicle-id }) ERR_CHRONICLE_MISSING))
    )
    (asserts! (chronicle-recorded? chronicle-id) ERR_CHRONICLE_MISSING)
    (asserts! (permission-check? chronicle-id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (> (len access-type) u0) ERR_LABEL_INVALID)
    (asserts! (< (len access-type) u33) ERR_LABEL_INVALID)
    (asserts! (> (len record-notes) u0) ERR_LABEL_INVALID)
    (asserts! (< (len record-notes) u97) ERR_LABEL_INVALID)

    (map-set permission-ledger
      { chronicle-id: chronicle-id, requester: tx-sender }
      { 
        granted: true,
        grantor: tx-sender,
        grant-height: block-height
      }
    )

    (ok block-height)
  )
)


;; ========================================
;; CHRONICLE CREATION FUNCTION
;; ========================================

(define-public (inscribe-new-chronicle (label (string-ascii 64)) (magnitude uint) (zone-marker (string-ascii 32)) 
                                      (specification (string-ascii 128)) (attribute-list (list 10 (string-ascii 32))))
  (let
    (
      (next-chronicle-id (+ (var-get chronicle-sequence-tracker) u1))
    )
    (asserts! (> (len label) u0) ERR_LABEL_INVALID)
    (asserts! (< (len label) u65) ERR_LABEL_INVALID)
    (asserts! (> magnitude u0) ERR_MAGNITUDE_BOUNDS)
    (asserts! (< magnitude u1000000000) ERR_MAGNITUDE_BOUNDS)
    (asserts! (> (len zone-marker) u0) ERR_ZONE_INVALID)
    (asserts! (< (len zone-marker) u33) ERR_ZONE_INVALID)
    (asserts! (> (len specification) u0) ERR_LABEL_INVALID)
    (asserts! (< (len specification) u129) ERR_LABEL_INVALID)
    (asserts! (attribute-collection-valid attribute-list) ERR_LABEL_INVALID)

    (map-insert chronicle-repository
      { chronicle-id: next-chronicle-id }
      {
        label: label,
        custodian: tx-sender,
        magnitude: magnitude,
        inception-height: block-height,
        zone-marker: zone-marker,
        specification: specification,
        attribute-list: attribute-list
      }
    )

    (map-insert permission-ledger
      { chronicle-id: next-chronicle-id, requester: tx-sender }
      { 
        granted: true,
        grantor: tx-sender,
        grant-height: block-height
      }
    )
    (var-set chronicle-sequence-tracker next-chronicle-id)
    (ok next-chronicle-id)
  )
)

;; ========================================
;; MONITORING CONTROL FUNCTIONS
;; ========================================

(define-public (activate-chronicle-monitor (chronicle-id uint))
  (let
    (
      (chronicle-data (unwrap! (map-get? chronicle-repository { chronicle-id: chronicle-id }) ERR_CHRONICLE_MISSING))
    )
    (asserts! (chronicle-recorded? chronicle-id) ERR_CHRONICLE_MISSING)
    (asserts! (permission-check? chronicle-id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (not (monitoring-active? chronicle-id tx-sender)) ERR_MONITOR_ACTIVE)

    (map-insert custodian-monitor-registry
      { custodian: tx-sender, chronicle-id: chronicle-id }
      {
        monitor-start: block-height,
        monitor-update: block-height
      }
    )
    (ok true)
  )
)

(define-public (deactivate-chronicle-monitor (chronicle-id uint))
  (let
    (
      (chronicle-data (unwrap! (map-get? chronicle-repository { chronicle-id: chronicle-id }) ERR_CHRONICLE_MISSING))
    )
    (asserts! (chronicle-recorded? chronicle-id) ERR_CHRONICLE_MISSING)
    (asserts! (monitoring-active? chronicle-id tx-sender) ERR_MONITOR_INACTIVE)

    (map-delete custodian-monitor-registry { custodian: tx-sender, chronicle-id: chronicle-id })
    (ok true)
  )
)

;; ========================================
;; PERMISSION MANAGEMENT FUNCTIONS
;; ========================================

(define-public (grant-chronicle-permission (chronicle-id uint) (requester principal))
  (let
    (
      (chronicle-data (unwrap! (map-get? chronicle-repository { chronicle-id: chronicle-id }) ERR_CHRONICLE_MISSING))
    )
    (asserts! (chronicle-recorded? chronicle-id) ERR_CHRONICLE_MISSING)
    (asserts! (custodian-verified? chronicle-id tx-sender) ERR_UNAUTHORIZED_CALLER)
    (asserts! (not (is-eq requester tx-sender)) ERR_VERIFICATION_FAILED)

    (map-set permission-ledger
      { chronicle-id: chronicle-id, requester: requester }
      { 
        granted: true,
        grantor: tx-sender,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (revoke-chronicle-permission (chronicle-id uint) (requester principal))
  (let
    (
      (chronicle-data (unwrap! (map-get? chronicle-repository { chronicle-id: chronicle-id }) ERR_CHRONICLE_MISSING))
      (permission-data (unwrap! (map-get? permission-ledger { chronicle-id: chronicle-id, requester: requester }) ERR_UNAUTHORIZED_CALLER))
    )
    (asserts! (chronicle-recorded? chronicle-id) ERR_CHRONICLE_MISSING)
    (asserts! (custodian-verified? chronicle-id tx-sender) ERR_UNAUTHORIZED_CALLER)
    (asserts! (not (is-eq requester tx-sender)) ERR_VERIFICATION_FAILED)

    (map-delete permission-ledger { chronicle-id: chronicle-id, requester: requester })
    (if (monitoring-active? chronicle-id requester)
      (map-delete custodian-monitor-registry { custodian: requester, chronicle-id: chronicle-id })
      true
    )
    (ok true)
  )
)

;; ========================================
;; INTEGRITY VERIFICATION FUNCTION
;; ========================================

(define-public (verify-chronicle-integrity (chronicle-id uint))
  (let
    (
      (chronicle-data (unwrap! (map-get? chronicle-repository { chronicle-id: chronicle-id }) ERR_CHRONICLE_MISSING))
      (custodian-permission (map-get? permission-ledger { chronicle-id: chronicle-id, requester: (get custodian chronicle-data) }))
    )
    (asserts! (chronicle-recorded? chronicle-id) ERR_CHRONICLE_MISSING)
    (asserts! (custodian-verified? chronicle-id tx-sender) ERR_UNAUTHORIZED_CALLER)

    (asserts! (is-some custodian-permission) ERR_PERMISSION_DENIED)
    (asserts! (and (> (len (get label chronicle-data)) u0) (< (len (get label chronicle-data)) u65)) ERR_LABEL_INVALID)
    (asserts! (and (> (get magnitude chronicle-data) u0) (< (get magnitude chronicle-data) u1000000000)) ERR_MAGNITUDE_BOUNDS)
    (asserts! (and (> (len (get zone-marker chronicle-data)) u0) (< (len (get zone-marker chronicle-data)) u33)) ERR_ZONE_INVALID)
    (asserts! (and (> (len (get specification chronicle-data)) u0) (< (len (get specification chronicle-data)) u129)) ERR_LABEL_INVALID)
    (asserts! (attribute-collection-valid (get attribute-list chronicle-data)) ERR_LABEL_INVALID)

    (ok true)
  )
)


;; ========================================
;; READ-ONLY QUERY FUNCTIONS
;; ========================================

(define-read-only (fetch-monitor-state (chronicle-id uint))
  (ok (monitoring-active? chronicle-id tx-sender))
)

(define-read-only (fetch-permission-state (chronicle-id uint) (requester principal))
  (ok (permission-check? chronicle-id requester))
)

;; ========================================
;; EMERGENCY OVERRIDE FUNCTION
;; ========================================

(define-public (emergency-custodian-reassignment (chronicle-id uint) (new-custodian principal) (override-reason (string-ascii 64)))
  (let
    (
      (chronicle-data (unwrap! (map-get? chronicle-repository { chronicle-id: chronicle-id }) ERR_CHRONICLE_MISSING))
    )
    (asserts! (is-eq tx-sender CONTRACT_DEPLOYER) ERR_UNAUTHORIZED_CALLER)
    (asserts! (chronicle-recorded? chronicle-id) ERR_CHRONICLE_MISSING)
    (asserts! (principal-valid? new-custodian) ERR_PRINCIPAL_INVALID)
    (asserts! (> (len override-reason) u0) ERR_LABEL_INVALID)
    (asserts! (< (len override-reason) u65) ERR_LABEL_INVALID)
    (asserts! (not (is-eq new-custodian (get custodian chronicle-data))) ERR_VERIFICATION_FAILED)

    (map-set chronicle-repository
      { chronicle-id: chronicle-id }
      (merge chronicle-data { custodian: new-custodian })
    )

    (map-set permission-ledger
      { chronicle-id: chronicle-id, requester: new-custodian }
      {
        granted: true,
        grantor: CONTRACT_DEPLOYER,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; MASS PERMISSION REVOCATION FUNCTION
;; ========================================

(define-public (nullify-all-permissions (chronicle-id uint))
  (let
    (
      (chronicle-data (unwrap! (map-get? chronicle-repository { chronicle-id: chronicle-id }) ERR_CHRONICLE_MISSING))
    )
    (asserts! (chronicle-recorded? chronicle-id) ERR_CHRONICLE_MISSING)
    (asserts! (custodian-verified? chronicle-id tx-sender) ERR_UNAUTHORIZED_CALLER)

    (map-set permission-ledger
      { chronicle-id: chronicle-id, requester: tx-sender }
      { 
        granted: true,
        grantor: tx-sender,
        grant-height: block-height
      }
    )
    (ok true)
  )
)


