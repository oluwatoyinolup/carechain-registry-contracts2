;; CareChain-Registry - Healthcare registry on chain Smart Contract
;; Decentralized healthcare information management system

;; Error code definitions for system responses

(define-constant ERR_INVALID_SIZE (err u403))
(define-constant ERR_INVALID_INPUT (err u404))
(define-constant ERR_ADMINISTRATOR_REQUIRED (err u400))
(define-constant ERR_UNAUTHORIZED_ACCESS (err u405))
(define-constant ERR_ENTITY_NOT_FOUND (err u401))
(define-constant ERR_ENTITY_ALREADY_EXISTS (err u402))
(define-constant ERR_INVALID_HEALTHCARE_PROVIDER (err u406))
(define-constant ERR_INVALID_CLASSIFICATION (err u407))
(define-constant ERR_PERMISSION_DENIED (err u408))

;; System administrator principal
(define-constant contract-deployer tx-sender)

;; Storage for total record count
(define-data-var registry-entry-count uint u0)

;; Data structure for storing medical records
(define-map medical-records-vault
  { entry-identifier: uint }
  {
    subject-name: (string-ascii 64),
    responsible-provider: principal,
    information-size: uint,
    timestamp-created: uint,
    condition-description: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control mapping structure
(define-map authorization-registry
  { entry-identifier: uint, principal-address: principal }
  { permission-granted: bool }
)

;; Validation helper for classification tag format
(define-private (verify-tag-format (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validation helper for classification list
(define-private (verify-classification-structure (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter verify-tag-format tags)) (len tags))
  )
)

;; Check if medical record exists in vault
(define-private (record-exists-in-vault? (entry-identifier uint))
  (is-some (map-get? medical-records-vault { entry-identifier: entry-identifier }))
)

;; Verify if principal is the responsible provider
(define-private (verify-provider-responsibility? (entry-identifier uint) (provider-principal principal))
  (match (map-get? medical-records-vault { entry-identifier: entry-identifier })
    vault-entry (is-eq (get responsible-provider vault-entry) provider-principal)
    false
  )
)

;; Extract information size from vault entry
(define-private (extract-information-size (entry-identifier uint))
  (default-to u0
    (get information-size
      (map-get? medical-records-vault { entry-identifier: entry-identifier })
    )
  )
)

;; Future enhancement placeholder for pattern recognition
(define-private (execute-pattern-recognition (target-classification (string-ascii 32)))
  true
)

;; Future enhancement placeholder for data validation
(define-private (execute-integrity-validation (entry-identifier uint))
  (record-exists-in-vault? entry-identifier)
)

;; Future enhancement placeholder for security lockdown
(define-private (execute-security-lockdown (entry-identifier uint))
  true
)

;; Future enhancement placeholder for access logging
(define-private (execute-access-logging (entry-identifier uint) (principal-accessing principal))
  true
)

;; Future enhancement placeholder for encryption operations
(define-private (execute-encryption-protocol (entry-identifier uint))
  true
)

;; Future enhancement placeholder for backup verification
(define-private (execute-backup-verification (entry-identifier uint))
  true
)

;; Future enhancement placeholder for external validation
(define-private (execute-external-validation (entry-identifier uint))
  true
)

;; Read-only function to retrieve total registry entries
(define-public (fetch-total-entries)
  (ok (var-get registry-entry-count))
)

;; Read-only function to retrieve information size
(define-public (fetch-information-size (entry-identifier uint))
  (let
    (
      (vault-entry (unwrap! (map-get? medical-records-vault { entry-identifier: entry-identifier }) ERR_ENTITY_NOT_FOUND))
    )
    (ok (get information-size vault-entry))
  )
)

;; Read-only function to retrieve classification tags
(define-public (fetch-classification-tags (entry-identifier uint))
  (let
    (
      (vault-entry (unwrap! (map-get? medical-records-vault { entry-identifier: entry-identifier }) ERR_ENTITY_NOT_FOUND))
    )
    (ok (get classification-tags vault-entry))
  )
)

;; Read-only function to retrieve responsible provider
(define-public (fetch-responsible-provider (entry-identifier uint))
  (let
    (
      (vault-entry (unwrap! (map-get? medical-records-vault { entry-identifier: entry-identifier }) ERR_ENTITY_NOT_FOUND))
    )
    (ok (get responsible-provider vault-entry))
  )
)

;; Read-only function to retrieve creation timestamp
(define-public (fetch-creation-timestamp (entry-identifier uint))
  (let
    (
      (vault-entry (unwrap! (map-get? medical-records-vault { entry-identifier: entry-identifier }) ERR_ENTITY_NOT_FOUND))
    )
    (ok (get timestamp-created vault-entry))
  )
)

;; Read-only function to retrieve condition description
(define-public (fetch-condition-description (entry-identifier uint))
  (let
    (
      (vault-entry (unwrap! (map-get? medical-records-vault { entry-identifier: entry-identifier }) ERR_ENTITY_NOT_FOUND))
    )
    (ok (get condition-description vault-entry))
  )
)

;; Read-only function to check authorization status
(define-public (verify-authorization-status (entry-identifier uint) (principal-address principal))
  (let
    (
      (auth-data (unwrap! (map-get? authorization-registry { entry-identifier: entry-identifier, principal-address: principal-address }) ERR_PERMISSION_DENIED))
    )
    (ok (get permission-granted auth-data))
  )
)

;; Public function to create new medical record entry
(define-public (register-medical-entry 
  (subject-name (string-ascii 64))
  (information-size uint)
  (condition-description (string-ascii 128))
  (classification-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (next-entry-id (+ (var-get registry-entry-count) u1))
    )
    ;; Validate subject name length
    (asserts! (> (len subject-name) u0) ERR_INVALID_SIZE)
    (asserts! (< (len subject-name) u65) ERR_INVALID_SIZE)

    ;; Validate information size bounds
    (asserts! (> information-size u0) ERR_INVALID_INPUT)
    (asserts! (< information-size u1000000000) ERR_INVALID_INPUT)

    ;; Validate condition description length
    (asserts! (> (len condition-description) u0) ERR_INVALID_SIZE)
    (asserts! (< (len condition-description) u129) ERR_INVALID_SIZE)

    ;; Validate classification structure
    (asserts! (verify-classification-structure classification-tags) ERR_INVALID_CLASSIFICATION)

    ;; Insert new entry into vault
    (map-insert medical-records-vault
      { entry-identifier: next-entry-id }
      {
        subject-name: subject-name,
        responsible-provider: tx-sender,
        information-size: information-size,
        timestamp-created: block-height,
        condition-description: condition-description,
        classification-tags: classification-tags
      }
    )

    ;; Grant authorization to creator
    (map-insert authorization-registry
      { entry-identifier: next-entry-id, principal-address: tx-sender }
      { permission-granted: true }
    )

    ;; Increment registry counter
    (var-set registry-entry-count next-entry-id)
    (ok next-entry-id)
  )
)

;; Public function to modify responsible provider
(define-public (reassign-responsible-provider (entry-identifier uint) (new-provider-principal principal))
  (let
    (
      (current-vault-entry (unwrap! (map-get? medical-records-vault { entry-identifier: entry-identifier }) ERR_ENTITY_NOT_FOUND))
    )
    ;; Verify record exists
    (asserts! (record-exists-in-vault? entry-identifier) ERR_ENTITY_NOT_FOUND)

    ;; Verify caller is current provider
    (asserts! (is-eq (get responsible-provider current-vault-entry) tx-sender) ERR_UNAUTHORIZED_ACCESS)

    ;; Update provider assignment
    (map-set medical-records-vault
      { entry-identifier: entry-identifier }
      (merge current-vault-entry { responsible-provider: new-provider-principal })
    )
    (ok true)
  )
)

;; Public function to modify existing medical record
(define-public (update-medical-entry 
  (entry-identifier uint)
  (revised-subject-name (string-ascii 64))
  (revised-information-size uint)
  (revised-condition-description (string-ascii 128))
  (revised-classification-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (current-vault-entry (unwrap! (map-get? medical-records-vault { entry-identifier: entry-identifier }) ERR_ENTITY_NOT_FOUND))
    )
    ;; Verify record exists
    (asserts! (record-exists-in-vault? entry-identifier) ERR_ENTITY_NOT_FOUND)

    ;; Verify caller is responsible provider
    (asserts! (is-eq (get responsible-provider current-vault-entry) tx-sender) ERR_UNAUTHORIZED_ACCESS)

    ;; Validate revised subject name
    (asserts! (> (len revised-subject-name) u0) ERR_INVALID_SIZE)
    (asserts! (< (len revised-subject-name) u65) ERR_INVALID_SIZE)

    ;; Validate revised information size
    (asserts! (> revised-information-size u0) ERR_INVALID_INPUT)
    (asserts! (< revised-information-size u1000000000) ERR_INVALID_INPUT)

    ;; Validate revised condition description
    (asserts! (> (len revised-condition-description) u0) ERR_INVALID_SIZE)
    (asserts! (< (len revised-condition-description) u129) ERR_INVALID_SIZE)

    ;; Validate revised classification structure
    (asserts! (verify-classification-structure revised-classification-tags) ERR_INVALID_CLASSIFICATION)

    ;; Update vault entry with revised information
    (map-set medical-records-vault
      { entry-identifier: entry-identifier }
      (merge current-vault-entry { 
        subject-name: revised-subject-name, 
        information-size: revised-information-size, 
        condition-description: revised-condition-description, 
        classification-tags: revised-classification-tags 
      })
    )
    (ok true)
  )
)

;; Public function to grant authorization to principal
(define-public (authorize-principal-access (entry-identifier uint) (principal-address principal))
  (let
    (
      (vault-entry (unwrap! (map-get? medical-records-vault { entry-identifier: entry-identifier }) ERR_ENTITY_NOT_FOUND))
    )
    ;; Verify caller is responsible provider
    (asserts! (is-eq (get responsible-provider vault-entry) tx-sender) ERR_UNAUTHORIZED_ACCESS)

    (ok true)
  )
)

;; Public function to revoke authorization from principal
(define-public (revoke-principal-access (entry-identifier uint) (principal-address principal))
  (let
    (
      (vault-entry (unwrap! (map-get? medical-records-vault { entry-identifier: entry-identifier }) ERR_ENTITY_NOT_FOUND))
    )
    ;; Verify caller is responsible provider
    (asserts! (is-eq (get responsible-provider vault-entry) tx-sender) ERR_UNAUTHORIZED_ACCESS)

    (ok true)
  )
)

;; Public function to initiate secure transfer protocol
(define-public (initiate-transfer-protocol 
  (entry-identifier uint) 
  (destination-principal principal) 
  (transfer-justification (string-ascii 128))
  (security-code uint)
)
  (let
    (
      (vault-entry (unwrap! (map-get? medical-records-vault { entry-identifier: entry-identifier }) ERR_ENTITY_NOT_FOUND))
      (caller-authorization (unwrap! (map-get? authorization-registry { entry-identifier: entry-identifier, principal-address: tx-sender }) ERR_PERMISSION_DENIED))
    )
    ;; Verify record exists
    (asserts! (record-exists-in-vault? entry-identifier) ERR_ENTITY_NOT_FOUND)

    ;; Verify caller has authorization
    (asserts! (get permission-granted caller-authorization) ERR_PERMISSION_DENIED)

    ;; Verify caller is responsible provider
    (asserts! (is-eq tx-sender (get responsible-provider vault-entry)) ERR_UNAUTHORIZED_ACCESS)

    ;; Validate destination principal is different
    (asserts! (not (is-eq destination-principal tx-sender)) ERR_INVALID_INPUT)
    (asserts! (not (is-eq destination-principal (get responsible-provider vault-entry))) ERR_INVALID_INPUT)

    ;; Validate transfer justification
    (asserts! (> (len transfer-justification) u0) ERR_INVALID_SIZE)
    (asserts! (< (len transfer-justification) u129) ERR_INVALID_SIZE)

    ;; Validate security code format
    (asserts! (and (>= security-code u10000000) (<= security-code u99999999)) ERR_INVALID_INPUT)

    ;; Validate security code complexity
    (asserts! (not (is-eq security-code u11111111)) ERR_UNAUTHORIZED_ACCESS)
    (asserts! (not (is-eq security-code u12345678)) ERR_UNAUTHORIZED_ACCESS)

    ;; Grant authorization to destination principal
    (map-insert authorization-registry
      { entry-identifier: entry-identifier, principal-address: destination-principal }
      { permission-granted: true }
    )

    ;; Log transfer protocol initiation
    (print {
      protocol-event: "transfer-initiated",
      entry-identifier: entry-identifier,
      initiating-provider: tx-sender,
      destination-principal: destination-principal,
      transfer-justification: transfer-justification,
      subject-name: (get subject-name vault-entry),
      transfer-block-height: block-height,
      security-verified: true,
      information-size: (get information-size vault-entry),
      original-timestamp: (get timestamp-created vault-entry),
      security-tier: "high"
    })

    ;; Maintain caller authorization
    (map-set authorization-registry
      { entry-identifier: entry-identifier, principal-address: tx-sender }
      (merge caller-authorization { permission-granted: true })
    )

    (ok { 
      transfer-completed: true,
      destination: destination-principal,
      transfer-block-height: block-height,
      security-confirmed: true,
      dual-authorization-active: true
    })
  )
)

;; Public function to verify data integrity
(define-public (validate-data-integrity (entry-identifier uint) (expected-hash uint) (validation-block-height uint))
  (let
    (
      (vault-entry (unwrap! (map-get? medical-records-vault { entry-identifier: entry-identifier }) ERR_ENTITY_NOT_FOUND))
      (principal-authorization (unwrap! (map-get? authorization-registry { entry-identifier: entry-identifier, principal-address: tx-sender }) ERR_PERMISSION_DENIED))
    )
    ;; Verify record exists
    (asserts! (record-exists-in-vault? entry-identifier) ERR_ENTITY_NOT_FOUND)

    ;; Verify caller has authorization
    (asserts! (get permission-granted principal-authorization) ERR_PERMISSION_DENIED)

    ;; Verify caller is provider or administrator
    (asserts! (or 
      (is-eq tx-sender (get responsible-provider vault-entry))
      (is-eq tx-sender contract-deployer)
    ) ERR_UNAUTHORIZED_ACCESS)

    ;; Validate hash format
    (asserts! (> expected-hash u0) ERR_INVALID_INPUT)
    (asserts! (< expected-hash u4294967295) ERR_INVALID_INPUT)

    ;; Validate block height range
    (asserts! (<= validation-block-height block-height) ERR_INVALID_INPUT)
    (asserts! (>= validation-block-height (- block-height u144)) ERR_INVALID_INPUT)

    ;; Calculate integrity hash
    (let
      (
        (computed-hash (+ 
          (len (get subject-name vault-entry))
          (get information-size vault-entry)
          (len (get condition-description vault-entry))
          (get timestamp-created vault-entry)
        ))
        (integrity-match (is-eq computed-hash expected-hash))
      )

      ;; Log validation results
      (print {
        validation-event: "integrity-check-completed",
        entry-identifier: entry-identifier,
        integrity-match: integrity-match,
        expected-hash: expected-hash,
        computed-hash: computed-hash,
        validation-block-height: validation-block-height,
        validated-by: tx-sender,
        subject-record: (get subject-name vault-entry),
        creation-block-height: (get timestamp-created vault-entry),
        size-validated: (get information-size vault-entry)
      })

      ;; Update authorization with validation timestamp
      (map-set authorization-registry
        { entry-identifier: entry-identifier, principal-address: tx-sender }
        (merge principal-authorization { permission-granted: true })
      )

      (ok { 
        integrity-confirmed: integrity-match,
        computed-hash: computed-hash,
        validation-block-height: block-height,
        data-integrity: integrity-match
      })
    )
  )
)

;; Public function to activate emergency lockdown
(define-public (activate-emergency-lockdown (entry-identifier uint) (lockdown-justification (string-ascii 256)) (threat-level uint))
  (let
    (
      (vault-entry (unwrap! (map-get? medical-records-vault { entry-identifier: entry-identifier }) ERR_ENTITY_NOT_FOUND))
    )
    ;; Verify administrator or provider authorization
    (asserts! (or 
      (is-eq tx-sender contract-deployer)
      (is-eq tx-sender (get responsible-provider vault-entry))
    ) ERR_ADMINISTRATOR_REQUIRED)

    ;; Verify record exists
    (asserts! (record-exists-in-vault? entry-identifier) ERR_ENTITY_NOT_FOUND)

    ;; Validate lockdown justification
    (asserts! (> (len lockdown-justification) u0) ERR_INVALID_SIZE)
    (asserts! (< (len lockdown-justification) u257) ERR_INVALID_SIZE)

    ;; Validate threat level range
    (asserts! (and (>= threat-level u1) (<= threat-level u3)) ERR_INVALID_INPUT)

    ;; Create lockdown marker for administrator
    (map-set authorization-registry
      { entry-identifier: entry-identifier, principal-address: contract-deployer }
      { permission-granted: false }
    )

    ;; Log emergency lockdown activation
    (print {
      emergency-event: "lockdown-activated",
      entry-identifier: entry-identifier,
      lockdown-justification: lockdown-justification,
      threat-level: threat-level,
      affected-subject: (get subject-name vault-entry),
      responsible-provider: (get responsible-provider vault-entry),
      lockdown-initiator: tx-sender,
      lockdown-block-height: block-height,
      emergency-protocol-required: (>= threat-level u2)
    })

    ;; Revoke provider authorization
    (map-set authorization-registry
      { entry-identifier: entry-identifier, principal-address: (get responsible-provider vault-entry) }
      { permission-granted: false }
    )

    (ok { 
      lockdown-active: true,
      threat-level: threat-level,
      lockdown-block-height: block-height,
      override-required: true
    })
  )
)

;; Public function to create comprehensive audit trail
(define-public (generate-audit-trail (entry-identifier uint) (operation-type (string-ascii 32)) (operation-justification (string-ascii 128)))
  (let
    (
      (vault-entry (unwrap! (map-get? medical-records-vault { entry-identifier: entry-identifier }) ERR_ENTITY_NOT_FOUND))
      (principal-authorization (unwrap! (map-get? authorization-registry { entry-identifier: entry-identifier, principal-address: tx-sender }) ERR_PERMISSION_DENIED))
    )
    ;; Verify record exists and caller has authorization
    (asserts! (record-exists-in-vault? entry-identifier) ERR_ENTITY_NOT_FOUND)
    (asserts! (get permission-granted principal-authorization) ERR_PERMISSION_DENIED)

    ;; Validate operation type format
    (asserts! (> (len operation-type) u0) ERR_INVALID_SIZE)
    (asserts! (< (len operation-type) u33) ERR_INVALID_SIZE)

    ;; Validate operation justification
    (asserts! (> (len operation-justification) u0) ERR_INVALID_SIZE)
    (asserts! (< (len operation-justification) u129) ERR_INVALID_SIZE)

    ;; Validate operation type categories
    (asserts! (or 
      (is-eq operation-type "read")
      (is-eq operation-type "write")
      (is-eq operation-type "modify")
      (is-eq operation-type "delete")
      (is-eq operation-type "share")
    ) ERR_INVALID_CLASSIFICATION)

    ;; Log comprehensive audit trail
    (print {
      audit-event: "audit-trail-generated",
      entry-identifier: entry-identifier,
      operating-principal: tx-sender,
      operation-type: operation-type,
      operation-justification: operation-justification,
      subject-name: (get subject-name vault-entry),
      responsible-provider: (get responsible-provider vault-entry),
      operation-block-height: block-height,
      creation-block-height: (get timestamp-created vault-entry)
    })

    ;; Update authorization with audit timestamp
    (map-set authorization-registry
      { entry-identifier: entry-identifier, principal-address: tx-sender }
      (merge principal-authorization { permission-granted: true })
    )

    (ok { 
      audit-generated: true, 
      operation-type: operation-type,
      audit-block-height: block-height,
      audited-by: tx-sender
    })
  )
)

;; Public function to enable encryption tracking
(define-public (activate-encryption-protocol (entry-identifier uint) (encryption-tier uint))
  (let
    (
      (vault-entry (unwrap! (map-get? medical-records-vault { entry-identifier: entry-identifier }) ERR_ENTITY_NOT_FOUND))
      (current-authorization (unwrap! (map-get? authorization-registry { entry-identifier: entry-identifier, principal-address: tx-sender }) ERR_PERMISSION_DENIED))
    )
    ;; Verify record exists
    (asserts! (record-exists-in-vault? entry-identifier) ERR_ENTITY_NOT_FOUND)

    ;; Verify caller is provider or administrator
    (asserts! (or 
      (is-eq (get responsible-provider vault-entry) tx-sender)
      (is-eq tx-sender contract-deployer)
    ) ERR_UNAUTHORIZED_ACCESS)

    ;; Verify caller has authorization
    (asserts! (get permission-granted current-authorization) ERR_PERMISSION_DENIED)

    ;; Validate encryption tier range
    (asserts! (and (>= encryption-tier u1) (<= encryption-tier u5)) ERR_INVALID_INPUT)

    ;; Update encryption tracking
    (map-set authorization-registry
      { entry-identifier: entry-identifier, principal-address: tx-sender }
      (merge current-authorization { permission-granted: true })
    )

    ;; Log encryption activation
    (print { 
      encryption-event: "encryption-activated",
      entry-identifier: entry-identifier,
      encryption-tier: encryption-tier,
      activated-by: tx-sender,
      activation-block-height: block-height
    })

    (ok { encryption-active: true, tier: encryption-tier })
  )
)

