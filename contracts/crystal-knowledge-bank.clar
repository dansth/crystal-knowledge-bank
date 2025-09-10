;; crystal-knowledge-bank - decentralized information management system with granular access controls

;; ========== ADMINISTRATIVE CONSTANTS ==========
(define-constant VAULT_ADMINISTRATOR tx-sender)

;; ========== ACCESS CONTROL DEFINITIONS ==========
(define-constant PERMISSION_VIEW "read")
(define-constant PERMISSION_EDIT "write") 
(define-constant PERMISSION_CONTROL "admin")

;; ========== OPERATIONAL ERROR CODES ==========
(define-constant ERR_UNAUTHORIZED_ACCESS (err u100))
(define-constant ERR_MALFORMED_INPUT (err u101))
(define-constant ERR_ENTITY_NOT_FOUND (err u102))
(define-constant ERR_ENTITY_ALREADY_EXISTS (err u103))
(define-constant ERR_INVALID_METADATA_FORMAT (err u104))
(define-constant ERR_ACCESS_DENIED (err u105))
(define-constant ERR_INVALID_TIME_SPAN (err u106))
(define-constant ERR_CLEARANCE_INSUFFICIENT (err u107))
(define-constant ERR_CLASSIFICATION_INVALID (err u108))

;; ========== GLOBAL SYSTEM VARIABLES ==========
(define-data-var entity-counter uint u0)

;; ========== DATA STRUCTURE DEFINITIONS ==========

;; Primary information entity storage structure
(define-map information-vault
    { entity-identifier: uint }
    {
        designation: (string-ascii 50),
        proprietor: principal,
        cryptographic-signature: (string-ascii 64),
        description: (string-ascii 200),
        genesis-block: uint,
        last-update-block: uint,
        classification: (string-ascii 20),
        tag-collection: (list 5 (string-ascii 30))
    }
)

;; Permission matrix for collaborative access management
(define-map access-permissions-registry
    { entity-identifier: uint, authorized-principal: principal }
    {
        permission-tier: (string-ascii 10),
        authorization-block: uint,
        termination-block: uint,
        edit-privileges: bool
    }
)

;; Secondary storage implementation for enhanced performance
(define-map optimized-information-vault
    { entity-identifier: uint }
    {
        designation: (string-ascii 50),
        proprietor: principal,
        cryptographic-signature: (string-ascii 64),
        description: (string-ascii 200),
        genesis-block: uint,
        last-update-block: uint,
        classification: (string-ascii 20),
        tag-collection: (list 5 (string-ascii 30))
    }
)

;; ========== INPUT VALIDATION FUNCTIONS ==========

;; Validates designation string format and length constraints
(define-private (validate-designation-format (designation (string-ascii 50)))
    (and
        (> (len designation) u0)
        (<= (len designation) u50)
    )
)

;; Verifies cryptographic signature meets protocol requirements
(define-private (validate-signature-format (signature (string-ascii 64)))
    (and
        (is-eq (len signature) u64)
        (> (len signature) u0)
    )
)

;; Ensures description text adheres to system specifications
(define-private (validate-description-format (description (string-ascii 200)))
    (and
        (>= (len description) u1)
        (<= (len description) u200)
    )
)

;; Validates individual tag structure and content
(define-private (validate-single-tag (tag (string-ascii 30)))
    (and
        (> (len tag) u0)
        (<= (len tag) u30)
    )
)

;; Comprehensive tag collection validation
(define-private (validate-tag-collection (tags (list 5 (string-ascii 30))))
    (and
        (>= (len tags) u1)
        (<= (len tags) u5)
        (is-eq (len (filter validate-single-tag tags)) (len tags))
    )
)

;; Classification category validation against system standards
(define-private (validate-classification-type (classification (string-ascii 20)))
    (and
        (>= (len classification) u1)
        (<= (len classification) u20)
    )
)

;; Permission level validation for access control
(define-private (validate-permission-level (permission-tier (string-ascii 10)))
    (or
        (is-eq permission-tier PERMISSION_VIEW)
        (is-eq permission-tier PERMISSION_EDIT)
        (is-eq permission-tier PERMISSION_CONTROL)
    )
)

;; Time duration boundary validation
(define-private (validate-time-duration (block-duration uint))
    (and
        (> block-duration u0)
        (<= block-duration u52560)
    )
)

;; Edit permission flag validation
(define-private (validate-edit-permission (edit-privileges bool))
    (or (is-eq edit-privileges true) (is-eq edit-privileges false))
)

;; Prevents self-authorization scenarios
(define-private (validate-distinct-principal (target-principal principal))
    (not (is-eq target-principal tx-sender))
)

;; ========== ENTITY VERIFICATION UTILITIES ==========

;; Confirms entity presence in the vault system
(define-private (entity-exists-check (entity-identifier uint))
    (is-some (map-get? information-vault { entity-identifier: entity-identifier }))
)

;; Verifies ownership rights for specified entity
(define-private (verify-entity-ownership (entity-identifier uint) (candidate-owner principal))
    (match (map-get? information-vault { entity-identifier: entity-identifier })
        vault-entry (is-eq (get proprietor vault-entry) candidate-owner)
        false
    )
)

;; ========== PRIMARY SYSTEM OPERATIONS ==========

;; Registers new information entity in the vault system
(define-public (establish-information-entity
    (designation (string-ascii 50))
    (cryptographic-signature (string-ascii 64))
    (description (string-ascii 200))
    (classification (string-ascii 20))
    (tag-collection (list 5 (string-ascii 30)))
)
    (let
        (
            (next-entity-id (+ (var-get entity-counter) u1))
            (current-block-height block-height)
        )
        (asserts! (validate-designation-format designation) ERR_MALFORMED_INPUT)
        (asserts! (validate-signature-format cryptographic-signature) ERR_MALFORMED_INPUT)
        (asserts! (validate-description-format description) ERR_INVALID_METADATA_FORMAT)
        (asserts! (validate-classification-type classification) ERR_CLASSIFICATION_INVALID)
        (asserts! (validate-tag-collection tag-collection) ERR_INVALID_METADATA_FORMAT)

        (map-set information-vault
            { entity-identifier: next-entity-id }
            {
                designation: designation,
                proprietor: tx-sender,
                cryptographic-signature: cryptographic-signature,
                description: description,
                genesis-block: current-block-height,
                last-update-block: current-block-height,
                classification: classification,
                tag-collection: tag-collection
            }
        )

        (var-set entity-counter next-entity-id)
        (ok next-entity-id)
    )
)

;; Modifies existing information entity with updated parameters
(define-public (modify-information-entity
    (entity-identifier uint)
    (updated-designation (string-ascii 50))
    (updated-signature (string-ascii 64))
    (updated-description (string-ascii 200))
    (updated-tags (list 5 (string-ascii 30)))
)
    (let
        (
            (existing-entity (unwrap! (map-get? information-vault { entity-identifier: entity-identifier }) ERR_ENTITY_NOT_FOUND))
        )
        (asserts! (verify-entity-ownership entity-identifier tx-sender) ERR_UNAUTHORIZED_ACCESS)
        (asserts! (validate-designation-format updated-designation) ERR_MALFORMED_INPUT)
        (asserts! (validate-signature-format updated-signature) ERR_MALFORMED_INPUT)
        (asserts! (validate-description-format updated-description) ERR_INVALID_METADATA_FORMAT)
        (asserts! (validate-tag-collection updated-tags) ERR_INVALID_METADATA_FORMAT)

        (map-set information-vault
            { entity-identifier: entity-identifier }
            (merge existing-entity {
                designation: updated-designation,
                cryptographic-signature: updated-signature,
                description: updated-description,
                last-update-block: block-height,
                tag-collection: updated-tags
            })
        )
        (ok true)
    )
)

;; Configures collaborative access permissions for specified entity
(define-public (configure-access-privileges
    (entity-identifier uint)
    (authorized-principal principal)
    (permission-tier (string-ascii 10))
    (access-duration uint)
    (edit-privileges bool)
)
    (let
        (
            (current-block-height block-height)
            (access-termination-block (+ current-block-height access-duration))
        )
        (asserts! (entity-exists-check entity-identifier) ERR_ENTITY_NOT_FOUND)
        (asserts! (verify-entity-ownership entity-identifier tx-sender) ERR_UNAUTHORIZED_ACCESS)
        (asserts! (validate-distinct-principal authorized-principal) ERR_MALFORMED_INPUT)
        (asserts! (validate-permission-level permission-tier) ERR_CLEARANCE_INSUFFICIENT)
        (asserts! (validate-time-duration access-duration) ERR_INVALID_TIME_SPAN)
        (asserts! (validate-edit-permission edit-privileges) ERR_MALFORMED_INPUT)

        (map-set access-permissions-registry
            { entity-identifier: entity-identifier, authorized-principal: authorized-principal }
            {
                permission-tier: permission-tier,
                authorization-block: current-block-height,
                termination-block: access-termination-block,
                edit-privileges: edit-privileges
            }
        )
        (ok true)
    )
)

;; ========== ALTERNATIVE IMPLEMENTATION METHODS ==========

;; Streamlined entity modification process
(define-public (streamlined-entity-revision
    (entity-identifier uint)
    (revised-designation (string-ascii 50))
    (revised-signature (string-ascii 64))
    (revised-description (string-ascii 200))
    (revised-tags (list 5 (string-ascii 30)))
)
    (let
        (
            (target-entity (unwrap! (map-get? information-vault { entity-identifier: entity-identifier }) ERR_ENTITY_NOT_FOUND))
        )
        (asserts! (verify-entity-ownership entity-identifier tx-sender) ERR_UNAUTHORIZED_ACCESS)
        (let
            (
                (enhanced-entity (merge target-entity {
                    designation: revised-designation,
                    cryptographic-signature: revised-signature,
                    description: revised-description,
                    tag-collection: revised-tags
                }))
            )
            (map-set information-vault { entity-identifier: entity-identifier } enhanced-entity)
            (ok true)
        )
    )
)

;; Accelerated entity registration protocol
(define-public (accelerated-entity-registration
    (designation (string-ascii 50))
    (cryptographic-signature (string-ascii 64))
    (description (string-ascii 200))
    (classification (string-ascii 20))
    (tag-collection (list 5 (string-ascii 30)))
)
    (let
        (
            (generated-entity-id (+ (var-get entity-counter) u1))
            (registration-block block-height)
        )
        (asserts! (validate-designation-format designation) ERR_MALFORMED_INPUT)
        (asserts! (validate-signature-format cryptographic-signature) ERR_MALFORMED_INPUT)
        (asserts! (validate-description-format description) ERR_INVALID_METADATA_FORMAT)
        (asserts! (validate-classification-type classification) ERR_CLASSIFICATION_INVALID)
        (asserts! (validate-tag-collection tag-collection) ERR_INVALID_METADATA_FORMAT)

        (map-set information-vault
            { entity-identifier: generated-entity-id }
            {
                designation: designation,
                proprietor: tx-sender,
                cryptographic-signature: cryptographic-signature,
                description: description,
                genesis-block: registration-block,
                last-update-block: registration-block,
                classification: classification,
                tag-collection: tag-collection
            }
        )

        (var-set entity-counter generated-entity-id)
        (ok generated-entity-id)
    )
)

;; Enhanced security entity modification protocol  
(define-public (secured-entity-modification
    (entity-identifier uint)
    (secure-designation (string-ascii 50))
    (secure-signature (string-ascii 64))
    (secure-description (string-ascii 200))
    (secure-tags (list 5 (string-ascii 30)))
)
    (let
        (
            (retrieved-entity (unwrap! (map-get? information-vault { entity-identifier: entity-identifier }) ERR_ENTITY_NOT_FOUND))
        )
        (asserts! (verify-entity-ownership entity-identifier tx-sender) ERR_UNAUTHORIZED_ACCESS)
        (asserts! (validate-designation-format secure-designation) ERR_MALFORMED_INPUT)
        (asserts! (validate-signature-format secure-signature) ERR_MALFORMED_INPUT)
        (asserts! (validate-description-format secure-description) ERR_INVALID_METADATA_FORMAT)
        (asserts! (validate-tag-collection secure-tags) ERR_INVALID_METADATA_FORMAT)

        (map-set information-vault
            { entity-identifier: entity-identifier }
            (merge retrieved-entity {
                designation: secure-designation,
                cryptographic-signature: secure-signature,
                description: secure-description,
                last-update-block: block-height,
                tag-collection: secure-tags
            })
        )
        (ok true)
    )
)

;; Optimized storage implementation for entity creation
(define-public (optimized-storage-entity-creation
    (designation (string-ascii 50))
    (cryptographic-signature (string-ascii 64))
    (description (string-ascii 200))
    (classification (string-ascii 20))
    (tag-collection (list 5 (string-ascii 30)))
)
    (let
        (
            (optimized-entity-id (+ (var-get entity-counter) u1))
            (creation-timestamp block-height)
        )
        (asserts! (validate-designation-format designation) ERR_MALFORMED_INPUT)
        (asserts! (validate-signature-format cryptographic-signature) ERR_MALFORMED_INPUT)
        (asserts! (validate-description-format description) ERR_INVALID_METADATA_FORMAT)
        (asserts! (validate-classification-type classification) ERR_CLASSIFICATION_INVALID)
        (asserts! (validate-tag-collection tag-collection) ERR_INVALID_METADATA_FORMAT)

        (map-set optimized-information-vault
            { entity-identifier: optimized-entity-id }
            {
                designation: designation,
                proprietor: tx-sender,
                cryptographic-signature: cryptographic-signature,
                description: description,
                genesis-block: creation-timestamp,
                last-update-block: creation-timestamp,
                classification: classification,
                tag-collection: tag-collection
            }
        )

        (var-set entity-counter optimized-entity-id)
        (ok optimized-entity-id)
    )
)

