;; Chronos-Binding-Protocol - Vow Management Infrastructure
;; =========================================================
;; Decentralized protocol for managing personal and collaborative vows
;; with temporal enforcement and hierarchical priority systems built on
;; immutable blockchain technology for maximum trust and verification

;; =========================================================
;; CORE DATA PERSISTENCE LAYER
;; =========================================================

;; Primary storage mechanism for all vow-related information
(define-map vow-storage-vault
    principal
    {
        vow-description: (string-ascii 100),
        completion-status: bool
    }
)

;; Secondary storage for priority classification system
(define-map priority-classification-vault
    principal
    {
        priority-level: uint
    }
)

;; Tertiary storage for temporal constraint management
(define-map temporal-constraint-vault
    principal
    {
        deadline-block: uint,
        alert-sent: bool
    }
)

;; =========================================================
;; ERROR CODE DEFINITIONS
;; =========================================================

;; Standard error responses following HTTP conventions
(define-constant VOW_ALREADY_EXISTS_ERROR (err u409))
(define-constant INVALID_INPUT_ERROR (err u400))
(define-constant VOW_NOT_FOUND_ERROR (err u404))

;; =========================================================
;; TEMPORAL MANAGEMENT FUNCTIONS
;; =========================================================

;; Function to establish temporal boundaries for vow completion
;; Input: block-count represents the number of blocks until deadline
(define-public (configure-temporal-constraints (block-count uint))
    (let
        (
            (caller-address tx-sender)
            (current-vow (map-get? vow-storage-vault caller-address))
            (calculated-deadline (+ block-height block-count))
        )
        ;; Verify that caller has an active vow
        (if (is-some current-vow)
            ;; Validate that block count is positive
            (if (> block-count u0)
                (begin
                    ;; Store temporal constraints in dedicated vault
                    (map-set temporal-constraint-vault caller-address
                        {
                            deadline-block: calculated-deadline,
                            alert-sent: false
                        }
                    )
                    (ok "Temporal constraints successfully configured")
                )
                ;; Return error for invalid block count
                INVALID_INPUT_ERROR
            )
            ;; Return error if no vow exists
            VOW_NOT_FOUND_ERROR
        )
    )
)

;; =========================================================
;; PRIORITY CLASSIFICATION FUNCTIONS
;; =========================================================

;; Function to assign priority levels to existing vows
;; Priority scale: 1 (low) to 3 (high)
(define-public (assign-priority-classification (priority-value uint))
    (let
        (
            (caller-address tx-sender)
            (existing-vow (map-get? vow-storage-vault caller-address))
        )
        ;; Check if caller has an active vow
        (if (is-some existing-vow)
            ;; Validate priority value is within acceptable range
            (if (and (>= priority-value u1) (<= priority-value u3))
                (begin
                    ;; Store priority classification
                    (map-set priority-classification-vault caller-address
                        {
                            priority-level: priority-value
                        }
                    )
                    (ok "Priority classification successfully assigned")
                )
                ;; Return error for invalid priority value
                INVALID_INPUT_ERROR
            )
            ;; Return error if no vow exists
            VOW_NOT_FOUND_ERROR
        )
    )
)

;; =========================================================
;; VERIFICATION AND AUDIT FUNCTIONS
;; =========================================================

;; Read-only function to verify vow status without state modification
;; Returns comprehensive information about caller's vow status
(define-public (audit-vow-status)
    (let
        (
            (caller-address tx-sender)
            (vow-record (map-get? vow-storage-vault caller-address))
        )
        ;; Check if vow exists for caller
        (if (is-some vow-record)
            (let
                (
                    (vow-details (unwrap! vow-record VOW_NOT_FOUND_ERROR))
                    (description-text (get vow-description vow-details))
                    (is-completed (get completion-status vow-details))
                )
                ;; Return detailed vow information
                (ok {
                    vow-exists: true,
                    description-length: (len description-text),
                    is-fulfilled: is-completed
                })
            )
            ;; Return default status for non-existent vow
            (ok {
                vow-exists: false,
                description-length: u0,
                is-fulfilled: false
            })
        )
    )
)

;; =========================================================
;; PRIMARY VOW MANAGEMENT FUNCTIONS
;; =========================================================

;; Function to create new personal vow with description
;; Only one vow per principal address allowed
(define-public (establish-personal-vow 
    (description-text (string-ascii 100)))
    (let
        (
            (caller-address tx-sender)
            (existing-vow (map-get? vow-storage-vault caller-address))
        )
        ;; Ensure no existing vow for this address
        (if (is-none existing-vow)
            (begin
                ;; Validate description is not empty
                (if (is-eq description-text "")
                    INVALID_INPUT_ERROR
                    (begin
                        ;; Create new vow record
                        (map-set vow-storage-vault caller-address
                            {
                                vow-description: description-text,
                                completion-status: false
                            }
                        )
                        (ok "Personal vow successfully established")
                    )
                )
            )
            ;; Return error if vow already exists
            VOW_ALREADY_EXISTS_ERROR
        )
    )
)

;; Function to modify existing vow parameters
;; Allows updating both description and completion status
(define-public (modify-existing-vow
    (updated-description (string-ascii 100))
    (completion-flag bool))
    (let
        (
            (caller-address tx-sender)
            (current-vow (map-get? vow-storage-vault caller-address))
        )
        ;; Verify vow exists for modification
        (if (is-some current-vow)
            (begin
                ;; Validate updated description is not empty
                (if (is-eq updated-description "")
                    INVALID_INPUT_ERROR
                    (begin
                        ;; Validate completion flag is boolean
                        (if (or (is-eq completion-flag true) (is-eq completion-flag false))
                            (begin
                                ;; Update existing vow record
                                (map-set vow-storage-vault caller-address
                                    {
                                        vow-description: updated-description,
                                        completion-status: completion-flag
                                    }
                                )
                                (ok "Existing vow successfully modified")
                            )
                            ;; Return error for invalid completion flag
                            INVALID_INPUT_ERROR
                        )
                    )
                )
            )
            ;; Return error if vow doesn't exist
            VOW_NOT_FOUND_ERROR
        )
    )
)

;; =========================================================
;; COLLABORATIVE VOW FUNCTIONS
;; =========================================================

;; Function to assign vow to another principal address
;; Enables delegation of vows to external parties
(define-public (assign-external-vow
    (target-principal principal)
    (vow-description (string-ascii 100)))
    (let
        (
            (target-existing-vow (map-get? vow-storage-vault target-principal))
        )
        ;; Ensure target principal has no existing vow
        (if (is-none target-existing-vow)
            (begin
                ;; Validate description is not empty
                (if (is-eq vow-description "")
                    INVALID_INPUT_ERROR
                    (begin
                        ;; Create vow record for target principal
                        (map-set vow-storage-vault target-principal
                            {
                                vow-description: vow-description,
                                completion-status: false
                            }
                        )
                        (ok "External vow successfully assigned to target principal")
                    )
                )
            )
            ;; Return error if target already has vow
            VOW_ALREADY_EXISTS_ERROR
        )
    )
)

;; =========================================================
;; SYSTEM ADMINISTRATION FUNCTIONS
;; =========================================================

;; Function to completely remove all vow data for caller
;; Performs comprehensive cleanup across all storage vaults
(define-public (execute-complete-purge)
    (let
        (
            (caller-address tx-sender)
            (caller-vow (map-get? vow-storage-vault caller-address))
        )
        ;; Verify caller has vow data to purge
        (if (is-some caller-vow)
            (begin
                ;; Remove data from all three storage vaults
                (map-delete vow-storage-vault caller-address)
                (map-delete priority-classification-vault caller-address)
                (map-delete temporal-constraint-vault caller-address)
                (ok "Complete data purge successfully executed")
            )
            ;; Return error if no vow exists to purge
            VOW_NOT_FOUND_ERROR
        )
    )
)

;; Function to generate comprehensive analytics for caller
;; Provides detailed overview of all vow-related data
(define-public (compile-comprehensive-metrics)
    (let
        (
            (caller-address tx-sender)
            (vow-info (map-get? vow-storage-vault caller-address))
            (priority-info (map-get? priority-classification-vault caller-address))
            (temporal-info (map-get? temporal-constraint-vault caller-address))
        )
        ;; Check if caller has primary vow data
        (if (is-some vow-info)
            (let
                (
                    (vow-record (unwrap! vow-info VOW_NOT_FOUND_ERROR))
                    (priority-score (if (is-some priority-info) 
                                       (get priority-level (unwrap! priority-info VOW_NOT_FOUND_ERROR))
                                       u0))
                    (has-temporal-constraints (is-some temporal-info))
                )
                ;; Return comprehensive metrics
                (ok {
                    vow-active: true,
                    fulfillment-complete: (get completion-status vow-record),
                    priority-configured: (> priority-score u0),
                    temporal-constraints-set: has-temporal-constraints
                })
            )
            ;; Return default metrics for non-existent vow
            (ok {
                vow-active: false,
                fulfillment-complete: false,
                priority-configured: false,
                temporal-constraints-set: false
            })
        )
    )
)

;; =========================================================
;; EXTENDED UTILITY FUNCTIONS
;; =========================================================

;; Additional read-only function for external system integration
;; Provides basic vow existence check without detailed information
(define-read-only (check-vow-existence (target-principal principal))
    (let
        (
            (vow-record (map-get? vow-storage-vault target-principal))
        )
        ;; Return boolean indicating vow existence
        (is-some vow-record)
    )
)

;; Function to retrieve basic vow information for external queries
;; Returns essential vow data for integration purposes
(define-read-only (fetch-vow-summary (target-principal principal))
    (let
        (
            (vow-record (map-get? vow-storage-vault target-principal))
        )
        ;; Check if vow exists for target principal
        (if (is-some vow-record)
            (let
                (
                    (vow-data (unwrap-panic vow-record))
                )
                ;; Return basic vow information
                (some {
                    description: (get vow-description vow-data),
                    completed: (get completion-status vow-data)
                })
            )
            ;; Return none if vow doesn't exist
            none
        )
    )
)

;; Utility function for batch vow status verification
;; Enables checking multiple principals in single operation
(define-read-only (batch-vow-verification (principal-list (list 10 principal)))
    (map check-vow-existence principal-list)
)

;; Function to calculate vow completion percentage
;; Useful for analytics and reporting purposes
(define-read-only (calculate-completion-metrics)
    (let
        (
            (caller-address tx-sender)
            (vow-record (map-get? vow-storage-vault caller-address))
        )
        ;; Check if caller has vow
        (if (is-some vow-record)
            (let
                (
                    (vow-data (unwrap-panic vow-record))
                    (is-complete (get completion-status vow-data))
                )
                ;; Return completion percentage
                (if is-complete u100 u0)
            )
            ;; Return zero for non-existent vow
            u0
        )
    )
)

