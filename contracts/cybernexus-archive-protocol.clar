;; CyberNexus Digital Archive: Comprehensive Asset Management Protocol
;; 
;; Advanced decentralized system for cataloging digital creative works
;; Enables secure ownership transfer, collaborative collections, and access control
;; Built with Clarity for immutable transparency and decentralized governance

(define-constant SYSTEM_OVERSEER tx-sender)

;; Numerical identifier for tracking sequential asset generation
(define-data-var global-asset-identifier uint u0)

;; Sequential tracker for collaborative collection groups
(define-data-var collection-group-tracker uint u0)

;; System error response definitions for transaction failures
(define-constant ERROR_NOT_FOUND (err u301))
(define-constant ERROR_ALREADY_EXISTS (err u302))
(define-constant ERROR_INVALID_TEXT (err u303))
(define-constant ERROR_SIZE_VIOLATION (err u304))
(define-constant ERROR_AUTHENTICATION_FAILED (err u305))
(define-constant ERROR_UNAUTHORIZED_ACTION (err u306))
(define-constant ERROR_ADMIN_REQUIRED (err u307))
(define-constant ERROR_OPERATION_BLOCKED (err u308))

;; Central storage for all registered digital assets and their metadata
(define-map digital-assets-vault
    {asset-identifier: uint}
    {
        work-title: (string-ascii 64),
        original-author: (string-ascii 32),
        current-holder: principal,
        content-duration: uint,
        creation-block-height: uint,
        content-category: (string-ascii 32),
        descriptive-labels: (list 8 (string-ascii 24))
    }
)

;; Access control matrix for managing viewing permissions between users and assets
(define-map viewing-privileges
    {asset-identifier: uint, authorized-viewer: principal}
    {access-enabled: bool}
)

;; Historical tracking of permission changes between principals for audit purposes
(define-map access-history-log
    {asset-identifier: uint, permission-grantor: principal, permission-recipient: principal}
    {
        permission-granted-block: uint,
        permission-revoked-block: uint,
        currently-active: bool
    }
)

;; User-generated ratings and commentary system for quality assessment
(define-map community-reviews
    {asset-identifier: uint, review-author: principal}
    {
        numerical-score: uint,
        written-commentary: (optional (string-ascii 256)),
        most-recent-edit-block: uint,
        initial-review-block: uint
    }
)

;; Aggregated statistics for community engagement metrics per asset
(define-map review-statistics
    {asset-identifier: uint}
    {
        total-review-count: uint,
        most-recent-review-block: uint
    }
)

;; Personal collection management system for individual users
(define-map personal-collection-registry
    {collection-owner: principal, collection-sequence: uint}
    {
        collection-title: (string-ascii 64),
        collection-summary: (string-ascii 128),
        creation-timestamp: uint,
        last-modification-timestamp: uint,
        contained-items-count: uint,
        public-visibility: bool
    }
)

;; Tracking mechanism for user collection counters and sequential numbering
(define-map user-collection-counters
    {collection-owner: principal}
    {most-recent-collection-id: uint}
)

;; Association table linking assets to personal collections with ordering
(define-map collection-asset-links
    {collection-owner: principal, collection-sequence: uint, asset-identifier: uint}
    {
        addition-timestamp: uint,
        ordering-position: uint
    }
)

;; Collaborative group registry for multi-user curated collections
(define-map collaborative-groups
    {group-identifier: uint}
    {
        group-designation: (string-ascii 64),
        group-overview: (string-ascii 256),
        group-founder: principal,
        thematic-category: (string-ascii 32),
        establishment-block: uint,
        last-activity-block: uint,
        member-asset-count: uint,
        collaboration-enabled: bool
    }
)

;; Membership tracking for collaborative groups with role assignments
(define-map group-membership-registry
    {group-identifier: uint, member-principal: principal}
    {
        membership-active: bool,
        joining-block-height: uint,
        founder-privileges: bool
    }
)

;; Asset inclusion tracking within collaborative groups with contribution history
(define-map group-asset-registry
    {group-identifier: uint, asset-identifier: uint}
    {
        contributing-member: principal,
        inclusion-timestamp: uint
    }
)

;; Verification function to confirm asset existence in primary registry
(define-private (verify-asset-exists (asset-identifier uint))
    (is-some (map-get? digital-assets-vault {asset-identifier: asset-identifier}))
)

;; Ownership validation function for asset rights management
(define-private (confirm-ownership-rights (asset-identifier uint) (checking-user principal))
    (match (map-get? digital-assets-vault {asset-identifier: asset-identifier})
        asset-details (is-eq (get current-holder asset-details) checking-user)
        false
    )
)

;; Duration extraction utility for asset metadata retrieval
(define-private (extract-asset-duration (asset-identifier uint))
    (default-to u0 
        (get content-duration 
            (map-get? digital-assets-vault {asset-identifier: asset-identifier})
        )
    )
)

;; Label validation for ensuring proper tag formatting and length
(define-private (validate-single-label (label (string-ascii 24)))
    (and 
        (> (len label) u0)
        (< (len label) u25)
    )
)

;; Batch label validation for verifying entire tag collections meet standards
(define-private (validate-label-collection (labels (list 8 (string-ascii 24))))
    (and
        (> (len labels) u0)
        (<= (len labels) u8)
        (is-eq (len (filter validate-single-label labels)) (len labels))
    )
)

;; Collection sequence retrieval for user library management
(define-private (fetch-latest-collection-sequence (collection-owner principal))
    (get most-recent-collection-id (default-to {most-recent-collection-id: u0} 
        (map-get? user-collection-counters {collection-owner: collection-owner})))
)

;; Asset preparation utility for bulk processing operations
(define-private (format-asset-reference (asset-identifier uint))
    {asset-identifier: asset-identifier}
)

;; Group asset integration helper for batch additions during group creation
(define-private (integrate-asset-into-group (asset-reference {asset-identifier: uint}))
    (let
        ((asset-identifier (get asset-identifier asset-reference)))
        (and 
            (verify-asset-exists asset-identifier)
            (map-insert group-asset-registry
                {group-identifier: (var-get collection-group-tracker), asset-identifier: asset-identifier}
                {
                    contributing-member: tx-sender,
                    inclusion-timestamp: block-height
                }
            )
        )
    )
)

;; Primary asset registration function for adding new works to the archive
(define-public (register-digital-asset 
        (work-title (string-ascii 64))
        (original-author (string-ascii 32))
        (content-duration uint)
        (content-category (string-ascii 32))
        (descriptive-labels (list 8 (string-ascii 24)))
    )
    (let
        ((next-asset-identifier (+ (var-get global-asset-identifier) u1)))

        ;; Comprehensive input validation for all parameters
        (asserts! (and (> (len work-title) u0) (< (len work-title) u65)) ERROR_INVALID_TEXT)
        (asserts! (and (> (len original-author) u0) (< (len original-author) u33)) ERROR_INVALID_TEXT)
        (asserts! (and (> content-duration u0) (< content-duration u10000)) ERROR_SIZE_VIOLATION)
        (asserts! (and (> (len content-category) u0) (< (len content-category) u33)) ERROR_INVALID_TEXT)
        (asserts! (validate-label-collection descriptive-labels) ERROR_INVALID_TEXT)

        ;; Asset registration in primary vault with complete metadata
        (map-insert digital-assets-vault
            {asset-identifier: next-asset-identifier}
            {
                work-title: work-title,
                original-author: original-author,
                current-holder: tx-sender,
                content-duration: content-duration,
                creation-block-height: block-height,
                content-category: content-category,
                descriptive-labels: descriptive-labels
            }
        )

        ;; Automatic permission grant to registering user for immediate access
        (map-insert viewing-privileges
            {asset-identifier: next-asset-identifier, authorized-viewer: tx-sender}
            {access-enabled: true}
        )

        ;; Global counter increment and successful registration response
        (var-set global-asset-identifier next-asset-identifier)
        (ok next-asset-identifier)
    )
)

;; Asset modification function for updating existing work metadata
(define-public (modify-asset-metadata 
        (asset-identifier uint) 
        (updated-title (string-ascii 64)) 
        (updated-duration uint) 
        (updated-category (string-ascii 32)) 
        (updated-labels (list 8 (string-ascii 24)))
    )
    (let
        ((current-asset-data (unwrap! (map-get? digital-assets-vault {asset-identifier: asset-identifier}) ERROR_NOT_FOUND)))

        ;; Authorization and existence verification
        (asserts! (verify-asset-exists asset-identifier) ERROR_NOT_FOUND)
        (asserts! (is-eq (get current-holder current-asset-data) tx-sender) ERROR_AUTHENTICATION_FAILED)
        (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERROR_INVALID_TEXT)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) ERROR_SIZE_VIOLATION)
        (asserts! (and (> (len updated-category) u0) (< (len updated-category) u33)) ERROR_INVALID_TEXT)
        (asserts! (validate-label-collection updated-labels) ERROR_INVALID_TEXT)

        ;; Metadata update preserving original author and creation timestamp
        (map-set digital-assets-vault
            {asset-identifier: asset-identifier}
            (merge current-asset-data {
                work-title: updated-title,
                content-duration: updated-duration,
                content-category: updated-category,
                descriptive-labels: updated-labels
            })
        )
        (ok true)
    )
)

;; Ownership transfer mechanism for changing asset rights holder
(define-public (transfer-asset-rights (asset-identifier uint) (recipient-principal principal))
    (let
        ((current-asset-data (unwrap! (map-get? digital-assets-vault {asset-identifier: asset-identifier}) ERROR_NOT_FOUND)))

        ;; Ownership verification and existence check
        (asserts! (verify-asset-exists asset-identifier) ERROR_NOT_FOUND)
        (asserts! (is-eq (get current-holder current-asset-data) tx-sender) ERROR_AUTHENTICATION_FAILED)

        ;; Rights transfer execution with metadata preservation
        (map-set digital-assets-vault
            {asset-identifier: asset-identifier}
            (merge current-asset-data {current-holder: recipient-principal})
        )
        (ok true)
    )
)

;; Asset removal function for complete deletion from archive
(define-public (remove-digital-asset (asset-identifier uint))
    (let
        ((current-asset-data (unwrap! (map-get? digital-assets-vault {asset-identifier: asset-identifier}) ERROR_NOT_FOUND)))

        ;; Authorization verification before deletion
        (asserts! (verify-asset-exists asset-identifier) ERROR_NOT_FOUND)
        (asserts! (is-eq (get current-holder current-asset-data) tx-sender) ERROR_AUTHENTICATION_FAILED)

        ;; Complete asset and permission data removal
        (map-delete digital-assets-vault {asset-identifier: asset-identifier})
        (map-delete viewing-privileges {asset-identifier: asset-identifier, authorized-viewer: tx-sender})
        (ok true)
    )
)

;; Permission granting mechanism for sharing asset access with other users
(define-public (authorize-asset-viewing 
        (asset-identifier uint)
        (target-viewer principal)
    )
    (let
        ((current-asset-data (unwrap! (map-get? digital-assets-vault {asset-identifier: asset-identifier}) ERROR_NOT_FOUND)))

        ;; Ownership verification and self-grant prevention
        (asserts! (verify-asset-exists asset-identifier) ERROR_NOT_FOUND)
        (asserts! (is-eq (get current-holder current-asset-data) tx-sender) ERROR_AUTHENTICATION_FAILED)
        (asserts! (not (is-eq tx-sender target-viewer)) ERROR_INVALID_TEXT)

        ;; Duplicate permission prevention
        (asserts! (is-none (map-get? viewing-privileges {asset-identifier: asset-identifier, authorized-viewer: target-viewer})) 
                 ERROR_ALREADY_EXISTS)

        ;; Permission registration in access control matrix
        (map-insert viewing-privileges
            {asset-identifier: asset-identifier, authorized-viewer: target-viewer}
            {access-enabled: true}
        )

        ;; Historical record creation for audit trail
        (map-insert access-history-log
            {asset-identifier: asset-identifier, permission-grantor: tx-sender, permission-recipient: target-viewer}
            {
                permission-granted-block: block-height,
                permission-revoked-block: u0,
                currently-active: true
            }
        )

        (ok true)
    )
)

;; Permission revocation function for removing previously granted access rights
(define-public (revoke-asset-viewing 
        (asset-identifier uint)
        (target-viewer principal)
    )
    (let
        ((current-asset-data (unwrap! (map-get? digital-assets-vault {asset-identifier: asset-identifier}) ERROR_NOT_FOUND))
         (permission-record (unwrap! (map-get? access-history-log {asset-identifier: asset-identifier, permission-grantor: tx-sender, permission-recipient: target-viewer}) ERROR_NOT_FOUND)))

        ;; Authorization and active permission verification
        (asserts! (verify-asset-exists asset-identifier) ERROR_NOT_FOUND)
        (asserts! (is-eq (get current-holder current-asset-data) tx-sender) ERROR_AUTHENTICATION_FAILED)
        (asserts! (get currently-active permission-record) ERROR_UNAUTHORIZED_ACTION)

        (ok true)
    )
)

;; Community review submission system for asset quality assessment
(define-public (submit-community-review 
        (asset-identifier uint)
        (numerical-score uint)
        (written-commentary (optional (string-ascii 256)))
    )
    (let
        ((current-asset-data (unwrap! (map-get? digital-assets-vault {asset-identifier: asset-identifier}) ERROR_NOT_FOUND))
         (user-access-data (default-to {access-enabled: false} (map-get? viewing-privileges {asset-identifier: asset-identifier, authorized-viewer: tx-sender})))
         (previous-review (map-get? community-reviews {asset-identifier: asset-identifier, review-author: tx-sender})))

        ;; Access verification and rating validation
        (asserts! (verify-asset-exists asset-identifier) ERROR_NOT_FOUND)
        (asserts! (or 
                    (is-eq (get current-holder current-asset-data) tx-sender)
                    (get access-enabled user-access-data)
                  ) 
                ERROR_UNAUTHORIZED_ACTION)
        (asserts! (and (>= numerical-score u1) (<= numerical-score u5)) ERROR_INVALID_TEXT)

        ;; Commentary length validation when provided
        (if (is-some written-commentary)
            (asserts! (and 
                        (> (len (default-to "" written-commentary)) u0) 
                        (< (len (default-to "" written-commentary)) u257)
                      ) 
                    ERROR_INVALID_TEXT)
            true
        )

        ;; Review creation or update based on previous submissions
        (if (is-some previous-review)
            ;; Existing review modification
            (map-set community-reviews
                {asset-identifier: asset-identifier, review-author: tx-sender}
                {
                    numerical-score: numerical-score,
                    written-commentary: written-commentary,
                    most-recent-edit-block: block-height,
                    initial-review-block: (get initial-review-block (unwrap! previous-review ERROR_NOT_FOUND))
                }
            )
            ;; New review registration
            (map-insert community-reviews
                {asset-identifier: asset-identifier, review-author: tx-sender}
                {
                    numerical-score: numerical-score,
                    written-commentary: written-commentary,
                    most-recent-edit-block: block-height,
                    initial-review-block: block-height
                }
            )
        )

        ;; Statistical metrics update for community engagement tracking
        (match (map-get? review-statistics {asset-identifier: asset-identifier})
            current-statistics (map-set review-statistics
                {asset-identifier: asset-identifier}
                (merge current-statistics {
                    total-review-count: (if (is-some previous-review) 
                                            (get total-review-count current-statistics) 
                                            (+ (get total-review-count current-statistics) u1)),
                    most-recent-review-block: block-height
                })
            )
            (map-insert review-statistics
                {asset-identifier: asset-identifier}
                {
                    total-review-count: u1,
                    most-recent-review-block: block-height
                }
            )
        )

        (ok true)
    )
)

;; Personal collection addition function for library management
(define-public (include-in-personal-collection 
        (collection-sequence uint)
        (asset-identifier uint)
    )
    (let
        ((collection-data (unwrap! (map-get? personal-collection-registry {collection-owner: tx-sender, collection-sequence: collection-sequence}) ERROR_NOT_FOUND))
         (current-asset-data (unwrap! (map-get? digital-assets-vault {asset-identifier: asset-identifier}) ERROR_NOT_FOUND))
         (user-access-data (default-to {access-enabled: false} (map-get? viewing-privileges {asset-identifier: asset-identifier, authorized-viewer: tx-sender}))))

        ;; Asset existence and access permission verification
        (asserts! (verify-asset-exists asset-identifier) ERROR_NOT_FOUND)
        (asserts! (or 
                    (is-eq (get current-holder current-asset-data) tx-sender)
                    (get access-enabled user-access-data)
                  ) 
                ERROR_UNAUTHORIZED_ACTION)

        ;; Duplicate inclusion prevention
        (asserts! (is-none (map-get? collection-asset-links {collection-owner: tx-sender, collection-sequence: collection-sequence, asset-identifier: asset-identifier})) 
                 ERROR_ALREADY_EXISTS)

        (ok true)
    )
)

;; Collaborative group creation with initial asset population
(define-public (establish-collaborative-group
        (group-designation (string-ascii 64))
        (group-overview (string-ascii 256))
        (thematic-category (string-ascii 32))
        (founding-assets (list 20 uint))
        (collaboration-enabled bool)
    )
    (let
        ((next-group-identifier (+ (var-get collection-group-tracker) u1))
         (verified-assets (filter verify-asset-exists founding-assets)))

        ;; Input parameter validation for group creation
        (asserts! (and (> (len group-designation) u0) (< (len group-designation) u65)) ERROR_INVALID_TEXT)
        (asserts! (and (> (len group-overview) u0) (< (len group-overview) u257)) ERROR_INVALID_TEXT)
        (asserts! (and (> (len thematic-category) u0) (< (len thematic-category) u33)) ERROR_INVALID_TEXT)

        ;; Founder membership registration with administrative privileges
        (map-insert group-membership-registry
            {group-identifier: next-group-identifier, member-principal: tx-sender}
            {
                membership-active: true,
                joining-block-height: block-height,
                founder-privileges: true
            }
        )

        ;; Batch asset integration into newly created group
        (map integrate-asset-into-group (map format-asset-reference verified-assets))

        ;; Global group counter advancement
        (var-set collection-group-tracker next-group-identifier)

        (ok next-group-identifier)
    )
)

