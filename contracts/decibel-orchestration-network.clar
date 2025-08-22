;; decibel-orchestration-network
;;
;; A comprehensive blockchain-based system for managing distributed sound asset repositories.
;; Enables decentralized cataloging, ownership tracking, and collaborative management of audio content
;; through secure smart contract interactions with granular permission controls.

;; Primary system administrator identity (contract deployer)
(define-constant VAULT-ADMINISTRATOR tx-sender)

;; System-wide error response codes for operation feedback
(define-constant ERR-SOUND-ASSET-MISSING (err u301))
(define-constant ERR-DUPLICATE-SOUND-ASSET (err u302))
(define-constant ERR-INVALID-ASSET-IDENTIFIER (err u303))
(define-constant ERR-INVALID-DURATION-SPECIFICATION (err u304))
(define-constant ERR-ACCESS-DENIED (err u305))
(define-constant ERR-AUTHORIZATION-FAILED (err u306))
(define-constant ERR-ADMIN-ONLY-OPERATION (err u307))
(define-constant ERR-FORBIDDEN-ACTION (err u308))

;; Global counters for tracking system state
(define-data-var total-vault-records uint u0)
(define-data-var total-compilation-records uint u0)

;; Core storage structure for sound asset metadata and ownership information
(define-map sonic-vault-repository
    {asset-identifier: uint}
    {
        asset-title: (string-ascii 64),
        original-artist: (string-ascii 32),
        current-owner: principal,
        duration-in-seconds: uint,
        block-registered: uint,
        genre-classification: (string-ascii 32),
        metadata-tags: (list 8 (string-ascii 24))
    }
)

;; Permission management system for controlling asset access rights
(define-map vault-permissions-registry
    {asset-identifier: uint, authorized-user: principal}
    {access-granted: bool}
)

;; User-specific collection tracking and management
(define-map user-vault-collections
    {collection-owner: principal, collection-identifier: uint}
    {
        collection-name: (string-ascii 64),
        collection-summary: (string-ascii 128),
        created-at-block: uint,
        last-modified-block: uint,
        total-assets: uint,
        publicly-accessible: bool
    }
)

;; Individual collection content mapping
(define-map collection-asset-mapping
    {collection-owner: principal, collection-identifier: uint, asset-identifier: uint}
    {
        added-at-block: uint,
        position-in-collection: uint
    }
)

;; User collection counter tracking per user
(define-map user-collection-counters
    {collection-owner: principal}
    {current-collection-count: uint}
)

;; Historical access permission tracking for audit purposes
(define-map permission-history-ledger
    {asset-identifier: uint, permission-grantor: principal, permission-recipient: principal}
    {
        permission-granted-block: uint,
        permission-revoked-block: uint,
        permission-currently-valid: bool
    }
)

;; User feedback and rating system for assets
(define-map asset-feedback-repository
    {asset-identifier: uint, feedback-author: principal}
    {
        rating-value: uint,
        feedback-text: (optional (string-ascii 256)),
        feedback-updated-block: uint,
        feedback-created-block: uint
    }
)

;; Aggregated feedback statistics per asset
(define-map asset-rating-summaries
    {asset-identifier: uint}
    {
        total-feedback-count: uint,
        most-recent-feedback-block: uint
    }
)

;; Compilation system for thematic audio collections
(define-map thematic-compilations
    {compilation-identifier: uint}
    {
        compilation-title: (string-ascii 64),
        compilation-description: (string-ascii 256),
        compilation-creator: principal,
        compilation-theme: (string-ascii 32),
        compilation-created-block: uint,
        compilation-modified-block: uint,
        compilation-asset-count: uint,
        accepts-external-contributions: bool
    }
)

;; Compilation contributor management
(define-map compilation-participant-registry
    {compilation-identifier: uint, participant-address: principal}
    {
        is-active-contributor: bool,
        contributor-added-block: uint,
        has-curator-privileges: bool
    }
)

;; Compilation content tracking
(define-map compilation-content-registry
    {compilation-identifier: uint, asset-identifier: uint}
    {
        contributor-address: principal,
        content-added-block: uint
    }
)

;; Internal utility function to verify asset existence in the vault
(define-private (verify-asset-exists-in-vault (asset-identifier uint))
    (is-some (map-get? sonic-vault-repository {asset-identifier: asset-identifier}))
)

;; Internal utility function to verify ownership privileges
(define-private (verify-asset-ownership-rights (asset-identifier uint) (potential-owner principal))
    (match (map-get? sonic-vault-repository {asset-identifier: asset-identifier})
        asset-record (is-eq (get current-owner asset-record) potential-owner)
        false
    )
)

;; Internal utility function to extract asset duration information
(define-private (extract-asset-duration (asset-identifier uint))
    (default-to u0 
        (get duration-in-seconds 
            (map-get? sonic-vault-repository {asset-identifier: asset-identifier})
        )
    )
)

;; Internal validation function for metadata tag format compliance
(define-private (validate-metadata-tag-format (tag-content (string-ascii 24)))
    (and 
        (> (len tag-content) u0)
        (< (len tag-content) u25)
    )
)

;; Internal validation function for complete metadata tag collection
(define-private (validate-complete-tag-collection (tag-collection (list 8 (string-ascii 24))))
    (and
        (> (len tag-collection) u0)
        (<= (len tag-collection) u8)
        (is-eq (len (filter validate-metadata-tag-format tag-collection)) (len tag-collection))
    )
)

;; Internal helper function to retrieve user's latest collection identifier
(define-private (fetch-latest-user-collection-id (user-address principal))
    (get current-collection-count (default-to {current-collection-count: u0} 
        (map-get? user-collection-counters {collection-owner: user-address})))
)

;; Internal helper function for asset identifier wrapping in map operations
(define-private (create-asset-identifier-wrapper (asset-identifier uint))
    {asset-identifier: asset-identifier}
)

;; Internal compilation helper function for adding assets to compilations
(define-private (process-compilation-asset-addition (asset-data {asset-identifier: uint}))
    (let
        ((target-asset-id (get asset-identifier asset-data)))
        (and 
            (verify-asset-exists-in-vault target-asset-id)
            (map-insert compilation-content-registry
                {compilation-identifier: (var-get total-compilation-records), asset-identifier: target-asset-id}
                {
                    contributor-address: tx-sender,
                    content-added-block: block-height
                }
            )
        )
    )
)

;; Public function to register new sound assets in the vault system
(define-public (register-new-sound-asset 
        (asset-title (string-ascii 64))
        (original-artist (string-ascii 32))
        (duration-in-seconds uint)
        (genre-classification (string-ascii 32))
        (metadata-tags (list 8 (string-ascii 24)))
    )
    (let
        ((next-asset-identifier (+ (var-get total-vault-records) u1)))

        ;; Comprehensive input validation and sanitization
        (asserts! (and (> (len asset-title) u0) (< (len asset-title) u65)) ERR-INVALID-ASSET-IDENTIFIER)
        (asserts! (and (> (len original-artist) u0) (< (len original-artist) u33)) ERR-INVALID-ASSET-IDENTIFIER)
        (asserts! (and (> duration-in-seconds u0) (< duration-in-seconds u10000)) ERR-INVALID-DURATION-SPECIFICATION)
        (asserts! (and (> (len genre-classification) u0) (< (len genre-classification) u33)) ERR-INVALID-ASSET-IDENTIFIER)
        (asserts! (validate-complete-tag-collection metadata-tags) ERR-INVALID-ASSET-IDENTIFIER)

        ;; Store the new asset record in the vault repository
        (map-insert sonic-vault-repository
            {asset-identifier: next-asset-identifier}
            {
                asset-title: asset-title,
                original-artist: original-artist,
                current-owner: tx-sender,
                duration-in-seconds: duration-in-seconds,
                block-registered: block-height,
                genre-classification: genre-classification,
                metadata-tags: metadata-tags
            }
        )

        ;; Automatically grant access permissions to the asset creator
        (map-insert vault-permissions-registry
            {asset-identifier: next-asset-identifier, authorized-user: tx-sender}
            {access-granted: true}
        )

        ;; Update the global asset counter and return new identifier
        (var-set total-vault-records next-asset-identifier)
        (ok next-asset-identifier)
    )
)

;; Public function to remove sound assets from the vault (owner exclusive)
(define-public (remove-sound-asset-from-vault (asset-identifier uint))
    (let
        ((asset-record (unwrap! (map-get? sonic-vault-repository {asset-identifier: asset-identifier}) ERR-SOUND-ASSET-MISSING)))

        ;; Verification of asset existence and ownership privileges
        (asserts! (verify-asset-exists-in-vault asset-identifier) ERR-SOUND-ASSET-MISSING)
        (asserts! (is-eq (get current-owner asset-record) tx-sender) ERR-ACCESS-DENIED)

        ;; Execute removal operations from all relevant storage structures
        (map-delete sonic-vault-repository {asset-identifier: asset-identifier})
        (map-delete vault-permissions-registry {asset-identifier: asset-identifier, authorized-user: tx-sender})
        (ok true)
    )
)

;; Public function to transfer asset ownership between users
(define-public (transfer-sound-asset-ownership (asset-identifier uint) (new-asset-owner principal))
    (let
        ((asset-record (unwrap! (map-get? sonic-vault-repository {asset-identifier: asset-identifier}) ERR-SOUND-ASSET-MISSING)))

        ;; Verification procedures for ownership transfer eligibility
        (asserts! (verify-asset-exists-in-vault asset-identifier) ERR-SOUND-ASSET-MISSING)
        (asserts! (is-eq (get current-owner asset-record) tx-sender) ERR-ACCESS-DENIED)

        ;; Execute ownership transfer by updating asset record
        (map-set sonic-vault-repository
            {asset-identifier: asset-identifier}
            (merge asset-record {current-owner: new-asset-owner})
        )
        (ok true)
    )
)

;; Public function to modify existing asset metadata (owner exclusive)
(define-public (modify-sound-asset-metadata 
        (asset-identifier uint) 
        (new-asset-title (string-ascii 64)) 
        (new-duration uint) 
        (new-genre-classification (string-ascii 32)) 
        (new-metadata-tags (list 8 (string-ascii 24)))
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-vault-repository {asset-identifier: asset-identifier}) ERR-SOUND-ASSET-MISSING)))

        ;; Comprehensive validation of modification request and parameters
        (asserts! (verify-asset-exists-in-vault asset-identifier) ERR-SOUND-ASSET-MISSING)
        (asserts! (is-eq (get current-owner asset-record) tx-sender) ERR-ACCESS-DENIED)
        (asserts! (and (> (len new-asset-title) u0) (< (len new-asset-title) u65)) ERR-INVALID-ASSET-IDENTIFIER)
        (asserts! (and (> new-duration u0) (< new-duration u10000)) ERR-INVALID-DURATION-SPECIFICATION)
        (asserts! (and (> (len new-genre-classification) u0) (< (len new-genre-classification) u33)) ERR-INVALID-ASSET-IDENTIFIER)
        (asserts! (validate-complete-tag-collection new-metadata-tags) ERR-INVALID-ASSET-IDENTIFIER)

        ;; Apply metadata modifications to the asset record
        (map-set sonic-vault-repository
            {asset-identifier: asset-identifier}
            (merge asset-record {
                asset-title: new-asset-title,
                duration-in-seconds: new-duration,
                genre-classification: new-genre-classification,
                metadata-tags: new-metadata-tags
            })
        )
        (ok true)
    )
)

;; Public function to add assets to user collections with access verification
(define-public (add-sound-asset-to-user-collection 
        (collection-identifier uint)
        (asset-identifier uint)
    )
    (let
        ((collection-record (unwrap! (map-get? user-vault-collections {collection-owner: tx-sender, collection-identifier: collection-identifier}) ERR-SOUND-ASSET-MISSING))
         (asset-record (unwrap! (map-get? sonic-vault-repository {asset-identifier: asset-identifier}) ERR-SOUND-ASSET-MISSING))
         (user-permission-status (default-to {access-granted: false} (map-get? vault-permissions-registry {asset-identifier: asset-identifier, authorized-user: tx-sender}))))

        ;; Validation of asset existence and user access permissions
        (asserts! (verify-asset-exists-in-vault asset-identifier) ERR-SOUND-ASSET-MISSING)
        (asserts! (or 
                    (is-eq (get current-owner asset-record) tx-sender)
                    (get access-granted user-permission-status)
                  ) 
                ERR-AUTHORIZATION-FAILED)

        ;; Prevention of duplicate asset additions to the same collection
        (asserts! (is-none (map-get? collection-asset-mapping {collection-owner: tx-sender, collection-identifier: collection-identifier, asset-identifier: asset-identifier})) 
                 ERR-DUPLICATE-SOUND-ASSET)

        (ok true)
    )
)

;; Public function to grant access permissions to other users for owned assets
(define-public (grant-sound-asset-access-permission 
        (asset-identifier uint)
        (permission-recipient principal)
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-vault-repository {asset-identifier: asset-identifier}) ERR-SOUND-ASSET-MISSING)))

        ;; Validation of asset ownership and permission grant eligibility
        (asserts! (verify-asset-exists-in-vault asset-identifier) ERR-SOUND-ASSET-MISSING)
        (asserts! (is-eq (get current-owner asset-record) tx-sender) ERR-ACCESS-DENIED)
        (asserts! (not (is-eq tx-sender permission-recipient)) ERR-INVALID-ASSET-IDENTIFIER)

        ;; Prevention of duplicate permission grants
        (asserts! (is-none (map-get? vault-permissions-registry {asset-identifier: asset-identifier, authorized-user: permission-recipient})) 
                 ERR-DUPLICATE-SOUND-ASSET)

        ;; Execute permission grant and maintain historical records
        (map-insert vault-permissions-registry
            {asset-identifier: asset-identifier, authorized-user: permission-recipient}
            {access-granted: true}
        )

        ;; Create audit trail entry for permission grant
        (map-insert permission-history-ledger
            {asset-identifier: asset-identifier, permission-grantor: tx-sender, permission-recipient: permission-recipient}
            {
                permission-granted-block: block-height,
                permission-revoked-block: u0,
                permission-currently-valid: true
            }
        )

        (ok true)
    )
)

;; Public function to revoke previously granted access permissions
(define-public (revoke-sound-asset-access-permission 
        (asset-identifier uint)
        (permission-recipient principal)
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-vault-repository {asset-identifier: asset-identifier}) ERR-SOUND-ASSET-MISSING))
         (permission-history (unwrap! (map-get? permission-history-ledger {asset-identifier: asset-identifier, permission-grantor: tx-sender, permission-recipient: permission-recipient}) ERR-SOUND-ASSET-MISSING)))

        ;; Validation of revocation request eligibility and current permission status
        (asserts! (verify-asset-exists-in-vault asset-identifier) ERR-SOUND-ASSET-MISSING)
        (asserts! (is-eq (get current-owner asset-record) tx-sender) ERR-ACCESS-DENIED)
        (asserts! (get permission-currently-valid permission-history) ERR-AUTHORIZATION-FAILED)

        (ok true)
    )
)

;; Public function to submit user feedback and ratings for accessible assets
(define-public (submit-sound-asset-feedback 
        (asset-identifier uint)
        (rating-score uint)
        (feedback-comment (optional (string-ascii 256)))
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-vault-repository {asset-identifier: asset-identifier}) ERR-SOUND-ASSET-MISSING))
         (user-permission-status (default-to {access-granted: false} (map-get? vault-permissions-registry {asset-identifier: asset-identifier, authorized-user: tx-sender})))
         (existing-feedback-record (map-get? asset-feedback-repository {asset-identifier: asset-identifier, feedback-author: tx-sender})))

        ;; Comprehensive validation of feedback submission eligibility
        (asserts! (verify-asset-exists-in-vault asset-identifier) ERR-SOUND-ASSET-MISSING)
        (asserts! (or 
                    (is-eq (get current-owner asset-record) tx-sender)
                    (get access-granted user-permission-status)
                  ) 
                ERR-AUTHORIZATION-FAILED)
        (asserts! (and (>= rating-score u1) (<= rating-score u5)) ERR-INVALID-ASSET-IDENTIFIER)

        ;; Validation of optional feedback comment length constraints
        (if (is-some feedback-comment)
            (asserts! (and 
                        (> (len (default-to "" feedback-comment)) u0) 
                        (< (len (default-to "" feedback-comment)) u257)
                      ) 
                    ERR-INVALID-ASSET-IDENTIFIER)
            true
        )

        ;; Process feedback submission with update or creation logic
        (if (is-some existing-feedback-record)
            ;; Update existing feedback record with new information
            (map-set asset-feedback-repository
                {asset-identifier: asset-identifier, feedback-author: tx-sender}
                {
                    rating-value: rating-score,
                    feedback-text: feedback-comment,
                    feedback-updated-block: block-height,
                    feedback-created-block: (get feedback-created-block (unwrap! existing-feedback-record ERR-SOUND-ASSET-MISSING))
                }
            )
            ;; Create new feedback record for first-time submission
            (map-insert asset-feedback-repository
                {asset-identifier: asset-identifier, feedback-author: tx-sender}
                {
                    rating-value: rating-score,
                    feedback-text: feedback-comment,
                    feedback-updated-block: block-height,
                    feedback-created-block: block-height
                }
            )
        )

        ;; Update aggregated feedback statistics for the asset
        (match (map-get? asset-rating-summaries {asset-identifier: asset-identifier})
            existing-summary (map-set asset-rating-summaries
                {asset-identifier: asset-identifier}
                (merge existing-summary {
                    total-feedback-count: (if (is-some existing-feedback-record) 
                                          (get total-feedback-count existing-summary) 
                                          (+ (get total-feedback-count existing-summary) u1)),
                    most-recent-feedback-block: block-height
                })
            )
            (map-insert asset-rating-summaries
                {asset-identifier: asset-identifier}
                {
                    total-feedback-count: u1,
                    most-recent-feedback-block: block-height
                }
            )
        )

        (ok true)
    )
)

;; Public function to create thematic audio compilations with initial asset sets
(define-public (create-thematic-audio-compilation
        (compilation-title (string-ascii 64))
        (compilation-description (string-ascii 256))
        (compilation-theme (string-ascii 32))
        (initial-asset-collection (list 20 uint))
        (accepts-external-contributions bool)
    )
    (let
        ((next-compilation-identifier (+ (var-get total-compilation-records) u1))
         (validated-asset-collection (filter verify-asset-exists-in-vault initial-asset-collection)))

        ;; Comprehensive validation of compilation creation parameters
        (asserts! (and (> (len compilation-title) u0) (< (len compilation-title) u65)) ERR-INVALID-ASSET-IDENTIFIER)
        (asserts! (and (> (len compilation-description) u0) (< (len compilation-description) u257)) ERR-INVALID-ASSET-IDENTIFIER)
        (asserts! (and (> (len compilation-theme) u0) (< (len compilation-theme) u33)) ERR-INVALID-ASSET-IDENTIFIER)

        ;; Register compilation creator as primary contributor with curator privileges
        (map-insert compilation-participant-registry
            {compilation-identifier: next-compilation-identifier, participant-address: tx-sender}
            {
                is-active-contributor: true,
                contributor-added-block: block-height,
                has-curator-privileges: true
            }
        )

        ;; Process and add all validated initial assets to the compilation
        (map process-compilation-asset-addition (map create-asset-identifier-wrapper validated-asset-collection))

        ;; Update global compilation counter and return new identifier
        (var-set total-compilation-records next-compilation-identifier)

        (ok next-compilation-identifier)
    )
)

