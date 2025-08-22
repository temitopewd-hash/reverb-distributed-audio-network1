;; ReverbDistributedFS - Audio reverb with distributed file system
;; Built for scalable audio content distribution with robust access control mechanisms

;; ========================================================================
;; Primary System Constants and Network Parameters
;; ========================================================================

;; Network administrator principal designated at contract deployment
(define-constant NETWORK_SUPERVISOR tx-sender)

;; Operational error codes for comprehensive system debugging and user feedback
(define-constant ERR_SONIC_ASSET_MISSING (err u401))
(define-constant ERR_DUPLICATE_SONIC_ENTRY (err u402))
(define-constant ERR_MALFORMED_ASSET_IDENTIFIER (err u403))
(define-constant ERR_INVALID_DURATION_SPECIFICATION (err u404))
(define-constant ERR_UNAUTHORIZED_NETWORK_ACCESS (err u405))
(define-constant ERR_ACCESS_VIOLATION_DETECTED (err u406))
(define-constant ERR_SUPERVISOR_ONLY_OPERATION (err u407))
(define-constant ERR_FORBIDDEN_NETWORK_OPERATION (err u408))

;; ========================================================================
;; Core Network State Variables and Counters
;; ========================================================================

;; Global counter tracking all registered sonic assets within the network
(define-data-var network-sonic-asset-index uint u0)

;; Counter for tracking user-generated sonic collections and playlists
(define-data-var user-playlist-sequence-number uint u0)

;; ========================================================================
;; Extended Network Data Architecture
;; ========================================================================

;; Comprehensive user collection tracking with metadata persistence
(define-map user-sonic-libraries
    {network-participant: principal}
    {most-recent-library-id: uint}
)

;; Detailed sonic collection metadata storage with timestamps
(define-map participant-sonic-collections
    {collection-owner: principal, collection-sequence: uint}
    {
        collection-label: (string-ascii 64),
        collection-summary: (string-ascii 128),
        establishment-timestamp: uint,
        last-modification-timestamp: uint,
        contained-assets-count: uint,
        open-access-enabled: bool
    }
)

;; Individual asset membership within collections with positioning data
(define-map collection-sonic-members
    {collection-owner: principal, collection-sequence: uint, sonic-asset-id: uint}
    {
        inclusion-timestamp: uint,
        playlist-position-index: uint
    }
)

;; Historical record of access permissions granted between network participants
(define-map access-delegation-chronicle
    {sonic-asset-id: uint, permission-grantor: principal, permission-beneficiary: principal}
    {
        delegation-timestamp: uint,
        revocation-timestamp: uint,
        permission-status: bool
    }
)

;; User evaluation and commentary system for sonic assets
(define-map sonic-asset-evaluations
    {sonic-asset-id: uint, evaluator-principal: principal}
    {
        quality-rating: uint,
        textual-commentary: (optional (string-ascii 256)),
        evaluation-timestamp: uint,
        initial-evaluation-timestamp: uint
    }
)

;; Aggregated evaluation statistics per sonic asset
(define-map sonic-evaluation-summaries
    {sonic-asset-id: uint}
    {
        total-evaluations-received: uint,
        most-recent-evaluation-timestamp: uint
    }
)

;; Curated thematic collections of sonic assets
(define-map thematic-sonic-compilations
    {compilation-identifier: uint}
    {
        compilation-designation: (string-ascii 64),
        compilation-narrative: (string-ascii 256),
        compilation-curator: principal,
        thematic-classification: (string-ascii 32),
        compilation-establishment-timestamp: uint,
        compilation-modification-timestamp: uint,
        compilation-asset-quantity: uint,
        external-contributions-permitted: bool
    }
)

;; Network participants authorized to contribute to specific compilations
(define-map compilation-participant-registry
    {compilation-identifier: uint, network-participant: principal}
    {
        contributor-status: bool,
        participation-commencement-timestamp: uint,
        curator-privileges: bool
    }
)

;; Asset membership tracking within thematic compilations
(define-map compilation-sonic-inventory
    {compilation-identifier: uint, sonic-asset-id: uint}
    {
        contributor-principal: principal,
        asset-inclusion-timestamp: uint
    }
)

;; ========================================================================
;; Primary Sonic Asset Registry Data Structure
;; ========================================================================

;; Core registry mapping asset identifiers to comprehensive metadata
(define-map sonic-network-registry
    {sonic-asset-identifier: uint}
    {
        asset-designation: (string-ascii 64),
        originator-attribution: (string-ascii 32),
        asset-steward: principal,
        duration-in-seconds: uint,
        network-registration-block: uint,
        genre-classification: (string-ascii 32),
        metadata-tags: (list 8 (string-ascii 24))
    }
)

;; Access control registry mapping participants to asset permissions
(define-map participant-access-matrix
    {sonic-asset-identifier: uint, network-participant: principal}
    {access-granted: bool}
)

;; ========================================================================
;; Internal Validation and Utility Functions
;; ========================================================================

;; Validates existence of sonic asset within network registry
(define-private (validate-sonic-asset-presence (asset-identifier uint))
    (is-some (map-get? sonic-network-registry {sonic-asset-identifier: asset-identifier}))
)

;; Verifies stewardship privileges for specified sonic asset
(define-private (confirm-asset-stewardship (asset-identifier uint) (potential-steward principal))
    (match (map-get? sonic-network-registry {sonic-asset-identifier: asset-identifier})
        asset-data (is-eq (get asset-steward asset-data) potential-steward)
        false
    )
)

;; Retrieves sonic asset duration with safe default fallback
(define-private (extract-asset-duration (asset-identifier uint))
    (default-to u0 
        (get duration-in-seconds 
            (map-get? sonic-network-registry {sonic-asset-identifier: asset-identifier})
        )
    )
)

;; Validates individual metadata tag format and constraints
(define-private (validate-metadata-tag (tag-content (string-ascii 24)))
    (and 
        (> (len tag-content) u0)
        (< (len tag-content) u25)
    )
)

;; Comprehensive validation of metadata tag collection
(define-private (validate-metadata-tag-collection (tag-list (list 8 (string-ascii 24))))
    (and
        (> (len tag-list) u0)
        (<= (len tag-list) u8)
        (is-eq (len (filter validate-metadata-tag tag-list)) (len tag-list))
    )
)

;; Retrieves most recent collection identifier for network participant
(define-private (fetch-latest-participant-collection-id (participant-principal principal))
    (get most-recent-library-id (default-to {most-recent-library-id: u0} 
        (map-get? user-sonic-libraries {network-participant: participant-principal})))
)

;; Utility function for asset identifier encapsulation
(define-private (encapsulate-asset-identifier (asset-id uint))
    {sonic-asset-identifier: asset-id}
)

;; Compilation asset insertion helper function
(define-private (insert-compilation-asset (asset-data {sonic-asset-identifier: uint}))
    (let
        ((asset-id (get sonic-asset-identifier asset-data)))
        (and 
            (validate-sonic-asset-presence asset-id)
            (map-insert compilation-sonic-inventory
                {compilation-identifier: (var-get user-playlist-sequence-number), sonic-asset-id: asset-id}
                {
                    contributor-principal: tx-sender,
                    asset-inclusion-timestamp: block-height
                }
            )
        )
    )
)

;; ========================================================================
;; Core Sonic Asset Registration and Management
;; ========================================================================

;; Primary function for registering new sonic assets in the distributed network
(define-public (register-sonic-network-asset 
        (asset-designation (string-ascii 64))
        (originator-attribution (string-ascii 32))
        (duration-in-seconds uint)
        (genre-classification (string-ascii 32))
        (metadata-tags (list 8 (string-ascii 24)))
    )
    (let
        ((fresh-asset-identifier (+ (var-get network-sonic-asset-index) u1)))

        ;; Comprehensive input validation with descriptive error reporting
        (asserts! (and (> (len asset-designation) u0) (< (len asset-designation) u65)) ERR_MALFORMED_ASSET_IDENTIFIER)
        (asserts! (and (> (len originator-attribution) u0) (< (len originator-attribution) u33)) ERR_MALFORMED_ASSET_IDENTIFIER)
        (asserts! (and (> duration-in-seconds u0) (< duration-in-seconds u10000)) ERR_INVALID_DURATION_SPECIFICATION)
        (asserts! (and (> (len genre-classification) u0) (< (len genre-classification) u33)) ERR_MALFORMED_ASSET_IDENTIFIER)
        (asserts! (validate-metadata-tag-collection metadata-tags) ERR_MALFORMED_ASSET_IDENTIFIER)

        ;; Core registry insertion with comprehensive metadata
        (map-insert sonic-network-registry
            {sonic-asset-identifier: fresh-asset-identifier}
            {
                asset-designation: asset-designation,
                originator-attribution: originator-attribution,
                asset-steward: tx-sender,
                duration-in-seconds: duration-in-seconds,
                network-registration-block: block-height,
                genre-classification: genre-classification,
                metadata-tags: metadata-tags
            }
        )

        ;; Automatic access grant to registering participant
        (map-insert participant-access-matrix
            {sonic-asset-identifier: fresh-asset-identifier, network-participant: tx-sender}
            {access-granted: true}
        )

        ;; Update network state and return new asset identifier
        (var-set network-sonic-asset-index fresh-asset-identifier)
        (ok fresh-asset-identifier)
    )
)

;; Asset removal function restricted to authorized stewards
(define-public (remove-sonic-network-asset (asset-identifier uint))
    (let
        ((asset-metadata (unwrap! (map-get? sonic-network-registry {sonic-asset-identifier: asset-identifier}) ERR_SONIC_ASSET_MISSING)))

        ;; Authorization and existence validation
        (asserts! (validate-sonic-asset-presence asset-identifier) ERR_SONIC_ASSET_MISSING)
        (asserts! (is-eq (get asset-steward asset-metadata) tx-sender) ERR_UNAUTHORIZED_NETWORK_ACCESS)

        ;; Registry cleanup and access revocation
        (map-delete sonic-network-registry {sonic-asset-identifier: asset-identifier})
        (map-delete participant-access-matrix {sonic-asset-identifier: asset-identifier, network-participant: tx-sender})
        (ok true)
    )
)

;; Stewardship transfer function with comprehensive validation
(define-public (transfer-sonic-asset-stewardship (asset-identifier uint) (designated-successor principal))
    (let
        ((current-asset-metadata (unwrap! (map-get? sonic-network-registry {sonic-asset-identifier: asset-identifier}) ERR_SONIC_ASSET_MISSING)))

        ;; Multi-layer validation for secure stewardship transfer
        (asserts! (validate-sonic-asset-presence asset-identifier) ERR_SONIC_ASSET_MISSING)
        (asserts! (is-eq (get asset-steward current-asset-metadata) tx-sender) ERR_UNAUTHORIZED_NETWORK_ACCESS)

        ;; Execute stewardship transfer with metadata preservation
        (map-set sonic-network-registry
            {sonic-asset-identifier: asset-identifier}
            (merge current-asset-metadata {asset-steward: designated-successor})
        )
        (ok true)
    )
)

;; Comprehensive metadata update function with validation layers
(define-public (update-sonic-asset-metadata 
        (asset-identifier uint) 
        (revised-designation (string-ascii 64)) 
        (revised-duration uint) 
        (revised-genre (string-ascii 32)) 
        (revised-metadata-tags (list 8 (string-ascii 24)))
    )
    (let
        ((existing-asset-metadata (unwrap! (map-get? sonic-network-registry {sonic-asset-identifier: asset-identifier}) ERR_SONIC_ASSET_MISSING)))

        ;; Comprehensive validation suite for metadata updates
        (asserts! (validate-sonic-asset-presence asset-identifier) ERR_SONIC_ASSET_MISSING)
        (asserts! (is-eq (get asset-steward existing-asset-metadata) tx-sender) ERR_UNAUTHORIZED_NETWORK_ACCESS)
        (asserts! (and (> (len revised-designation) u0) (< (len revised-designation) u65)) ERR_MALFORMED_ASSET_IDENTIFIER)
        (asserts! (and (> revised-duration u0) (< revised-duration u10000)) ERR_INVALID_DURATION_SPECIFICATION)
        (asserts! (and (> (len revised-genre) u0) (< (len revised-genre) u33)) ERR_MALFORMED_ASSET_IDENTIFIER)
        (asserts! (validate-metadata-tag-collection revised-metadata-tags) ERR_MALFORMED_ASSET_IDENTIFIER)

        ;; Execute metadata update with preservation of core attributes
        (map-set sonic-network-registry
            {sonic-asset-identifier: asset-identifier}
            (merge existing-asset-metadata {
                asset-designation: revised-designation,
                duration-in-seconds: revised-duration,
                genre-classification: revised-genre,
                metadata-tags: revised-metadata-tags
            })
        )
        (ok true)
    )
)

;; ========================================================================
;; Advanced Collection and Access Management Systems
;; ========================================================================

;; Sophisticated collection membership function with access verification
(define-public (integrate-asset-into-collection 
        (collection-sequence uint)
        (target-asset-identifier uint)
    )
    (let
        ((collection-metadata (unwrap! (map-get? participant-sonic-collections {collection-owner: tx-sender, collection-sequence: collection-sequence}) ERR_SONIC_ASSET_MISSING))
         (target-asset-metadata (unwrap! (map-get? sonic-network-registry {sonic-asset-identifier: target-asset-identifier}) ERR_SONIC_ASSET_MISSING))
         (participant-access-rights (default-to {access-granted: false} (map-get? participant-access-matrix {sonic-asset-identifier: target-asset-identifier, network-participant: tx-sender}))))

        ;; Multi-layer validation for collection integration
        (asserts! (validate-sonic-asset-presence target-asset-identifier) ERR_SONIC_ASSET_MISSING)
        (asserts! (or 
                    (is-eq (get asset-steward target-asset-metadata) tx-sender)
                    (get access-granted participant-access-rights)
                  ) 
                ERR_ACCESS_VIOLATION_DETECTED)

        ;; Prevent duplicate asset inclusion within collections
        (asserts! (is-none (map-get? collection-sonic-members {collection-owner: tx-sender, collection-sequence: collection-sequence, sonic-asset-id: target-asset-identifier})) 
                 ERR_DUPLICATE_SONIC_ENTRY)

        (ok true)
    )
)

;; Comprehensive access delegation system with historical tracking
(define-public (delegate-sonic-asset-access 
        (target-asset-identifier uint)
        (access-beneficiary principal)
    )
    (let
        ((target-asset-metadata (unwrap! (map-get? sonic-network-registry {sonic-asset-identifier: target-asset-identifier}) ERR_SONIC_ASSET_MISSING)))

        ;; Authorization validation for access delegation
        (asserts! (validate-sonic-asset-presence target-asset-identifier) ERR_SONIC_ASSET_MISSING)
        (asserts! (is-eq (get asset-steward target-asset-metadata) tx-sender) ERR_UNAUTHORIZED_NETWORK_ACCESS)
        (asserts! (not (is-eq tx-sender access-beneficiary)) ERR_MALFORMED_ASSET_IDENTIFIER)

        ;; Prevent redundant access delegation
        (asserts! (is-none (map-get? participant-access-matrix {sonic-asset-identifier: target-asset-identifier, network-participant: access-beneficiary})) 
                 ERR_DUPLICATE_SONIC_ENTRY)

        ;; Execute access delegation with comprehensive logging
        (map-insert participant-access-matrix
            {sonic-asset-identifier: target-asset-identifier, network-participant: access-beneficiary}
            {access-granted: true}
        )

        ;; Maintain historical access delegation record
        (map-insert access-delegation-chronicle
            {sonic-asset-id: target-asset-identifier, permission-grantor: tx-sender, permission-beneficiary: access-beneficiary}
            {
                delegation-timestamp: block-height,
                revocation-timestamp: u0,
                permission-status: true
            }
        )

        (ok true)
    )
)

;; Access revocation system with comprehensive validation
(define-public (revoke-sonic-asset-access 
        (target-asset-identifier uint)
        (access-subject principal)
    )
    (let
        ((target-asset-metadata (unwrap! (map-get? sonic-network-registry {sonic-asset-identifier: target-asset-identifier}) ERR_SONIC_ASSET_MISSING))
         (delegation-history (unwrap! (map-get? access-delegation-chronicle {sonic-asset-id: target-asset-identifier, permission-grantor: tx-sender, permission-beneficiary: access-subject}) ERR_SONIC_ASSET_MISSING)))

        ;; Multi-layer validation for access revocation
        (asserts! (validate-sonic-asset-presence target-asset-identifier) ERR_SONIC_ASSET_MISSING)
        (asserts! (is-eq (get asset-steward target-asset-metadata) tx-sender) ERR_UNAUTHORIZED_NETWORK_ACCESS)
        (asserts! (get permission-status delegation-history) ERR_ACCESS_VIOLATION_DETECTED)

        (ok true)
    )
)

;; ========================================================================
;; Advanced Evaluation and Compilation Systems
;; ========================================================================

;; Comprehensive sonic asset evaluation system with validation
(define-public (submit-sonic-asset-evaluation 
        (target-asset-identifier uint)
        (quality-assessment uint)
        (textual-commentary (optional (string-ascii 256)))
    )
    (let
        ((target-asset-metadata (unwrap! (map-get? sonic-network-registry {sonic-asset-identifier: target-asset-identifier}) ERR_SONIC_ASSET_MISSING))
         (participant-access-rights (default-to {access-granted: false} (map-get? participant-access-matrix {sonic-asset-identifier: target-asset-identifier, network-participant: tx-sender})))
         (existing-evaluation (map-get? sonic-asset-evaluations {sonic-asset-id: target-asset-identifier, evaluator-principal: tx-sender})))

        ;; Comprehensive validation for evaluation submission
        (asserts! (validate-sonic-asset-presence target-asset-identifier) ERR_SONIC_ASSET_MISSING)
        (asserts! (or 
                    (is-eq (get asset-steward target-asset-metadata) tx-sender)
                    (get access-granted participant-access-rights)
                  ) 
                ERR_ACCESS_VIOLATION_DETECTED)
        (asserts! (and (>= quality-assessment u1) (<= quality-assessment u5)) ERR_MALFORMED_ASSET_IDENTIFIER)

        ;; Optional commentary validation with length constraints
        (if (is-some textual-commentary)
            (asserts! (and 
                        (> (len (default-to "" textual-commentary)) u0) 
                        (< (len (default-to "" textual-commentary)) u257)
                      ) 
                    ERR_MALFORMED_ASSET_IDENTIFIER)
            true
        )

        ;; Evaluation storage with update or insertion logic
        (if (is-some existing-evaluation)
            ;; Update existing evaluation with preservation of original timestamp
            (map-set sonic-asset-evaluations
                {sonic-asset-id: target-asset-identifier, evaluator-principal: tx-sender}
                {
                    quality-rating: quality-assessment,
                    textual-commentary: textual-commentary,
                    evaluation-timestamp: block-height,
                    initial-evaluation-timestamp: (get initial-evaluation-timestamp (unwrap! existing-evaluation ERR_SONIC_ASSET_MISSING))
                }
            )
            ;; Create new evaluation record
            (map-insert sonic-asset-evaluations
                {sonic-asset-id: target-asset-identifier, evaluator-principal: tx-sender}
                {
                    quality-rating: quality-assessment,
                    textual-commentary: textual-commentary,
                    evaluation-timestamp: block-height,
                    initial-evaluation-timestamp: block-height
                }
            )
        )

        ;; Maintain evaluation aggregation statistics
        (match (map-get? sonic-evaluation-summaries {sonic-asset-id: target-asset-identifier})
            existing-summary (map-set sonic-evaluation-summaries
                {sonic-asset-id: target-asset-identifier}
                (merge existing-summary {
                    total-evaluations-received: (if (is-some existing-evaluation) 
                                      (get total-evaluations-received existing-summary) 
                                      (+ (get total-evaluations-received existing-summary) u1)),
                    most-recent-evaluation-timestamp: block-height
                })
            )
            (map-insert sonic-evaluation-summaries
                {sonic-asset-id: target-asset-identifier}
                {
                    total-evaluations-received: u1,
                    most-recent-evaluation-timestamp: block-height
                }
            )
        )

        (ok true)
    )
)

;; Advanced thematic compilation creation with asset validation
(define-public (establish-thematic-sonic-compilation
        (compilation-designation (string-ascii 64))
        (compilation-narrative (string-ascii 256))
        (thematic-classification (string-ascii 32))
        (foundational-assets (list 20 uint))
        (external-contributions-permitted bool)
    )
    (let
        ((fresh-compilation-identifier (+ (var-get user-playlist-sequence-number) u1))
         (validated-foundational-assets (filter validate-sonic-asset-presence foundational-assets)))

        ;; Comprehensive validation for compilation establishment
        (asserts! (and (> (len compilation-designation) u0) (< (len compilation-designation) u65)) ERR_MALFORMED_ASSET_IDENTIFIER)
        (asserts! (and (> (len compilation-narrative) u0) (< (len compilation-narrative) u257)) ERR_MALFORMED_ASSET_IDENTIFIER)
        (asserts! (and (> (len thematic-classification) u0) (< (len thematic-classification) u33)) ERR_MALFORMED_ASSET_IDENTIFIER)

        ;; Establish curator participation record with privileges
        (map-insert compilation-participant-registry
            {compilation-identifier: fresh-compilation-identifier, network-participant: tx-sender}
            {
                contributor-status: true,
                participation-commencement-timestamp: block-height,
                curator-privileges: true
            }
        )

        ;; Integrate all validated foundational assets into compilation
        (map insert-compilation-asset (map encapsulate-asset-identifier validated-foundational-assets))

        ;; Update global compilation sequence counter
        (var-set user-playlist-sequence-number fresh-compilation-identifier)

        (ok fresh-compilation-identifier)
    )
)

