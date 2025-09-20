;; Frequency Distribution Core: Advanced Sonic Asset Distribution Network
;; 
;; Protocol enabling decentralized management of audio intellectual property
;; Facilitates registration, access control, and community curation of sonic assets
;; Implemented using Clarity language for immutable transparency

;; System tracking counters
(define-data-var total-registered-tracks uint u0)
(define-data-var total-created-clusters uint u0)

;; Protocol response codes
(define-constant ERR-DURATION-BOUNDS (err u304))
(define-constant ERR-ACCESS-DENIED (err u305)) 
(define-constant ERR-RIGHTS-VIOLATION (err u306))
(define-constant ERR-ADMIN-ONLY (err u307))
(define-constant ERR-FORBIDDEN-ACTION (err u308))
(define-constant ERR-TRACK-NOT-FOUND (err u301))
(define-constant ERR-DUPLICATE-ENTRY (err u302))
(define-constant ERR-INVALID-INPUT (err u303))

;; Network administrator designation
(define-constant NEXUS-ADMIN tx-sender)

;; Core sonic asset data structure
(define-map sonic-asset-registry
    {track-index: uint}
    {
        asset-title: (string-ascii 64),
        creator-name: (string-ascii 32),
        ownership-principal: principal,
        duration-in-seconds: uint,
        genesis-block: uint,
        genre-classification: (string-ascii 32),
        metadata-tags: (list 8 (string-ascii 24))
    }
)

;; Access control matrix for sonic assets
(define-map listener-permissions
    {track-index: uint, user-principal: principal}
    {permission-status: bool}
)

;; User collection management system
(define-map user-collection-metadata
    {owner-principal: principal, collection-index: uint}
    {
        collection-name: (string-ascii 64),
        collection-description: (string-ascii 128),
        genesis-timestamp: uint,
        last-update-timestamp: uint,
        total-asset-count: uint,
        visibility-public: bool
    }
)

;; Collection asset membership tracking
(define-map collection-asset-links
    {owner-principal: principal, collection-index: uint, track-index: uint}
    {
        timestamp-added: uint,
        position-in-sequence: uint
    }
)

;; User collection counter tracking
(define-map owner-collection-state
    {owner-principal: principal}
    {current-max-collection-id: uint}
)

;; Collaborative cluster definitions
(define-map cluster-definitions
    {cluster-index: uint}
    {
        cluster-title: (string-ascii 64),
        cluster-overview: (string-ascii 256),
        cluster-owner: principal,
        thematic-style: (string-ascii 32),
        establishment-block: uint,
        recent-modification-block: uint,
        included-track-count: uint,
        open-collaboration: bool
    }
)

;; Cluster membership management
(define-map cluster-participants
    {cluster-index: uint, participant-principal: principal}
    {
        active-participant: bool,
        entry-timestamp: uint,
        is-cluster-founder: bool
    }
)

;; Cluster asset inclusion tracking
(define-map cluster-track-registry
    {cluster-index: uint, track-index: uint}
    {
        contributing-participant: principal,
        inclusion-timestamp: uint
    }
)

;; Permission grant audit trail
(define-map access-grant-ledger
    {track-index: uint, grantor-principal: principal, grantee-principal: principal}
    {
        initial-grant-block: uint,
        termination-block: uint,
        currently-active: bool
    }
)

;; User rating and review system
(define-map user-evaluations
    {track-index: uint, reviewer-principal: principal}
    {
        rating-value: uint,
        review-text: (optional (string-ascii 256)),
        last-revision-block: uint,
        original-submission-block: uint
    }
)

;; Aggregated rating metrics
(define-map rating-aggregates
    {track-index: uint}
    {
        total-review-count: uint,
        most-recent-review-block: uint
    }
)

;; Internal validation functions

;; Confirms existence of registered sonic asset
(define-private (verify-track-registration (track-index uint))
    (is-some (map-get? sonic-asset-registry {track-index: track-index}))
)

;; Validates ownership rights for specific track
(define-private (confirm-ownership-rights (track-index uint) (claiming-principal principal))
    (match (map-get? sonic-asset-registry {track-index: track-index})
        track-record (is-eq (get ownership-principal track-record) claiming-principal)
        false
    )
)

;; Retrieves track duration for calculations
(define-private (extract-track-duration (track-index uint))
    (default-to u0 
        (get duration-in-seconds 
            (map-get? sonic-asset-registry {track-index: track-index})
        )
    )
)

;; Validates individual metadata tag format
(define-private (validate-single-tag (tag-string (string-ascii 24)))
    (and 
        (> (len tag-string) u0)
        (< (len tag-string) u25)
    )
)

;; Validates complete metadata tag collection
(define-private (validate-tag-collection (tag-list (list 8 (string-ascii 24))))
    (and
        (> (len tag-list) u0)
        (<= (len tag-list) u8)
        (is-eq (len (filter validate-single-tag tag-list)) (len tag-list))
    )
)

;; Gets latest collection ID for user
(define-private (fetch-latest-collection-id (owner-principal principal))
    (get current-max-collection-id (default-to {current-max-collection-id: u0} 
        (map-get? owner-collection-state {owner-principal: owner-principal})))
)

;; Prepares track data for batch processing
(define-private (format-track-reference (track-index uint))
    {track-index: track-index}
)

;; Integrates track into cluster during batch operation
(define-private (process-cluster-track-addition (track-reference {track-index: uint}))
    (let
        ((target-track-index (get track-index track-reference)))
        (and 
            (verify-track-registration target-track-index)
            (map-insert cluster-track-registry
                {cluster-index: (var-get total-created-clusters), track-index: target-track-index}
                {
                    contributing-participant: tx-sender,
                    inclusion-timestamp: block-height
                }
            )
        )
    )
)

;; Primary protocol operations

;; Registers new sonic asset in the protocol
(define-public (register-sonic-asset 
        (asset-title (string-ascii 64))
        (creator-name (string-ascii 32))
        (duration-seconds uint)
        (genre-category (string-ascii 32))
        (metadata-tags (list 8 (string-ascii 24)))
    )
    (let
        ((next-track-index (+ (var-get total-registered-tracks) u1)))

        ;; Input parameter validation
        (asserts! (and (> (len asset-title) u0) (< (len asset-title) u65)) ERR-INVALID-INPUT)
        (asserts! (and (> (len creator-name) u0) (< (len creator-name) u33)) ERR-INVALID-INPUT)
        (asserts! (and (> duration-seconds u0) (< duration-seconds u10000)) ERR-DURATION-BOUNDS)
        (asserts! (and (> (len genre-category) u0) (< (len genre-category) u33)) ERR-INVALID-INPUT)
        (asserts! (validate-tag-collection metadata-tags) ERR-INVALID-INPUT)

        ;; Register sonic asset in protocol
        (map-insert sonic-asset-registry
            {track-index: next-track-index}
            {
                asset-title: asset-title,
                creator-name: creator-name,
                ownership-principal: tx-sender,
                duration-in-seconds: duration-seconds,
                genesis-block: block-height,
                genre-classification: genre-category,
                metadata-tags: metadata-tags
            }
        )

        ;; Set initial owner permissions
        (map-insert listener-permissions
            {track-index: next-track-index, user-principal: tx-sender}
            {permission-status: true}
        )

        ;; Increment protocol counter
        (var-set total-registered-tracks next-track-index)
        (ok next-track-index)
    )
)

;; Removes sonic asset from protocol registry
(define-public (deregister-sonic-asset (track-index uint))
    (let
        ((asset-record (unwrap! (map-get? sonic-asset-registry {track-index: track-index}) ERR-TRACK-NOT-FOUND)))

        ;; Verify asset exists and ownership
        (asserts! (verify-track-registration track-index) ERR-TRACK-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) ERR-ACCESS-DENIED)

        ;; Remove asset and associated permissions
        (map-delete sonic-asset-registry {track-index: track-index})
        (map-delete listener-permissions {track-index: track-index, user-principal: tx-sender})
        (ok true)
    )
)

;; Transfers ownership rights to new principal
(define-public (execute-ownership-transfer (track-index uint) (recipient-principal principal))
    (let
        ((asset-record (unwrap! (map-get? sonic-asset-registry {track-index: track-index}) ERR-TRACK-NOT-FOUND)))

        ;; Validate transfer prerequisites
        (asserts! (verify-track-registration track-index) ERR-TRACK-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) ERR-ACCESS-DENIED)

        ;; Execute ownership transfer
        (map-set sonic-asset-registry
            {track-index: track-index}
            (merge asset-record {ownership-principal: recipient-principal})
        )
        (ok true)
    )
)

;; Modifies existing sonic asset parameters
(define-public (modify-asset-parameters 
        (track-index uint) 
        (updated-title (string-ascii 64)) 
        (updated-duration uint) 
        (updated-genre (string-ascii 32)) 
        (updated-tags (list 8 (string-ascii 24)))
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-asset-registry {track-index: track-index}) ERR-TRACK-NOT-FOUND)))

        ;; Authorization and input validation
        (asserts! (verify-track-registration track-index) ERR-TRACK-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) ERR-ACCESS-DENIED)
        (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERR-INVALID-INPUT)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) ERR-DURATION-BOUNDS)
        (asserts! (and (> (len updated-genre) u0) (< (len updated-genre) u33)) ERR-INVALID-INPUT)
        (asserts! (validate-tag-collection updated-tags) ERR-INVALID-INPUT)

        ;; Apply parameter updates
        (map-set sonic-asset-registry
            {track-index: track-index}
            (merge asset-record {
                asset-title: updated-title,
                duration-in-seconds: updated-duration,
                genre-classification: updated-genre,
                metadata-tags: updated-tags
            })
        )
        (ok true)
    )
)

;; Integrates asset into personal collection
(define-public (integrate-into-collection 
        (collection-index uint)
        (target-track-index uint)
    )
    (let
        ((collection-record (unwrap! (map-get? user-collection-metadata {owner-principal: tx-sender, collection-index: collection-index}) ERR-TRACK-NOT-FOUND))
         (asset-record (unwrap! (map-get? sonic-asset-registry {track-index: target-track-index}) ERR-TRACK-NOT-FOUND))
         (user-access-status (default-to {permission-status: false} (map-get? listener-permissions {track-index: target-track-index, user-principal: tx-sender}))))

        ;; Validate prerequisites for integration
        (asserts! (verify-track-registration target-track-index) ERR-TRACK-NOT-FOUND)
        (asserts! (or 
                    (is-eq (get ownership-principal asset-record) tx-sender)
                    (get permission-status user-access-status)
                  ) 
                ERR-RIGHTS-VIOLATION)

        ;; Prevent duplicate additions
        (asserts! (is-none (map-get? collection-asset-links {owner-principal: tx-sender, collection-index: collection-index, track-index: target-track-index})) 
                 ERR-DUPLICATE-ENTRY)

        (ok true)
    )
)

;; Establishes access permissions for sonic asset
(define-public (establish-listener-access 
        (track-index uint)
        (target-listener principal)
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-asset-registry {track-index: track-index}) ERR-TRACK-NOT-FOUND)))

        ;; Validate permission grant prerequisites
        (asserts! (verify-track-registration track-index) ERR-TRACK-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) ERR-ACCESS-DENIED)
        (asserts! (not (is-eq tx-sender target-listener)) ERR-INVALID-INPUT)

        ;; Prevent duplicate permission grants
        (asserts! (is-none (map-get? listener-permissions {track-index: track-index, user-principal: target-listener})) 
                 ERR-DUPLICATE-ENTRY)

        ;; Create permission entry
        (map-insert listener-permissions
            {track-index: track-index, user-principal: target-listener}
            {permission-status: true}
        )

        ;; Log permission grant in audit trail
        (map-insert access-grant-ledger
            {track-index: track-index, grantor-principal: tx-sender, grantee-principal: target-listener}
            {
                initial-grant-block: block-height,
                termination-block: u0,
                currently-active: true
            }
        )

        (ok true)
    )
)

;; Terminates previously granted access permissions
(define-public (terminate-listener-access 
        (track-index uint)
        (target-listener principal)
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-asset-registry {track-index: track-index}) ERR-TRACK-NOT-FOUND))
         (grant-record (unwrap! (map-get? access-grant-ledger {track-index: track-index, grantor-principal: tx-sender, grantee-principal: target-listener}) ERR-TRACK-NOT-FOUND)))

        ;; Validate termination prerequisites
        (asserts! (verify-track-registration track-index) ERR-TRACK-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) ERR-ACCESS-DENIED)
        (asserts! (get currently-active grant-record) ERR-RIGHTS-VIOLATION)

        (ok true)
    )
)

;; Records user evaluation for sonic asset
(define-public (record-asset-evaluation 
        (track-index uint)
        (rating-score uint)
        (review-commentary (optional (string-ascii 256)))
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-asset-registry {track-index: track-index}) ERR-TRACK-NOT-FOUND))
         (user-access-status (default-to {permission-status: false} (map-get? listener-permissions {track-index: track-index, user-principal: tx-sender})))
         (previous-evaluation (map-get? user-evaluations {track-index: track-index, reviewer-principal: tx-sender})))

        ;; Validate evaluation prerequisites
        (asserts! (verify-track-registration track-index) ERR-TRACK-NOT-FOUND)
        (asserts! (or 
                    (is-eq (get ownership-principal asset-record) tx-sender)
                    (get permission-status user-access-status)
                  ) 
                ERR-RIGHTS-VIOLATION)
        (asserts! (and (>= rating-score u1) (<= rating-score u5)) ERR-INVALID-INPUT)

        ;; Validate review commentary constraints
        (if (is-some review-commentary)
            (asserts! (and 
                        (> (len (default-to "" review-commentary)) u0) 
                        (< (len (default-to "" review-commentary)) u257)
                      ) 
                    ERR-INVALID-INPUT)
            true
        )

        ;; Process evaluation submission
        (if (is-some previous-evaluation)
            ;; Update existing evaluation record
            (map-set user-evaluations
                {track-index: track-index, reviewer-principal: tx-sender}
                {
                    rating-value: rating-score,
                    review-text: review-commentary,
                    last-revision-block: block-height,
                    original-submission-block: (get original-submission-block (unwrap! previous-evaluation ERR-TRACK-NOT-FOUND))
                }
            )
            ;; Create new evaluation record
            (map-insert user-evaluations
                {track-index: track-index, reviewer-principal: tx-sender}
                {
                    rating-value: rating-score,
                    review-text: review-commentary,
                    last-revision-block: block-height,
                    original-submission-block: block-height
                }
            )
        )

        ;; Update aggregate rating statistics
        (match (map-get? rating-aggregates {track-index: track-index})
            current-stats (map-set rating-aggregates
                {track-index: track-index}
                (merge current-stats {
                    total-review-count: (if (is-some previous-evaluation) 
                                      (get total-review-count current-stats) 
                                      (+ (get total-review-count current-stats) u1)),
                    most-recent-review-block: block-height
                })
            )
            (map-insert rating-aggregates
                {track-index: track-index}
                {
                    total-review-count: u1,
                    most-recent-review-block: block-height
                }
            )
        )

        (ok true)
    )
)

;; Creates collaborative thematic cluster
(define-public (initialize-thematic-cluster
        (cluster-name (string-ascii 64))
        (cluster-overview (string-ascii 256))
        (thematic-style (string-ascii 32))
        (seed-track-collection (list 20 uint))
        (collaboration-enabled bool)
    )
    (let
        ((new-cluster-index (+ (var-get total-created-clusters) u1))
         (validated-tracks (filter verify-track-registration seed-track-collection)))

        ;; Input parameter validation
        (asserts! (and (> (len cluster-name) u0) (< (len cluster-name) u65)) ERR-INVALID-INPUT)
        (asserts! (and (> (len cluster-overview) u0) (< (len cluster-overview) u257)) ERR-INVALID-INPUT)
        (asserts! (and (> (len thematic-style) u0) (< (len thematic-style) u33)) ERR-INVALID-INPUT)

        ;; Establish cluster founder status
        (map-insert cluster-participants
            {cluster-index: new-cluster-index, participant-principal: tx-sender}
            {
                active-participant: true,
                entry-timestamp: block-height,
                is-cluster-founder: true
            }
        )

        ;; Integrate validated tracks into new cluster
        (map process-cluster-track-addition (map format-track-reference validated-tracks))

        ;; Update cluster counter
        (var-set total-created-clusters new-cluster-index)

        (ok new-cluster-index)
    )
)

