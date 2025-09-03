;; StudioChain Keeper Framework

;; Protocol operation constants
(define-constant PROTOCOL-OVERSEER tx-sender)
(define-constant ERR-UNAUTHORIZED-OPERATION (err u401))
(define-constant ERR-MISSING-RESOURCE (err u404))
(define-constant ERR-DUPLICATE-ENTRY (err u409))
(define-constant ERR-INVALID-PARAMETERS (err u422))
(define-constant ERR-ACCESS-FORBIDDEN (err u403))
(define-constant ERR-INSUFFICIENT-PRIVILEGES (err u405))
(define-constant ERR-OPERATION-BLOCKED (err u406))

;; Global tracking mechanisms
(define-data-var masterpiece-registry-index uint u0)
(define-data-var exhibition-registry-index uint u0)

;; Primary content registration database
(define-map content-masterpieces
    {masterpiece-token: uint}
    {
        content-label: (string-ascii 64),
        originator-name: (string-ascii 32),
        rights-holder: principal,
        playback-duration: uint,
        inception-timestamp: uint,
        content-category: (string-ascii 32),
        descriptive-markers: (list 8 (string-ascii 24))
    }
)

;; Viewer authorization registry
(define-map viewer-permissions
    {content-token: uint, viewer-identity: principal}
    {permission-granted: bool}
)

;; Permission chronology tracker
(define-map permission-chronicles
    {content-token: uint, rights-grantor: principal, permission-recipient: principal}
    {
        authorization-height: uint,
        termination-height: uint,
        permission-status: bool
    }
)

;; Content evaluation system
(define-map content-evaluations
    {content-token: uint, evaluator-identity: principal}
    {
        evaluation-score: uint,
        evaluation-commentary: (optional (string-ascii 256)),
        last-modification-height: uint,
        initial-evaluation-height: uint
    }
)

;; Aggregated evaluation metrics
(define-map evaluation-statistics
    {content-token: uint}
    {
        cumulative-evaluations: uint,
        most-recent-evaluation-height: uint
    }
)

;; Personal collection management
(define-map curator-collection-trackers
    {collection-owner: principal}
    {latest-collection-identifier: uint}
)

;; Individual collection specifications
(define-map personal-collections
    {collection-owner: principal, collection-identifier: uint}
    {
        collection-title: (string-ascii 64),
        collection-summary: (string-ascii 128),
        establishment-height: uint,
        last-update-height: uint,
        contained-items: uint,
        public-visibility: bool
    }
)

;; Collection content mapping
(define-map collection-contents
    {collection-owner: principal, collection-identifier: uint, content-token: uint}
    {
        addition-timestamp: uint,
        arrangement-position: uint
    }
)

;; Thematic exhibition registry
(define-map thematic-exhibitions
    {exhibition-identifier: uint}
    {
        exhibition-title: (string-ascii 64),
        exhibition-description: (string-ascii 256),
        exhibition-creator: principal,
        thematic-focus: (string-ascii 32),
        creation-timestamp: uint,
        modification-timestamp: uint,
        featured-content-count: uint,
        collaborative-submissions: bool
    }
)

;; Exhibition participation tracking
(define-map exhibition-collaborators
    {exhibition-identifier: uint, collaborator-identity: principal}
    {
        participation-active: bool,
        joining-timestamp: uint,
        founder-status: bool
    }
)

;; Exhibition content registry
(define-map exhibition-content-registry
    {exhibition-identifier: uint, content-token: uint}
    {
        contributing-member: principal,
        integration-timestamp: uint
    }
)

;; Content existence verification utility
(define-private (verify-content-exists (content-token uint))
    (is-some (map-get? content-masterpieces {masterpiece-token: content-token}))
)

;; Ownership validation utility
(define-private (validate-content-ownership (content-token uint) (identity principal))
    (match (map-get? content-masterpieces {masterpiece-token: content-token})
        content-details (is-eq (get rights-holder content-details) identity)
        false
    )
)

;; Content duration retrieval utility
(define-private (extract-content-duration (content-token uint))
    (default-to u0 
        (get playback-duration 
            (map-get? content-masterpieces {masterpiece-token: content-token})
        )
    )
)

;; Marker validation utility
(define-private (validate-individual-marker (marker (string-ascii 24)))
    (and 
        (> (len marker) u0)
        (< (len marker) u25)
    )
)

;; Comprehensive marker validation utility
(define-private (validate-marker-collection (markers (list 8 (string-ascii 24))))
    (and
        (> (len markers) u0)
        (<= (len markers) u8)
        (is-eq (len (filter validate-individual-marker markers)) (len markers))
    )
)

;; Latest collection identifier retrieval utility
(define-private (retrieve-latest-collection-id (owner principal))
    (get latest-collection-identifier (default-to {latest-collection-identifier: u0} 
        (map-get? curator-collection-trackers {collection-owner: owner})))
)

;; Content token preparation for batch processing
(define-private (prepare-content-token (content-token uint))
    {content-token: content-token}
)

;; Exhibition content integration during batch operations
(define-private (integrate-content-into-exhibition (content-data {content-token: uint}))
    (let
        ((content-token (get content-token content-data)))
        (and 
            (verify-content-exists content-token)
            (map-insert exhibition-content-registry
                {exhibition-identifier: (var-get exhibition-registry-index), content-token: content-token}
                {
                    contributing-member: tx-sender,
                    integration-timestamp: block-height
                }
            )
        )
    )
)

;; Content registration endpoint
(define-public (register-new-masterpiece 
        (content-label (string-ascii 64))
        (originator-name (string-ascii 32))
        (playback-duration uint)
        (content-category (string-ascii 32))
        (descriptive-markers (list 8 (string-ascii 24)))
    )
    (let
        ((fresh-content-token (+ (var-get masterpiece-registry-index) u1)))

        (asserts! (and (> (len content-label) u0) (< (len content-label) u65)) ERR-INVALID-PARAMETERS)
        (asserts! (and (> (len originator-name) u0) (< (len originator-name) u33)) ERR-INVALID-PARAMETERS)
        (asserts! (and (> playback-duration u0) (< playback-duration u10000)) ERR-INVALID-PARAMETERS)
        (asserts! (and (> (len content-category) u0) (< (len content-category) u33)) ERR-INVALID-PARAMETERS)
        (asserts! (validate-marker-collection descriptive-markers) ERR-INVALID-PARAMETERS)

        (map-insert content-masterpieces
            {masterpiece-token: fresh-content-token}
            {
                content-label: content-label,
                originator-name: originator-name,
                rights-holder: tx-sender,
                playback-duration: playback-duration,
                inception-timestamp: block-height,
                content-category: content-category,
                descriptive-markers: descriptive-markers
            }
        )

        (map-insert viewer-permissions
            {content-token: fresh-content-token, viewer-identity: tx-sender}
            {permission-granted: true}
        )

        (var-set masterpiece-registry-index fresh-content-token)
        (ok fresh-content-token)
    )
)

;; Content metadata modification endpoint
(define-public (modify-masterpiece-metadata 
        (content-token uint) 
        (updated-label (string-ascii 64)) 
        (updated-duration uint) 
        (updated-category (string-ascii 32)) 
        (updated-markers (list 8 (string-ascii 24)))
    )
    (let
        ((content-details (unwrap! (map-get? content-masterpieces {masterpiece-token: content-token}) ERR-MISSING-RESOURCE)))

        (asserts! (verify-content-exists content-token) ERR-MISSING-RESOURCE)
        (asserts! (is-eq (get rights-holder content-details) tx-sender) ERR-UNAUTHORIZED-OPERATION)
        (asserts! (and (> (len updated-label) u0) (< (len updated-label) u65)) ERR-INVALID-PARAMETERS)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) ERR-INVALID-PARAMETERS)
        (asserts! (and (> (len updated-category) u0) (< (len updated-category) u33)) ERR-INVALID-PARAMETERS)
        (asserts! (validate-marker-collection updated-markers) ERR-INVALID-PARAMETERS)

        (map-set content-masterpieces
            {masterpiece-token: content-token}
            (merge content-details {
                content-label: updated-label,
                playback-duration: updated-duration,
                content-category: updated-category,
                descriptive-markers: updated-markers
            })
        )
        (ok true)
    )
)

;; Rights transfer mechanism
(define-public (transfer-content-rights (content-token uint) (recipient-identity principal))
    (let
        ((content-details (unwrap! (map-get? content-masterpieces {masterpiece-token: content-token}) ERR-MISSING-RESOURCE)))

        (asserts! (verify-content-exists content-token) ERR-MISSING-RESOURCE)
        (asserts! (is-eq (get rights-holder content-details) tx-sender) ERR-UNAUTHORIZED-OPERATION)

        (map-set content-masterpieces
            {masterpiece-token: content-token}
            (merge content-details {rights-holder: recipient-identity})
        )
        (ok true)
    )
)

;; Content removal mechanism
(define-public (deregister-masterpiece (content-token uint))
    (let
        ((content-details (unwrap! (map-get? content-masterpieces {masterpiece-token: content-token}) ERR-MISSING-RESOURCE)))

        (asserts! (verify-content-exists content-token) ERR-MISSING-RESOURCE)
        (asserts! (is-eq (get rights-holder content-details) tx-sender) ERR-UNAUTHORIZED-OPERATION)

        (map-delete content-masterpieces {masterpiece-token: content-token})
        (map-delete viewer-permissions {content-token: content-token, viewer-identity: tx-sender})
        (ok true)
    )
)

;; Viewer authorization mechanism
(define-public (authorize-content-viewer 
        (content-token uint)
        (viewer-identity principal)
    )
    (let
        ((content-details (unwrap! (map-get? content-masterpieces {masterpiece-token: content-token}) ERR-MISSING-RESOURCE)))

        (asserts! (verify-content-exists content-token) ERR-MISSING-RESOURCE)
        (asserts! (is-eq (get rights-holder content-details) tx-sender) ERR-UNAUTHORIZED-OPERATION)
        (asserts! (not (is-eq tx-sender viewer-identity)) ERR-INVALID-PARAMETERS)

        (asserts! (is-none (map-get? viewer-permissions {content-token: content-token, viewer-identity: viewer-identity})) 
                 ERR-DUPLICATE-ENTRY)

        (map-insert viewer-permissions
            {content-token: content-token, viewer-identity: viewer-identity}
            {permission-granted: true}
        )

        (map-insert permission-chronicles
            {content-token: content-token, rights-grantor: tx-sender, permission-recipient: viewer-identity}
            {
                authorization-height: block-height,
                termination-height: u0,
                permission-status: true
            }
        )

        (ok true)
    )
)

;; Viewer authorization revocation mechanism
(define-public (revoke-viewer-authorization 
        (content-token uint)
        (viewer-identity principal)
    )
    (let
        ((content-details (unwrap! (map-get? content-masterpieces {masterpiece-token: content-token}) ERR-MISSING-RESOURCE))
         (permission-record (unwrap! (map-get? permission-chronicles {content-token: content-token, rights-grantor: tx-sender, permission-recipient: viewer-identity}) ERR-MISSING-RESOURCE)))

        (asserts! (verify-content-exists content-token) ERR-MISSING-RESOURCE)
        (asserts! (is-eq (get rights-holder content-details) tx-sender) ERR-UNAUTHORIZED-OPERATION)
        (asserts! (get permission-status permission-record) ERR-ACCESS-FORBIDDEN)

        (ok true)
    )
)

;; Content evaluation submission mechanism
(define-public (submit-content-evaluation 
        (content-token uint)
        (evaluation-score uint)
        (evaluation-commentary (optional (string-ascii 256)))
    )
    (let
        ((content-details (unwrap! (map-get? content-masterpieces {masterpiece-token: content-token}) ERR-MISSING-RESOURCE))
         (viewer-authorization (default-to {permission-granted: false} (map-get? viewer-permissions {content-token: content-token, viewer-identity: tx-sender})))
         (prior-evaluation (map-get? content-evaluations {content-token: content-token, evaluator-identity: tx-sender})))

        (asserts! (verify-content-exists content-token) ERR-MISSING-RESOURCE)
        (asserts! (or 
                    (is-eq (get rights-holder content-details) tx-sender)
                    (get permission-granted viewer-authorization)
                  ) 
                ERR-ACCESS-FORBIDDEN)
        (asserts! (and (>= evaluation-score u1) (<= evaluation-score u5)) ERR-INVALID-PARAMETERS)

        (if (is-some evaluation-commentary)
            (asserts! (and 
                        (> (len (default-to "" evaluation-commentary)) u0) 
                        (< (len (default-to "" evaluation-commentary)) u257)
                      ) 
                    ERR-INVALID-PARAMETERS)
            true
        )

        (if (is-some prior-evaluation)
            (map-set content-evaluations
                {content-token: content-token, evaluator-identity: tx-sender}
                {
                    evaluation-score: evaluation-score,
                    evaluation-commentary: evaluation-commentary,
                    last-modification-height: block-height,
                    initial-evaluation-height: (get initial-evaluation-height (unwrap! prior-evaluation ERR-MISSING-RESOURCE))
                }
            )
            (map-insert content-evaluations
                {content-token: content-token, evaluator-identity: tx-sender}
                {
                    evaluation-score: evaluation-score,
                    evaluation-commentary: evaluation-commentary,
                    last-modification-height: block-height,
                    initial-evaluation-height: block-height
                }
            )
        )

        (match (map-get? evaluation-statistics {content-token: content-token})
            existing-stats (map-set evaluation-statistics
                {content-token: content-token}
                (merge existing-stats {
                    cumulative-evaluations: (if (is-some prior-evaluation) 
                                      (get cumulative-evaluations existing-stats) 
                                      (+ (get cumulative-evaluations existing-stats) u1)),
                    most-recent-evaluation-height: block-height
                })
            )
            (map-insert evaluation-statistics
                {content-token: content-token}
                {
                    cumulative-evaluations: u1,
                    most-recent-evaluation-height: block-height
                }
            )
        )

        (ok true)
    )
)

;; Personal collection integration mechanism
(define-public (integrate-into-personal-collection 
        (collection-identifier uint)
        (content-token uint)
    )
    (let
        ((collection-details (unwrap! (map-get? personal-collections {collection-owner: tx-sender, collection-identifier: collection-identifier}) ERR-MISSING-RESOURCE))
         (content-details (unwrap! (map-get? content-masterpieces {masterpiece-token: content-token}) ERR-MISSING-RESOURCE))
         (viewer-authorization (default-to {permission-granted: false} (map-get? viewer-permissions {content-token: content-token, viewer-identity: tx-sender}))))

        (asserts! (verify-content-exists content-token) ERR-MISSING-RESOURCE)
        (asserts! (or 
                    (is-eq (get rights-holder content-details) tx-sender)
                    (get permission-granted viewer-authorization)
                  ) 
                ERR-ACCESS-FORBIDDEN)

        (asserts! (is-none (map-get? collection-contents {collection-owner: tx-sender, collection-identifier: collection-identifier, content-token: content-token})) 
                 ERR-DUPLICATE-ENTRY)

        (ok true)
    )
)

;; Thematic exhibition creation mechanism
(define-public (establish-thematic-exhibition
        (exhibition-title (string-ascii 64))
        (exhibition-description (string-ascii 256))
        (thematic-focus (string-ascii 32))
        (founding-content (list 20 uint))
        (collaborative-submissions bool)
    )
    (let
        ((fresh-exhibition-id (+ (var-get exhibition-registry-index) u1))
         (validated-content (filter verify-content-exists founding-content)))

        (asserts! (and (> (len exhibition-title) u0) (< (len exhibition-title) u65)) ERR-INVALID-PARAMETERS)
        (asserts! (and (> (len exhibition-description) u0) (< (len exhibition-description) u257)) ERR-INVALID-PARAMETERS)
        (asserts! (and (> (len thematic-focus) u0) (< (len thematic-focus) u33)) ERR-INVALID-PARAMETERS)

        (map-insert exhibition-collaborators
            {exhibition-identifier: fresh-exhibition-id, collaborator-identity: tx-sender}
            {
                participation-active: true,
                joining-timestamp: block-height,
                founder-status: true
            }
        )

        (map integrate-content-into-exhibition (map prepare-content-token validated-content))

        (var-set exhibition-registry-index fresh-exhibition-id)

        (ok fresh-exhibition-id)
    )
)

