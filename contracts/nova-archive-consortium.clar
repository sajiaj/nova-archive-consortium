;; nova-archive-consortium: Decentralized Creative Asset Management Infrastructure

;; ------------------------------------------------------------
;; Configuration Constants and System Parameters
;; ------------------------------------------------------------
(define-constant PROTOCOL-ADMINISTRATOR tx-sender)
(define-constant ERR-ITEM-NOT-LOCATED (err u301))
(define-constant ERR-DUPLICATE-ENTRY (err u302))
(define-constant ERR-INVALID-PARAMETERS (err u303))
(define-constant ERR-THRESHOLD-VIOLATION (err u304))
(define-constant ERR-AUTHORIZATION-FAILED (err u305))
(define-constant ERR-PERMISSION-DENIED (err u306))
(define-constant ERR-ELEVATED-ACCESS-REQUIRED (err u307))
(define-constant ERR-OPERATION-FORBIDDEN (err u308))

;; ------------------------------------------------------------
;; System State Tracking Variables
;; ------------------------------------------------------------
(define-data-var compilation-sequence-tracker uint u0)
(define-data-var item-registry-sequence uint u0)

;; ------------------------------------------------------------
;; Core Registry Data Structures
;; ------------------------------------------------------------

;; Main item repository mapping
(define-map item-repository
    {record-id: uint}
    {
        designation: (string-ascii 64),
        originator: (string-ascii 32),
        guardian: principal,
        time-span: uint,
        inception-height: uint,
        category: (string-ascii 32),
        descriptors: (list 8 (string-ascii 24))
    }
)

;; User evaluation system mapping
(define-map user-evaluations
    {record-id: uint, evaluator: principal}
    {
        score: uint,
        commentary: (optional (string-ascii 256)),
        update-height: uint,
        initial-height: uint
    }
)

;; Evaluation statistics aggregation mapping
(define-map evaluation-statistics
    {record-id: uint}
    {
        total-evaluations: uint,
        recent-evaluation-height: uint
    }
)

;; Access authorization mapping
(define-map access-authorizations
    {record-id: uint, authorized-user: principal}
    {authorization-status: bool}
)

;; Authorization transaction history mapping
(define-map authorization-chronicle
    {record-id: uint, authorizer: principal, recipient: principal}
    {
        authorization-height: uint,
        revocation-height: uint,
        current-status: bool
    }
)

;; Compilation registry for curated collections
(define-map compilation-registry
    {compilation-id: uint}
    {
        compilation-title: (string-ascii 64),
        compilation-summary: (string-ascii 256),
        compilation-organizer: principal,
        compilation-subject: (string-ascii 32),
        establishment-height: uint,
        modification-height: uint,
        included-items: uint,
        accepts-contributions: bool
    }
)

;; Compilation membership tracking
(define-map compilation-membership
    {compilation-id: uint, member: principal}
    {
        membership-status: bool,
        enrollment-height: uint,
        organizer-role: bool
    }
)

;; Items within compilations mapping
(define-map compilation-contents
    {compilation-id: uint, record-id: uint}
    {
        content-contributor: principal,
        inclusion-height: uint
    }
)

;; Individual user collections mapping
(define-map user-collections
    {collector: principal, user-collection-id: uint}
    {
        collection-designation: (string-ascii 64),
        collection-notes: (string-ascii 128),
        establishment-height: uint,
        revision-height: uint,
        collection-size: uint,
        visibility-public: bool
    }
)

;; Collection contents mapping
(define-map collection-contents
    {collector: principal, user-collection-id: uint, record-id: uint}
    {
        insertion-height: uint,
        sequence-number: uint
    }
)

;; Collector sequence tracking
(define-map collector-sequences
    {collector: principal}
    {upcoming-collection-id: uint}
)

;; ------------------------------------------------------------
;; Internal Validation Functions
;; ------------------------------------------------------------

;; Confirms existence of item in repository
(define-private (item-is-registered (record-id uint))
    (is-some (map-get? item-repository {record-id: record-id}))
)

;; Extracts time-span value for specified item
(define-private (retrieve-item-timespan (record-id uint))
    (default-to u0 
        (get time-span 
            (map-get? item-repository {record-id: record-id})
        )
    )
)

;; Validates individual descriptor format
(define-private (validate-descriptor-format (descriptor (string-ascii 24)))
    (and 
        (> (len descriptor) u0)
        (< (len descriptor) u25)
    )
)

;; Validates complete descriptor collection
(define-private (validate-descriptor-collection (descriptors (list 8 (string-ascii 24))))
    (and
        (> (len descriptors) u0)
        (<= (len descriptors) u8)
        (is-eq (len (filter validate-descriptor-format descriptors)) (len descriptors))
    )
)

;; Validates guardian authority for item
(define-private (confirm-guardian-authority (record-id uint) (claimed-guardian principal))
    (match (map-get? item-repository {record-id: record-id})
        item-information (is-eq (get guardian item-information) claimed-guardian)
        false
    )
)

;; Retrieves subsequent collection identifier
(define-private (fetch-next-collection-identifier (collector principal))
    (get upcoming-collection-id (default-to {upcoming-collection-id: u0} 
        (map-get? collector-sequences {collector: collector})))
)

;; ------------------------------------------------------------
;; Primary Contract Functions
;; ------------------------------------------------------------

;; Creates new item registration in the system
(define-public (establish-item-registration 
        (designation (string-ascii 64))
        (originator (string-ascii 32))
        (time-span uint)
        (category (string-ascii 32))
        (descriptors (list 8 (string-ascii 24)))
    )
    (let
        ((fresh-record-id (+ (var-get item-registry-sequence) u1)))

        ;; Parameter validation procedures
        (asserts! (and (> (len designation) u0) (< (len designation) u65)) ERR-INVALID-PARAMETERS)
        (asserts! (and (> (len originator) u0) (< (len originator) u33)) ERR-INVALID-PARAMETERS)
        (asserts! (and (> time-span u0) (< time-span u10000)) ERR-THRESHOLD-VIOLATION)
        (asserts! (and (> (len category) u0) (< (len category) u33)) ERR-INVALID-PARAMETERS)
        (asserts! (validate-descriptor-collection descriptors) ERR-INVALID-PARAMETERS)

        ;; Establish repository entry
        (map-insert item-repository
            {record-id: fresh-record-id}
            {
                designation: designation,
                originator: originator,
                guardian: tx-sender,
                time-span: time-span,
                inception-height: block-height,
                category: category,
                descriptors: descriptors
            }
        )

        ;; Initialize access authorization for creator
        (map-insert access-authorizations
            {record-id: fresh-record-id, authorized-user: tx-sender}
            {authorization-status: true}
        )

        ;; Update sequence counter and return identifier
        (var-set item-registry-sequence fresh-record-id)
        (ok fresh-record-id)
    )
)

;; Removes item registration from system
(define-public (remove-item-registration (record-id uint))
    (let
        ((item-information (unwrap! (map-get? item-repository {record-id: record-id}) ERR-ITEM-NOT-LOCATED)))

        ;; Authorization validation procedures
        (asserts! (item-is-registered record-id) ERR-ITEM-NOT-LOCATED)
        (asserts! (is-eq (get guardian item-information) tx-sender) ERR-AUTHORIZATION-FAILED)

        ;; Execute removal operations
        (map-delete item-repository {record-id: record-id})
        (map-delete access-authorizations {record-id: record-id, authorized-user: tx-sender})
        (ok true)
    )
)

;; Transfers guardian authority to different principal
(define-public (transfer-guardian-authority (record-id uint) (successor-guardian principal))
    (let
        ((item-information (unwrap! (map-get? item-repository {record-id: record-id}) ERR-ITEM-NOT-LOCATED)))

        ;; Authorization validation procedures
        (asserts! (item-is-registered record-id) ERR-ITEM-NOT-LOCATED)
        (asserts! (is-eq (get guardian item-information) tx-sender) ERR-AUTHORIZATION-FAILED)

        ;; Execute authority transfer
        (map-set item-repository
            {record-id: record-id}
            (merge item-information {guardian: successor-guardian})
        )
        (ok true)
    )
)

;; Updates item metadata information
(define-public (revise-item-metadata 
        (record-id uint) 
        (updated-designation (string-ascii 64)) 
        (updated-timespan uint) 
        (updated-category (string-ascii 32)) 
        (updated-descriptors (list 8 (string-ascii 24)))
    )
    (let
        ((item-information (unwrap! (map-get? item-repository {record-id: record-id}) ERR-ITEM-NOT-LOCATED)))

        ;; Authorization and validation procedures
        (asserts! (item-is-registered record-id) ERR-ITEM-NOT-LOCATED)
        (asserts! (is-eq (get guardian item-information) tx-sender) ERR-AUTHORIZATION-FAILED)
        (asserts! (and (> (len updated-designation) u0) (< (len updated-designation) u65)) ERR-INVALID-PARAMETERS)
        (asserts! (and (> updated-timespan u0) (< updated-timespan u10000)) ERR-THRESHOLD-VIOLATION)
        (asserts! (and (> (len updated-category) u0) (< (len updated-category) u33)) ERR-INVALID-PARAMETERS)
        (asserts! (validate-descriptor-collection updated-descriptors) ERR-INVALID-PARAMETERS)

        ;; Execute metadata revision
        (map-set item-repository
            {record-id: record-id}
            (merge item-information {
                designation: updated-designation,
                time-span: updated-timespan,
                category: updated-category,
                descriptors: updated-descriptors
            })
        )
        (ok true)
    )
)

;; Processes user evaluation submission
(define-public (process-user-evaluation 
        (record-id uint)
        (score uint)
        (commentary (optional (string-ascii 256)))
    )
    (let
        ((item-information (unwrap! (map-get? item-repository {record-id: record-id}) ERR-ITEM-NOT-LOCATED))
         (authorization-details (default-to {authorization-status: false} (map-get? access-authorizations {record-id: record-id, authorized-user: tx-sender})))
         (current-evaluation (map-get? user-evaluations {record-id: record-id, evaluator: tx-sender})))

        ;; Authorization and validation procedures
        (asserts! (item-is-registered record-id) ERR-ITEM-NOT-LOCATED)
        (asserts! (or 
                    (is-eq (get guardian item-information) tx-sender)
                    (get authorization-status authorization-details)
                  ) 
                ERR-PERMISSION-DENIED)
        (asserts! (and (>= score u1) (<= score u5)) ERR-INVALID-PARAMETERS)

        ;; Validate commentary length when provided
        (if (is-some commentary)
            (asserts! (and 
                        (> (len (default-to "" commentary)) u0) 
                        (< (len (default-to "" commentary)) u257)
                      ) 
                    ERR-INVALID-PARAMETERS)
            true
        )

        ;; Process evaluation creation or update
        (if (is-some current-evaluation)
            ;; Update existing evaluation
            (map-set user-evaluations
                {record-id: record-id, evaluator: tx-sender}
                {
                    score: score,
                    commentary: commentary,
                    update-height: block-height,
                    initial-height: (get initial-height (unwrap! current-evaluation ERR-ITEM-NOT-LOCATED))
                }
            )
            ;; Create new evaluation
            (map-insert user-evaluations
                {record-id: record-id, evaluator: tx-sender}
                {
                    score: score,
                    commentary: commentary,
                    update-height: block-height,
                    initial-height: block-height
                }
            )
        )

        ;; Update statistical tracking
        (match (map-get? evaluation-statistics {record-id: record-id})
            current-statistics (map-set evaluation-statistics
                {record-id: record-id}
                (merge current-statistics {
                    total-evaluations: (if (is-some current-evaluation) 
                                      (get total-evaluations current-statistics) 
                                      (+ (get total-evaluations current-statistics) u1)),
                    recent-evaluation-height: block-height
                })
            )
            (map-insert evaluation-statistics
                {record-id: record-id}
                {
                    total-evaluations: u1,
                    recent-evaluation-height: block-height
                }
            )
        )

        (ok true)
    )
)

;; Establishes access authorization for item
(define-public (establish-access-authorization 
        (record-id uint)
        (authorized-user principal)
    )
    (let
        ((item-information (unwrap! (map-get? item-repository {record-id: record-id}) ERR-ITEM-NOT-LOCATED)))

        ;; Authorization validation procedures
        (asserts! (item-is-registered record-id) ERR-ITEM-NOT-LOCATED)
        (asserts! (is-eq (get guardian item-information) tx-sender) ERR-AUTHORIZATION-FAILED)
        (asserts! (not (is-eq tx-sender authorized-user)) ERR-INVALID-PARAMETERS)

        ;; Prevent duplicate authorization
        (asserts! (is-none (map-get? access-authorizations {record-id: record-id, authorized-user: authorized-user})) 
                 ERR-DUPLICATE-ENTRY)

        ;; Create authorization record
        (map-insert access-authorizations
            {record-id: record-id, authorized-user: authorized-user}
            {authorization-status: true}
        )

        ;; Record transaction history
        (map-insert authorization-chronicle
            {record-id: record-id, authorizer: tx-sender, recipient: authorized-user}
            {
                authorization-height: block-height,
                revocation-height: u0,
                current-status: true
            }
        )

        (ok true)
    )
)

;; Revokes previously granted access authorization
(define-public (revoke-access-authorization 
        (record-id uint)
        (authorized-user principal)
    )
    (let
        ((item-information (unwrap! (map-get? item-repository {record-id: record-id}) ERR-ITEM-NOT-LOCATED))
         (authorization-record (unwrap! (map-get? authorization-chronicle {record-id: record-id, authorizer: tx-sender, recipient: authorized-user}) ERR-ITEM-NOT-LOCATED)))

        ;; Authorization validation procedures
        (asserts! (item-is-registered record-id) ERR-ITEM-NOT-LOCATED)
        (asserts! (is-eq (get guardian item-information) tx-sender) ERR-AUTHORIZATION-FAILED)
        (asserts! (get current-status authorization-record) ERR-PERMISSION-DENIED)

        (ok true)
    )
)

;; Adds item to user's personal collection
(define-public (include-in-personal-collection 
        (user-collection-id uint)
        (record-id uint)
    )
    (let
        ((collection-information (unwrap! (map-get? user-collections {collector: tx-sender, user-collection-id: user-collection-id}) ERR-ITEM-NOT-LOCATED))
         (item-information (unwrap! (map-get? item-repository {record-id: record-id}) ERR-ITEM-NOT-LOCATED))
         (authorization-details (default-to {authorization-status: false} (map-get? access-authorizations {record-id: record-id, authorized-user: tx-sender}))))

        ;; Authorization and validation procedures
        (asserts! (item-is-registered record-id) ERR-ITEM-NOT-LOCATED)
        (asserts! (or 
                    (is-eq (get guardian item-information) tx-sender)
                    (get authorization-status authorization-details)
                  ) 
                ERR-PERMISSION-DENIED)

        ;; Prevent duplicate entries
        (asserts! (is-none (map-get? collection-contents {collector: tx-sender, user-collection-id: user-collection-id, record-id: record-id})) 
                 ERR-DUPLICATE-ENTRY)

        (ok true)
    )
)

