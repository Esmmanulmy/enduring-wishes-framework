;; enduring-wishes-framework - Lasting desires system


;; ========================================
;; ERROR DEFINITIONS
;; ========================================
(define-constant ERR_ENTRY_NOT_FOUND (err u301))
(define-constant ERR_ENTRY_DUPLICATE (err u302))
(define-constant ERR_TITLE_PROBLEM (err u303))
(define-constant ERR_VALUE_BOUNDS (err u304))
(define-constant ERR_NOT_AUTHORIZED (err u305))
(define-constant ERR_PLACE_PROBLEM (err u306))
(define-constant ERR_NOT_AVAILABLE (err u307))
(define-constant ERR_ACCESS_DENIED (err u308))
(define-constant ERR_TOKEN_PROBLEM (err u309))
(define-constant ERR_PRINCIPAL_PROBLEM (err u310))
(define-constant ERR_MARKER_DUPLICATE (err u311))
(define-constant ERR_MARKER_MISSING (err u312))

;; ========================================
;; AUTHORITY CONFIGURATION
;; ========================================
(define-constant DEPLOYER_ADDRESS tx-sender)

;; ========================================
;; GLOBAL STATE TRACKERS
;; ========================================
(define-data-var entry-counter uint u0)

;; ========================================
;; PRIMARY STORAGE STRUCTURES
;; ========================================

;; Core entry repository
(define-map entry-vault
  { entry-id: uint }
  {
    entry-title: (string-ascii 64),
    owner-principal: principal,
    value-amount: uint,
    creation-height: uint,
    place-identifier: (string-ascii 32),
    info-text: (string-ascii 128),
    tag-collection: (list 10 (string-ascii 32))
  }
)

;; Owner marker tracking
(define-map owner-markers
  { owner-principal: principal, entry-id: uint }
  {
    marker-height: uint,
    last-touch-height: uint
  }
)

;; Access authorization mapping
(define-map access-grants
  { entry-id: uint, accessor: principal }
  { 
    access-allowed: bool,
    granter-principal: principal,
    grant-height: uint
  }
)

;; ========================================
;; READ-ONLY QUERY FUNCTIONS
;; ========================================

;; Retrieve principal validity status
(define-private (check-principal-validity (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Retrieve entry existence status
(define-private (check-entry-existence (id uint))
  (is-some (map-get? entry-vault { entry-id: id }))
)

;; Retrieve ownership verification
(define-private (verify-entry-ownership (id uint) (caller principal))
  (match (map-get? entry-vault { entry-id: id })
    vault-entry (is-eq (get owner-principal vault-entry) caller)
    false
  )
)

;; Retrieve access authorization status
(define-private (check-access-authorization (id uint) (accessor principal))
  (match (map-get? access-grants { entry-id: id, accessor: accessor })
    grant-entry (get access-allowed grant-entry)
    false
  )
)

;; Retrieve marker existence status
(define-private (check-marker-existence (id uint) (owner principal))
  (is-some (map-get? owner-markers { owner-principal: owner, entry-id: id }))
)

;; Retrieve value from entry
(define-private (extract-entry-value (id uint))
  (default-to u0 
    (get value-amount 
      (map-get? entry-vault { entry-id: id })
    )
  )
)

;; ========================================
;; VALIDATION UTILITIES
;; ========================================

;; Validate value boundaries
(define-private (validate-value-range (value uint))
  (and (> value u0) (< value u1000000000))
)

;; Validate single tag format
(define-private (validate-single-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validate complete tag collection
(define-private (validate-tag-collection (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-single-tag tags)) (len tags))
  )
)

;; ========================================
;; ENTRY CREATION INTERFACE
;; ========================================

;; Initialize new entry record
(define-public (initialize-entry (title (string-ascii 64)) (value uint) (place (string-ascii 32)) 
                                  (info (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-id (+ (var-get entry-counter) u1))
    )
    (asserts! (> (len title) u0) ERR_TITLE_PROBLEM)
    (asserts! (< (len title) u65) ERR_TITLE_PROBLEM)
    (asserts! (validate-value-range value) ERR_VALUE_BOUNDS)
    (asserts! (> (len place) u0) ERR_PLACE_PROBLEM)
    (asserts! (< (len place) u33) ERR_PLACE_PROBLEM)
    (asserts! (> (len info) u0) ERR_TITLE_PROBLEM)
    (asserts! (< (len info) u129) ERR_TITLE_PROBLEM)
    (asserts! (validate-tag-collection tags) ERR_TITLE_PROBLEM)

    (map-insert entry-vault
      { entry-id: next-id }
      {
        entry-title: title,
        owner-principal: tx-sender,
        value-amount: value,
        creation-height: block-height,
        place-identifier: place,
        info-text: info,
        tag-collection: tags
      }
    )

    (map-insert access-grants
      { entry-id: next-id, accessor: tx-sender }
      { 
        access-allowed: true,
        granter-principal: tx-sender,
        grant-height: block-height
      }
    )

    (var-set entry-counter next-id)
    (ok next-id)
  )
)

;; ========================================
;; ENTRY MODIFICATION INTERFACE
;; ========================================

;; Modify existing entry data
(define-public (modify-entry-data (id uint) (title (string-ascii 64)) (value uint) 
                                   (place (string-ascii 32)) (info (string-ascii 128)) 
                                   (tags (list 10 (string-ascii 32))))
  (let
    (
      (existing-entry (unwrap! (map-get? entry-vault { entry-id: id }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (check-entry-existence id) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get owner-principal existing-entry) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> (len title) u0) ERR_TITLE_PROBLEM)
    (asserts! (< (len title) u65) ERR_TITLE_PROBLEM)
    (asserts! (validate-value-range value) ERR_VALUE_BOUNDS)
    (asserts! (> (len place) u0) ERR_PLACE_PROBLEM)
    (asserts! (< (len place) u33) ERR_PLACE_PROBLEM)
    (asserts! (> (len info) u0) ERR_TITLE_PROBLEM)
    (asserts! (< (len info) u129) ERR_TITLE_PROBLEM)
    (asserts! (validate-tag-collection tags) ERR_TITLE_PROBLEM)

    (map-set entry-vault
      { entry-id: id }
      (merge existing-entry { 
        entry-title: title, 
        value-amount: value, 
        place-identifier: place, 
        info-text: info, 
        tag-collection: tags 
      })
    )
    (ok true)
  )
)

;; ========================================
;; OWNERSHIP TRANSFER INTERFACE
;; ========================================

;; Execute ownership transfer
(define-public (execute-ownership-transfer (id uint) (recipient principal))
  (let
    (
      (existing-entry (unwrap! (map-get? entry-vault { entry-id: id }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (check-entry-existence id) ERR_ENTRY_NOT_FOUND)
    (asserts! (verify-entry-ownership id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq recipient tx-sender)) ERR_TOKEN_PROBLEM)
    (asserts! (check-principal-validity recipient) ERR_PRINCIPAL_PROBLEM)

    (map-set entry-vault
      { entry-id: id }
      (merge existing-entry { owner-principal: recipient })
    )

    (map-set access-grants
      { entry-id: id, accessor: recipient }
      {
        access-allowed: true,
        granter-principal: tx-sender,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

;; Execute administrative override transfer
(define-public (execute-admin-override (id uint) (recipient principal) (reason (string-ascii 64)))
  (let
    (
      (existing-entry (unwrap! (map-get? entry-vault { entry-id: id }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender DEPLOYER_ADDRESS) ERR_NOT_AUTHORIZED)
    (asserts! (check-entry-existence id) ERR_ENTRY_NOT_FOUND)
    (asserts! (check-principal-validity recipient) ERR_PRINCIPAL_PROBLEM)
    (asserts! (> (len reason) u0) ERR_TITLE_PROBLEM)
    (asserts! (< (len reason) u65) ERR_TITLE_PROBLEM)
    (asserts! (not (is-eq recipient (get owner-principal existing-entry))) ERR_TOKEN_PROBLEM)

    (map-set entry-vault
      { entry-id: id }
      (merge existing-entry { owner-principal: recipient })
    )

    (map-set access-grants
      { entry-id: id, accessor: recipient }
      {
        access-allowed: true,
        granter-principal: DEPLOYER_ADDRESS,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; ACCESS CONTROL INTERFACE
;; ========================================

;; Authorize accessor principal
(define-public (authorize-accessor (id uint) (accessor principal))
  (let
    (
      (existing-entry (unwrap! (map-get? entry-vault { entry-id: id }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (check-entry-existence id) ERR_ENTRY_NOT_FOUND)
    (asserts! (verify-entry-ownership id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq accessor tx-sender)) ERR_TOKEN_PROBLEM)

    (map-set access-grants
      { entry-id: id, accessor: accessor }
      { 
        access-allowed: true,
        granter-principal: tx-sender,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

;; Revoke accessor authorization
(define-public (revoke-accessor-authorization (id uint) (accessor principal))
  (let
    (
      (existing-entry (unwrap! (map-get? entry-vault { entry-id: id }) ERR_ENTRY_NOT_FOUND))
      (grant-entry (unwrap! (map-get? access-grants { entry-id: id, accessor: accessor }) ERR_NOT_AUTHORIZED))
    )
    (asserts! (check-entry-existence id) ERR_ENTRY_NOT_FOUND)
    (asserts! (verify-entry-ownership id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq accessor tx-sender)) ERR_TOKEN_PROBLEM)

    (map-delete access-grants { entry-id: id, accessor: accessor })

    (if (check-marker-existence id accessor)
      (map-delete owner-markers { owner-principal: accessor, entry-id: id })
      true
    )
    (ok true)
  )
)

;; ========================================
;; MARKER MANAGEMENT INTERFACE
;; ========================================

;; Register entry marker
(define-public (register-entry-marker (id uint))
  (let
    (
      (existing-entry (unwrap! (map-get? entry-vault { entry-id: id }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (check-entry-existence id) ERR_ENTRY_NOT_FOUND)
    (asserts! (check-access-authorization id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (check-marker-existence id tx-sender)) ERR_MARKER_DUPLICATE)

    (map-insert owner-markers
      { owner-principal: tx-sender, entry-id: id }
      {
        marker-height: block-height,
        last-touch-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; VERIFICATION PROTOCOL INTERFACE
;; ========================================

;; Execute verification protocol
(define-public (execute-verification-protocol (id uint) (token uint) (operation (string-ascii 32)))
  (let
    (
      (existing-entry (unwrap! (map-get? entry-vault { entry-id: id }) ERR_ENTRY_NOT_FOUND))
      (grant-entry (unwrap! (map-get? access-grants { entry-id: id, accessor: tx-sender }) ERR_ACCESS_DENIED))
      (computed-hash (+ id block-height (get value-amount existing-entry)))
    )
    (asserts! (check-entry-existence id) ERR_ENTRY_NOT_FOUND)
    (asserts! (check-access-authorization id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len operation) u0) ERR_TITLE_PROBLEM)
    (asserts! (< (len operation) u33) ERR_TITLE_PROBLEM)
    (asserts! (> token u0) ERR_TOKEN_PROBLEM)

    (asserts! (is-eq (mod computed-hash u1000) (mod token u1000)) ERR_TOKEN_PROBLEM)

    (map-set access-grants
      { entry-id: id, accessor: tx-sender }
      (merge grant-entry { grant-height: block-height })
    )

    (ok computed-hash)
  )
)

;; Register audit event
(define-public (register-audit-event (id uint) (action (string-ascii 32)) (metadata (string-ascii 96)))
  (let
    (
      (existing-entry (unwrap! (map-get? entry-vault { entry-id: id }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (check-entry-existence id) ERR_ENTRY_NOT_FOUND)
    (asserts! (check-access-authorization id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len action) u0) ERR_TITLE_PROBLEM)
    (asserts! (< (len action) u33) ERR_TITLE_PROBLEM)
    (asserts! (> (len metadata) u0) ERR_TITLE_PROBLEM)
    (asserts! (< (len metadata) u97) ERR_TITLE_PROBLEM)

    (map-set access-grants
      { entry-id: id, accessor: tx-sender }
      { 
        access-allowed: true,
        granter-principal: tx-sender,
        grant-height: block-height
      }
    )

    (ok block-height)
  )
)

;; Execute integrity validation
(define-public (execute-integrity-validation (id uint))
  (let
    (
      (existing-entry (unwrap! (map-get? entry-vault { entry-id: id }) ERR_ENTRY_NOT_FOUND))
      (owner-grant (map-get? access-grants { entry-id: id, accessor: (get owner-principal existing-entry) }))
    )
    (asserts! (check-entry-existence id) ERR_ENTRY_NOT_FOUND)
    (asserts! (verify-entry-ownership id tx-sender) ERR_NOT_AUTHORIZED)

    (asserts! (is-some owner-grant) ERR_ACCESS_DENIED)
    (asserts! (and (> (len (get entry-title existing-entry)) u0) (< (len (get entry-title existing-entry)) u65)) ERR_TITLE_PROBLEM)
    (asserts! (validate-value-range (get value-amount existing-entry)) ERR_VALUE_BOUNDS)
    (asserts! (and (> (len (get place-identifier existing-entry)) u0) (< (len (get place-identifier existing-entry)) u33)) ERR_PLACE_PROBLEM)
    (asserts! (and (> (len (get info-text existing-entry)) u0) (< (len (get info-text existing-entry)) u129)) ERR_TITLE_PROBLEM)
    (asserts! (validate-tag-collection (get tag-collection existing-entry)) ERR_TITLE_PROBLEM)

    (ok true)
  )
)

