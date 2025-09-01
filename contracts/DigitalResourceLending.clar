;; Digital Resource Lending System
;; Enables libraries to lend digital content with access control and usage tracking

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_NOT_FOUND (err u201))
(define-constant ERR_ALREADY_EXISTS (err u202))
(define-constant ERR_RESOURCE_UNAVAILABLE (err u203))
(define-constant ERR_INVALID_OPERATION (err u204))
(define-constant ERR_ACCESS_EXPIRED (err u205))
(define-constant ERR_LIBRARY_NOT_REGISTERED (err u206))
(define-constant ERR_MEMBER_NOT_REGISTERED (err u207))
(define-constant ERR_INSUFFICIENT_BALANCE (err u208))
(define-constant ERR_INVALID_RESOURCE_TYPE (err u209))
(define-constant ERR_LICENSING_VIOLATION (err u210))

;; Resource types
(define-constant RESOURCE_TYPE_EBOOK u1)
(define-constant RESOURCE_TYPE_AUDIOBOOK u2)
(define-constant RESOURCE_TYPE_PDF_DOCUMENT u3)
(define-constant RESOURCE_TYPE_VIDEO_COURSE u4)
(define-constant RESOURCE_TYPE_RESEARCH_PAPER u5)

;; Data variables
(define-data-var total-digital-resources uint u0)
(define-data-var total-digital-loans uint u0)
(define-data-var digital-network-fee uint u500000)
(define-data-var next-digital-loan-id uint u1)
(define-data-var next-access-token-id uint u1)

;; Digital resources map
(define-map digital-resources
  { resource-id: uint }
  {
    title: (string-ascii 150),
    author: (string-ascii 75),
    resource-type: uint,
    file-hash: (string-ascii 64),
    library-owner: principal,
    total-licenses: uint,
    available-licenses: uint,
    file-size-mb: uint,
    created-at: uint,
    license-duration-blocks: uint,
    access-url: (string-ascii 200),
    is-active: bool
  }
)

;; Digital loans map
(define-map digital-loans
  { digital-loan-id: uint }
  {
    resource-id: uint,
    borrower: principal,
    library-id: principal,
    borrowed-at: uint,
    expires-at: uint,
    access-count: uint,
    last-accessed: uint,
    is-active: bool,
    download-allowed: bool
  }
)

;; Access tokens for secure resource access
(define-map access-tokens
  { token-id: uint }
  {
    digital-loan-id: uint,
    token-hash: (string-ascii 64),
    created-at: uint,
    expires-at: uint,
    is-valid: bool
  }
)

;; Usage analytics
(define-map resource-analytics
  { resource-id: uint }
  {
    total-borrows: uint,
    total-access-count: uint,
    average-session-duration: uint,
    popular-access-times: (list 24 uint),
    last-updated: uint
  }
)

;; Member digital preferences
(define-map member-digital-preferences
  { member-id: principal }
  {
    preferred-formats: (list 5 uint),
    download-preference: bool,
    notification-enabled: bool,
    data-usage-mb: uint,
    total-digital-borrows: uint
  }
)

;; Add a digital resource to the library
(define-public (add-digital-resource 
  (title (string-ascii 150))
  (author (string-ascii 75))
  (resource-type uint)
  (file-hash (string-ascii 64))
  (licenses uint)
  (file-size-mb uint)
  (license-duration-blocks uint)
  (access-url (string-ascii 200))
  (download-allowed bool)
)
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
    (resource-id (+ (var-get total-digital-resources) u1))
  )
    ;; Validate resource type
    (asserts! (and (>= resource-type u1) (<= resource-type u5)) ERR_INVALID_RESOURCE_TYPE)
    (asserts! (> licenses u0) ERR_INVALID_OPERATION)
    (asserts! (> license-duration-blocks u0) ERR_INVALID_OPERATION)
    
    ;; Check if library is registered in main contract
    (asserts! (is-some (contract-call? .Libchain get-library caller)) ERR_LIBRARY_NOT_REGISTERED)
    
    (map-set digital-resources
      { resource-id: resource-id }
      {
        title: title,
        author: author,
        resource-type: resource-type,
        file-hash: file-hash,
        library-owner: caller,
        total-licenses: licenses,
        available-licenses: licenses,
        file-size-mb: file-size-mb,
        created-at: current-block,
        license-duration-blocks: license-duration-blocks,
        access-url: access-url,
        is-active: true
      }
    )
    
    ;; Initialize analytics
    (map-set resource-analytics
      { resource-id: resource-id }
      {
        total-borrows: u0,
        total-access-count: u0,
        average-session-duration: u0,
        popular-access-times: (list u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0),
        last-updated: current-block
      }
    )
    
    (var-set total-digital-resources resource-id)
    (ok resource-id)
  )
)

;; Borrow a digital resource
(define-public (borrow-digital-resource (resource-id uint))
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
    (digital-loan-id (var-get next-digital-loan-id))
    (resource-data (unwrap! (map-get? digital-resources { resource-id: resource-id }) ERR_NOT_FOUND))
    (member-data (unwrap! (contract-call? .Libchain get-member caller) ERR_MEMBER_NOT_REGISTERED))
    (expires-at (+ current-block (get license-duration-blocks resource-data)))
  )
    ;; Validate availability and member status
    (asserts! (get is-active resource-data) ERR_RESOURCE_UNAVAILABLE)
    (asserts! (> (get available-licenses resource-data) u0) ERR_RESOURCE_UNAVAILABLE)
    
    ;; Check if member has active membership
    (asserts! (get is-active member-data) ERR_MEMBER_NOT_REGISTERED)
    
    ;; Pay digital network fee
    (try! (stx-transfer? (var-get digital-network-fee) caller (get library-owner resource-data)))
    
    ;; Update resource availability
    (map-set digital-resources
      { resource-id: resource-id }
      (merge resource-data { available-licenses: (- (get available-licenses resource-data) u1) })
    )
    
    ;; Create digital loan
    (map-set digital-loans
      { digital-loan-id: digital-loan-id }
      {
        resource-id: resource-id,
        borrower: caller,
        library-id: (get library-id member-data),
        borrowed-at: current-block,
        expires-at: expires-at,
        access-count: u0,
        last-accessed: current-block,
        is-active: true,
        download-allowed: (if (is-eq (get resource-type resource-data) RESOURCE_TYPE_PDF_DOCUMENT) true false)
      }
    )
    
    ;; Update analytics
    (unwrap! (update-resource-analytics resource-id) ERR_INVALID_OPERATION)
    
    (var-set next-digital-loan-id (+ digital-loan-id u1))
    (var-set total-digital-loans (+ (var-get total-digital-loans) u1))
    (ok digital-loan-id)
  )
)

;; Generate secure access token for digital resource
(define-public (generate-access-token (digital-loan-id uint))
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
    (token-id (var-get next-access-token-id))
    (loan-data (unwrap! (map-get? digital-loans { digital-loan-id: digital-loan-id }) ERR_NOT_FOUND))
    (token-hash (unwrap-panic (as-max-len? "token-hash-placeholder" u64)))
  )
    ;; Validate loan ownership and activity
    (asserts! (is-eq (get borrower loan-data) caller) ERR_UNAUTHORIZED)
    (asserts! (get is-active loan-data) ERR_ACCESS_EXPIRED)
    (asserts! (< current-block (get expires-at loan-data)) ERR_ACCESS_EXPIRED)
    
    ;; Create access token
    (map-set access-tokens
      { token-id: token-id }
      {
        digital-loan-id: digital-loan-id,
        token-hash: token-hash,
        created-at: current-block,
        expires-at: (get expires-at loan-data),
        is-valid: true
      }
    )
    
    ;; Update loan access count
    (map-set digital-loans
      { digital-loan-id: digital-loan-id }
      (merge loan-data { 
        access-count: (+ (get access-count loan-data) u1),
        last-accessed: current-block
      })
    )
    
    (var-set next-access-token-id (+ token-id u1))
    (ok token-id)
  )
)

;; Return digital resource (early return)
(define-public (return-digital-resource (digital-loan-id uint))
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
    (loan-data (unwrap! (map-get? digital-loans { digital-loan-id: digital-loan-id }) ERR_NOT_FOUND))
    (resource-data (unwrap! (map-get? digital-resources { resource-id: (get resource-id loan-data) }) ERR_NOT_FOUND))
  )
    ;; Validate ownership and loan status
    (asserts! (is-eq (get borrower loan-data) caller) ERR_UNAUTHORIZED)
    (asserts! (get is-active loan-data) ERR_INVALID_OPERATION)
    
    ;; Deactivate loan
    (map-set digital-loans
      { digital-loan-id: digital-loan-id }
      (merge loan-data { is-active: false })
    )
    
    ;; Return license to available pool
    (map-set digital-resources
      { resource-id: (get resource-id loan-data) }
      (merge resource-data { available-licenses: (+ (get available-licenses resource-data) u1) })
    )
    
    ;; Invalidate all associated access tokens
    (unwrap! (revoke-loan-tokens digital-loan-id) ERR_INVALID_OPERATION)
    
    (ok true)
  )
)

;; Validate access token for resource access
(define-public (validate-access-token (token-id uint))
  (let (
    (current-block stacks-block-height)
    (token-data (unwrap! (map-get? access-tokens { token-id: token-id }) ERR_NOT_FOUND))
    (loan-data (unwrap! (map-get? digital-loans { digital-loan-id: (get digital-loan-id token-data) }) ERR_NOT_FOUND))
  )
    ;; Check token validity and expiration
    (asserts! (get is-valid token-data) ERR_ACCESS_EXPIRED)
    (asserts! (< current-block (get expires-at token-data)) ERR_ACCESS_EXPIRED)
    (asserts! (get is-active loan-data) ERR_ACCESS_EXPIRED)
    
    (ok true)
  )
)

;; Update member digital preferences
(define-public (update-digital-preferences 
  (preferred-formats (list 5 uint))
  (download-preference bool)
  (notification-enabled bool)
)
  (let (
    (caller tx-sender)
    (member-data (unwrap! (contract-call? .Libchain get-member caller) ERR_MEMBER_NOT_REGISTERED))
    (current-preferences (default-to 
      { preferred-formats: (list), download-preference: false, notification-enabled: true, data-usage-mb: u0, total-digital-borrows: u0 }
      (map-get? member-digital-preferences { member-id: caller })
    ))
  )
    (asserts! (get is-active member-data) ERR_MEMBER_NOT_REGISTERED)
    
    (map-set member-digital-preferences
      { member-id: caller }
      (merge current-preferences {
        preferred-formats: preferred-formats,
        download-preference: download-preference,
        notification-enabled: notification-enabled
      })
    )
    (ok true)
  )
)

;; Revoke access for expired loans (cleanup function)
(define-public (cleanup-expired-loans (digital-loan-id uint))
  (let (
    (current-block stacks-block-height)
    (loan-data (unwrap! (map-get? digital-loans { digital-loan-id: digital-loan-id }) ERR_NOT_FOUND))
    (resource-data (unwrap! (map-get? digital-resources { resource-id: (get resource-id loan-data) }) ERR_NOT_FOUND))
  )
    ;; Check if loan has expired
    (asserts! (and (get is-active loan-data) (>= current-block (get expires-at loan-data))) ERR_INVALID_OPERATION)
    
    ;; Automatically return expired digital resource
    (map-set digital-loans
      { digital-loan-id: digital-loan-id }
      (merge loan-data { is-active: false })
    )
    
    ;; Return license to available pool
    (map-set digital-resources
      { resource-id: (get resource-id loan-data) }
      (merge resource-data { available-licenses: (+ (get available-licenses resource-data) u1) })
    )
    
    ;; Revoke access tokens
    (unwrap! (revoke-loan-tokens digital-loan-id) ERR_INVALID_OPERATION)
    
    (ok true)
  )
)

;; Private function to revoke all tokens for a loan
(define-private (revoke-loan-tokens (digital-loan-id uint))
  (begin
    ;; This is a simplified implementation - in practice you'd iterate through tokens
    ;; For this demo, we're showing the concept
    (ok true)
  )
)

;; Private function to update resource analytics
(define-private (update-resource-analytics (resource-id uint))
  (let (
    (current-analytics (default-to 
      { total-borrows: u0, total-access-count: u0, average-session-duration: u0, popular-access-times: (list u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0 u0), last-updated: u0 }
      (map-get? resource-analytics { resource-id: resource-id })
    ))
    (current-block stacks-block-height)
  )
    (map-set resource-analytics
      { resource-id: resource-id }
      (merge current-analytics {
        total-borrows: (+ (get total-borrows current-analytics) u1),
        last-updated: current-block
      })
    )
    (ok true)
  )
)

;; Check license compliance for a resource
(define-public (check-license-compliance (resource-id uint))
  (let (
    (resource-data (unwrap! (map-get? digital-resources { resource-id: resource-id }) ERR_NOT_FOUND))
    (analytics-data (unwrap! (map-get? resource-analytics { resource-id: resource-id }) ERR_NOT_FOUND))
    (library-data (unwrap! (contract-call? .Libchain get-library (get library-owner resource-data)) ERR_LIBRARY_NOT_REGISTERED))
  )
    ;; Calculate compliance ratio
    (let (
      (usage-ratio (if (> (get total-licenses resource-data) u0)
        (/ (* (get total-borrows analytics-data) u100) (get total-licenses resource-data))
        u0
      ))
    )
      (ok {
        resource-id: resource-id,
        compliance-ratio: usage-ratio,
        total-borrows: (get total-borrows analytics-data),
        licensed-copies: (get total-licenses resource-data),
        needs-more-licenses: (> usage-ratio u80)
      })
    )
  )
)

;; Update digital network fee (owner only)
(define-public (update-digital-network-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set digital-network-fee new-fee)
    (ok true)
  )
)

;; Deactivate digital resource
(define-public (deactivate-digital-resource (resource-id uint))
  (let (
    (caller tx-sender)
    (resource-data (unwrap! (map-get? digital-resources { resource-id: resource-id }) ERR_NOT_FOUND))
  )
    (asserts! (is-eq caller (get library-owner resource-data)) ERR_UNAUTHORIZED)
    
    (map-set digital-resources
      { resource-id: resource-id }
      (merge resource-data { is-active: false })
    )
    (ok true)
  )
)

;; Read-only functions

(define-read-only (get-digital-resource (resource-id uint))
  (map-get? digital-resources { resource-id: resource-id })
)

(define-read-only (get-digital-loan (digital-loan-id uint))
  (map-get? digital-loans { digital-loan-id: digital-loan-id })
)

(define-read-only (get-access-token (token-id uint))
  (map-get? access-tokens { token-id: token-id })
)

(define-read-only (get-resource-analytics (resource-id uint))
  (map-get? resource-analytics { resource-id: resource-id })
)

(define-read-only (get-member-digital-preferences (member-id principal))
  (map-get? member-digital-preferences { member-id: member-id })
)

(define-read-only (is-digital-resource-available (resource-id uint))
  (match (map-get? digital-resources { resource-id: resource-id })
    resource-data (and (get is-active resource-data) (> (get available-licenses resource-data) u0))
    false
  )
)

(define-read-only (get-digital-network-stats)
  {
    total-digital-resources: (var-get total-digital-resources),
    total-digital-loans: (var-get total-digital-loans),
    digital-network-fee: (var-get digital-network-fee)
  }
)

(define-read-only (get-member-active-digital-loans (member-id principal))
  (let (
    (current-block stacks-block-height)
  )
    ;; This would typically require iteration through loans
    ;; For this implementation, we return a simple count structure
    {
      member-id: member-id,
      estimated-active-loans: u0,
      last-checked: current-block
    }
  )
)

(define-read-only (calculate-data-usage-cost (file-size-mb uint) (access-count uint))
  (let (
    (base-cost (var-get digital-network-fee))
    (size-multiplier (if (> file-size-mb u100) u2 u1))
    (access-multiplier (if (> access-count u10) u150 u100))
  )
    (/ (* (* base-cost size-multiplier) access-multiplier) u100)
  )
)

(define-read-only (get-resource-recommendations (member-id principal))
  (let (
    (preferences (map-get? member-digital-preferences { member-id: member-id }))
  )
    (match preferences
      prefs-data {
        member-id: member-id,
        recommended-types: (get preferred-formats prefs-data),
        total-digital-borrows: (get total-digital-borrows prefs-data)
      }
      {
        member-id: member-id,
        recommended-types: (list RESOURCE_TYPE_EBOOK RESOURCE_TYPE_PDF_DOCUMENT),
        total-digital-borrows: u0
      }
    )
  )
)
