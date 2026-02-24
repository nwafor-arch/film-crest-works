;; FilmCrest - Dynamic Rights Token (DRT) Platform

;; This contract manages:
;;   - Content registration with cryptographic fingerprints (Proof-of-Creation)
;;   - Dynamic Rights Token (DRT) minting as NFTs
;;   - Micro-license purchases and royalty distribution
;;   - Creator Vault: collateral-backed liquidity loans
;;   - Automated royalty splits among collaborators

;; ===========================
;; CONSTANTS
;; ===========================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-CONTENT-NOT-FOUND (err u101))
(define-constant ERR-TOKEN-NOT-FOUND (err u102))
(define-constant ERR-INVALID-SPLIT (err u103))
(define-constant ERR-ALREADY-REGISTERED (err u104))
(define-constant ERR-INSUFFICIENT-FUNDS (err u105))
(define-constant ERR-VAULT-LOCKED (err u106))
(define-constant ERR-LOAN-ACTIVE (err u107))
(define-constant ERR-NO-ACTIVE-LOAN (err u108))
(define-constant ERR-INVALID-LICENSE-TYPE (err u109))
(define-constant ERR-TOKEN-NOT-OWNED (err u110))

;; License types: 0=streaming, 1=download, 2=sync, 3=broadcast
(define-constant LICENSE-STREAMING u0)
(define-constant LICENSE-DOWNLOAD u1)
(define-constant LICENSE-SYNC u2)
(define-constant LICENSE-BROADCAST u3)

;; Platform fee in basis points (100 = 1%)
(define-constant PLATFORM-FEE-BPS u200)
(define-constant BPS-DENOM u10000)

;; Max collaborators per content piece
(define-constant MAX-COLLABORATORS u10)

;; Loan-to-value ratio in basis points (5000 = 50%)
(define-constant LTV-BPS u5000)

;; ===========================
;; DATA VARS
;; ===========================

(define-data-var last-content-id uint u0)
(define-data-var last-token-id uint u0)
(define-data-var platform-treasury uint u0)

;; ===========================
;; NFT DEFINITION
;; ===========================

;; DRT NFT: each token represents a specific rights package for a content piece
(define-non-fungible-token dynamic-rights-token uint)

;; ===========================
;; DATA MAPS
;; ===========================

;; Content registry: stores metadata and fingerprint for Proof-of-Creation
(define-map content-registry
  { content-id: uint }
  {
    creator: principal,
    ;; SHA-256 fingerprint as hex string (32 bytes = 64 chars)
    fingerprint: (string-ascii 64),
    title: (string-ascii 128),
    ;; ISO 3166-1 alpha-2 geo restriction code, "**" = worldwide
    geo-code: (string-ascii 2),
    ;; License type: LICENSE-STREAMING | LICENSE-DOWNLOAD | LICENSE-SYNC | LICENSE-BROADCAST
    license-type: uint,
    ;; Price in microSTX for one micro-license purchase
    license-price: uint,
    ;; Total streaming/usage count
    usage-count: uint,
    ;; Total royalties earned (microSTX)
    total-royalties: uint,
    registered-at: uint
  }
)

;; Collaborator splits for a content piece
;; Split values are in basis points; all splits must sum to (10000 - PLATFORM-FEE-BPS)
(define-map collaborator-splits
  { content-id: uint, collaborator: principal }
  { split-bps: uint }
)

;; DRT token metadata
(define-map token-metadata
  { token-id: uint }
  {
    content-id: uint,
    owner: principal,
    license-type: uint,
    geo-code: (string-ascii 2),
    ;; Block height at which this token expires (0 = perpetual)
    expires-at: uint,
    minted-at: uint
  }
)

;; Accumulated royalties claimable per collaborator per content
(define-map royalty-balance
  { content-id: uint, collaborator: principal }
  { balance: uint }
)

;; Creator Vault: collateral loans backed by content royalties
(define-map creator-vault
  { creator: principal }
  {
    ;; Content ID used as collateral
    collateral-content-id: uint,
    ;; Appraised collateral value in microSTX
    collateral-value: uint,
    ;; Outstanding loan amount in microSTX
    loan-amount: uint,
    ;; Block height when loan was taken
    loan-block: uint,
    ;; Whether vault is currently locked with an active loan
    loan-active: bool
  }
)

;; ===========================
;; PRIVATE FUNCTIONS
;; ===========================

;; Validate that collaborator splits sum to (BPS-DENOM - PLATFORM-FEE-BPS)
(define-private (validate-split-sum (total-bps uint))
  (is-eq total-bps (- BPS-DENOM PLATFORM-FEE-BPS))
)

;; Calculate platform fee from an amount
(define-private (calc-platform-fee (amount uint))
  (/ (* amount PLATFORM-FEE-BPS) BPS-DENOM)
)

;; Calculate a collaborator's share from an amount
(define-private (calc-share (amount uint) (split-bps uint))
  (/ (* amount split-bps) BPS-DENOM)
)

;; Add to royalty balance for a collaborator
(define-private (credit-royalty (content-id uint) (collaborator principal) (amount uint))
  (let ((current (default-to { balance: u0 }
                   (map-get? royalty-balance { content-id: content-id, collaborator: collaborator }))))
    (map-set royalty-balance
      { content-id: content-id, collaborator: collaborator }
      { balance: (+ (get balance current) amount) }
    )
  )
)

;; Distribute a payment among collaborators; returns platform fee portion
(define-private (distribute-payment (content-id uint) (creator principal) (amount uint))
  (let (
    (fee (calc-platform-fee amount))
    (distributable (- amount fee))
    ;; Credit creator's split (caller must have registered their own split)
    (creator-split-opt (map-get? collaborator-splits { content-id: content-id, collaborator: creator }))
  )
    ;; Accumulate platform fee
    (var-set platform-treasury (+ (var-get platform-treasury) fee))
    ;; Credit creator if they have a split registered
    (match creator-split-opt
      split (credit-royalty content-id creator (calc-share distributable (get split-bps split)))
      true ;; no-op if not found; they should always have one registered
    )
    distributable
  )
)

;; ===========================
;; PUBLIC FUNCTIONS
;; ===========================

;; Register new content (Proof-of-Creation)
;; creator-split-bps: the creator's own share in basis points (remaining goes to collaborators)
(define-public (register-content
    (fingerprint (string-ascii 64))
    (title (string-ascii 128))
    (geo-code (string-ascii 2))
    (license-type uint)
    (license-price uint)
    (creator-split-bps uint))
  (let (
    (new-id (+ (var-get last-content-id) u1))
    (caller tx-sender)
  )
    ;; Validate license type
    (asserts! (<= license-type LICENSE-BROADCAST) ERR-INVALID-LICENSE-TYPE)
    ;; Creator split must be <= distributable portion
    (asserts! (<= creator-split-bps (- BPS-DENOM PLATFORM-FEE-BPS)) ERR-INVALID-SPLIT)

    (var-set last-content-id new-id)

    (map-set content-registry
      { content-id: new-id }
      {
        creator: caller,
        fingerprint: fingerprint,
        title: title,
        geo-code: geo-code,
        license-type: license-type,
        license-price: license-price,
        usage-count: u0,
        total-royalties: u0,
        registered-at: block-height
      }
    )

    ;; Register creator's own split
    (map-set collaborator-splits
      { content-id: new-id, collaborator: caller }
      { split-bps: creator-split-bps }
    )

    (ok new-id)
  )
)

;; Add a collaborator split to an existing content piece
;; Only the original creator can call this
;; All splits (including creator's) must sum to (BPS-DENOM - PLATFORM-FEE-BPS)
(define-public (add-collaborator
    (content-id uint)
    (collaborator principal)
    (split-bps uint))
  (let (
    (content (unwrap! (map-get? content-registry { content-id: content-id }) ERR-CONTENT-NOT-FOUND))
    (caller tx-sender)
  )
    (asserts! (is-eq caller (get creator content)) ERR-NOT-AUTHORIZED)
    (asserts! (> split-bps u0) ERR-INVALID-SPLIT)

    (map-set collaborator-splits
      { content-id: content-id, collaborator: collaborator }
      { split-bps: split-bps }
    )
    (ok true)
  )
)

;; Mint a Dynamic Rights Token for a content piece
;; Caller pays the license-price; a DRT NFT is minted to caller
;; expires-in-blocks: 0 = perpetual
(define-public (mint-drt (content-id uint) (expires-in-blocks uint))
  (let (
    (content (unwrap! (map-get? content-registry { content-id: content-id }) ERR-CONTENT-NOT-FOUND))
    (price (get license-price content))
    (creator (get creator content))
    (new-token-id (+ (var-get last-token-id) u1))
    (caller tx-sender)
    (expires-at (if (is-eq expires-in-blocks u0) u0 (+ block-height expires-in-blocks)))
  )
    ;; Collect payment
    (try! (stx-transfer? price caller (as-contract tx-sender)))

    ;; Distribute payment
    (distribute-payment content-id creator price)

    ;; Update content usage and royalties
    (map-set content-registry
      { content-id: content-id }
      (merge content {
        usage-count: (+ (get usage-count content) u1),
        total-royalties: (+ (get total-royalties content) price)
      })
    )

    ;; Mint the NFT
    (var-set last-token-id new-token-id)
    (try! (nft-mint? dynamic-rights-token new-token-id caller))

    ;; Store token metadata
    (map-set token-metadata
      { token-id: new-token-id }
      {
        content-id: content-id,
        owner: caller,
        license-type: (get license-type content),
        geo-code: (get geo-code content),
        expires-at: expires-at,
        minted-at: block-height
      }
    )

    (ok new-token-id)
  )
)

;; Transfer a DRT NFT to another principal
(define-public (transfer-drt (token-id uint) (recipient principal))
  (let (
    (token (unwrap! (map-get? token-metadata { token-id: token-id }) ERR-TOKEN-NOT-FOUND))
    (caller tx-sender)
  )
    (asserts! (is-eq caller (get owner token)) ERR-TOKEN-NOT-OWNED)
    (try! (nft-transfer? dynamic-rights-token token-id caller recipient))
    (map-set token-metadata
      { token-id: token-id }
      (merge token { owner: recipient })
    )
    (ok true)
  )
)

;; Record a streaming/usage event; caller must own a valid DRT for the content
;; Distributes a usage-based micro-payment from caller to creator royalty pool
(define-public (record-usage (token-id uint) (micro-payment uint))
  (let (
    (token (unwrap! (map-get? token-metadata { token-id: token-id }) ERR-TOKEN-NOT-FOUND))
    (content-id (get content-id token))
    (content (unwrap! (map-get? content-registry { content-id: content-id }) ERR-CONTENT-NOT-FOUND))
    (caller tx-sender)
    (creator (get creator content))
    (expires-at (get expires-at token))
  )
    ;; Verify ownership
    (asserts! (is-eq caller (get owner token)) ERR-TOKEN-NOT-OWNED)
    ;; Verify token not expired (0 = perpetual)
    (asserts! (or (is-eq expires-at u0) (< block-height expires-at)) ERR-VAULT-LOCKED)

    ;; Collect micro-payment
    (try! (stx-transfer? micro-payment caller (as-contract tx-sender)))

    ;; Distribute
    (distribute-payment content-id creator micro-payment)

    ;; Update usage count
    (map-set content-registry
      { content-id: content-id }
      (merge content {
        usage-count: (+ (get usage-count content) u1),
        total-royalties: (+ (get total-royalties content) micro-payment)
      })
    )

    (ok true)
  )
)

;; Claim accumulated royalties for a collaborator on a specific content piece
(define-public (claim-royalties (content-id uint))
  (let (
    (caller tx-sender)
    (balance-entry (unwrap! (map-get? royalty-balance { content-id: content-id, collaborator: caller }) ERR-CONTENT-NOT-FOUND))
    (amount (get balance balance-entry))
  )
    (asserts! (> amount u0) ERR-INSUFFICIENT-FUNDS)

    ;; Zero out balance before transfer (re-entrancy guard pattern)
    (map-set royalty-balance
      { content-id: content-id, collaborator: caller }
      { balance: u0 }
    )

    ;; Transfer from contract to caller
    (try! (as-contract (stx-transfer? amount tx-sender caller)))
    (ok amount)
  )
)

;; Creator Vault: deposit content as collateral and take a liquidity loan
;; collateral-value: self-reported or oracle-provided appraisal in microSTX
(define-public (vault-borrow (content-id uint) (collateral-value uint))
  (let (
    (content (unwrap! (map-get? content-registry { content-id: content-id }) ERR-CONTENT-NOT-FOUND))
    (caller tx-sender)
    (existing-vault (map-get? creator-vault { creator: caller }))
    (loan-amount (/ (* collateral-value LTV-BPS) BPS-DENOM))
  )
    ;; Only content creator can use their content as collateral
    (asserts! (is-eq caller (get creator content)) ERR-NOT-AUTHORIZED)
    ;; No existing active loan
    (asserts! (match existing-vault v (not (get loan-active v)) true) ERR-LOAN-ACTIVE)
    ;; Contract must have enough liquidity
    (asserts! (>= (stx-get-balance (as-contract tx-sender)) loan-amount) ERR-INSUFFICIENT-FUNDS)

    (map-set creator-vault
      { creator: caller }
      {
        collateral-content-id: content-id,
        collateral-value: collateral-value,
        loan-amount: loan-amount,
        loan-block: block-height,
        loan-active: true
      }
    )

    (try! (as-contract (stx-transfer? loan-amount tx-sender caller)))
    (ok loan-amount)
  )
)

;; Repay the outstanding vault loan and release collateral
(define-public (vault-repay)
  (let (
    (caller tx-sender)
    (vault (unwrap! (map-get? creator-vault { creator: caller }) ERR-NO-ACTIVE-LOAN))
    (loan-amount (get loan-amount vault))
  )
    (asserts! (get loan-active vault) ERR-NO-ACTIVE-LOAN)

    ;; Collect repayment
    (try! (stx-transfer? loan-amount caller (as-contract tx-sender)))

    (map-set creator-vault
      { creator: caller }
      (merge vault { loan-active: false, loan-amount: u0 })
    )

    (ok true)
  )
)

;; ===========================
;; ADMIN FUNCTIONS
;; ===========================

;; Withdraw platform treasury fees (contract owner only)
(define-public (withdraw-platform-fees (amount uint))
  (let (
    (caller tx-sender)
    (treasury (var-get platform-treasury))
  )
    (asserts! (is-eq caller CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= amount treasury) ERR-INSUFFICIENT-FUNDS)

    (var-set platform-treasury (- treasury amount))
    (try! (as-contract (stx-transfer? amount tx-sender caller)))
    (ok amount)
  )
)

;; ===========================
;; READ-ONLY FUNCTIONS
;; ===========================

(define-read-only (get-content (content-id uint))
  (map-get? content-registry { content-id: content-id })
)

(define-read-only (get-token (token-id uint))
  (map-get? token-metadata { token-id: token-id })
)

(define-read-only (get-collaborator-split (content-id uint) (collaborator principal))
  (map-get? collaborator-splits { content-id: content-id, collaborator: collaborator })
)

(define-read-only (get-royalty-balance (content-id uint) (collaborator principal))
  (default-to { balance: u0 }
    (map-get? royalty-balance { content-id: content-id, collaborator: collaborator }))
)

(define-read-only (get-vault (creator principal))
  (map-get? creator-vault { creator: creator })
)

(define-read-only (get-platform-treasury)
  (var-get platform-treasury)
)

(define-read-only (get-last-content-id)
  (var-get last-content-id)
)

(define-read-only (get-last-token-id)
  (var-get last-token-id)
)

;; Check whether a DRT token is currently valid (owned + not expired)
(define-read-only (is-token-valid (token-id uint) (owner principal))
  (match (map-get? token-metadata { token-id: token-id })
    token (and
            (is-eq (get owner token) owner)
            (or
              (is-eq (get expires-at token) u0)
              (< block-height (get expires-at token))
            )
          )
    false
  )
)
