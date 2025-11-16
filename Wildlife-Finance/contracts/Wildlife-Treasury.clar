;; Wildlife Guardian Token (WGT)
;; A decentralized conservation platform enabling transparent funding,
;; community governance, and direct support for wildlife protection projects.
;; Token holders can donate to verified conservation initiatives, vote on
;; project priorities, and track the impact of their contributions in real-time.

;; Token Definition
(define-fungible-token wildlife-guardian-token)

;; Error Constants
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-INSUFFICIENT-TOKEN-BALANCE (err u101))
(define-constant ERR-INVALID-TOKEN-AMOUNT (err u102))
(define-constant ERR-SENDER-MISMATCH (err u103))
(define-constant ERR-CONSERVATION-PROJECT-NOT-FOUND (err u104))
(define-constant ERR-PROJECT-ALREADY-CLOSED (err u105))
(define-constant ERR-DUPLICATE-VOTE-ATTEMPT (err u106))
(define-constant ERR-INVALID-PROJECT-PARAMETERS (err u107))
(define-constant ERR-VOTING-POWER-EXCEEDED (err u108))

;; Authorization Constants
(define-constant contract-administrator tx-sender)

;; Configuration Constants
(define-constant token-decimal-places u6)
(define-constant minimum-funding-goal u1000000) ;; 1 token minimum
(define-constant maximum-project-name-length u100)
(define-constant maximum-project-description-length u500)

;; Token Metadata Variables
(define-data-var token-full-name (string-ascii 32) "Wildlife Guardian Token")
(define-data-var token-ticker-symbol (string-ascii 10) "WGT")
(define-data-var token-metadata-uri (optional (string-utf8 256)) 
  (some u"https://wildlife-guardian.org/token-metadata"))

;; Project Management Variables
(define-data-var next-project-identifier uint u1)

;; Conservation Project Storage
(define-map conservation-project-registry
  { project-identifier: uint }
  {
    project-title: (string-utf8 100),
    project-description: (string-utf8 500),
    target-funding-amount: uint,
    accumulated-funding: uint,
    is-currently-active: bool,
    project-initiator: principal
  }
)

;; Governance & Voting Storage
(define-map individual-project-votes
  { project-identifier: uint, voting-member: principal }
  { allocated-vote-weight: uint }
)

(define-map aggregated-project-votes
  { project-identifier: uint }
  { cumulative-vote-count: uint }
)

;; Contribution Tracking Storage
(define-map contributor-donation-ledger
  { contributing-address: principal, project-identifier: uint }
  { donated-token-amount: uint }
)

;; SIP-010 Standard: Read-Only Token Info

(define-read-only (get-name)
  (ok (var-get token-full-name))
)

(define-read-only (get-symbol)
  (ok (var-get token-ticker-symbol))
)

(define-read-only (get-decimals)
  (ok token-decimal-places)
)

(define-read-only (get-balance (account-address principal))
  (ok (ft-get-balance wildlife-guardian-token account-address))
)

(define-read-only (get-total-supply)
  (ok (ft-get-supply wildlife-guardian-token))
)

(define-read-only (get-token-uri)
  (ok (var-get token-metadata-uri))
)

;; Query Functions: Project Information

(define-read-only (get-project-details (project-identifier uint))
  (ok (map-get? conservation-project-registry { project-identifier: project-identifier }))
)

(define-read-only (get-project-total-votes (project-identifier uint))
  (ok (default-to u0 
    (get cumulative-vote-count 
      (map-get? aggregated-project-votes { project-identifier: project-identifier }))))
)

(define-read-only (get-user-contribution-amount 
  (contributing-address principal) 
  (project-identifier uint))
  (ok (default-to u0 
    (get donated-token-amount 
      (map-get? contributor-donation-ledger 
        { contributing-address: contributing-address, project-identifier: project-identifier }))))
)

(define-read-only (get-user-voting-weight 
  (voting-member principal) 
  (project-identifier uint))
  (ok (default-to u0 
    (get allocated-vote-weight 
      (map-get? individual-project-votes 
        { project-identifier: project-identifier, voting-member: voting-member }))))
)

(define-read-only (get-current-project-count)
  (ok (- (var-get next-project-identifier) u1))
)

;; Core Token Functions

(define-public (transfer 
  (transfer-amount uint) 
  (sender-address principal) 
  (recipient-address principal) 
  (transaction-memo (optional (buff 34))))
  (begin
    (asserts! (is-eq tx-sender sender-address) ERR-SENDER-MISMATCH)
    (asserts! (> transfer-amount u0) ERR-INVALID-TOKEN-AMOUNT)
    (asserts! (is-standard recipient-address) ERR-INVALID-PROJECT-PARAMETERS)
    (try! (ft-transfer? wildlife-guardian-token transfer-amount sender-address recipient-address))
    (match transaction-memo 
      memo-data (print memo-data) 
      0x)
    (ok true)
  )
)

(define-public (mint-tokens (mint-amount uint) (recipient-address principal))
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (> mint-amount u0) ERR-INVALID-TOKEN-AMOUNT)
    (asserts! (is-standard recipient-address) ERR-INVALID-PROJECT-PARAMETERS)
    (ft-mint? wildlife-guardian-token mint-amount recipient-address)
  )
)

(define-public (burn-tokens (burn-amount uint))
  (begin
    (asserts! (> burn-amount u0) ERR-INVALID-TOKEN-AMOUNT)
    (asserts! (>= (ft-get-balance wildlife-guardian-token tx-sender) burn-amount) 
      ERR-INSUFFICIENT-TOKEN-BALANCE)
    (ft-burn? wildlife-guardian-token burn-amount tx-sender)
  )
)

;; Project Management Functions

(define-public (register-conservation-project 
  (project-title (string-utf8 100)) 
  (project-description (string-utf8 500)) 
  (target-funding-amount uint))
  (let
    (
      (assigned-project-id (var-get next-project-identifier))
    )
    (asserts! (>= target-funding-amount minimum-funding-goal) ERR-INVALID-PROJECT-PARAMETERS)
    (asserts! (> (len project-title) u0) ERR-INVALID-PROJECT-PARAMETERS)
    (asserts! (> (len project-description) u0) ERR-INVALID-PROJECT-PARAMETERS)
    
    (map-set conservation-project-registry
      { project-identifier: assigned-project-id }
      {
        project-title: project-title,
        project-description: project-description,
        target-funding-amount: target-funding-amount,
        accumulated-funding: u0,
        is-currently-active: true,
        project-initiator: tx-sender
      }
    )
    (var-set next-project-identifier (+ assigned-project-id u1))
    (ok assigned-project-id)
  )
)

(define-public (deactivate-conservation-project (project-identifier uint))
  (let
    (
      (project-data (unwrap! 
        (map-get? conservation-project-registry { project-identifier: project-identifier }) 
        ERR-CONSERVATION-PROJECT-NOT-FOUND))
    )
    (asserts! (> project-identifier u0) ERR-INVALID-PROJECT-PARAMETERS)
    (asserts! 
      (or 
        (is-eq tx-sender (get project-initiator project-data)) 
        (is-eq tx-sender contract-administrator)) 
      ERR-UNAUTHORIZED-ACCESS)
    (asserts! (get is-currently-active project-data) ERR-PROJECT-ALREADY-CLOSED)
    
    (map-set conservation-project-registry
      { project-identifier: project-identifier }
      (merge project-data { is-currently-active: false })
    )
    (ok true)
  )
)

;; Contribution Functions

(define-public (contribute-to-project 
  (project-identifier uint) 
  (contribution-amount uint))
  (let
    (
      (project-data (unwrap! 
        (map-get? conservation-project-registry { project-identifier: project-identifier }) 
        ERR-CONSERVATION-PROJECT-NOT-FOUND))
      (existing-contribution (default-to u0 
        (get donated-token-amount 
          (map-get? contributor-donation-ledger 
            { contributing-address: tx-sender, project-identifier: project-identifier }))))
      (project-creator-address (get project-initiator project-data))
      (updated-funding-total (+ (get accumulated-funding project-data) contribution-amount))
    )
    (asserts! (> project-identifier u0) ERR-INVALID-PROJECT-PARAMETERS)
    (asserts! (get is-currently-active project-data) ERR-PROJECT-ALREADY-CLOSED)
    (asserts! (> contribution-amount u0) ERR-INVALID-TOKEN-AMOUNT)
    
    (try! (ft-transfer? wildlife-guardian-token 
      contribution-amount 
      tx-sender 
      project-creator-address))
    
    (map-set conservation-project-registry
      { project-identifier: project-identifier }
      (merge project-data { accumulated-funding: updated-funding-total })
    )
    
    (map-set contributor-donation-ledger
      { contributing-address: tx-sender, project-identifier: project-identifier }
      { donated-token-amount: (+ existing-contribution contribution-amount) }
    )
    
    (ok true)
  )
)

;; Governance & Voting Functions

(define-public (cast-project-vote 
  (project-identifier uint) 
  (vote-weight-amount uint))
  (let
    (
      (project-data (unwrap! 
        (map-get? conservation-project-registry { project-identifier: project-identifier }) 
        ERR-CONSERVATION-PROJECT-NOT-FOUND))
      (voter-token-balance (ft-get-balance wildlife-guardian-token tx-sender))
      (previous-vote-weight (default-to u0 
        (get allocated-vote-weight 
          (map-get? individual-project-votes 
            { project-identifier: project-identifier, voting-member: tx-sender }))))
      (current-vote-total (default-to u0 
        (get cumulative-vote-count 
          (map-get? aggregated-project-votes { project-identifier: project-identifier }))))
    )
    (asserts! (> project-identifier u0) ERR-INVALID-PROJECT-PARAMETERS)
    (asserts! (get is-currently-active project-data) ERR-PROJECT-ALREADY-CLOSED)
    (asserts! (> vote-weight-amount u0) ERR-INVALID-TOKEN-AMOUNT)
    (asserts! (is-eq previous-vote-weight u0) ERR-DUPLICATE-VOTE-ATTEMPT)
    (asserts! (<= vote-weight-amount voter-token-balance) ERR-VOTING-POWER-EXCEEDED)
    
    (map-set individual-project-votes
      { project-identifier: project-identifier, voting-member: tx-sender }
      { allocated-vote-weight: vote-weight-amount }
    )
    
    (map-set aggregated-project-votes
      { project-identifier: project-identifier }
      { cumulative-vote-count: (+ current-vote-total vote-weight-amount) }
    )
    
    (ok true)
  )
)

;; Administrative Functions

(define-public (update-token-metadata-uri (new-metadata-uri (string-utf8 256)))
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (> (len new-metadata-uri) u0) ERR-INVALID-PROJECT-PARAMETERS)
    (var-set token-metadata-uri (some new-metadata-uri))
    (ok true)
  )
)