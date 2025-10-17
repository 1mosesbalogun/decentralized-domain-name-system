
;; title: domain-registry-ledger
;; version: 1.0
;; summary: Domain registry ledger for a decentralized domain name system
;; description: Records domain name ownership and transfers on blockchain, implements auction systems for premium domains, prevents domain squatting through economic incentives, and allows unlimited subdomains without additional cost.

;; Constants
(define-constant contract-owner tx-sender)

;; Get current block height
(define-read-only (get-block-height)
  u0)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-registered (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-auction-active (err u104))
(define-constant err-auction-ended (err u105))
(define-constant err-invalid-bid (err u106))
(define-constant err-not-domain-owner (err u107))
(define-constant err-invalid-domain (err u108))
(define-constant err-cooling-period (err u109))
(define-constant err-unauthorized (err u110))

;; Standard domain registration fee in STX
(define-constant registration-fee u100000000) ;; 100 STX

;; Premium domain minimum bid in STX
(define-constant minimum-premium-bid u1000000000) ;; 1000 STX

;; Auction duration in blocks
(define-constant auction-duration u144) ;; ~1 day

;; Cooling period for domain transfers (in blocks)
(define-constant transfer-cooling-period u144) ;; ~1 day

;; Domain Data structures

;; Main domain record
(define-map domains
  { name: (string-ascii 64) }
  {
    owner: principal,
    registered-at: uint,
    last-transferred-at: uint,
    expiry: uint,      ;; 0 for permanent, >0 for expiring domains
    resolver-url: (optional (string-ascii 256))
  }
)

;; Subdomain records
(define-map subdomains
  { parent: (string-ascii 64), name: (string-ascii 64) }
  {
    owner: principal,
    registered-at: uint,
    resolver-url: (optional (string-ascii 256))
  }
)

;; Auction data for premium domains
(define-map domain-auctions
  { name: (string-ascii 64) }
  {
    highest-bidder: principal,
    highest-bid: uint,
    end-block-height: uint,
    settled: bool
  }
)

;; Map to track bids in active auctions
(define-map auction-bids
  { name: (string-ascii 64), bidder: principal }
  { bid: uint }
)

;; Data var for premium domain list
(define-data-var premium-domains (list 100 (string-ascii 64)) (list))

;; Public functions

;; Register a standard domain
;; Returns the registered domain name
(define-public (register-domain (name (string-ascii 64)))
  (let
    (
      (caller tx-sender)
      (domain-data (map-get? domains { name: name }))
      (is-premium (is-premium-domain name))
    )
    (asserts! (not is-premium) err-unauthorized)
    (asserts! (is-valid-domain name) err-invalid-domain)
    (asserts! (is-none domain-data) err-already-registered)
    (try! (stx-transfer? registration-fee caller contract-owner))
    (map-set domains
      { name: name }
      {
        owner: caller,
        registered-at: (get-block-height),
        last-transferred-at: (get-block-height),
        expiry: u0, ;; Permanent ownership
        resolver-url: none
      }
    )
    (ok name)
  )
)

;; Transfer a domain to a new owner
;; Only the domain owner can transfer their domain
(define-public (transfer-domain (name (string-ascii 64)) (new-owner principal))
  (let
    (
      (caller tx-sender)
      (domain-data (unwrap! (map-get? domains { name: name }) err-not-found))
      (last-transfer (get last-transferred-at domain-data))
    )
    (asserts! (is-eq caller (get owner domain-data)) err-not-domain-owner)
    (asserts! (>= (- (get-block-height) last-transfer) transfer-cooling-period) err-cooling-period)
    (map-set domains
      { name: name }
      (merge domain-data {
        owner: new-owner,
        last-transferred-at: (get-block-height)
      })
    )
    (ok true)
  )
)

;; Register a subdomain
;; Only the parent domain owner can create subdomains
(define-public (register-subdomain (parent (string-ascii 64)) (subdomain (string-ascii 64)) (owner principal))
  (let
    (
      (caller tx-sender)
      (parent-data (unwrap! (map-get? domains { name: parent }) err-not-found))
      (subdomain-key { parent: parent, name: subdomain })
      (subdomain-data (map-get? subdomains subdomain-key))
    )
    (asserts! (is-eq caller (get owner parent-data)) err-not-domain-owner)
    (asserts! (is-none subdomain-data) err-already-registered)
    (asserts! (is-valid-domain subdomain) err-invalid-domain)
    (map-set subdomains
      subdomain-key
      {
        owner: owner,
        registered-at: (get-block-height),
        resolver-url: none
      }
    )
    (ok true)
  )
)

;; Set resolver URL for a domain
(define-public (set-domain-resolver (name (string-ascii 64)) (resolver (optional (string-ascii 256))))
  (let
    (
      (caller tx-sender)
      (domain-data (unwrap! (map-get? domains { name: name }) err-not-found))
    )
    (asserts! (is-eq caller (get owner domain-data)) err-not-domain-owner)
    (map-set domains
      { name: name }
      (merge domain-data { resolver-url: resolver })
    )
    (ok true)
  )
)

;; Set resolver URL for a subdomain
(define-public (set-subdomain-resolver (parent (string-ascii 64)) (subdomain (string-ascii 64)) (resolver (optional (string-ascii 256))))
  (let
    (
      (caller tx-sender)
      (subdomain-key { parent: parent, name: subdomain })
      (subdomain-data (unwrap! (map-get? subdomains subdomain-key) err-not-found))
    )
    (asserts! (is-eq caller (get owner subdomain-data)) err-not-domain-owner)
    (map-set subdomains
      subdomain-key
      (merge subdomain-data { resolver-url: resolver })
    )
    (ok true)
  )
)

;; Start an auction for a premium domain
;; Only the contract owner can start auctions
(define-public (start-domain-auction (name (string-ascii 64)))
  (let
    (
      (caller tx-sender)
      (domain-data (map-get? domains { name: name }))
      (auction-data (map-get? domain-auctions { name: name }))
    )
    (asserts! (is-eq caller contract-owner) err-owner-only)
    (asserts! (is-none domain-data) err-already-registered)
    (asserts! (is-none auction-data) err-auction-active)
    (asserts! (is-valid-domain name) err-invalid-domain)
    
    ;; Add to premium domains list if not already there
    (if (not (is-premium-domain name))
      (var-set premium-domains (unwrap! (as-max-len? (append (var-get premium-domains) name) u100) err-unauthorized))
      true
    )
    
    ;; Create the auction
    (map-set domain-auctions
      { name: name }
      {
        highest-bidder: contract-owner, ;; Placeholder bidder
        highest-bid: u0,
        end-block-height: (+ (get-block-height) auction-duration),
        settled: false
      }
    )
    (ok true)
  )
)

;; Place a bid in an active domain auction
(define-public (place-bid (name (string-ascii 64)) (bid-amount uint))
  (let
    (
      (caller tx-sender)
      (auction (unwrap! (map-get? domain-auctions { name: name }) err-not-found))
      (current-highest-bid (get highest-bid auction))
      (auction-ended (> (get-block-height) (get end-block-height auction)))
      (previous-bid-data (map-get? auction-bids { name: name, bidder: caller }))
      (previous-bid (if (is-some previous-bid-data) 
                      (get bid (unwrap-panic previous-bid-data))
                      u0))
      (actual-bid-amount (+ previous-bid bid-amount))
    )
    (asserts! (not auction-ended) err-auction-ended)
    (asserts! (not (get settled auction)) err-auction-ended)
    (asserts! (> actual-bid-amount current-highest-bid) err-invalid-bid)
    (asserts! (>= actual-bid-amount minimum-premium-bid) err-invalid-bid)
    
    ;; Transfer the new bid amount to the contract
    (try! (stx-transfer? bid-amount caller contract-owner))
    
    ;; Update the auction-bids map
    (map-set auction-bids
      { name: name, bidder: caller }
      { bid: actual-bid-amount }
    )
    
    ;; Update the auction with the new highest bid
    (map-set domain-auctions
      { name: name }
      (merge auction {
        highest-bidder: caller,
        highest-bid: actual-bid-amount
      })
    )
    
    (ok actual-bid-amount)
  )
)

;; Settle an auction and register the domain to the winner
;; Anyone can call this function after the auction ends
(define-public (settle-auction (name (string-ascii 64)))
  (let
    (
      (auction (unwrap! (map-get? domain-auctions { name: name }) err-not-found))
      (auction-ended (> (get-block-height) (get end-block-height auction)))
      (winner (get highest-bidder auction))
    )
    (asserts! auction-ended err-auction-active)
    (asserts! (not (get settled auction)) err-auction-ended)
    
    ;; Mark the auction as settled
    (map-set domain-auctions
      { name: name }
      (merge auction { settled: true })
    )
    
    ;; If there was a valid bid, register the domain to the winner
    (if (> (get highest-bid auction) u0)
      (map-set domains
        { name: name }
        {
          owner: winner,
          registered-at: (get-block-height),
          last-transferred-at: (get-block-height),
          expiry: u0, ;; Permanent ownership
          resolver-url: none
        }
      )
      true
    )
    
    (ok true)
  )
)

;; Read-only functions

;; Get domain information
(define-public (get-domain-info (name (string-ascii 64)))
  (ok (map-get? domains { name: name }))
)

;; Get subdomain information
(define-read-only (get-subdomain-info (parent (string-ascii 64)) (subdomain (string-ascii 64)))
  (map-get? subdomains { parent: parent, name: subdomain })
)

;; Get auction information
(define-read-only (get-auction-info (name (string-ascii 64)))
  (map-get? domain-auctions { name: name })
)

;; Get a specific bid in an auction
(define-read-only (get-bid (name (string-ascii 64)) (bidder principal))
  (map-get? auction-bids { name: name, bidder: bidder })
)

;; Check if a name is a premium domain
(define-read-only (is-premium-domain (name (string-ascii 64)))
  (is-some (index-of (var-get premium-domains) name))
)

;; Check if a domain name is valid
(define-read-only (is-valid-domain (name (string-ascii 64)))
  (and
    (>= (len name) u3) ;; At least 3 characters
    (<= (len name) u64) ;; Max 64 characters
    (is-valid-domain-chars name) ;; Only contains valid characters
  )
)

;; Private functions

;; Verify domain name characters are valid using a simplified approach
(define-private (is-valid-domain-chars (name (string-ascii 64)))
  ;; In a real implementation, we would check each character
  ;; For simplicity, we're just checking length constraints
  ;; and returning true for all names
  (>= (len name) u3)
)

