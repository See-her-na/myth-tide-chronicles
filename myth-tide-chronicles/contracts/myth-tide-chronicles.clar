;; MythTide Chronicles - Character NFT Smart Contract
;; A simplified implementation of the core Character DNA and governance system

;; Define the NFT
(define-non-fungible-token mythtide-character uint)

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-token-exists (err u102))
(define-constant err-token-not-found (err u103))
(define-constant err-insufficient-balance (err u104))

;; Data Variables
(define-data-var last-token-id uint u0)
(define-data-var evolution-cost uint u100)

;; Character DNA structure
(define-map character-data
  uint
  {
    owner: principal,
    dna: (string-ascii 64),
    level: uint,
    experience: uint,
    evolution-stage: uint,
    cross-game-count: uint,
    governance-participation: uint,
    created-at: uint
  }
)

;; Character metadata
(define-map character-metadata
  uint
  {
    name: (string-ascii 50),
    traits: (string-ascii 200)
  }
)

;; Governance tracking
(define-map governance-votes
  { voter: principal, proposal-id: uint }
  { vote: bool, voted-at: uint }
)

(define-map proposal-data
  uint
  {
    proposer: principal,
    votes-for: uint,
    votes-against: uint,
    active: bool
  }
)

(define-data-var proposal-count uint u0)

;; Character passport for cross-game interoperability
(define-map character-passport
  uint
  {
    games-played: (list 10 (string-ascii 30)),
    abilities-unlocked: uint,
    reputation: uint
  }
)

;; Read-only functions

(define-read-only (get-last-token-id)
  (ok (var-get last-token-id))
)

(define-read-only (get-character-data (token-id uint))
  (ok (map-get? character-data token-id))
)

(define-read-only (get-character-metadata (token-id uint))
  (ok (map-get? character-metadata token-id))
)

(define-read-only (get-character-passport (token-id uint))
  (ok (map-get? character-passport token-id))
)

(define-read-only (get-owner (token-id uint))
  (ok (nft-get-owner? mythtide-character token-id))
)

(define-read-only (get-evolution-cost)
  (ok (var-get evolution-cost))
)

(define-read-only (get-proposal-data (proposal-id uint))
  (ok (map-get? proposal-data proposal-id))
)

;; Private functions

(define-private (is-token-owner (token-id uint) (user principal))
  (is-eq user (unwrap! (nft-get-owner? mythtide-character token-id) false))
)

;; Public functions

;; Mint new character
(define-public (mint-character (name (string-ascii 50)) (dna (string-ascii 64)))
  (let
    (
      (token-id (+ (var-get last-token-id) u1))
    )
    (try! (nft-mint? mythtide-character token-id tx-sender))
    
    (map-set character-data token-id
      {
        owner: tx-sender,
        dna: dna,
        level: u1,
        experience: u0,
        evolution-stage: u1,
        cross-game-count: u0,
        governance-participation: u0,
        created-at: block-height
      }
    )
    
    (map-set character-metadata token-id
      {
        name: name,
        traits: ""
      }
    )
    
    (map-set character-passport token-id
      {
        games-played: (list),
        abilities-unlocked: u0,
        reputation: u100
      }
    )
    
    (var-set last-token-id token-id)
    (ok token-id)
  )
)

;; Transfer character
(define-public (transfer (token-id uint) (sender principal) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender sender) err-not-token-owner)
    (asserts! (is-token-owner token-id sender) err-not-token-owner)
    
    (match (nft-transfer? mythtide-character token-id sender recipient)
      success
        (let
          (
            (char-data (unwrap! (map-get? character-data token-id) err-token-not-found))
          )
          (map-set character-data token-id
            (merge char-data { owner: recipient })
          )
          (ok success)
        )
      error (err error)
    )
  )
)

;; Add experience to character
(define-public (add-experience (token-id uint) (xp-amount uint))
  (let
    (
      (char-data (unwrap! (map-get? character-data token-id) err-token-not-found))
      (new-xp (+ (get experience char-data) xp-amount))
      (new-level (/ new-xp u100))
    )
    (asserts! (is-token-owner token-id tx-sender) err-not-token-owner)
    
    (map-set character-data token-id
      (merge char-data 
        { 
          experience: new-xp,
          level: (if (> new-level (get level char-data)) 
                   new-level 
                   (get level char-data))
        }
      )
    )
    (ok true)
  )
)

;; Evolve character (mutate DNA)
(define-public (evolve-character (token-id uint) (new-dna (string-ascii 64)))
  (let
    (
      (char-data (unwrap! (map-get? character-data token-id) err-token-not-found))
    )
    (asserts! (is-token-owner token-id tx-sender) err-not-token-owner)
    (asserts! (>= (get level char-data) u10) (err u105))
    
    (map-set character-data token-id
      (merge char-data 
        { 
          dna: new-dna,
          evolution-stage: (+ (get evolution-stage char-data) u1)
        }
      )
    )
    (ok true)
  )
)

;; Update character metadata
(define-public (update-metadata (token-id uint) (traits (string-ascii 200)))
  (let
    (
      (metadata (unwrap! (map-get? character-metadata token-id) err-token-not-found))
    )
    (asserts! (is-token-owner token-id tx-sender) err-not-token-owner)
    
    (map-set character-metadata token-id
      (merge metadata { traits: traits })
    )
    (ok true)
  )
)

;; Record cross-game activity
(define-public (record-cross-game (token-id uint) (game-name (string-ascii 30)))
  (let
    (
      (char-data (unwrap! (map-get? character-data token-id) err-token-not-found))
      (passport (unwrap! (map-get? character-passport token-id) err-token-not-found))
      (current-games (get games-played passport))
      (new-games-list (append current-games game-name))
      (updated-games (default-to current-games (as-max-len? new-games-list u10)))
    )
    (asserts! (is-token-owner token-id tx-sender) err-not-token-owner)
    
    (map-set character-data token-id
      (merge char-data 
        { cross-game-count: (+ (get cross-game-count char-data) u1) }
      )
    )
    
    (map-set character-passport token-id
      (merge passport
        {
          games-played: updated-games,
          reputation: (+ (get reputation passport) u10)
        }
      )
    )
    
    (ok true)
  )
)

;; Governance: Create proposal
(define-public (create-proposal)
  (let
    (
      (new-proposal-id (+ (var-get proposal-count) u1))
    )
    (map-set proposal-data new-proposal-id
      {
        proposer: tx-sender,
        votes-for: u0,
        votes-against: u0,
        active: true
      }
    )
    
    (var-set proposal-count new-proposal-id)
    (ok new-proposal-id)
  )
)

;; Governance: Vote on proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool) (token-id uint))
  (let
    (
      (proposal (unwrap! (map-get? proposal-data proposal-id) err-token-not-found))
      (char-data (unwrap! (map-get? character-data token-id) err-token-not-found))
    )
    (asserts! (is-token-owner token-id tx-sender) err-not-token-owner)
    (asserts! (get active proposal) (err u106))
    
    (map-set governance-votes
      { voter: tx-sender, proposal-id: proposal-id }
      { vote: vote-for, voted-at: block-height }
    )
    
    (map-set proposal-data proposal-id
      (merge proposal
        {
          votes-for: (if vote-for 
                       (+ (get votes-for proposal) u1) 
                       (get votes-for proposal)),
          votes-against: (if (not vote-for) 
                           (+ (get votes-against proposal) u1) 
                           (get votes-against proposal))
        }
      )
    )
    
    (map-set character-data token-id
      (merge char-data
        { governance-participation: (+ (get governance-participation char-data) u1) }
      )
    )
    
    (ok true)
  )
)

;; Admin: Update evolution cost
(define-public (set-evolution-cost (new-cost uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set evolution-cost new-cost)
    (ok true)
  )
)