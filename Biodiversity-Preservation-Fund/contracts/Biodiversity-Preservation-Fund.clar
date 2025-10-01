;; Biodiversity Preservation Fund - Smart Contract
;; Tokenize endangered species protection with transparent funding

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-funds (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-already-exists (err u105))
(define-constant err-campaign-ended (err u106))
(define-constant err-campaign-active (err u107))

;; Data Variables
(define-data-var next-species-id uint u1)
(define-data-var next-campaign-id uint u1)
(define-data-var platform-fee uint u250) ;; 2.5%

;; Data Maps
(define-map species-registry
  uint
  {
    name: (string-ascii 50),
    scientific-name: (string-ascii 100),
    habitat: (string-ascii 100),
    threat-level: (string-ascii 20),
    population-estimate: uint,
    conservation-status: (string-ascii 30),
    created-at: uint,
    verified: bool
  }
)

(define-map conservation-campaigns
  uint
  {
    species-id: uint,
    title: (string-ascii 100),
    description: (string-ascii 500),
    target-amount: uint,
    raised-amount: uint,
    organizer: principal,
    start-block: uint,
    end-block: uint,
    status: (string-ascii 20),
    verification-doc: (string-ascii 200)
  }
)

(define-map campaign-contributors
  {campaign-id: uint, contributor: principal}
  {
    amount: uint,
    timestamp: uint,
    tokens-earned: uint
  }
)

(define-map biodiversity-tokens
  principal
  uint
)

(define-map conservation-milestones
  {campaign-id: uint, milestone-id: uint}
  {
    description: (string-ascii 200),
    target-amount: uint,
    achieved: bool,
    achievement-date: (optional uint),
    evidence-hash: (optional (buff 32))
  }
)

(define-map species-guardians
  {species-id: uint, guardian: principal}
  {
    stake-amount: uint,
    guardian-since: uint,
    reputation-score: uint
  }
)

;; Read-only functions
(define-read-only (get-species-info (species-id uint))
  (map-get? species-registry species-id)
)

(define-read-only (get-campaign-info (campaign-id uint))
  (map-get? conservation-campaigns campaign-id)
)

(define-read-only (get-contribution (campaign-id uint) (contributor principal))
  (map-get? campaign-contributors {campaign-id: campaign-id, contributor: contributor})
)

(define-read-only (get-token-balance (holder principal))
  (default-to u0 (map-get? biodiversity-tokens holder))
)

(define-read-only (get-milestone (campaign-id uint) (milestone-id uint))
  (map-get? conservation-milestones {campaign-id: campaign-id, milestone-id: milestone-id})
)

(define-read-only (get-species-guardian (species-id uint) (guardian principal))
  (map-get? species-guardians {species-id: species-id, guardian: guardian})
)

(define-read-only (calculate-tokens-earned (amount uint))
  ;; 1 STX = 100 BIO tokens
  (* amount u100)
)

;; Public functions

;; Register a new endangered species
(define-public (register-species
  (name (string-ascii 50))
  (scientific-name (string-ascii 100))
  (habitat (string-ascii 100))
  (threat-level (string-ascii 20))
  (population-estimate uint)
  (conservation-status (string-ascii 30))
)
  (let ((species-id (var-get next-species-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set species-registry species-id {
      name: name,
      scientific-name: scientific-name,
      habitat: habitat,
      threat-level: threat-level,
      population-estimate: population-estimate,
      conservation-status: conservation-status,
      created-at: block-height,
      verified: true
    })
    (var-set next-species-id (+ species-id u1))
    (ok species-id)
  )
)

;; Create conservation campaign
(define-public (create-campaign
  (species-id uint)
  (title (string-ascii 100))
  (description (string-ascii 500))
  (target-amount uint)
  (duration-blocks uint)
  (verification-doc (string-ascii 200))
)
  (let ((campaign-id (var-get next-campaign-id)))
    (asserts! (is-some (get-species-info species-id)) err-not-found)
    (asserts! (> target-amount u0) err-invalid-amount)
    (asserts! (> duration-blocks u0) err-invalid-amount)
    
    (map-set conservation-campaigns campaign-id {
      species-id: species-id,
      title: title,
      description: description,
      target-amount: target-amount,
      raised-amount: u0,
      organizer: tx-sender,
      start-block: block-height,
      end-block: (+ block-height duration-blocks),
      status: "active",
      verification-doc: verification-doc
    })
    (var-set next-campaign-id (+ campaign-id u1))
    (ok campaign-id)
  )
)

;; Contribute to conservation campaign
(define-public (contribute-to-campaign (campaign-id uint) (amount uint))
  (let (
    (campaign (unwrap! (get-campaign-info campaign-id) err-not-found))
    (current-contribution (default-to {amount: u0, timestamp: u0, tokens-earned: u0}
                          (get-contribution campaign-id tx-sender)))
    (tokens-to-mint (calculate-tokens-earned amount))
    (current-balance (get-token-balance tx-sender))
  )
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (is-eq (get status campaign) "active") err-campaign-ended)
    (asserts! (<= block-height (get end-block campaign)) err-campaign-ended)
    
    ;; Transfer STX from contributor to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update campaign raised amount
    (map-set conservation-campaigns campaign-id
      (merge campaign {raised-amount: (+ (get raised-amount campaign) amount)})
    )
    
    ;; Update contributor record
    (map-set campaign-contributors {campaign-id: campaign-id, contributor: tx-sender} {
      amount: (+ (get amount current-contribution) amount),
      timestamp: block-height,
      tokens-earned: (+ (get tokens-earned current-contribution) tokens-to-mint)
    })
    
    ;; Mint biodiversity tokens
    (map-set biodiversity-tokens tx-sender (+ current-balance tokens-to-mint))
    
    (ok true)
  )
)

;; Become a species guardian
(define-public (become-guardian (species-id uint) (stake-amount uint))
  (let ((current-stake (default-to {stake-amount: u0, guardian-since: u0, reputation-score: u0}
                        (get-species-guardian species-id tx-sender))))
    (asserts! (is-some (get-species-info species-id)) err-not-found)
    (asserts! (> stake-amount u0) err-invalid-amount)
    
    ;; Transfer stake to contract
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    ;; Update guardian record
    (map-set species-guardians {species-id: species-id, guardian: tx-sender} {
      stake-amount: (+ (get stake-amount current-stake) stake-amount),
      guardian-since: (if (is-eq (get guardian-since current-stake) u0) 
                        block-height 
                        (get guardian-since current-stake)),
      reputation-score: (get reputation-score current-stake)
    })
    
    (ok true)
  )
)

;; Add milestone to campaign
(define-public (add-milestone
  (campaign-id uint)
  (milestone-id uint)
  (description (string-ascii 200))
  (target-amount uint)
)
  (let ((campaign (unwrap! (get-campaign-info campaign-id) err-not-found)))
    (asserts! (is-eq tx-sender (get organizer campaign)) err-unauthorized)
    (asserts! (> target-amount u0) err-invalid-amount)
    
    (map-set conservation-milestones {campaign-id: campaign-id, milestone-id: milestone-id} {
      description: description,
      target-amount: target-amount,
      achieved: false,
      achievement-date: none,
      evidence-hash: none
    })
    
    (ok true)
  )
)

;; Mark milestone as achieved
(define-public (achieve-milestone
  (campaign-id uint)
  (milestone-id uint)
  (evidence-hash (buff 32))
)
  (let (
    (campaign (unwrap! (get-campaign-info campaign-id) err-not-found))
    (milestone (unwrap! (get-milestone campaign-id milestone-id) err-not-found))
  )
    (asserts! (is-eq tx-sender (get organizer campaign)) err-unauthorized)
    (asserts! (not (get achieved milestone)) err-already-exists)
    
    (map-set conservation-milestones {campaign-id: campaign-id, milestone-id: milestone-id}
      (merge milestone {
        achieved: true,
        achievement-date: (some block-height),
        evidence-hash: (some evidence-hash)
      })
    )
    
    (ok true)
  )
)

;; Withdraw funds (campaign organizer only)
(define-public (withdraw-funds (campaign-id uint) (amount uint))
  (let ((campaign (unwrap! (get-campaign-info campaign-id) err-not-found)))
    (asserts! (is-eq tx-sender (get organizer campaign)) err-unauthorized)
    (asserts! (<= amount (get raised-amount campaign)) err-insufficient-funds)
    (asserts! (> amount u0) err-invalid-amount)
    
    ;; Calculate platform fee
    (let ((fee-amount (/ (* amount (var-get platform-fee)) u10000))
          (net-amount (- amount fee-amount)))
      
      ;; Transfer net amount to organizer
      (try! (as-contract (stx-transfer? net-amount tx-sender (get organizer campaign))))
      
      ;; Transfer fee to contract owner
      (try! (as-contract (stx-transfer? fee-amount tx-sender contract-owner)))
      
      ;; Update campaign raised amount
      (map-set conservation-campaigns campaign-id
        (merge campaign {raised-amount: (- (get raised-amount campaign) amount)})
      )
      
      (ok net-amount)
    )
  )
)

;; End campaign (organizer or contract owner only)
(define-public (end-campaign (campaign-id uint))
  (let ((campaign (unwrap! (get-campaign-info campaign-id) err-not-found)))
    (asserts! (or (is-eq tx-sender (get organizer campaign))
                  (is-eq tx-sender contract-owner)) err-unauthorized)
    (asserts! (is-eq (get status campaign) "active") err-campaign-active)
    
    (map-set conservation-campaigns campaign-id
      (merge campaign {status: "completed"})
    )
    
    (ok true)
  )
)

;; Update platform fee (owner only)
(define-public (update-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u1000) err-invalid-amount) ;; Max 10%
    (var-set platform-fee new-fee)
    (ok true)
  )
)

;; Initialize contract
(begin
  (print "Biodiversity Preservation Fund Contract Deployed")
  (ok true)
)