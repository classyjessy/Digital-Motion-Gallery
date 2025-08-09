;; ChainGIF Studio - Decentralized GIF Creation Platform
;; A comprehensive smart contract for creating, managing, and sharing animated GIFs on the blockchain
;; Users can mint GIF NFTs with custom animations, manage visibility, build social profiles, and engage through likes
;; Features include creator monetization, social interactions, and decentralized storage of animation metadata

;; ERROR CONSTANTS

(define-constant ERR-OWNER-ONLY-ACCESS (err u100))
(define-constant ERR-ANIMATION-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u102))
(define-constant ERR-DUPLICATE-ENTRY-EXISTS (err u103))
(define-constant ERR-INVALID-INPUT-PARAMETERS (err u104))
(define-constant ERR-INSUFFICIENT-PAYMENT-FUNDS (err u105))
(define-constant ERR-CONTRACT-CURRENTLY-PAUSED (err u106))
(define-constant ERR-ALREADY-LIKED-ANIMATION (err u107))
(define-constant ERR-PRIVATE-ANIMATION-ACCESS (err u108))
(define-constant ERR-INVALID-FRAME-COUNT (err u109))
(define-constant ERR-INVALID-DIMENSIONS-RANGE (err u110))
(define-constant ERR-INVALID-TIMING-PARAMETERS (err u111))
(define-constant ERR-USERNAME-ALREADY-TAKEN (err u112))

;; CONFIGURATION CONSTANTS

(define-constant contract-deployer tx-sender)
(define-constant default-creation-cost u1000000) ;; 1 STX in microSTX
(define-constant max-animation-frames u100)
(define-constant max-user-animations u1000)
(define-constant max-animation-likes u1000)
(define-constant max-tag-count u10)
(define-constant min-frame-delay-ms u50)
(define-constant max-frame-delay-ms u5000)
(define-constant min-animation-dimension u1)
(define-constant max-animation-dimension u2048)
(define-constant max-animation-name-length u64)
(define-constant max-animation-description-length u256)
(define-constant max-frame-url-length u128)
(define-constant max-tag-length u32)
(define-constant max-username-length u32)
(define-constant max-fee-amount u100000000) ;; 100 STX in microSTX
(define-constant max-withdrawal-amount u1000000000) ;; 1000 STX in microSTX

;; STATE VARIABLES

(define-data-var next-animation-identifier uint u1)
(define-data-var platform-creation-fee uint default-creation-cost)
(define-data-var platform-operation-status bool true) ;; true = active, false = paused

;; DATA STRUCTURES

;; Core animation metadata storage
(define-map animated-gif-registry 
  { animation-id: uint }
  {
    original-creator: principal,
    animation-title: (string-ascii 64),
    animation-description: (string-ascii 256),
    frame-sequence: (list 100 (string-ascii 128)),
    frame-timing-delay: uint,
    canvas-width: uint,
    canvas-height: uint,
    creation-block-height: uint,
    public-visibility: bool,
    category-tags: (list 10 (string-ascii 32)),
    total-view-count: uint
  }
)

;; User animation ownership tracking
(define-map creator-animation-portfolio
  { creator-address: principal }
  { owned-animation-ids: (list 1000 uint) }
)

;; Social engagement system
(define-map animation-social-metrics
  { animation-id: uint }
  { 
    total-like-count: uint,
    user-addresses-who-liked: (list 1000 principal)
  }
)

;; User profile and reputation system
(define-map user-creator-profiles
  { user-address: principal }
  {
    display-username: (string-ascii 32),
    total-animations-created: uint,
    cumulative-likes-received: uint,
    account-creation-height: uint,
    profile-verified: bool
  }
)

;; Username uniqueness enforcement
(define-map username-registry
  { username-string: (string-ascii 32) }
  { owner-address: principal }
)

;; VALIDATION HELPER FUNCTIONS

(define-private (validate-creator-permissions)
  (is-eq tx-sender contract-deployer)
)

(define-private (validate-platform-operational-status)
  (var-get platform-operation-status)
)

(define-private (validate-animation-creation-parameters 
                  (title-string (string-ascii 64)) 
                  (description-string (string-ascii 256))
                  (frame-list (list 100 (string-ascii 128)))
                  (timing-delay uint)
                  (width-pixels uint)
                  (height-pixels uint))
  (and 
    (> (len title-string) u0)
    (<= (len title-string) max-animation-name-length)
    (<= (len description-string) max-animation-description-length)
    (> (len frame-list) u0)
    (<= (len frame-list) max-animation-frames)
    (>= timing-delay min-frame-delay-ms)
    (<= timing-delay max-frame-delay-ms)
    (>= width-pixels min-animation-dimension)
    (<= width-pixels max-animation-dimension)
    (>= height-pixels min-animation-dimension)
    (<= height-pixels max-animation-dimension)
  )
)

(define-private (validate-category-tags (tags (list 10 (string-ascii 32))))
  (and
    (<= (len tags) max-tag-count)
    (fold check-tag-validity tags true)
  )
)

(define-private (check-tag-validity (tag (string-ascii 32)) (valid-so-far bool))
  (and valid-so-far
       (> (len tag) u0)
       (<= (len tag) max-tag-length))
)

(define-private (validate-animation-id (animation-id uint))
  (and
    (> animation-id u0)
    (< animation-id (var-get next-animation-identifier))
  )
)

(define-private (validate-fee-amount (fee uint))
  (and
    (>= fee u0)
    (<= fee max-fee-amount)
  )
)

(define-private (validate-withdrawal-amount (amount uint))
  (and
    (> amount u0)
    (<= amount max-withdrawal-amount)
  )
)

(define-private (validate-username-availability (username-to-check (string-ascii 32)))
  (and 
    (> (len username-to-check) u0)
    (<= (len username-to-check) max-username-length)
    (is-none (map-get? username-registry { username-string: username-to-check }))
  )
)

;; DATA MANAGEMENT HELPER FUNCTIONS

(define-private (register-animation-to-creator (creator-principal principal) (animation-identifier uint))
  (let ((existing-portfolio (default-to { owned-animation-ids: (list) } 
                                        (map-get? creator-animation-portfolio { creator-address: creator-principal }))))
    (match (as-max-len? (append (get owned-animation-ids existing-portfolio) animation-identifier) u1000)
      updated-list (begin
                     (map-set creator-animation-portfolio
                       { creator-address: creator-principal }
                       { owned-animation-ids: updated-list })
                     (ok true))
      ERR-INVALID-INPUT-PARAMETERS
    )
  )
)

(define-private (initialize-animation-social-engagement (animation-identifier uint))
  (begin
    (map-set animation-social-metrics
      { animation-id: animation-identifier }
      {
        total-like-count: u0,
        user-addresses-who-liked: (list)
      }
    )
    (ok true)
  )
)

(define-private (update-creator-profile-statistics (creator-principal principal))
  (let ((current-profile-data (default-to 
                               { 
                                 display-username: "", 
                                 total-animations-created: u0, 
                                 cumulative-likes-received: u0,
                                 account-creation-height: stacks-block-height,
                                 profile-verified: false
                               } 
                               (map-get? user-creator-profiles { user-address: creator-principal }))))
    (map-set user-creator-profiles
      { user-address: creator-principal }
      (merge current-profile-data { 
        total-animations-created: (+ (get total-animations-created current-profile-data) u1) 
      })
    )
    (ok true)
  )
)

;; CORE ANIMATION CREATION FUNCTIONALITY

(define-public (mint-animated-gif-nft (animation-title (string-ascii 64))
                                      (animation-description (string-ascii 256))
                                      (frame-sequence (list 100 (string-ascii 128)))
                                      (frame-timing-delay uint)
                                      (canvas-width uint)
                                      (canvas-height uint)
                                      (public-visibility bool)
                                      (category-tags (list 10 (string-ascii 32))))
  (let (
    (new-animation-id (var-get next-animation-identifier))
    (creation-payment-amount (var-get platform-creation-fee))
    (validated-tags category-tags)
  )
    ;; Operational and parameter validation
    (asserts! (validate-platform-operational-status) ERR-CONTRACT-CURRENTLY-PAUSED)
    (asserts! (validate-animation-creation-parameters 
               animation-title animation-description frame-sequence 
               frame-timing-delay canvas-width canvas-height) ERR-INVALID-INPUT-PARAMETERS)
    (asserts! (validate-category-tags validated-tags) ERR-INVALID-INPUT-PARAMETERS)
    
    ;; Process creation fee payment
    (try! (stx-transfer? creation-payment-amount tx-sender contract-deployer))
    
    ;; Register new animation in main registry
    (map-set animated-gif-registry
      { animation-id: new-animation-id }
      {
        original-creator: tx-sender,
        animation-title: animation-title,
        animation-description: animation-description,
        frame-sequence: frame-sequence,
        frame-timing-delay: frame-timing-delay,
        canvas-width: canvas-width,
        canvas-height: canvas-height,
        creation-block-height: stacks-block-height,
        public-visibility: public-visibility,
        category-tags: validated-tags,
        total-view-count: u0
      }
    )
    
    ;; Initialize social engagement tracking
    (unwrap-panic (initialize-animation-social-engagement new-animation-id))
    
    ;; Link animation to creator's portfolio
    (try! (register-animation-to-creator tx-sender new-animation-id))
    
    ;; Update creator's profile statistics
    (unwrap-panic (update-creator-profile-statistics tx-sender))
    
    ;; Increment global animation counter
    (var-set next-animation-identifier (+ new-animation-id u1))
    
    (ok new-animation-id)
  )
)

;; SOCIAL INTERACTION FEATURES

(define-public (express-appreciation-for-animation (target-animation-id uint))
  (let (
    (validated-animation-id target-animation-id)
    (animation-metadata (unwrap! (map-get? animated-gif-registry { animation-id: validated-animation-id }) ERR-ANIMATION-NOT-FOUND))
    (current-social-metrics (default-to { total-like-count: u0, user-addresses-who-liked: (list) } 
                                        (map-get? animation-social-metrics { animation-id: validated-animation-id })))
    (user-already-expressed-appreciation (is-some (index-of (get user-addresses-who-liked current-social-metrics) tx-sender)))
  )
    ;; Validation checks
    (asserts! (validate-animation-id validated-animation-id) ERR-INVALID-INPUT-PARAMETERS)
    (asserts! (not user-already-expressed-appreciation) ERR-ALREADY-LIKED-ANIMATION)
    (asserts! (get public-visibility animation-metadata) ERR-PRIVATE-ANIMATION-ACCESS)
    
    ;; Update animation social metrics
    (map-set animation-social-metrics
      { animation-id: validated-animation-id }
      {
        total-like-count: (+ (get total-like-count current-social-metrics) u1),
        user-addresses-who-liked: (unwrap! (as-max-len? (append (get user-addresses-who-liked current-social-metrics) tx-sender) u1000) 
                                          ERR-INVALID-INPUT-PARAMETERS)
      }
    )
    
    ;; Update original creator's cumulative statistics
    (let ((animation-creator (get original-creator animation-metadata))
          (creator-profile-data (default-to 
                                { 
                                  display-username: "", 
                                  total-animations-created: u0, 
                                  cumulative-likes-received: u0,
                                  account-creation-height: stacks-block-height,
                                  profile-verified: false
                                }
                                (map-get? user-creator-profiles { user-address: animation-creator }))))
      (map-set user-creator-profiles
        { user-address: animation-creator }
        (merge creator-profile-data { 
          cumulative-likes-received: (+ (get cumulative-likes-received creator-profile-data) u1) 
        })
      )
    )
    
    (ok true)
  )
)

;; ANIMATION MANAGEMENT FUNCTIONS

(define-public (modify-animation-visibility-settings (target-animation-id uint) (new-visibility-status bool))
  (let ((validated-animation-id target-animation-id)
        (animation-metadata (unwrap! (map-get? animated-gif-registry { animation-id: validated-animation-id }) ERR-ANIMATION-NOT-FOUND)))
    (asserts! (validate-animation-id validated-animation-id) ERR-INVALID-INPUT-PARAMETERS)
    (asserts! (is-eq tx-sender (get original-creator animation-metadata)) ERR-UNAUTHORIZED-ACCESS)
    
    (map-set animated-gif-registry
      { animation-id: validated-animation-id }
      (merge animation-metadata { public-visibility: new-visibility-status })
    )
    
    (ok true)
  )
)

(define-public (increment-animation-view-counter (target-animation-id uint))
  (let ((validated-animation-id target-animation-id)
        (animation-metadata (unwrap! (map-get? animated-gif-registry { animation-id: validated-animation-id }) ERR-ANIMATION-NOT-FOUND)))
    (asserts! (validate-animation-id validated-animation-id) ERR-INVALID-INPUT-PARAMETERS)
    (asserts! (get public-visibility animation-metadata) ERR-PRIVATE-ANIMATION-ACCESS)
    
    (map-set animated-gif-registry
      { animation-id: validated-animation-id }
      (merge animation-metadata { total-view-count: (+ (get total-view-count animation-metadata) u1) })
    )
    
    (ok true)
  )
)

;; USER PROFILE MANAGEMENT

(define-public (establish-creator-profile (desired-username (string-ascii 32)))
  (let ((current-profile-data (default-to 
                               { 
                                 display-username: "", 
                                 total-animations-created: u0, 
                                 cumulative-likes-received: u0,
                                 account-creation-height: stacks-block-height,
                                 profile-verified: false
                               }
                               (map-get? user-creator-profiles { user-address: tx-sender }))))
    ;; Username validation and availability check
    (asserts! (validate-username-availability desired-username) ERR-USERNAME-ALREADY-TAKEN)
    
    ;; Reserve username in registry
    (map-set username-registry
      { username-string: desired-username }
      { owner-address: tx-sender }
    )
    
    ;; Update user profile with new username
    (map-set user-creator-profiles
      { user-address: tx-sender }
      (merge current-profile-data { display-username: desired-username })
    )
    
    (ok true)
  )
)

;; PLATFORM ADMINISTRATION FUNCTIONS

(define-public (adjust-platform-creation-fee (new-fee-amount uint))
  (let ((validated-fee new-fee-amount))
    (asserts! (validate-creator-permissions) ERR-OWNER-ONLY-ACCESS)
    (asserts! (validate-fee-amount validated-fee) ERR-INVALID-INPUT-PARAMETERS)
    (var-set platform-creation-fee validated-fee)
    (ok true)
  )
)

(define-public (toggle-platform-operational-state)
  (begin
    (asserts! (validate-creator-permissions) ERR-OWNER-ONLY-ACCESS)
    (var-set platform-operation-status (not (var-get platform-operation-status)))
    (ok (var-get platform-operation-status))
  )
)

(define-public (withdraw-accumulated-platform-fees (withdrawal-amount uint))
  (let ((validated-amount withdrawal-amount))
    (asserts! (validate-creator-permissions) ERR-OWNER-ONLY-ACCESS)
    (asserts! (validate-withdrawal-amount validated-amount) ERR-INVALID-INPUT-PARAMETERS)
    (try! (stx-transfer? validated-amount (as-contract tx-sender) contract-deployer))
    (ok validated-amount)
  )
)

;; READ-ONLY QUERY FUNCTIONS

(define-read-only (retrieve-animation-metadata (animation-identifier uint))
  (map-get? animated-gif-registry { animation-id: animation-identifier })
)

(define-read-only (retrieve-animation-social-metrics (animation-identifier uint))
  (map-get? animation-social-metrics { animation-id: animation-identifier })
)

(define-read-only (retrieve-creator-animation-portfolio (creator-address principal))
  (map-get? creator-animation-portfolio { creator-address: creator-address })
)

(define-read-only (retrieve-user-profile-information (user-address principal))
  (map-get? user-creator-profiles { user-address: user-address })
)

(define-read-only (get-current-creation-fee-amount)
  (var-get platform-creation-fee)
)

(define-read-only (get-next-available-animation-id)
  (var-get next-animation-identifier)
)

(define-read-only (check-platform-operational-status)
  (var-get platform-operation-status)
)

(define-read-only (verify-user-appreciation-status (animation-identifier uint) (user-address principal))
  (let ((social-metrics-data (map-get? animation-social-metrics { animation-id: animation-identifier })))
    (match social-metrics-data
      metrics-found (is-some (index-of (get user-addresses-who-liked metrics-found) user-address))
      false
    )
  )
)

(define-read-only (check-animation-existence (animation-identifier uint))
  (is-some (map-get? animated-gif-registry { animation-id: animation-identifier }))
)

(define-read-only (verify-username-availability (username-to-check (string-ascii 32)))
  (is-none (map-get? username-registry { username-string: username-to-check }))
)

(define-read-only (get-username-owner (username-string (string-ascii 32)))
  (map-get? username-registry { username-string: username-string })
)