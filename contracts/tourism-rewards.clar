;; Local Tourism Rewards Smart Contract
;; A TravelFi system that rewards users for verified eco-tourism activities
;; Users earn tokens for visiting eco-friendly destinations and completing sustainable tourism activities

;; ====================
;; ERROR CONSTANTS
;; ====================
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-REGISTERED (err u101))
(define-constant ERR-DESTINATION-NOT-FOUND (err u102))
(define-constant ERR-ACTIVITY-NOT-FOUND (err u103))
(define-constant ERR-INSUFFICIENT-BALANCE (err u104))
(define-constant ERR-ALREADY-VERIFIED (err u105))
(define-constant ERR-INVALID-VERIFICATION (err u106))
(define-constant ERR-USER-NOT-FOUND (err u107))
(define-constant ERR-DESTINATION-EXISTS (err u108))
(define-constant ERR-INVALID-REWARD-AMOUNT (err u109))
(define-constant ERR-VERIFICATION-EXPIRED (err u110))

;; ====================
;; DATA CONSTANTS
;; ====================
(define-constant CONTRACT-OWNER tx-sender)
(define-constant TOKEN-NAME "EcoTourismToken")
(define-constant TOKEN-SYMBOL "ECT")
(define-constant DECIMALS u6)
(define-constant VERIFICATION-VALIDITY-PERIOD u144) ;; ~24 hours in blocks
(define-constant MAX-DESTINATIONS u1000)
(define-constant MAX-REWARD-PER-ACTIVITY u10000000) ;; 10 ECT tokens

;; ====================
;; DATA VARIABLES
;; ====================
(define-data-var contract-admin principal CONTRACT-OWNER)
(define-data-var total-supply uint u0)
(define-data-var destination-count uint u0)
(define-data-var activity-count uint u0)
(define-data-var total-users uint u0)
(define-data-var total-verifications uint u0)

;; ====================
;; DATA MAPS
;; ====================
;; User profiles and balances
(define-map user-balances principal uint)
(define-map user-profiles
    principal
    {
        username: (string-ascii 64),
        total-activities: uint,
        total-rewards: uint,
        eco-score: uint,
        registration-block: uint,
        is-verified: bool
    }
)

;; Tourism destinations
(define-map destinations
    uint ;; destination-id
    {
        name: (string-ascii 128),
        location: (string-ascii 256),
        eco-category: (string-ascii 64),
        base-reward: uint,
        sustainability-score: uint,
        creator: principal,
        is-active: bool,
        creation-block: uint
    }
)

;; Tourism activities
(define-map activities
    uint ;; activity-id
    {
        destination-id: uint,
        name: (string-ascii 128),
        description: (string-ascii 512),
        activity-type: (string-ascii 64),
        reward-amount: uint,
        difficulty-level: uint,
        carbon-offset: uint,
        is-active: bool,
        creation-block: uint
    }
)

;; Activity verifications
(define-map verifications
    {user: principal, activity-id: uint}
    {
        verification-hash: (buff 32),
        verification-block: uint,
        verifier: principal,
        reward-claimed: bool,
        gps-coordinates: (string-ascii 128),
        photo-hash: (buff 32),
        is-valid: bool
    }
)

;; User activity completions
(define-map user-activities
    {user: principal, activity-id: uint}
    {
        completion-count: uint,
        last-completion: uint,
        total-rewards: uint
    }
)

;; Destination ratings
(define-map destination-ratings
    {user: principal, destination-id: uint}
    {
        rating: uint, ;; 1-5 stars
        review: (string-ascii 512),
        rating-block: uint
    }
)

;; ====================
;; READ-ONLY FUNCTIONS
;; ====================
(define-read-only (get-balance (user principal))
    (default-to u0 (map-get? user-balances user))
)

(define-read-only (get-user-profile (user principal))
    (map-get? user-profiles user)
)

(define-read-only (get-destination (destination-id uint))
    (map-get? destinations destination-id)
)

(define-read-only (get-activity (activity-id uint))
    (map-get? activities activity-id)
)

(define-read-only (get-verification (user principal) (activity-id uint))
    (map-get? verifications {user: user, activity-id: activity-id})
)

(define-read-only (get-user-activity-stats (user principal) (activity-id uint))
    (map-get? user-activities {user: user, activity-id: activity-id})
)

(define-read-only (get-destination-rating (user principal) (destination-id uint))
    (map-get? destination-ratings {user: user, destination-id: destination-id})
)

(define-read-only (get-contract-stats)
    {
        total-supply: (var-get total-supply),
        destination-count: (var-get destination-count),
        activity-count: (var-get activity-count),
        total-users: (var-get total-users),
        total-verifications: (var-get total-verifications),
        contract-admin: (var-get contract-admin)
    }
)

(define-read-only (is-admin (user principal))
    (is-eq user (var-get contract-admin))
)

;; ====================
;; PRIVATE FUNCTIONS
;; ====================
(define-private (mint-tokens (recipient principal) (amount uint))
    (let (
        (current-balance (get-balance recipient))
        (new-balance (+ current-balance amount))
    )
        (map-set user-balances recipient new-balance)
        (var-set total-supply (+ (var-get total-supply) amount))
        (ok true)
    )
)

(define-private (burn-tokens (user principal) (amount uint))
    (let (
        (current-balance (get-balance user))
    )
        (if (>= current-balance amount)
            (begin
                (map-set user-balances user (- current-balance amount))
                (var-set total-supply (- (var-get total-supply) amount))
                (ok true)
            )
            ERR-INSUFFICIENT-BALANCE
        )
    )
)

(define-private (calculate-eco-score (base-score uint) (sustainability-score uint) (user-activity-count uint))
    (+ base-score (* sustainability-score (/ user-activity-count u10)))
)

(define-private (is-verification-valid (verification-block uint))
    (<= (- stacks-block-height verification-block) VERIFICATION-VALIDITY-PERIOD)
)

;; ====================
;; PUBLIC FUNCTIONS
;; ====================

;; User Registration
(define-public (register-user (username (string-ascii 64)))
    (let (
        (caller tx-sender)
        (existing-profile (map-get? user-profiles caller))
    )
        (if (is-some existing-profile)
            ERR-ALREADY-REGISTERED
            (begin
                (map-set user-profiles caller {
                    username: username,
                    total-activities: u0,
                    total-rewards: u0,
                    eco-score: u100, ;; Starting eco-score
                    registration-block: stacks-block-height,
                    is-verified: false
                })
                (map-set user-balances caller u0)
                (var-set total-users (+ (var-get total-users) u1))
                (ok true)
            )
        )
    )
)

;; Create new destination (admin only)
(define-public (create-destination 
    (name (string-ascii 128))
    (location (string-ascii 256))
    (eco-category (string-ascii 64))
    (base-reward uint)
    (sustainability-score uint)
)
    (let (
        (new-destination-id (+ (var-get destination-count) u1))
    )
        (if (not (is-admin tx-sender))
            ERR-NOT-AUTHORIZED
            (if (> new-destination-id MAX-DESTINATIONS)
                (err u999) ;; Max destinations reached
                (begin
                    (map-set destinations new-destination-id {
                        name: name,
                        location: location,
                        eco-category: eco-category,
                        base-reward: base-reward,
                        sustainability-score: sustainability-score,
                        creator: tx-sender,
                        is-active: true,
                        creation-block: stacks-block-height
                    })
                    (var-set destination-count new-destination-id)
                    (ok new-destination-id)
                )
            )
        )
    )
)

;; Create new activity
(define-public (create-activity
    (destination-id uint)
    (name (string-ascii 128))
    (description (string-ascii 512))
    (activity-type (string-ascii 64))
    (reward-amount uint)
    (difficulty-level uint)
    (carbon-offset uint)
)
    (let (
        (new-activity-id (+ (var-get activity-count) u1))
        (destination (map-get? destinations destination-id))
    )
        (if (is-none destination)
            ERR-DESTINATION-NOT-FOUND
            (if (> reward-amount MAX-REWARD-PER-ACTIVITY)
                ERR-INVALID-REWARD-AMOUNT
                (begin
                    (map-set activities new-activity-id {
                        destination-id: destination-id,
                        name: name,
                        description: description,
                        activity-type: activity-type,
                        reward-amount: reward-amount,
                        difficulty-level: difficulty-level,
                        carbon-offset: carbon-offset,
                        is-active: true,
                        creation-block: stacks-block-height
                    })
                    (var-set activity-count new-activity-id)
                    (ok new-activity-id)
                )
            )
        )
    )
)

;; Submit activity verification
(define-public (submit-verification
    (activity-id uint)
    (verification-hash (buff 32))
    (gps-coordinates (string-ascii 128))
    (photo-hash (buff 32))
)
    (let (
        (caller tx-sender)
        (activity (map-get? activities activity-id))
        (existing-verification (map-get? verifications {user: caller, activity-id: activity-id}))
        (user-profile (map-get? user-profiles caller))
    )
        (if (is-none activity)
            ERR-ACTIVITY-NOT-FOUND
            (if (is-none user-profile)
                ERR-USER-NOT-FOUND
                (if (is-some existing-verification)
                    ERR-ALREADY-VERIFIED
                    (begin
                        (map-set verifications {user: caller, activity-id: activity-id} {
                            verification-hash: verification-hash,
                            verification-block: stacks-block-height,
                            verifier: caller,
                            reward-claimed: false,
                            gps-coordinates: gps-coordinates,
                            photo-hash: photo-hash,
                            is-valid: true ;; Initially valid, can be reviewed by admin
                        })
                        (var-set total-verifications (+ (var-get total-verifications) u1))
                        (ok true)
                    )
                )
            )
        )
    )
)

;; Claim reward for verified activity
(define-public (claim-reward (activity-id uint))
    (let (
        (caller tx-sender)
        (activity (unwrap! (map-get? activities activity-id) ERR-ACTIVITY-NOT-FOUND))
        (verification (unwrap! (map-get? verifications {user: caller, activity-id: activity-id}) ERR-INVALID-VERIFICATION))
        (user-profile (unwrap! (map-get? user-profiles caller) ERR-USER-NOT-FOUND))
        (reward-amount (get reward-amount activity))
        (user-activity-stats (default-to {completion-count: u0, last-completion: u0, total-rewards: u0}
                                         (map-get? user-activities {user: caller, activity-id: activity-id})))
    )
        (if (get reward-claimed verification)
            ERR-ALREADY-VERIFIED
            (if (not (get is-valid verification))
                ERR-INVALID-VERIFICATION
                (if (not (is-verification-valid (get verification-block verification)))
                    ERR-VERIFICATION-EXPIRED
                    (begin
                        ;; Mint reward tokens
                        (unwrap! (mint-tokens caller reward-amount) ERR-INSUFFICIENT-BALANCE)
                        
                        ;; Update verification as claimed
                        (map-set verifications {user: caller, activity-id: activity-id}
                            (merge verification {reward-claimed: true}))
                        
                        ;; Update user profile
                        (map-set user-profiles caller
                            (merge user-profile {
                                total-activities: (+ (get total-activities user-profile) u1),
                                total-rewards: (+ (get total-rewards user-profile) reward-amount),
                                eco-score: (calculate-eco-score 
                                    (get eco-score user-profile)
                                    (get sustainability-score (unwrap! (map-get? destinations (get destination-id activity)) ERR-DESTINATION-NOT-FOUND))
                                    (get total-activities user-profile)
                                )
                            })
                        )
                        
                        ;; Update user activity stats
                        (map-set user-activities {user: caller, activity-id: activity-id} {
                            completion-count: (+ (get completion-count user-activity-stats) u1),
                            last-completion: stacks-block-height,
                            total-rewards: (+ (get total-rewards user-activity-stats) reward-amount)
                        })
                        
                        (ok reward-amount)
                    )
                )
            )
        )
    )
)

;; Rate destination
(define-public (rate-destination (destination-id uint) (rating uint) (review (string-ascii 512)))
    (let (
        (caller tx-sender)
        (destination (map-get? destinations destination-id))
        (user-profile (map-get? user-profiles caller))
    )
        (if (is-none destination)
            ERR-DESTINATION-NOT-FOUND
            (if (is-none user-profile)
                ERR-USER-NOT-FOUND
                (if (or (< rating u1) (> rating u5))
                    (err u200) ;; Invalid rating
                    (begin
                        (map-set destination-ratings {user: caller, destination-id: destination-id} {
                            rating: rating,
                            review: review,
                            rating-block: stacks-block-height
                        })
                        (ok true)
                    )
                )
            )
        )
    )
)

;; Transfer tokens between users
(define-public (transfer (recipient principal) (amount uint))
    (let (
        (sender tx-sender)
        (sender-balance (get-balance sender))
        (recipient-balance (get-balance recipient))
    )
        (if (>= sender-balance amount)
            (begin
                (map-set user-balances sender (- sender-balance amount))
                (map-set user-balances recipient (+ recipient-balance amount))
                (ok true)
            )
            ERR-INSUFFICIENT-BALANCE
        )
    )
)

;; Admin function to validate/invalidate verification
(define-public (admin-validate-verification (user principal) (activity-id uint) (is-valid bool))
    (let (
        (verification (unwrap! (map-get? verifications {user: user, activity-id: activity-id}) ERR-INVALID-VERIFICATION))
    )
        (if (not (is-admin tx-sender))
            ERR-NOT-AUTHORIZED
            (begin
                (map-set verifications {user: user, activity-id: activity-id}
                    (merge verification {is-valid: is-valid}))
                (ok true)
            )
        )
    )
)

;; Admin function to update contract admin
(define-public (set-contract-admin (new-admin principal))
    (if (not (is-admin tx-sender))
        ERR-NOT-AUTHORIZED
        (begin
            (var-set contract-admin new-admin)
            (ok true)
        )
    )
)
