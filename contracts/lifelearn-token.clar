;; title: lifelearn-token
;; version: 1.0.0
;; summary: Lifelong Learning Token - Incentivizing continuous education and skill development
;; description: A comprehensive system for tracking learning achievements, verifying skills,
;;              and rewarding users with tokens for their educational progress.

;; traits
;; (none - no cross-contract calls or trait usage per requirements)

;; token definitions
(define-fungible-token lifelearn-token u1000000)

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-ACHIEVEMENT (err u102))
(define-constant ERR-ALREADY-CLAIMED (err u103))
(define-constant ERR-INSUFFICIENT-BALANCE (err u104))
(define-constant ERR-INVALID-SKILL-CATEGORY (err u105))
(define-constant ERR-INVALID-STREAK (err u106))
(define-constant ERR-USER-NOT-REGISTERED (err u107))
(define-constant ERR-INVALID-AMOUNT (err u108))

;; Achievement type constants
(define-constant ACHIEVEMENT-COURSE-COMPLETION u1)
(define-constant ACHIEVEMENT-CERTIFICATION u2)
(define-constant ACHIEVEMENT-SKILL-ASSESSMENT u3)
(define-constant ACHIEVEMENT-PROJECT-COMPLETION u4)
(define-constant ACHIEVEMENT-MENTORSHIP u5)

;; Skill category constants
(define-constant SKILL-TECHNICAL u1)
(define-constant SKILL-CREATIVE u2)
(define-constant SKILL-LEADERSHIP u3)
(define-constant SKILL-COMMUNICATION u4)
(define-constant SKILL-ANALYTICAL u5)

;; Reward amounts by achievement type
(define-constant COURSE-REWARD u50)
(define-constant CERTIFICATION-REWARD u150)
(define-constant SKILL-ASSESSMENT-REWARD u75)
(define-constant PROJECT-REWARD u100)
(define-constant MENTORSHIP-REWARD u200)

;; Skill category multipliers (base 100 = 1.0x)
(define-constant TECHNICAL-MULTIPLIER u120)
(define-constant CREATIVE-MULTIPLIER u110)
(define-constant LEADERSHIP-MULTIPLIER u130)
(define-constant COMMUNICATION-MULTIPLIER u105)
(define-constant ANALYTICAL-MULTIPLIER u115)

;; Streak bonus constants
(define-constant STREAK-7-BONUS u25)
(define-constant STREAK-30-BONUS u100)
(define-constant STREAK-90-BONUS u300)
(define-constant STREAK-365-BONUS u1000)

;; data vars
(define-data-var total-achievements uint u0)
(define-data-var total-registered-users uint u0)
(define-data-var contract-active bool true)

;; data maps
;; User registration and profile data
(define-map user-profiles
  principal
  {
    registered-at: uint,
    total-achievements: uint,
    total-tokens-earned: uint,
    current-streak: uint,
    last-activity: uint,
    skill-points: uint,
    verified-skills: (list 10 uint)
  }
)

;; Achievement records
(define-map achievements
  {user: principal, achievement-id: uint}
  {
    achievement-type: uint,
    skill-category: uint,
    timestamp: uint,
    verified: bool,
    tokens-awarded: uint,
    title: (string-ascii 100),
    description: (string-ascii 200)
  }
)

;; Learning streaks tracking
(define-map learning-streaks
  principal
  {
    current-streak: uint,
    longest-streak: uint,
    last-activity: uint,
    streak-bonuses-claimed: uint
  }
)

;; Skill category progress
(define-map skill-progress
  {user: principal, skill-category: uint}
  {
    total-achievements: uint,
    skill-level: uint,
    last-updated: uint
  }
)

;; Achievement ID counter
(define-map next-achievement-id principal uint)

;; Verified skill assessors (for decentralized verification)
(define-map skill-assessors principal bool)

;; public functions

;; Register a new user in the learning system
(define-public (register-user)
  (let (
    (user tx-sender)
    (current-time stacks-block-height)
  )
    (asserts! (var-get contract-active) ERR-NOT-FOUND)
    (asserts! (is-none (map-get? user-profiles user)) ERR-ALREADY-CLAIMED)
    
    ;; Initialize user profile
    (map-set user-profiles user {
      registered-at: current-time,
      total-achievements: u0,
      total-tokens-earned: u0,
      current-streak: u0,
      last-activity: current-time,
      skill-points: u0,
      verified-skills: (list)
    })
    
    ;; Initialize learning streak
    (map-set learning-streaks user {
      current-streak: u0,
      longest-streak: u0,
      last-activity: current-time,
      streak-bonuses-claimed: u0
    })
    
    ;; Initialize achievement counter
    (map-set next-achievement-id user u1)
    
    ;; Update total registered users
    (var-set total-registered-users (+ (var-get total-registered-users) u1))
    
    (ok true)
  )
)

;; Submit a learning achievement for verification
(define-public (submit-achievement 
  (achievement-type uint) 
  (skill-category uint) 
  (title (string-ascii 100)) 
  (description (string-ascii 200))
)
  (let (
    (user tx-sender)
    (current-time stacks-block-height)
    (user-profile (unwrap! (map-get? user-profiles user) ERR-USER-NOT-REGISTERED))
    (achievement-id (default-to u1 (map-get? next-achievement-id user)))
  )
    (asserts! (var-get contract-active) ERR-NOT-FOUND)
    (asserts! (is-valid-achievement-type achievement-type) ERR-INVALID-ACHIEVEMENT)
    (asserts! (is-valid-skill-category skill-category) ERR-INVALID-SKILL-CATEGORY)
    
    ;; Record the achievement
    (map-set achievements {user: user, achievement-id: achievement-id} {
      achievement-type: achievement-type,
      skill-category: skill-category,
      timestamp: current-time,
      verified: false,
      tokens-awarded: u0,
      title: title,
      description: description
    })
    
    ;; Update achievement counter
    (map-set next-achievement-id user (+ achievement-id u1))
    
    ;; Auto-verify and reward (simplified for demo - in production would require external verification)
    (unwrap-panic (verify-and-reward-achievement user achievement-id))
    
    (ok achievement-id)
  )
)

;; Verify an achievement and distribute rewards
(define-public (verify-and-reward-achievement (user principal) (achievement-id uint))
  (let (
    (achievement-key {user: user, achievement-id: achievement-id})
    (achievement (unwrap! (map-get? achievements achievement-key) ERR-NOT-FOUND))
    (current-time stacks-block-height)
  )
    (asserts! (var-get contract-active) ERR-NOT-FOUND)
    (asserts! (not (get verified achievement)) ERR-ALREADY-CLAIMED)
    
    (let (
      (base-reward (calculate-base-reward (get achievement-type achievement)))
      (category-multiplier (get-skill-multiplier (get skill-category achievement)))
      (final-reward (/ (* base-reward category-multiplier) u100))
    )
      ;; Mark achievement as verified
      (map-set achievements achievement-key 
        (merge achievement {verified: true, tokens-awarded: final-reward})
      )
      
      ;; Mint and transfer tokens
      (unwrap-panic (ft-mint? lifelearn-token final-reward user))
      
      ;; Update user profile
      (update-user-profile user final-reward)
      
      ;; Update learning streak
      (update-learning-streak user current-time)
      
      ;; Update skill progress
      (update-skill-progress user (get skill-category achievement))
      
      ;; Update global stats
      (var-set total-achievements (+ (var-get total-achievements) u1))
      
      (ok final-reward)
    )
  )
)

;; Claim streak bonuses
(define-public (claim-streak-bonus)
  (let (
    (user tx-sender)
    (streak-data (unwrap! (map-get? learning-streaks user) ERR-USER-NOT-REGISTERED))
    (current-streak (get current-streak streak-data))
  )
    (asserts! (var-get contract-active) ERR-NOT-FOUND)
    (asserts! (>= current-streak u7) ERR-INVALID-STREAK)
    
    (let (
      (bonus-amount (calculate-streak-bonus current-streak))
    )
      (asserts! (> bonus-amount u0) ERR-INVALID-AMOUNT)
      
      ;; Mint bonus tokens
      (unwrap-panic (ft-mint? lifelearn-token bonus-amount user))
      
      ;; Update streak bonuses claimed
      (map-set learning-streaks user 
        (merge streak-data {
          streak-bonuses-claimed: (+ (get streak-bonuses-claimed streak-data) u1)
        })
      )
      
      ;; Update user profile
      (update-user-profile user bonus-amount)
      
      (ok bonus-amount)
    )
  )
)

;; Transfer tokens between users
(define-public (transfer (amount uint) (from principal) (to principal) (memo (optional (buff 34))))
  (begin
    (asserts! (var-get contract-active) ERR-NOT-FOUND)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (ft-transfer? lifelearn-token amount from to)
  )
)

;; Add a skill assessor (contract owner only)
(define-public (add-skill-assessor (assessor principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (map-set skill-assessors assessor true)
    (ok true)
  )
)

;; Toggle contract active status (contract owner only)
(define-public (toggle-contract-status)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (var-set contract-active (not (var-get contract-active)))
    (ok (var-get contract-active))
  )
)

;; read only functions

;; Get user profile information
(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles user)
)

;; Get user's achievement by ID
(define-read-only (get-achievement (user principal) (achievement-id uint))
  (map-get? achievements {user: user, achievement-id: achievement-id})
)

;; Get user's learning streak data
(define-read-only (get-learning-streak (user principal))
  (map-get? learning-streaks user)
)

;; Get user's skill progress for a specific category
(define-read-only (get-skill-progress (user principal) (skill-category uint))
  (map-get? skill-progress {user: user, skill-category: skill-category})
)

;; Get token balance for a user
(define-read-only (get-balance (account principal))
  (ft-get-balance lifelearn-token account)
)

;; Get total token supply
(define-read-only (get-total-supply)
  (ft-get-supply lifelearn-token)
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-achievements: (var-get total-achievements),
    total-registered-users: (var-get total-registered-users),
    contract-active: (var-get contract-active),
    total-supply: (ft-get-supply lifelearn-token)
  }
)

;; Check if user is registered
(define-read-only (is-user-registered (user principal))
  (is-some (map-get? user-profiles user))
)

;; Get token name
(define-read-only (get-name)
  (ok "LifeLearn Token")
)

;; Get token symbol
(define-read-only (get-symbol)
  (ok "LLT")
)

;; Get token decimals
(define-read-only (get-decimals)
  (ok u6)
)

;; Get token URI
(define-read-only (get-token-uri)
  (ok (some "https://lifelearn.token/metadata"))
)

;; private functions

;; Update user profile after earning tokens
(define-private (update-user-profile (user principal) (tokens-earned uint))
  (let (
    (current-profile (unwrap-panic (map-get? user-profiles user)))
    (current-time stacks-block-height)
  )
    (map-set user-profiles user 
      (merge current-profile {
        total-achievements: (+ (get total-achievements current-profile) u1),
        total-tokens-earned: (+ (get total-tokens-earned current-profile) tokens-earned),
        last-activity: current-time,
        skill-points: (+ (get skill-points current-profile) u1)
      })
    )
  )
)

;; Update learning streak information
(define-private (update-learning-streak (user principal) (current-time uint))
  (let (
    (streak-data (unwrap-panic (map-get? learning-streaks user)))
    (last-activity (get last-activity streak-data))
    (time-diff (- current-time last-activity))
    ;; Assume 1 day = 86400 seconds, streak continues if within 2 days
    (streak-continues (<= time-diff u172800))
  )
    (if streak-continues
      (let (
        (new-streak (+ (get current-streak streak-data) u1))
        (new-longest (max-uint new-streak (get longest-streak streak-data)))
      )
        (map-set learning-streaks user 
          (merge streak-data {
            current-streak: new-streak,
            longest-streak: new-longest,
            last-activity: current-time
          })
        )
      )
      ;; Reset streak if too much time has passed
      (map-set learning-streaks user 
        (merge streak-data {
          current-streak: u1,
          last-activity: current-time
        })
      )
    )
  )
)

;; Update skill progress for a category
(define-private (update-skill-progress (user principal) (skill-category uint))
  (let (
    (progress-key {user: user, skill-category: skill-category})
    (current-progress (default-to {total-achievements: u0, skill-level: u0, last-updated: u0} 
                                  (map-get? skill-progress progress-key)))
    (new-total (+ (get total-achievements current-progress) u1))
    (new-level (calculate-skill-level new-total))
    (current-time stacks-block-height)
  )
    (map-set skill-progress progress-key {
      total-achievements: new-total,
      skill-level: new-level,
      last-updated: current-time
    })
  )
)

;; Calculate base reward amount based on achievement type
(define-private (calculate-base-reward (achievement-type uint))
  (if (is-eq achievement-type ACHIEVEMENT-COURSE-COMPLETION)
    COURSE-REWARD
    (if (is-eq achievement-type ACHIEVEMENT-CERTIFICATION)
      CERTIFICATION-REWARD
      (if (is-eq achievement-type ACHIEVEMENT-SKILL-ASSESSMENT)
        SKILL-ASSESSMENT-REWARD
        (if (is-eq achievement-type ACHIEVEMENT-PROJECT-COMPLETION)
          PROJECT-REWARD
          (if (is-eq achievement-type ACHIEVEMENT-MENTORSHIP)
            MENTORSHIP-REWARD
            u0
          )
        )
      )
    )
  )
)

;; Get skill category multiplier
(define-private (get-skill-multiplier (skill-category uint))
  (if (is-eq skill-category SKILL-TECHNICAL)
    TECHNICAL-MULTIPLIER
    (if (is-eq skill-category SKILL-CREATIVE)
      CREATIVE-MULTIPLIER
      (if (is-eq skill-category SKILL-LEADERSHIP)
        LEADERSHIP-MULTIPLIER
        (if (is-eq skill-category SKILL-COMMUNICATION)
          COMMUNICATION-MULTIPLIER
          (if (is-eq skill-category SKILL-ANALYTICAL)
            ANALYTICAL-MULTIPLIER
            u100
          )
        )
      )
    )
  )
)

;; Calculate streak bonus amount
(define-private (calculate-streak-bonus (streak uint))
  (if (>= streak u365)
    STREAK-365-BONUS
    (if (>= streak u90)
      STREAK-90-BONUS
      (if (>= streak u30)
        STREAK-30-BONUS
        (if (>= streak u7)
          STREAK-7-BONUS
          u0
        )
      )
    )
  )
)

;; Calculate skill level based on total achievements
(define-private (calculate-skill-level (achievement-count uint))
  (if (>= achievement-count u50)
    u5  ;; Master
    (if (>= achievement-count u25)
      u4  ;; Expert
      (if (>= achievement-count u10)
        u3  ;; Advanced
        (if (>= achievement-count u5)
          u2  ;; Intermediate
          u1  ;; Beginner
        )
      )
    )
  )
)

;; Validate achievement type
(define-private (is-valid-achievement-type (achievement-type uint))
  (or 
    (is-eq achievement-type ACHIEVEMENT-COURSE-COMPLETION)
    (is-eq achievement-type ACHIEVEMENT-CERTIFICATION)
    (is-eq achievement-type ACHIEVEMENT-SKILL-ASSESSMENT)
    (is-eq achievement-type ACHIEVEMENT-PROJECT-COMPLETION)
    (is-eq achievement-type ACHIEVEMENT-MENTORSHIP)
  )
)

;; Validate skill category
(define-private (is-valid-skill-category (skill-category uint))
  (or 
    (is-eq skill-category SKILL-TECHNICAL)
    (is-eq skill-category SKILL-CREATIVE)
    (is-eq skill-category SKILL-LEADERSHIP)
    (is-eq skill-category SKILL-COMMUNICATION)
    (is-eq skill-category SKILL-ANALYTICAL)
  )
)

;; Helper function to get maximum of two uints
(define-private (max-uint (a uint) (b uint))
  (if (>= a b) a b)
)

