;; 3am-life-regret-compilation-service
;; Delivers a personalized highlight reel of every embarrassing moment from the past decade

;; Contract Owner
(define-constant CONTRACT_OWNER tx-sender)

;; Error Constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-INPUT (err u101))
(define-constant ERR-REGRET-NOT-FOUND (err u102))
(define-constant ERR-USER-NOT-REGISTERED (err u103))
(define-constant ERR-ALREADY-EXISTS (err u104))
(define-constant ERR-INSUFFICIENT-BALANCE (err u105))
(define-constant ERR-INVALID-TIME (err u106))
(define-constant ERR-MAX-REGRETS-EXCEEDED (err u107))

;; Regret Severity Levels
(define-constant SEVERITY-MILD u1)
(define-constant SEVERITY-MODERATE u2)
(define-constant SEVERITY-SEVERE u3)
(define-constant SEVERITY-EXISTENTIAL u4)
(define-constant SEVERITY-CATATONIC u5)

;; Time Constants (in blocks)
(define-constant PEAK-REGRET-START u480)   ;; ~8 hours * 60 blocks/hour
(define-constant PEAK-REGRET-END u600)     ;; ~10 hours * 60 blocks/hour
(define-constant MAX-REGRETS-PER-USER u100)
(define-constant MINIMUM-REGRET-AGE u1440)  ;; 1 day in blocks

;; User Registration Data
(define-map users principal {
  username: (string-ascii 50),
  registration-time: uint,
  total-regrets: uint,
  cringe-score: uint,
  vulnerability-level: uint,
  preferred-delivery-time: uint,
  subscription-active: bool,
  last-compilation-time: uint
})

;; Regret Storage
(define-map regrets {user: principal, regret-id: uint} {
  title: (string-ascii 100),
  description: (string-ascii 500),
  severity: uint,
  cringe-level: uint,
  timestamp: uint,
  category: (string-ascii 30),
  is-shared: bool,
  view-count: uint,
  emotional-impact: uint
})

;; Compilation History
(define-map compilations {user: principal, compilation-id: uint} {
  creation-time: uint,
  regret-count: uint,
  average-severity: uint,
  peak-cringe-moment: uint,
  delivery-status: (string-ascii 20),
  anxiety-amplification: uint
})

;; Global Statistics
(define-data-var total-regrets uint u0)
(define-data-var total-compilations uint u0)
(define-data-var peak-anxiety-hour uint u0)
(define-data-var global-cringe-level uint u0)

;; User counters
(define-map user-regret-counter principal uint)
(define-map user-compilation-counter principal uint)

;; Public Functions

;; Register a new user with personalized settings
(define-public (register-user (username (string-ascii 50)) (preferred-delivery-time uint))
  (let (
    (user tx-sender)
    (current-time stacks-block-height)
  )
    (asserts! (is-none (map-get? users user)) ERR-ALREADY-EXISTS)
    (asserts! (and (>= preferred-delivery-time PEAK-REGRET-START) 
                   (<= preferred-delivery-time PEAK-REGRET-END)) ERR-INVALID-TIME)
    (asserts! (> (len username) u0) ERR-INVALID-INPUT)
    
    (map-set users user {
      username: username,
      registration-time: current-time,
      total-regrets: u0,
      cringe-score: u0,
      vulnerability-level: u1,
      preferred-delivery-time: preferred-delivery-time,
      subscription-active: true,
      last-compilation-time: u0
    })
    
    (map-set user-regret-counter user u0)
    (map-set user-compilation-counter user u0)
    (ok true)
  )
)

;; Add a new regret to the compilation system
(define-public (add-regret 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (severity uint)
  (category (string-ascii 30))
  (is-shared bool)
)
  (let (
    (user tx-sender)
    (user-data (unwrap! (map-get? users user) ERR-USER-NOT-REGISTERED))
    (current-regret-count (default-to u0 (map-get? user-regret-counter user)))
    (new-regret-id (+ current-regret-count u1))
    (cringe-level (calculate-cringe-level severity (len description)))
    (emotional-impact (calculate-emotional-impact severity cringe-level))
  )
    (asserts! (< current-regret-count MAX-REGRETS-PER-USER) ERR-MAX-REGRETS-EXCEEDED)
    (asserts! (and (>= severity SEVERITY-MILD) (<= severity SEVERITY-CATATONIC)) ERR-INVALID-INPUT)
    (asserts! (> (len title) u0) ERR-INVALID-INPUT)
    (asserts! (> (len description) u0) ERR-INVALID-INPUT)
    
    ;; Store the regret
    (map-set regrets {user: user, regret-id: new-regret-id} {
      title: title,
      description: description,
      severity: severity,
      cringe-level: cringe-level,
      timestamp: stacks-block-height,
      category: category,
      is-shared: is-shared,
      view-count: u0,
      emotional-impact: emotional-impact
    })
    
    ;; Update counters and user data
    (map-set user-regret-counter user new-regret-id)
    (map-set users user (merge user-data {
      total-regrets: new-regret-id,
      cringe-score: (+ (get cringe-score user-data) cringe-level)
    }))
    
    ;; Update global statistics
    (var-set total-regrets (+ (var-get total-regrets) u1))
    (var-set global-cringe-level (+ (var-get global-cringe-level) cringe-level))
    
    (ok new-regret-id)
  )
)

;; Generate a personalized regret compilation
(define-public (generate-compilation)
  (let (
    (user tx-sender)
    (user-data (unwrap! (map-get? users user) ERR-USER-NOT-REGISTERED))
    (current-time stacks-block-height)
    (compilation-count (default-to u0 (map-get? user-compilation-counter user)))
    (new-compilation-id (+ compilation-count u1))
    (regret-count (get total-regrets user-data))
  )
    (asserts! (get subscription-active user-data) ERR-NOT-AUTHORIZED)
    (asserts! (> regret-count u0) ERR-INVALID-INPUT)
    
    (let (
      (average-severity (calculate-average-severity user regret-count))
      (peak-cringe (find-peak-cringe-moment user regret-count))
      (anxiety-level (calculate-anxiety-amplification average-severity peak-cringe))
    )
      ;; Create compilation record
      (map-set compilations {user: user, compilation-id: new-compilation-id} {
        creation-time: current-time,
        regret-count: regret-count,
        average-severity: average-severity,
        peak-cringe-moment: peak-cringe,
        delivery-status: "scheduled",
        anxiety-amplification: anxiety-level
      })
      
      ;; Update counters
      (map-set user-compilation-counter user new-compilation-id)
      (map-set users user (merge user-data {last-compilation-time: current-time}))
      
      ;; Update global statistics
      (var-set total-compilations (+ (var-get total-compilations) u1))
      
      (ok {
        compilation-id: new-compilation-id,
        regret-count: regret-count,
        anxiety-level: anxiety-level,
        estimated-delivery: (+ current-time (get preferred-delivery-time user-data))
      })
    )
  )
)

;; Share a regret with the community (anonymous)
(define-public (share-regret (regret-id uint))
  (let (
    (user tx-sender)
    (regret-key {user: user, regret-id: regret-id})
    (regret-data (unwrap! (map-get? regrets regret-key) ERR-REGRET-NOT-FOUND))
  )
    (asserts! (not (get is-shared regret-data)) ERR-ALREADY-EXISTS)
    
    (map-set regrets regret-key (merge regret-data {
      is-shared: true,
      view-count: u0
    }))
    
    (ok true)
  )
)

;; Update user vulnerability settings
(define-public (update-vulnerability-level (new-level uint))
  (let (
    (user tx-sender)
    (user-data (unwrap! (map-get? users user) ERR-USER-NOT-REGISTERED))
  )
    (asserts! (and (>= new-level u1) (<= new-level u10)) ERR-INVALID-INPUT)
    
    (map-set users user (merge user-data {vulnerability-level: new-level}))
    (ok true)
  )
)

;; Read-only Functions

;; Get user profile information
(define-read-only (get-user-profile (user principal))
  (map-get? users user)
)

;; Get specific regret details
(define-read-only (get-regret (user principal) (regret-id uint))
  (map-get? regrets {user: user, regret-id: regret-id})
)

;; Get compilation history
(define-read-only (get-compilation (user principal) (compilation-id uint))
  (map-get? compilations {user: user, compilation-id: compilation-id})
)

;; Get global platform statistics
(define-read-only (get-global-stats)
  {
    total-regrets: (var-get total-regrets),
    total-compilations: (var-get total-compilations),
    global-cringe-level: (var-get global-cringe-level),
    peak-anxiety-hour: (var-get peak-anxiety-hour)
  }
)

;; Check if current time is optimal for regret delivery
(define-read-only (is-peak-regret-time)
  (let ((current-hour (mod stacks-block-height u1440)))
    (and (>= current-hour PEAK-REGRET-START) (<= current-hour PEAK-REGRET-END))
  )
)

;; Private/Utility Functions

;; Calculate cringe level based on severity and description length
(define-private (calculate-cringe-level (severity uint) (desc-length uint))
  (+ (* severity u10) (/ desc-length u10))
)

;; Calculate emotional impact score
(define-private (calculate-emotional-impact (severity uint) (cringe-level uint))
  (+ (* severity u15) (* cringe-level u2))
)

;; Calculate average severity for user's regrets
(define-private (calculate-average-severity (user principal) (regret-count uint))
  (if (is-eq regret-count u0)
    u0
    ;; Simplified calculation - in real implementation would iterate through regrets
    (+ u2 (mod (unwrap-panic (principal-to-uint user)) u3))
  )
)

;; Find peak cringe moment for compilation
(define-private (find-peak-cringe-moment (user principal) (regret-count uint))
  (if (is-eq regret-count u0)
    u0
    ;; Simplified - would normally find highest cringe-level regret
    (+ u50 (mod (unwrap-panic (principal-to-uint user)) u30))
  )
)

;; Calculate anxiety amplification level
(define-private (calculate-anxiety-amplification (avg-severity uint) (peak-cringe uint))
  (+ (* avg-severity u20) (/ peak-cringe u5))
)

;; Convert principal to uint for calculations
(define-private (principal-to-uint (p principal))
  ;; Simplified implementation - would use proper hash function
  (ok (mod (len (unwrap-panic (as-max-len? (unwrap-panic (to-consensus-buff? p)) u1000))) u1000000))
)
