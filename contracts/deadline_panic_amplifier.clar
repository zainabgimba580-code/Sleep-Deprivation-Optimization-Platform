;; tomorrow-deadline-panic-amplifier
;; Calculates exactly how unprepared you are for upcoming responsibilities at optimal anxiety hours

;; Contract Owner
(define-constant CONTRACT_OWNER tx-sender)

;; Error Constants
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-INVALID-INPUT (err u201))
(define-constant ERR-DEADLINE-NOT-FOUND (err u202))
(define-constant ERR-USER-NOT-REGISTERED (err u203))
(define-constant ERR-ALREADY-EXISTS (err u204))
(define-constant ERR-DEADLINE-PASSED (err u205))
(define-constant ERR-INVALID-PANIC-LEVEL (err u206))
(define-constant ERR-MAX-DEADLINES-EXCEEDED (err u207))

;; Panic Intensity Levels
(define-constant PANIC-LEVEL-CALM u1)
(define-constant PANIC-LEVEL-CONCERNED u2)
(define-constant PANIC-LEVEL-WORRIED u3)
(define-constant PANIC-LEVEL-ANXIOUS u4)
(define-constant PANIC-LEVEL-PANICKED u5)
(define-constant PANIC-LEVEL-EXISTENTIAL-CRISIS u6)

;; Time Constants (in blocks)
(define-constant OPTIMAL-PANIC-HOURS u240)    ;; 4 hours before deadline
(define-constant MAXIMUM-PANIC-WINDOW u720)   ;; 12 hours before deadline
(define-constant PROCRASTINATION-THRESHOLD u1440) ;; 24 hours
(define-constant MAX-DEADLINES-PER-USER u50)
(define-constant BLOCKS-PER-HOUR u60)

;; Preparation Status Constants
(define-constant STATUS-NOT-STARTED u0)
(define-constant STATUS-BARELY-STARTED u1)
(define-constant STATUS-HALF-HEARTED u2)
(define-constant STATUS-MAKING-PROGRESS u3)
(define-constant STATUS-NEARLY-DONE u4)
(define-constant STATUS-COMPLETED u5)

;; User Profile Data
(define-map panic-users principal {
  username: (string-ascii 50),
  registration-time: uint,
  total-deadlines: uint,
  panic-tolerance: uint,
  procrastination-score: uint,
  productivity-rating: uint,
  preferred-panic-level: uint,
  last-panic-session: uint,
  total-completions: uint
})

;; Deadline Storage
(define-map deadlines {user: principal, deadline-id: uint} {
  title: (string-ascii 150),
  description: (string-ascii 500),
  deadline-time: uint,
  creation-time: uint,
  importance-level: uint,
  estimated-work-hours: uint,
  current-preparation: uint,
  panic-amplification: uint,
  category: (string-ascii 40),
  completion-status: uint
})

;; Panic Session Records
(define-map panic-sessions {user: principal, session-id: uint} {
  start-time: uint,
  deadline-focus: uint,
  initial-panic-level: uint,
  peak-panic-level: uint,
  productivity-burst: uint,
  tasks-completed: uint,
  motivation-generated: uint,
  session-duration: uint
})

;; Productivity Metrics
(define-map productivity-stats {user: principal, date: uint} {
  panic-driven-tasks: uint,
  normal-tasks: uint,
  panic-efficiency-ratio: uint,
  stress-level: uint,
  accomplishment-score: uint
})

;; Global Analytics
(define-data-var total-deadlines uint u0)
(define-data-var total-panic-sessions uint u0)
(define-data-var global-procrastination-index uint u0)
(define-data-var peak-productivity-hour uint u0)

;; User Counters
(define-map user-deadline-counter principal uint)
(define-map user-session-counter principal uint)

;; Public Functions

;; Register user for deadline panic amplification services
(define-public (register-panic-user 
  (username (string-ascii 50)) 
  (panic-tolerance uint)
  (preferred-panic-level uint)
)
  (let (
    (user tx-sender)
    (current-time stacks-block-height)
  )
    (asserts! (is-none (map-get? panic-users user)) ERR-ALREADY-EXISTS)
    (asserts! (and (>= panic-tolerance u1) (<= panic-tolerance u10)) ERR-INVALID-INPUT)
    (asserts! (and (>= preferred-panic-level PANIC-LEVEL-CALM) 
                   (<= preferred-panic-level PANIC-LEVEL-EXISTENTIAL-CRISIS)) ERR-INVALID-PANIC-LEVEL)
    (asserts! (> (len username) u0) ERR-INVALID-INPUT)
    
    (map-set panic-users user {
      username: username,
      registration-time: current-time,
      total-deadlines: u0,
      panic-tolerance: panic-tolerance,
      procrastination-score: u50, ;; Default moderate procrastination
      productivity-rating: u5,
      preferred-panic-level: preferred-panic-level,
      last-panic-session: u0,
      total-completions: u0
    })
    
    (map-set user-deadline-counter user u0)
    (map-set user-session-counter user u0)
    (ok true)
  )
)

;; Add a new deadline with panic amplification settings
(define-public (add-deadline
  (title (string-ascii 150))
  (description (string-ascii 500))
  (deadline-time uint)
  (importance-level uint)
  (estimated-work-hours uint)
  (category (string-ascii 40))
)
  (let (
    (user tx-sender)
    (user-data (unwrap! (map-get? panic-users user) ERR-USER-NOT-REGISTERED))
    (current-deadline-count (default-to u0 (map-get? user-deadline-counter user)))
    (new-deadline-id (+ current-deadline-count u1))
    (current-time stacks-block-height)
  )
    (asserts! (< current-deadline-count MAX-DEADLINES-PER-USER) ERR-MAX-DEADLINES-EXCEEDED)
    (asserts! (> deadline-time current-time) ERR-DEADLINE-PASSED)
    (asserts! (and (>= importance-level u1) (<= importance-level u10)) ERR-INVALID-INPUT)
    (asserts! (> (len title) u0) ERR-INVALID-INPUT)
    (asserts! (> estimated-work-hours u0) ERR-INVALID-INPUT)
    
    (let (
      (panic-amplification (calculate-panic-amplification 
                            deadline-time 
                            current-time 
                            importance-level 
                            estimated-work-hours))
    )
      ;; Store the deadline
      (map-set deadlines {user: user, deadline-id: new-deadline-id} {
        title: title,
        description: description,
        deadline-time: deadline-time,
        creation-time: current-time,
        importance-level: importance-level,
        estimated-work-hours: estimated-work-hours,
        current-preparation: STATUS-NOT-STARTED,
        panic-amplification: panic-amplification,
        category: category,
        completion-status: STATUS-NOT-STARTED
      })
      
      ;; Update counters
      (map-set user-deadline-counter user new-deadline-id)
      (map-set panic-users user (merge user-data {
        total-deadlines: new-deadline-id
      }))
      
      ;; Update global statistics
      (var-set total-deadlines (+ (var-get total-deadlines) u1))
      
      (ok new-deadline-id)
    )
  )
)

;; Start a panic-driven productivity session
(define-public (initiate-panic-session (deadline-id uint))
  (let (
    (user tx-sender)
    (user-data (unwrap! (map-get? panic-users user) ERR-USER-NOT-REGISTERED))
    (deadline-key {user: user, deadline-id: deadline-id})
    (deadline-data (unwrap! (map-get? deadlines deadline-key) ERR-DEADLINE-NOT-FOUND))
    (session-count (default-to u0 (map-get? user-session-counter user)))
    (new-session-id (+ session-count u1))
    (current-time stacks-block-height)
  )
    (asserts! (> (get deadline-time deadline-data) current-time) ERR-DEADLINE-PASSED)
    
    (let (
      (time-remaining (- (get deadline-time deadline-data) current-time))
      (initial-panic (calculate-current-panic-level 
                      time-remaining 
                      (get importance-level deadline-data)
                      (get current-preparation deadline-data)))
      (productivity-burst (calculate-productivity-burst initial-panic))
    )
      ;; Create panic session record
      (map-set panic-sessions {user: user, session-id: new-session-id} {
        start-time: current-time,
        deadline-focus: deadline-id,
        initial-panic-level: initial-panic,
        peak-panic-level: initial-panic,
        productivity-burst: productivity-burst,
        tasks-completed: u0,
        motivation-generated: (+ (* initial-panic u10) productivity-burst),
        session-duration: u0
      })
      
      ;; Update counters
      (map-set user-session-counter user new-session-id)
      (map-set panic-users user (merge user-data {last-panic-session: current-time}))
      
      ;; Update global statistics
      (var-set total-panic-sessions (+ (var-get total-panic-sessions) u1))
      
      (ok {
        session-id: new-session-id,
        panic-level: initial-panic,
        productivity-boost: productivity-burst,
        time-remaining: time-remaining,
        motivation-score: (+ (* initial-panic u10) productivity-burst)
      })
    )
  )
)

;; Update preparation progress for a deadline
(define-public (update-preparation (deadline-id uint) (new-preparation-level uint))
  (let (
    (user tx-sender)
    (deadline-key {user: user, deadline-id: deadline-id})
    (deadline-data (unwrap! (map-get? deadlines deadline-key) ERR-DEADLINE-NOT-FOUND))
  )
    (asserts! (<= new-preparation-level STATUS-COMPLETED) ERR-INVALID-INPUT)
    (asserts! (>= new-preparation-level (get current-preparation deadline-data)) ERR-INVALID-INPUT)
    
    (map-set deadlines deadline-key (merge deadline-data {
      current-preparation: new-preparation-level,
      completion-status: new-preparation-level
    }))
    
    ;; Update user completion stats if fully completed
    (if (is-eq new-preparation-level STATUS-COMPLETED)
      (let (
        (user-data (unwrap-panic (map-get? panic-users user)))
      )
        (let (
          (new-rating (+ (get productivity-rating user-data) u1))
        )
          (map-set panic-users user (merge user-data {
            total-completions: (+ (get total-completions user-data) u1),
            productivity-rating: (if (> new-rating u10) u10 new-rating)
          }))
        )
        (ok true)
      )
      (ok true)
    )
  )
)

;; Calculate optimal panic timing for maximum productivity
(define-public (get-optimal-panic-schedule (deadline-id uint))
  (let (
    (user tx-sender)
    (deadline-key {user: user, deadline-id: deadline-id})
    (deadline-data (unwrap! (map-get? deadlines deadline-key) ERR-DEADLINE-NOT-FOUND))
    (current-time stacks-block-height)
    (time-remaining (- (get deadline-time deadline-data) current-time))
  )
    (asserts! (> time-remaining u0) ERR-DEADLINE-PASSED)
    
    (let (
      (optimal-start (calculate-optimal-panic-start time-remaining))
      (peak-panic-time (calculate-peak-panic-window time-remaining))
      (recommended-sessions (calculate-recommended-sessions time-remaining))
    )
      (ok {
        optimal-panic-start: (+ current-time optimal-start),
        peak-panic-window: (+ current-time peak-panic-time),
        recommended-sessions: recommended-sessions,
        current-panic-level: (calculate-current-panic-level 
                              time-remaining 
                              (get importance-level deadline-data)
                              (get current-preparation deadline-data)),
        procrastination-danger: (if (> time-remaining PROCRASTINATION-THRESHOLD) u1 u10)
      })
    )
  )
)

;; Read-only Functions

;; Get user panic profile
(define-read-only (get-panic-profile (user principal))
  (map-get? panic-users user)
)

;; Get deadline details with panic metrics
(define-read-only (get-deadline-details (user principal) (deadline-id uint))
  (map-get? deadlines {user: user, deadline-id: deadline-id})
)

;; Get panic session history
(define-read-only (get-panic-session (user principal) (session-id uint))
  (map-get? panic-sessions {user: user, session-id: session-id})
)

;; Get global panic and productivity statistics
(define-read-only (get-global-panic-stats)
  {
    total-deadlines: (var-get total-deadlines),
    total-panic-sessions: (var-get total-panic-sessions),
    global-procrastination-index: (var-get global-procrastination-index),
    peak-productivity-hour: (var-get peak-productivity-hour)
  }
)

;; Calculate current anxiety level for user
(define-read-only (get-current-anxiety-level (user principal))
  (let (
    (user-data (map-get? panic-users user))
  )
    (match user-data
      some-data {
        base-anxiety: (get panic-tolerance some-data),
        deadline-count: (get total-deadlines some-data),
        recent-activity: (- stacks-block-height (get last-panic-session some-data)),
        calculated-anxiety: (+ 
          (get panic-tolerance some-data) 
          (/ (get total-deadlines some-data) u5))
      }
      none
    )
  )
)

;; Private/Utility Functions

;; Calculate panic amplification based on deadline proximity and importance
(define-private (calculate-panic-amplification (deadline-time uint) (current-time uint) (importance uint) (work-hours uint))
  (let (
    (time-pressure (* (/ work-hours (- deadline-time current-time)) u100))
    (importance-multiplier (* importance u15))
  )
    (+ time-pressure importance-multiplier)
  )
)

;; Calculate current panic level based on multiple factors
(define-private (calculate-current-panic-level (time-remaining uint) (importance uint) (preparation uint))
  (let (
    (time-factor (if (< time-remaining OPTIMAL-PANIC-HOURS) u6 u2))
    (importance-factor (* importance u1))
    (preparation-penalty (- u6 preparation))
    (total-panic (+ time-factor importance-factor preparation-penalty))
  )
    (if (> total-panic PANIC-LEVEL-EXISTENTIAL-CRISIS) PANIC-LEVEL-EXISTENTIAL-CRISIS total-panic)
  )
)

;; Calculate productivity burst from panic level
(define-private (calculate-productivity-burst (panic-level uint))
  (* panic-level u25)
)

;; Calculate optimal time to start panicking
(define-private (calculate-optimal-panic-start (time-remaining uint))
  (if (> time-remaining MAXIMUM-PANIC-WINDOW)
    (- time-remaining MAXIMUM-PANIC-WINDOW)
    u0
  )
)

;; Calculate peak panic window for maximum efficiency
(define-private (calculate-peak-panic-window (time-remaining uint))
  (if (> time-remaining OPTIMAL-PANIC-HOURS)
    (- time-remaining OPTIMAL-PANIC-HOURS)
    u0
  )
)

;; Calculate recommended number of panic sessions
(define-private (calculate-recommended-sessions (time-remaining uint))
  (+ u1 (/ time-remaining u1440))
)
