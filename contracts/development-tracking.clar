;; Development Tracking Contract
;; Manages goal setting, activity logging, achievement tracking, and resource management for youth development

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u600))
(define-constant ERR-GOAL-NOT-FOUND (err u601))
(define-constant ERR-SESSION-NOT-FOUND (err u602))
(define-constant ERR-INVALID-PARAMETERS (err u603))
(define-constant ERR-RESOURCE-NOT-FOUND (err u604))
(define-constant ERR-ACHIEVEMENT-NOT-FOUND (err u605))
(define-constant ERR-ALREADY-EXISTS (err u606))
(define-constant MIN-RATING u1)
(define-constant MAX-RATING u5)
(define-constant MAX-GOAL-DURATION u365) ;; Maximum 365 days for a goal

;; Data Variables
(define-data-var next-goal-id uint u1)
(define-data-var next-session-id uint u1)
(define-data-var next-resource-id uint u1)
(define-data-var next-achievement-id uint u1)
(define-data-var total-goals uint u0)
(define-data-var completed-goals uint u0)
(define-data-var total-sessions uint u0)
(define-data-var total-development-hours uint u0)

;; Data Maps
(define-map development-goals uint {
  goal-id: uint,
  youth: principal,
  mentor: (optional principal),
  title: (string-utf8 150),
  description: (string-utf8 500),
  category: (string-ascii 40), ;; "academic", "career", "life-skills", "personal", "social"
  priority: (string-ascii 20), ;; "high", "medium", "low"
  target-date: uint,
  created-date: uint,
  status: (string-ascii 20), ;; "active", "paused", "completed", "cancelled"
  completion-date: (optional uint),
  progress-percentage: uint, ;; 0-100
  milestones: (list 10 (string-utf8 100)),
  milestones-completed: (list 10 bool),
  skills-developed: (list 8 (string-ascii 40)),
  resources-used: (list 15 uint), ;; Resource IDs
  mentor-notes: (optional (string-utf8 300)),
  youth-reflection: (optional (string-utf8 300)),
  success-rating: (optional uint) ;; 1-5 scale on goal achievement
})

(define-map mentoring-sessions uint {
  session-id: uint,
  mentorship-id: uint, ;; Reference to mentorship relationship
  mentor: principal,
  youth: principal,
  session-date: uint,
  duration: uint, ;; minutes
  session-type: (string-ascii 30), ;; "one-on-one", "group", "workshop", "project", "check-in"
  format: (string-ascii 20), ;; "in-person", "virtual", "phone"
  location: (string-utf8 200),
  goals-discussed: (list 5 uint), ;; Goal IDs
  topics-covered: (list 8 (string-ascii 50)),
  activities: (list 10 (string-utf8 100)),
  homework-assigned: (optional (string-utf8 300)),
  next-session-plan: (optional (string-utf8 200)),
  youth-engagement: uint, ;; 1-5 scale from mentor
  mentor-effectiveness: uint, ;; 1-5 scale from youth
  session-notes: (string-utf8 500),
  action-items: (list 8 (string-utf8 150)),
  resources-shared: (list 10 uint), ;; Resource IDs
  challenges-identified: (list 5 (string-utf8 100)),
  breakthroughs: (optional (string-utf8 200))
})

(define-map development-resources uint {
  resource-id: uint,
  title: (string-utf8 150),
  resource-type: (string-ascii 30), ;; "article", "video", "book", "course", "tool", "template", "exercise"
  category: (string-ascii 40), ;; Same categories as goals
  url: (optional (string-utf8 300)),
  description: (string-utf8 400),
  target-audience: (string-ascii 30), ;; "youth", "mentor", "both", "guardian"
  age-range: { min: uint, max: uint },
  difficulty-level: uint, ;; 1-5 scale
  estimated-time: uint, ;; minutes to complete
  skills-covered: (list 6 (string-ascii 40)),
  prerequisites: (list 3 (string-ascii 40)),
  created-by: principal,
  usage-count: uint,
  average-rating: uint, ;; 1-5 scale
  tags: (list 10 (string-ascii 30)),
  is-verified: bool,
  created-date: uint
})

(define-map youth-achievements uint {
  achievement-id: uint,
  title: (string-utf8 100),
  description: (string-utf8 300),
  category: (string-ascii 40),
  icon: (string-ascii 50),
  criteria: (string-utf8 400), ;; What needs to be done to earn it
  points-value: uint,
  rarity: (string-ascii 20), ;; "common", "uncommon", "rare", "epic", "legendary"
  unlock-requirements: (list 5 (string-ascii 50)),
  is-active: bool,
  created-date: uint
})

(define-map earned-achievements { youth: principal, achievement-id: uint } {
  earned-date: uint,
  mentor: (optional principal), ;; Mentor who helped achieve this
  related-goal: (optional uint), ;; Goal that led to this achievement
  session-earned: (optional uint), ;; Session where it was earned
  celebration-message: (string-utf8 200)
})

(define-map youth-progress principal {
  total-goals: uint,
  completed-goals: uint,
  active-goals: uint,
  total-sessions: uint,
  total-hours: uint,
  skill-areas: (list 12 (string-ascii 40)), ;; Skills being developed
  skill-levels: (list 12 uint), ;; Current proficiency 1-5 for each skill
  achievements-earned: uint,
  total-points: uint,
  current-streak: uint, ;; Consecutive weeks with activity
  longest-streak: uint,
  favorite-categories: (list 5 (string-ascii 40)),
  mentor-ratings-avg: uint, ;; Average mentor effectiveness rating
  engagement-score: uint, ;; Overall engagement level 1-100
  last-activity: uint,
  growth-areas: (list 6 (string-ascii 40)), ;; Areas for improvement
  strengths: (list 6 (string-ascii 40)) ;; Identified strengths
})

(define-map peer-connections { youth1: principal, youth2: principal } {
  connection-type: (string-ascii 30), ;; "study-buddy", "project-partner", "friend", "accountability"
  created-date: uint,
  shared-goals: (list 5 uint),
  shared-sessions: uint,
  connection-strength: uint, ;; 1-10 scale
  last-interaction: uint
})

;; Private Functions
(define-private (calculate-goal-progress (goal-id uint))
  (match (map-get? development-goals goal-id)
    goal
    (let (
      (milestones (get milestones goal))
      (completed-milestones (get milestones-completed goal))
      (total-milestones (len milestones))
    )
      (if (> total-milestones u0)
        (/ (* (len (filter is-completed completed-milestones)) u100) total-milestones)
        (get progress-percentage goal) ;; Fallback to manual progress
      )
    )
    u0
  )
)

(define-private (is-completed (completed bool))
  completed
)

(define-private (update-youth-progress (youth principal) (session-duration uint) (goals-worked-on (list 5 uint)))
  (match (map-get? youth-progress youth)
    progress
    (map-set youth-progress youth (merge progress {
      total-sessions: (+ (get total-sessions progress) u1),
      total-hours: (+ (get total-hours progress) (/ session-duration u60)),
      last-activity: stacks-block-height
    }))
    ;; Initialize if first session
    (map-set youth-progress youth {
      total-goals: (len goals-worked-on),
      completed-goals: u0,
      active-goals: (len goals-worked-on),
      total-sessions: u1,
      total-hours: (/ session-duration u60),
      skill-areas: (list),
      skill-levels: (list),
      achievements-earned: u0,
      total-points: u0,
      current-streak: u1,
      longest-streak: u1,
      favorite-categories: (list),
      mentor-ratings-avg: u3,
      engagement-score: u75,
      last-activity: stacks-block-height,
      growth-areas: (list),
      strengths: (list)
    })
  )
)

(define-private (check-achievement-eligibility (youth principal) (achievement-id uint))
  (match (map-get? youth-achievements achievement-id)
    achievement
    (match (map-get? youth-progress youth)
      progress
      ;; Simplified eligibility check - in practice would be more sophisticated
      (if (is-eq (get category achievement) "milestone")
        (>= (get completed-goals progress) u3) ;; Complete 3 goals
        (if (is-eq (get category achievement) "engagement")
          (>= (get total-sessions progress) u10) ;; Attend 10 sessions
          true ;; Default eligible
        )
      )
      false
    )
    false
  )
)

;; Public Functions

;; Create a development goal
(define-public (create-goal (youth principal)
                           (mentor (optional principal))
                           (title (string-utf8 150))
                           (description (string-utf8 500))
                           (category (string-ascii 40))
                           (priority (string-ascii 20))
                           (target-days uint)
                           (milestones (list 10 (string-utf8 100)))
                           (skills-to-develop (list 8 (string-ascii 40))))
  (let (
    (goal-id (var-get next-goal-id))
    (creator tx-sender)
    (target-date (+ stacks-block-height (* target-days u144))) ;; Approximate blocks per day
  )
    (asserts! (or (is-eq creator youth) 
                  (is-eq (some creator) mentor)) ERR-NOT-AUTHORIZED)
    (asserts! (<= target-days MAX-GOAL-DURATION) ERR-INVALID-PARAMETERS)
    (asserts! (> (len milestones) u0) ERR-INVALID-PARAMETERS)
    
    (map-set development-goals goal-id {
      goal-id: goal-id,
      youth: youth,
      mentor: mentor,
      title: title,
      description: description,
      category: category,
      priority: priority,
      target-date: target-date,
      created-date: stacks-block-height,
      status: "active",
      completion-date: none,
      progress-percentage: u0,
      milestones: milestones,
      milestones-completed: (list false false false false false false false false false false),
      skills-developed: skills-to-develop,
      resources-used: (list),
      mentor-notes: none,
      youth-reflection: none,
      success-rating: none
    })
    
    ;; Update counters
    (var-set next-goal-id (+ goal-id u1))
    (var-set total-goals (+ (var-get total-goals) u1))
    
    ;; Update youth progress
    (match (map-get? youth-progress youth)
      progress
      (map-set youth-progress youth (merge progress {
        total-goals: (+ (get total-goals progress) u1),
        active-goals: (+ (get active-goals progress) u1)
      }))
      ;; Initialize progress if first goal
      (map-set youth-progress youth {
        total-goals: u1,
        completed-goals: u0,
        active-goals: u1,
        total-sessions: u0,
        total-hours: u0,
        skill-areas: skills-to-develop,
        skill-levels: (list u1 u1 u1 u1 u1 u1 u1 u1), ;; Start at beginner level
        achievements-earned: u0,
        total-points: u0,
        current-streak: u0,
        longest-streak: u0,
        favorite-categories: (list category),
        mentor-ratings-avg: u3,
        engagement-score: u50,
        last-activity: stacks-block-height,
        growth-areas: (list),
        strengths: (list)
      })
    )
    
    (ok goal-id)
  )
)

;; Log a mentoring session
(define-public (log-session (mentorship-id uint)
                           (mentor principal)
                           (youth principal)
                           (duration uint)
                           (session-type (string-ascii 30))
                           (format (string-ascii 20))
                           (location (string-utf8 200))
                           (goals-discussed (list 5 uint))
                           (topics-covered (list 8 (string-ascii 50)))
                           (activities (list 10 (string-utf8 100)))
                           (session-notes (string-utf8 500))
                           (action-items (list 8 (string-utf8 150))))
  (let (
    (session-id (var-get next-session-id))
    (logger tx-sender)
  )
    (asserts! (or (is-eq logger mentor) (is-eq logger youth)) ERR-NOT-AUTHORIZED)
    (asserts! (> duration u0) ERR-INVALID-PARAMETERS)
    (asserts! (> (len topics-covered) u0) ERR-INVALID-PARAMETERS)
    
    (map-set mentoring-sessions session-id {
      session-id: session-id,
      mentorship-id: mentorship-id,
      mentor: mentor,
      youth: youth,
      session-date: stacks-block-height,
      duration: duration,
      session-type: session-type,
      format: format,
      location: location,
      goals-discussed: goals-discussed,
      topics-covered: topics-covered,
      activities: activities,
      homework-assigned: none,
      next-session-plan: none,
      youth-engagement: u3, ;; Default neutral rating
      mentor-effectiveness: u3,
      session-notes: session-notes,
      action-items: action-items,
      resources-shared: (list),
      challenges-identified: (list),
      breakthroughs: none
    })
    
    ;; Update counters
    (var-set next-session-id (+ session-id u1))
    (var-set total-sessions (+ (var-get total-sessions) u1))
    (var-set total-development-hours (+ (var-get total-development-hours) (/ duration u60)))
    
    ;; Update youth progress
    (update-youth-progress youth duration goals-discussed)
    
    (ok session-id)
  )
)

;; Update goal milestone completion
(define-public (complete-milestone (goal-id uint) (milestone-index uint))
  (let (
    (goal (unwrap! (map-get? development-goals goal-id) ERR-GOAL-NOT-FOUND))
    (updater tx-sender)
  )
    (asserts! (or (is-eq updater (get youth goal))
                  (is-eq (some updater) (get mentor goal))) ERR-NOT-AUTHORIZED)
    (asserts! (< milestone-index (len (get milestones goal))) ERR-INVALID-PARAMETERS)
    
    ;; Update the milestone completion status
    (let (
      (current-completions (get milestones-completed goal))
      (new-completions (unwrap! (replace-at? current-completions milestone-index true) ERR-INVALID-PARAMETERS))
    )
      (map-set development-goals goal-id (merge goal {
        milestones-completed: new-completions,
        progress-percentage: (calculate-goal-progress goal-id)
      }))
    )
    
    (ok true)
  )
)

;; Complete a goal
(define-public (complete-goal (goal-id uint) (success-rating uint) (youth-reflection (string-utf8 300)))
  (let (
    (goal (unwrap! (map-get? development-goals goal-id) ERR-GOAL-NOT-FOUND))
    (completer tx-sender)
  )
    (asserts! (or (is-eq completer (get youth goal))
                  (is-eq (some completer) (get mentor goal))) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= success-rating MIN-RATING) (<= success-rating MAX-RATING)) ERR-INVALID-PARAMETERS)
    
    (map-set development-goals goal-id (merge goal {
      status: "completed",
      completion-date: (some stacks-block-height),
      progress-percentage: u100,
      success-rating: (some success-rating),
      youth-reflection: (some youth-reflection)
    }))
    
    ;; Update global and youth progress
    (var-set completed-goals (+ (var-get completed-goals) u1))
    
    (match (map-get? youth-progress (get youth goal))
      progress
      (map-set youth-progress (get youth goal) (merge progress {
        completed-goals: (+ (get completed-goals progress) u1),
        active-goals: (- (get active-goals progress) u1)
      }))
      true
    )
    
    ;; Check for achievement eligibility
    (let (
      (youth (get youth goal))
    )
      ;; Check for goal completion achievement
      (if (and (>= success-rating u4)
               (is-none (map-get? earned-achievements { youth: youth, achievement-id: u1 })))
        (begin
          ;; Award first high-quality goal completion achievement
          (map-set earned-achievements { youth: youth, achievement-id: u1 } {
            earned-date: stacks-block-height,
            mentor: (get mentor goal),
            related-goal: (some goal-id),
            session-earned: none,
            celebration-message: u"Congratulations on completing your first goal with excellence!"
          })
          (ok true)
        )
        (ok true)
      )
    )
  )
)

;; Add a development resource
(define-public (add-resource (title (string-utf8 150))
                            (resource-type (string-ascii 30))
                            (category (string-ascii 40))
                            (url (optional (string-utf8 300)))
                            (description (string-utf8 400))
                            (target-audience (string-ascii 30))
                            (age-range { min: uint, max: uint })
                            (difficulty-level uint)
                            (estimated-time uint)
                            (skills-covered (list 6 (string-ascii 40)))
                            (tags (list 10 (string-ascii 30))))
  (let (
    (resource-id (var-get next-resource-id))
    (creator tx-sender)
  )
    (asserts! (and (>= difficulty-level u1) (<= difficulty-level u5)) ERR-INVALID-PARAMETERS)
    (asserts! (> estimated-time u0) ERR-INVALID-PARAMETERS)
    (asserts! (< (get min age-range) (get max age-range)) ERR-INVALID-PARAMETERS)
    
    (map-set development-resources resource-id {
      resource-id: resource-id,
      title: title,
      resource-type: resource-type,
      category: category,
      url: url,
      description: description,
      target-audience: target-audience,
      age-range: age-range,
      difficulty-level: difficulty-level,
      estimated-time: estimated-time,
      skills-covered: skills-covered,
      prerequisites: (list),
      created-by: creator,
      usage-count: u0,
      average-rating: u3,
      tags: tags,
      is-verified: false,
      created-date: stacks-block-height
    })
    
    (var-set next-resource-id (+ resource-id u1))
    (ok resource-id)
  )
)

;; Create an achievement
(define-public (create-achievement (title (string-utf8 100))
                                  (description (string-utf8 300))
                                  (category (string-ascii 40))
                                  (icon (string-ascii 50))
                                  (criteria (string-utf8 400))
                                  (points-value uint)
                                  (rarity (string-ascii 20)))
  (let (
    (achievement-id (var-get next-achievement-id))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> points-value u0) ERR-INVALID-PARAMETERS)
    
    (map-set youth-achievements achievement-id {
      achievement-id: achievement-id,
      title: title,
      description: description,
      category: category,
      icon: icon,
      criteria: criteria,
      points-value: points-value,
      rarity: rarity,
      unlock-requirements: (list),
      is-active: true,
      created-date: stacks-block-height
    })
    
    (var-set next-achievement-id (+ achievement-id u1))
    (ok achievement-id)
  )
)

;; Rate session effectiveness
(define-public (rate-session (session-id uint) (engagement-score uint) (effectiveness-score uint) (is-youth-rating bool))
  (let (
    (session (unwrap! (map-get? mentoring-sessions session-id) ERR-SESSION-NOT-FOUND))
    (rater tx-sender)
  )
    (asserts! (and (>= engagement-score MIN-RATING) (<= engagement-score MAX-RATING)) ERR-INVALID-PARAMETERS)
    (asserts! (and (>= effectiveness-score MIN-RATING) (<= effectiveness-score MAX-RATING)) ERR-INVALID-PARAMETERS)
    (asserts! (or (and is-youth-rating (is-eq rater (get youth session)))
                  (and (not is-youth-rating) (is-eq rater (get mentor session)))) ERR-NOT-AUTHORIZED)
    
    (if is-youth-rating
      (map-set mentoring-sessions session-id (merge session {
        mentor-effectiveness: effectiveness-score
      }))
      (map-set mentoring-sessions session-id (merge session {
        youth-engagement: engagement-score
      }))
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-goal (goal-id uint))
  (map-get? development-goals goal-id)
)

(define-read-only (get-session (session-id uint))
  (map-get? mentoring-sessions session-id)
)

(define-read-only (get-resource (resource-id uint))
  (map-get? development-resources resource-id)
)

(define-read-only (get-achievement (achievement-id uint))
  (map-get? youth-achievements achievement-id)
)

(define-read-only (get-youth-progress (youth principal))
  (map-get? youth-progress youth)
)

(define-read-only (get-earned-achievement (youth principal) (achievement-id uint))
  (map-get? earned-achievements { youth: youth, achievement-id: achievement-id })
)

(define-read-only (get-system-metrics)
  {
    total-goals: (var-get total-goals),
    completed-goals: (var-get completed-goals),
    total-sessions: (var-get total-sessions),
    total-development-hours: (var-get total-development-hours),
    completion-rate: (if (> (var-get total-goals) u0)
                      (/ (* (var-get completed-goals) u100) (var-get total-goals))
                      u0)
  }
)
