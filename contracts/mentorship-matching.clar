;; Mentorship Matching Contract
;; Handles youth and mentor registration, verification, and intelligent pairing for youth development

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u500))
(define-constant ERR-YOUTH-NOT-FOUND (err u501))
(define-constant ERR-MENTOR-NOT-FOUND (err u502))
(define-constant ERR-INVALID-PARAMETERS (err u503))
(define-constant ERR-ALREADY-MATCHED (err u504))
(define-constant ERR-MATCH-NOT-FOUND (err u505))
(define-constant ERR-ALREADY-REGISTERED (err u506))
(define-constant ERR-AGE-RESTRICTION (err u507))
(define-constant MIN-YOUTH-AGE u13)
(define-constant MAX-YOUTH-AGE u24)
(define-constant MIN-MENTOR-AGE u21)
(define-constant MIN-RATING u1)
(define-constant MAX-RATING u5)

;; Data Variables
(define-data-var next-youth-id uint u1)
(define-data-var next-mentor-id uint u1)
(define-data-var next-match-id uint u1)
(define-data-var total-youth uint u0)
(define-data-var total-mentors uint u0)
(define-data-var active-matches uint u0)
(define-data-var successful-matches uint u0)

;; Data Maps
(define-map youth-profiles principal {
  youth-id: uint,
  name: (string-utf8 100),
  age: uint,
  grade-level: (optional uint), ;; School grade or "graduated"
  interests: (list 8 (string-ascii 40)), ;; "academics", "sports", "arts", "technology", etc.
  career-goals: (list 5 (string-ascii 50)), ;; "medicine", "engineering", "business", etc.
  development-areas: (list 6 (string-ascii 40)), ;; "leadership", "communication", "study-skills"
  current-challenges: (list 4 (string-utf8 100)),
  preferred-mentor-type: (string-ascii 30), ;; "professional", "academic", "peer", "any"
  availability: (list 7 bool), ;; Days of week
  time-preferences: (list 3 (string-ascii 20)), ;; "morning", "afternoon", "evening"
  meeting-format: (string-ascii 20), ;; "in-person", "virtual", "both"
  location: (string-utf8 200),
  guardian-contact: (optional (string-utf8 200)), ;; Required for minors
  school-organization: (optional (string-utf8 100)),
  current-matches: uint,
  completed-goals: uint,
  total-sessions: uint,
  join-date: uint,
  is-active: bool
})

(define-map mentor-profiles principal {
  mentor-id: uint,
  name: (string-utf8 100),
  age: uint,
  profession: (string-utf8 100),
  expertise-areas: (list 8 (string-ascii 40)), ;; Areas of knowledge/skill
  industries: (list 5 (string-ascii 50)), ;; Professional industries
  education-level: (string-ascii 30), ;; "high-school", "bachelor", "master", "doctorate"
  mentoring-experience: uint, ;; Years of mentoring experience
  youth-age-preference: { min: uint, max: uint },
  mentoring-style: (string-ascii 30), ;; "structured", "casual", "project-based", "flexible"
  development-focus: (list 6 (string-ascii 40)), ;; What they help youth develop
  availability: (list 7 bool),
  time-preferences: (list 3 (string-ascii 20)),
  meeting-format: (string-ascii 20),
  location: (string-utf8 200),
  max-mentees: uint,
  background-verified: bool,
  training-completed: bool,
  mentor-rating: uint, ;; 1-5 scale
  total-mentees: uint,
  successful-completions: uint,
  total-hours: uint,
  join-date: uint,
  is-active: bool
})

(define-map mentorship-relationships uint {
  match-id: uint,
  mentor: principal,
  youth: principal,
  matching-score: uint, ;; Compatibility score 0-100
  mentorship-type: (string-ascii 30), ;; "academic", "career", "life-skills", "comprehensive"
  focus-areas: (list 5 (string-ascii 40)),
  goals: (list 8 (string-utf8 150)), ;; Collaborative goals
  start-date: uint,
  planned-duration: uint, ;; Weeks
  status: (string-ascii 20), ;; "active", "paused", "completed", "terminated"
  meeting-frequency: (string-ascii 20), ;; "weekly", "bi-weekly", "monthly"
  progress-rating: (optional uint), ;; Overall progress 1-5
  mentor-satisfaction: (optional uint),
  youth-satisfaction: (optional uint),
  guardian-approval: bool, ;; Required for minors
  total-meetings: uint,
  goals-achieved: uint,
  last-meeting: (optional uint)
})

(define-map mentor-verifications principal {
  verified-by: principal,
  verification-type: (string-ascii 30), ;; "background", "professional", "character"
  verification-status: bool,
  verification-score: uint,
  notes: (string-utf8 300),
  verification-date: uint,
  expiry-date: uint
})

(define-map youth-guardian-approvals { youth: principal, mentor: principal } {
  guardian-name: (string-utf8 100),
  approval-status: bool,
  approval-date: uint,
  conditions: (optional (string-utf8 300)),
  emergency-contact: (string-utf8 200)
})

(define-map mentorship-applications { youth: principal, mentor: principal } {
  application-date: uint,
  youth-interest-level: uint, ;; 1-5 scale
  mentor-interest-level: uint,
  proposed-goals: (list 5 (string-utf8 150)),
  proposed-schedule: (string-utf8 200),
  status: (string-ascii 20), ;; "pending", "accepted", "declined", "expired"
  decision-date: (optional uint)
})

;; Private Functions
(define-private (calculate-compatibility (mentor principal) (youth principal))
  (let (
    (mentor-profile (map-get? mentor-profiles mentor))
    (youth-profile (map-get? youth-profiles youth))
  )
    (match mentor-profile
      some-mentor
      (match youth-profile
        some-youth
        (let (
          (interest-match (calculate-interest-alignment mentor youth))
          (availability-match (calculate-availability-overlap mentor youth))
          (age-compatibility (calculate-age-compatibility some-mentor some-youth))
          (location-match (calculate-location-proximity mentor youth))
          (style-match (calculate-mentoring-style-fit some-mentor some-youth))
        )
          (+ (* interest-match u30) ;; 30% weight on interest alignment
             (* availability-match u25) ;; 25% weight on availability
             (* age-compatibility u20) ;; 20% weight on age compatibility
             (* location-match u15) ;; 15% weight on location
             (* style-match u10)) ;; 10% weight on mentoring style
        )
        u0
      )
      u0
    )
  )
)

(define-private (calculate-interest-alignment (mentor principal) (youth principal))
  ;; Simplified calculation - in practice would compare interest lists
  u75
)

(define-private (calculate-availability-overlap (mentor principal) (youth principal))
  ;; Simplified calculation - would compare availability schedules
  u80
)

(define-private (calculate-age-compatibility (mentor-profile (tuple (mentor-id uint) (name (string-utf8 100)) (age uint) (profession (string-utf8 100)) (expertise-areas (list 8 (string-ascii 40))) (industries (list 5 (string-ascii 50))) (education-level (string-ascii 30)) (mentoring-experience uint) (youth-age-preference (tuple (min uint) (max uint))) (mentoring-style (string-ascii 30)) (development-focus (list 6 (string-ascii 40))) (availability (list 7 bool)) (time-preferences (list 3 (string-ascii 20))) (meeting-format (string-ascii 20)) (location (string-utf8 200)) (max-mentees uint) (background-verified bool) (training-completed bool) (mentor-rating uint) (total-mentees uint) (successful-completions uint) (total-hours uint) (join-date uint) (is-active bool))) (youth-profile (tuple (youth-id uint) (name (string-utf8 100)) (age uint) (grade-level (optional uint)) (interests (list 8 (string-ascii 40))) (career-goals (list 5 (string-ascii 50))) (development-areas (list 6 (string-ascii 40))) (current-challenges (list 4 (string-utf8 100))) (preferred-mentor-type (string-ascii 30)) (availability (list 7 bool)) (time-preferences (list 3 (string-ascii 20))) (meeting-format (string-ascii 20)) (location (string-utf8 200)) (guardian-contact (optional (string-utf8 200))) (school-organization (optional (string-utf8 100))) (current-matches uint) (completed-goals uint) (total-sessions uint) (join-date uint) (is-active bool))))
  (let (
    (youth-age (get age youth-profile))
    (mentor-preference (get youth-age-preference mentor-profile))
    (min-age (get min mentor-preference))
    (max-age (get max mentor-preference))
  )
    (if (and (>= youth-age min-age) (<= youth-age max-age))
      u100
      u30 ;; Lower compatibility if outside preferred range
    )
  )
)

(define-private (calculate-location-proximity (mentor principal) (youth principal))
  ;; Simplified - in practice would use geographic distance
  u70
)

(define-private (calculate-mentoring-style-fit (mentor-profile (tuple (mentor-id uint) (name (string-utf8 100)) (age uint) (profession (string-utf8 100)) (expertise-areas (list 8 (string-ascii 40))) (industries (list 5 (string-ascii 50))) (education-level (string-ascii 30)) (mentoring-experience uint) (youth-age-preference (tuple (min uint) (max uint))) (mentoring-style (string-ascii 30)) (development-focus (list 6 (string-ascii 40))) (availability (list 7 bool)) (time-preferences (list 3 (string-ascii 20))) (meeting-format (string-ascii 20)) (location (string-utf8 200)) (max-mentees uint) (background-verified bool) (training-completed bool) (mentor-rating uint) (total-mentees uint) (successful-completions uint) (total-hours uint) (join-date uint) (is-active bool))) (youth-profile (tuple (youth-id uint) (name (string-utf8 100)) (age uint) (grade-level (optional uint)) (interests (list 8 (string-ascii 40))) (career-goals (list 5 (string-ascii 50))) (development-areas (list 6 (string-ascii 40))) (current-challenges (list 4 (string-utf8 100))) (preferred-mentor-type (string-ascii 30)) (availability (list 7 bool)) (time-preferences (list 3 (string-ascii 20))) (meeting-format (string-ascii 20)) (location (string-utf8 200)) (guardian-contact (optional (string-utf8 200))) (school-organization (optional (string-utf8 100))) (current-matches uint) (completed-goals uint) (total-sessions uint) (join-date uint) (is-active bool))))
  (let (
    (mentor-style (get mentoring-style mentor-profile))
    (youth-preference (get preferred-mentor-type youth-profile))
  )
    (if (or (is-eq youth-preference "any")
            (is-eq mentor-style "flexible"))
      u90
      u60 ;; Moderate fit for specific preferences
    )
  )
)

(define-private (is-mentor-available (mentor principal))
  (match (map-get? mentor-profiles mentor)
    mentor-profile
    (< (get total-mentees mentor-profile) (get max-mentees mentor-profile))
    false
  )
)

;; Public Functions

;; Register as a youth participant
(define-public (register-youth (name (string-utf8 100))
                              (age uint)
                              (grade-level (optional uint))
                              (interests (list 8 (string-ascii 40)))
                              (career-goals (list 5 (string-ascii 50)))
                              (development-areas (list 6 (string-ascii 40)))
                              (current-challenges (list 4 (string-utf8 100)))
                              (preferred-mentor-type (string-ascii 30))
                              (availability (list 7 bool))
                              (time-preferences (list 3 (string-ascii 20)))
                              (meeting-format (string-ascii 20))
                              (location (string-utf8 200))
                              (guardian-contact (optional (string-utf8 200)))
                              (school-organization (optional (string-utf8 100))))
  (let (
    (youth tx-sender)
    (youth-id (var-get next-youth-id))
  )
    (asserts! (is-none (map-get? youth-profiles youth)) ERR-ALREADY-REGISTERED)
    (asserts! (and (>= age MIN-YOUTH-AGE) (<= age MAX-YOUTH-AGE)) ERR-AGE-RESTRICTION)
    (asserts! (> (len interests) u0) ERR-INVALID-PARAMETERS)
    (asserts! (if (< age u18) (is-some guardian-contact) true) ERR-INVALID-PARAMETERS)
    
    (map-set youth-profiles youth {
      youth-id: youth-id,
      name: name,
      age: age,
      grade-level: grade-level,
      interests: interests,
      career-goals: career-goals,
      development-areas: development-areas,
      current-challenges: current-challenges,
      preferred-mentor-type: preferred-mentor-type,
      availability: availability,
      time-preferences: time-preferences,
      meeting-format: meeting-format,
      location: location,
      guardian-contact: guardian-contact,
      school-organization: school-organization,
      current-matches: u0,
      completed-goals: u0,
      total-sessions: u0,
      join-date: stacks-block-height,
      is-active: true
    })
    
    ;; Update counters
    (var-set next-youth-id (+ youth-id u1))
    (var-set total-youth (+ (var-get total-youth) u1))
    
    (ok youth-id)
  )
)

;; Register as a mentor
(define-public (register-mentor (name (string-utf8 100))
                               (age uint)
                               (profession (string-utf8 100))
                               (expertise-areas (list 8 (string-ascii 40)))
                               (industries (list 5 (string-ascii 50)))
                               (education-level (string-ascii 30))
                               (mentoring-experience uint)
                               (youth-age-preference { min: uint, max: uint })
                               (mentoring-style (string-ascii 30))
                               (development-focus (list 6 (string-ascii 40)))
                               (availability (list 7 bool))
                               (time-preferences (list 3 (string-ascii 20)))
                               (meeting-format (string-ascii 20))
                               (location (string-utf8 200))
                               (max-mentees uint))
  (let (
    (mentor tx-sender)
    (mentor-id (var-get next-mentor-id))
  )
    (asserts! (is-none (map-get? mentor-profiles mentor)) ERR-ALREADY-REGISTERED)
    (asserts! (>= age MIN-MENTOR-AGE) ERR-AGE-RESTRICTION)
    (asserts! (> max-mentees u0) ERR-INVALID-PARAMETERS)
    (asserts! (> (len expertise-areas) u0) ERR-INVALID-PARAMETERS)
    (asserts! (>= (get min youth-age-preference) MIN-YOUTH-AGE) ERR-INVALID-PARAMETERS)
    (asserts! (<= (get max youth-age-preference) MAX-YOUTH-AGE) ERR-INVALID-PARAMETERS)
    
    (map-set mentor-profiles mentor {
      mentor-id: mentor-id,
      name: name,
      age: age,
      profession: profession,
      expertise-areas: expertise-areas,
      industries: industries,
      education-level: education-level,
      mentoring-experience: mentoring-experience,
      youth-age-preference: youth-age-preference,
      mentoring-style: mentoring-style,
      development-focus: development-focus,
      availability: availability,
      time-preferences: time-preferences,
      meeting-format: meeting-format,
      location: location,
      max-mentees: max-mentees,
      background-verified: false,
      training-completed: false,
      mentor-rating: u3, ;; Start with neutral rating
      total-mentees: u0,
      successful-completions: u0,
      total-hours: u0,
      join-date: stacks-block-height,
      is-active: true
    })
    
    ;; Update counters
    (var-set next-mentor-id (+ mentor-id u1))
    (var-set total-mentors (+ (var-get total-mentors) u1))
    
    (ok mentor-id)
  )
)

;; Create a mentorship match
(define-public (create-mentorship (mentor principal)
                                 (youth principal)
                                 (mentorship-type (string-ascii 30))
                                 (focus-areas (list 5 (string-ascii 40)))
                                 (goals (list 8 (string-utf8 150)))
                                 (planned-duration uint)
                                 (meeting-frequency (string-ascii 20)))
  (let (
    (match-id (var-get next-match-id))
    (compatibility-score (calculate-compatibility mentor youth))
    (youth-profile (unwrap! (map-get? youth-profiles youth) ERR-YOUTH-NOT-FOUND))
  )
    (asserts! (is-some (map-get? mentor-profiles mentor)) ERR-MENTOR-NOT-FOUND)
    (asserts! (is-mentor-available mentor) ERR-ALREADY-MATCHED)
    (asserts! (> (len focus-areas) u0) ERR-INVALID-PARAMETERS)
    (asserts! (> (len goals) u0) ERR-INVALID-PARAMETERS)
    (asserts! (> planned-duration u0) ERR-INVALID-PARAMETERS)
    
    ;; Check if guardian approval required
    (let (
      (requires-guardian (< (get age youth-profile) u18))
      (has-guardian-contact (is-some (get guardian-contact youth-profile)))
    )
      (asserts! (if requires-guardian has-guardian-contact true) ERR-INVALID-PARAMETERS)
      
      ;; Create the mentorship relationship
      (map-set mentorship-relationships match-id {
        match-id: match-id,
        mentor: mentor,
        youth: youth,
        matching-score: compatibility-score,
        mentorship-type: mentorship-type,
        focus-areas: focus-areas,
        goals: goals,
        start-date: stacks-block-height,
        planned-duration: planned-duration,
        status: (if requires-guardian "pending" "active"), ;; Pending if guardian approval needed
        meeting-frequency: meeting-frequency,
        progress-rating: none,
        mentor-satisfaction: none,
        youth-satisfaction: none,
        guardian-approval: (not requires-guardian), ;; True if no guardian needed
        total-meetings: u0,
        goals-achieved: u0,
        last-meeting: none
      })
      
      ;; Update participant counts
      (match (map-get? mentor-profiles mentor)
        mentor-profile
        (map-set mentor-profiles mentor (merge mentor-profile {
          total-mentees: (+ (get total-mentees mentor-profile) u1)
        }))
        true
      )
      
      (map-set youth-profiles youth (merge youth-profile {
        current-matches: (+ (get current-matches youth-profile) u1)
      }))
      
      ;; Update global counters
      (var-set next-match-id (+ match-id u1))
      (var-set active-matches (+ (var-get active-matches) u1))
      
      (ok match-id)
    )
  )
)

;; Verify mentor (background check, etc.)
(define-public (verify-mentor (mentor principal)
                             (verification-type (string-ascii 30))
                             (verification-status bool)
                             (verification-score uint)
                             (notes (string-utf8 300))
                             (expiry-duration uint))
  (begin
    (asserts! (is-some (map-get? mentor-profiles mentor)) ERR-MENTOR-NOT-FOUND)
    (asserts! (and (>= verification-score MIN-RATING) (<= verification-score MAX-RATING)) ERR-INVALID-PARAMETERS)
    
    (map-set mentor-verifications mentor {
      verified-by: tx-sender,
      verification-type: verification-type,
      verification-status: verification-status,
      verification-score: verification-score,
      notes: notes,
      verification-date: stacks-block-height,
      expiry-date: (+ stacks-block-height expiry-duration)
    })
    
    ;; Update mentor profile if background verification
    (if (and verification-status (is-eq verification-type "background"))
      (begin
        (match (map-get? mentor-profiles mentor)
          mentor-profile
          (map-set mentor-profiles mentor (merge mentor-profile {
            background-verified: true
          }))
          true
        )
        (ok true)
      )
      (ok true)
    )
  )
)

;; Guardian approval for mentorship
(define-public (guardian-approve-mentorship (youth principal)
                                           (mentor principal)
                                           (guardian-name (string-utf8 100))
                                           (approval-status bool)
                                           (conditions (optional (string-utf8 300)))
                                           (emergency-contact (string-utf8 200)))
  (begin
    (asserts! (is-some (map-get? youth-profiles youth)) ERR-YOUTH-NOT-FOUND)
    (asserts! (is-some (map-get? mentor-profiles mentor)) ERR-MENTOR-NOT-FOUND)
    
    (map-set youth-guardian-approvals { youth: youth, mentor: mentor } {
      guardian-name: guardian-name,
      approval-status: approval-status,
      approval-date: stacks-block-height,
      conditions: conditions,
      emergency-contact: emergency-contact
    })
    
    ;; If approved, activate any pending mentorship
    (if approval-status
      ;; Find and activate matching mentorship - simplified for now
      (ok true)
      (ok true)
    )
  )
)

;; Rate a mentorship relationship
(define-public (rate-mentorship (match-id uint) (rating uint) (is-mentor bool))
  (let (
    (rater tx-sender)
    (relationship (unwrap! (map-get? mentorship-relationships match-id) ERR-MATCH-NOT-FOUND))
  )
    (asserts! (and (>= rating MIN-RATING) (<= rating MAX-RATING)) ERR-INVALID-PARAMETERS)
    (asserts! (or (and is-mentor (is-eq rater (get mentor relationship)))
                  (and (not is-mentor) (is-eq rater (get youth relationship)))) ERR-NOT-AUTHORIZED)
    
    ;; Update rating based on who is rating
    (if is-mentor
      (map-set mentorship-relationships match-id (merge relationship {
        mentor-satisfaction: (some rating)
      }))
      (map-set mentorship-relationships match-id (merge relationship {
        youth-satisfaction: (some rating)
      }))
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-youth-profile (youth principal))
  (map-get? youth-profiles youth)
)

(define-read-only (get-mentor-profile (mentor principal))
  (map-get? mentor-profiles mentor)
)

(define-read-only (get-mentorship-relationship (match-id uint))
  (map-get? mentorship-relationships match-id)
)

(define-read-only (get-mentor-verification (mentor principal))
  (map-get? mentor-verifications mentor)
)

(define-read-only (get-guardian-approval (youth principal) (mentor principal))
  (map-get? youth-guardian-approvals { youth: youth, mentor: mentor })
)

(define-read-only (get-compatibility-score (mentor principal) (youth principal))
  (calculate-compatibility mentor youth)
)

(define-read-only (get-system-stats)
  {
    total-youth: (var-get total-youth),
    total-mentors: (var-get total-mentors),
    active-matches: (var-get active-matches),
    successful-matches: (var-get successful-matches)
  }
)
