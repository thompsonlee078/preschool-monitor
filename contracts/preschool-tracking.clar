;; preschool-tracking
;; A comprehensive preschool monitoring system for tracking developmental milestones,
;; managing parent communications, planning activities, and assessing school readiness.

;; constants
(define-constant ERR_UNAUTHORIZED (err u1))
(define-constant ERR_CHILD_NOT_FOUND (err u2))
(define-constant ERR_INVALID_DATA (err u3))
(define-constant ERR_PERMISSION_DENIED (err u4))
(define-constant ERR_MILESTONE_NOT_FOUND (err u5))
(define-constant ERR_ACTIVITY_NOT_FOUND (err u6))

(define-constant MILESTONE_PHYSICAL u1)
(define-constant MILESTONE_COGNITIVE u2)
(define-constant MILESTONE_SOCIAL u3)
(define-constant MILESTONE_LANGUAGE u4)

(define-constant READINESS_LOW u1)
(define-constant READINESS_MEDIUM u2)
(define-constant READINESS_HIGH u3)

;; data maps and vars
;; Track contract owner (school administrator)
(define-data-var contract-owner principal tx-sender)

;; Child profiles with basic information
(define-map children
    { child-id: uint }
    {
        name: (string-ascii 50),
        birth-date: uint,
        parent-principal: principal,
        teacher-principal: principal,
        enrollment-date: uint,
        active: bool
    }
)

;; Developmental milestone tracking
(define-map milestones
    { child-id: uint, milestone-type: uint, milestone-id: uint }
    {
        description: (string-ascii 100),
        target-age-months: uint,
        achieved: bool,
        achievement-date: (optional uint),
        teacher-notes: (string-ascii 200),
        recorded-by: principal
    }
)

;; Parent communication log
(define-map communications
    { child-id: uint, communication-id: uint }
    {
        message: (string-ascii 300),
        sender: principal,
        timestamp: uint,
        message-type: (string-ascii 20),
        read-by-parent: bool
    }
)

;; Activity planning and tracking
(define-map activities
    { activity-id: uint }
    {
        title: (string-ascii 50),
        description: (string-ascii 200),
        planned-date: uint,
        target-milestone-type: uint,
        created-by: principal,
        participants: (list 20 uint)
    }
)

;; School readiness assessment
(define-map readiness-assessments
    { child-id: uint, assessment-date: uint }
    {
        physical-score: uint,
        cognitive-score: uint,
        social-score: uint,
        language-score: uint,
        overall-readiness: uint,
        notes: (string-ascii 200),
        assessed-by: principal
    }
)

;; Counters for unique IDs
(define-data-var next-child-id uint u1)
(define-data-var next-milestone-id uint u1)
(define-data-var next-communication-id uint u1)
(define-data-var next-activity-id uint u1)

;; private functions
(define-private (is-authorized-teacher (child-id uint) (caller principal))
    (match (map-get? children { child-id: child-id })
        child-data (or (is-eq caller (get teacher-principal child-data))
                      (is-eq caller (var-get contract-owner)))
        false
    )
)

(define-private (is-authorized-parent (child-id uint) (caller principal))
    (match (map-get? children { child-id: child-id })
        child-data (is-eq caller (get parent-principal child-data))
        false
    )
)

(define-private (calculate-readiness-score (physical uint) (cognitive uint) (social uint) (language uint))
    (let ((total (+ physical cognitive social language))
          (average (/ total u4)))
        (if (>= average u8)
            READINESS_HIGH
            (if (>= average u5)
                READINESS_MEDIUM
                READINESS_LOW
            )
        )
    )
)

;; public functions
;; Register a new child in the system
(define-public (register-child 
    (name (string-ascii 50))
    (birth-date uint)
    (parent-principal principal)
    (teacher-principal principal)
    (enrollment-date uint)
)
    (let ((child-id (var-get next-child-id)))
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_UNAUTHORIZED)
        (asserts! (> (len name) u0) ERR_INVALID_DATA)
        
        (map-set children
            { child-id: child-id }
            {
                name: name,
                birth-date: birth-date,
                parent-principal: parent-principal,
                teacher-principal: teacher-principal,
                enrollment-date: enrollment-date,
                active: true
            }
        )
        (var-set next-child-id (+ child-id u1))
        (ok child-id)
    )
)

;; Record a developmental milestone
(define-public (record-milestone
    (child-id uint)
    (milestone-type uint)
    (description (string-ascii 100))
    (target-age-months uint)
    (achieved bool)
    (teacher-notes (string-ascii 200))
)
    (let ((milestone-id (var-get next-milestone-id)))
        (asserts! (is-authorized-teacher child-id tx-sender) ERR_PERMISSION_DENIED)
        (asserts! (<= milestone-type u4) ERR_INVALID_DATA)
        (asserts! (> milestone-type u0) ERR_INVALID_DATA)
        
        (map-set milestones
            { child-id: child-id, milestone-type: milestone-type, milestone-id: milestone-id }
            {
                description: description,
                target-age-months: target-age-months,
                achieved: achieved,
                achievement-date: (if achieved (some stacks-block-height) none),
                teacher-notes: teacher-notes,
                recorded-by: tx-sender
            }
        )
        (var-set next-milestone-id (+ milestone-id u1))
        (ok milestone-id)
    )
)

;; Send communication to parents
(define-public (send-communication
    (child-id uint)
    (message (string-ascii 300))
    (message-type (string-ascii 20))
)
    (let ((comm-id (var-get next-communication-id)))
        (asserts! (is-authorized-teacher child-id tx-sender) ERR_PERMISSION_DENIED)
        (asserts! (> (len message) u0) ERR_INVALID_DATA)
        
        (map-set communications
            { child-id: child-id, communication-id: comm-id }
            {
                message: message,
                sender: tx-sender,
                timestamp: stacks-block-height,
                message-type: message-type,
                read-by-parent: false
            }
        )
        (var-set next-communication-id (+ comm-id u1))
        (ok comm-id)
    )
)

;; Mark communication as read by parent
(define-public (mark-communication-read (child-id uint) (communication-id uint))
    (let ((comm-key { child-id: child-id, communication-id: communication-id }))
        (asserts! (is-authorized-parent child-id tx-sender) ERR_PERMISSION_DENIED)
        (asserts! (is-some (map-get? communications comm-key)) ERR_INVALID_DATA)
        
        (match (map-get? communications comm-key)
            comm-data 
            (begin
                (map-set communications comm-key
                    (merge comm-data { read-by-parent: true })
                )
                (ok true)
            )
            ERR_INVALID_DATA
        )
    )
)

;; Plan an activity
(define-public (plan-activity
    (title (string-ascii 50))
    (description (string-ascii 200))
    (planned-date uint)
    (target-milestone-type uint)
    (participants (list 20 uint))
)
    (let ((activity-id (var-get next-activity-id)))
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_UNAUTHORIZED)
        (asserts! (> (len title) u0) ERR_INVALID_DATA)
        (asserts! (<= target-milestone-type u4) ERR_INVALID_DATA)
        
        (map-set activities
            { activity-id: activity-id }
            {
                title: title,
                description: description,
                planned-date: planned-date,
                target-milestone-type: target-milestone-type,
                created-by: tx-sender,
                participants: participants
            }
        )
        (var-set next-activity-id (+ activity-id u1))
        (ok activity-id)
    )
)

;; Assess school readiness
(define-public (assess-school-readiness
    (child-id uint)
    (physical-score uint)
    (cognitive-score uint)
    (social-score uint)
    (language-score uint)
    (notes (string-ascii 200))
)
    (let ((assessment-date stacks-block-height)
          (overall-readiness (calculate-readiness-score physical-score cognitive-score social-score language-score)))
        (asserts! (is-authorized-teacher child-id tx-sender) ERR_PERMISSION_DENIED)
        (asserts! (<= physical-score u10) ERR_INVALID_DATA)
        (asserts! (<= cognitive-score u10) ERR_INVALID_DATA)
        (asserts! (<= social-score u10) ERR_INVALID_DATA)
        (asserts! (<= language-score u10) ERR_INVALID_DATA)
        
        (map-set readiness-assessments
            { child-id: child-id, assessment-date: assessment-date }
            {
                physical-score: physical-score,
                cognitive-score: cognitive-score,
                social-score: social-score,
                language-score: language-score,
                overall-readiness: overall-readiness,
                notes: notes,
                assessed-by: tx-sender
            }
        )
        (ok overall-readiness)
    )
)

;; Read-only functions for data retrieval
(define-read-only (get-child-info (child-id uint))
    (map-get? children { child-id: child-id })
)

(define-read-only (get-milestone (child-id uint) (milestone-type uint) (milestone-id uint))
    (map-get? milestones { child-id: child-id, milestone-type: milestone-type, milestone-id: milestone-id })
)

(define-read-only (get-communication (child-id uint) (communication-id uint))
    (map-get? communications { child-id: child-id, communication-id: communication-id })
)

(define-read-only (get-activity (activity-id uint))
    (map-get? activities { activity-id: activity-id })
)

(define-read-only (get-readiness-assessment (child-id uint) (assessment-date uint))
    (map-get? readiness-assessments { child-id: child-id, assessment-date: assessment-date })
)

(define-read-only (get-contract-owner)
    (var-get contract-owner)
)
