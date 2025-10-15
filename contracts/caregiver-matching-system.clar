;; Caregiver Matching System Contract
;; Connects seniors with qualified caregivers based on needs and availability

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_PROFILE_NOT_FOUND (err u101))
(define-constant ERR_INVALID_DATA (err u102))
(define-constant ERR_ALREADY_REGISTERED (err u103))
(define-constant ERR_NOT_AVAILABLE (err u104))
(define-constant ERR_INVALID_RATING (err u105))
(define-constant ERR_BOOKING_CONFLICT (err u106))
(define-constant ERR_INSUFFICIENT_CREDENTIALS (err u107))
(define-constant ERR_EMERGENCY_ONLY (err u108))

;; Care level constants
(define-constant CARE_BASIC u1)
(define-constant CARE_INTERMEDIATE u2)
(define-constant CARE_ADVANCED u3)
(define-constant CARE_MEDICAL u4)
(define-constant CARE_EMERGENCY u5)

;; Status constants
(define-constant STATUS_ACTIVE u1)
(define-constant STATUS_INACTIVE u2)
(define-constant STATUS_SUSPENDED u3)
(define-constant STATUS_VERIFIED u4)

;; Data structures
(define-map senior-profiles
  { senior-id: principal }
  {
    name: (string-ascii 64),
    age: uint,
    location: (string-ascii 64),
    care-needs: (list 10 (string-ascii 32)),
    care-level: uint,
    mobility-score: uint,
    medical-conditions: (list 5 (string-ascii 64)),
    emergency-contact: principal,
    preferred-schedule: (string-ascii 128),
    budget-range: uint,
    registration-date: uint,
    profile-status: uint,
    family-members: (list 5 principal)
  }
)

(define-map caregiver-profiles
  { caregiver-id: principal }
  {
    name: (string-ascii 64),
    experience-years: uint,
    location: (string-ascii 64),
    specializations: (list 10 (string-ascii 32)),
    certifications: (list 10 (string-ascii 64)),
    max-care-level: uint,
    availability-schedule: (string-ascii 256),
    hourly-rate: uint,
    travel-radius: uint,
    languages: (list 5 (string-ascii 16)),
    rating: uint,
    total-reviews: uint,
    registration-date: uint,
    profile-status: uint,
    background-verified: bool
  }
)

(define-map care-matches
  { match-id: uint }
  {
    senior-id: principal,
    caregiver-id: principal,
    match-score: uint,
    start-date: uint,
    end-date: uint,
    service-type: (string-ascii 64),
    hourly-rate: uint,
    total-hours: uint,
    match-status: uint,
    created-date: uint,
    last-updated: uint
  }
)

(define-map care-schedules
  { schedule-id: uint }
  {
    match-id: uint,
    caregiver-id: principal,
    senior-id: principal,
    scheduled-date: uint,
    start-time: uint,
    end-time: uint,
    service-notes: (string-ascii 256),
    status: uint,
    completion-confirmed: bool,
    emergency-flag: bool
  }
)

(define-map caregiver-reviews
  { review-id: uint }
  {
    caregiver-id: principal,
    reviewer: principal,
    match-id: uint,
    rating: uint,
    review-text: (string-ascii 256),
    review-date: uint,
    service-quality: uint,
    punctuality: uint,
    communication: uint,
    verified: bool
  }
)

(define-map emergency-contacts
  { senior-id: principal }
  {
    primary-contact: principal,
    secondary-contact: (optional principal),
    medical-provider: (optional principal),
    emergency-instructions: (string-ascii 256),
    medical-alerts: (list 5 (string-ascii 64)),
    preferred-hospital: (string-ascii 64)
  }
)

;; Data variables
(define-data-var contract-admin principal CONTRACT_OWNER)
(define-data-var next-match-id uint u1)
(define-data-var next-schedule-id uint u1)
(define-data-var next-review-id uint u1)
(define-data-var matching-fee uint u50000) ;; 0.05 tokens
(define-data-var minimum-rating uint u300) ;; 3.0 out of 5.0
(define-data-var emergency-response-time uint u30) ;; 30 minutes

;; Helper functions
(define-private (is-authorized (user principal))
  (or 
    (is-eq user (var-get contract-admin))
    (is-eq user CONTRACT_OWNER)
  )
)

(define-private (calculate-compatibility-score 
    (senior-needs (list 10 (string-ascii 32)))
    (caregiver-specs (list 10 (string-ascii 32)))
  )
  ;; Simplified compatibility scoring - in real implementation would be more complex
  u75 ;; Return 75% compatibility as default
)

;; Senior registration and profile management
(define-public (register-senior
    (name (string-ascii 64))
    (age uint)
    (location (string-ascii 64))
    (care-needs (list 10 (string-ascii 32)))
    (care-level uint)
    (mobility-score uint)
    (medical-conditions (list 5 (string-ascii 64)))
    (emergency-contact principal)
  )
  (begin
    (asserts! (is-none (map-get? senior-profiles { senior-id: tx-sender })) ERR_ALREADY_REGISTERED)
    (asserts! (and (>= age u18) (<= age u120)) ERR_INVALID_DATA)
    (asserts! (and (>= care-level CARE_BASIC) (<= care-level CARE_EMERGENCY)) ERR_INVALID_DATA)
    (asserts! (<= mobility-score u100) ERR_INVALID_DATA)
    
    (map-set senior-profiles
      { senior-id: tx-sender }
      {
        name: name,
        age: age,
        location: location,
        care-needs: care-needs,
        care-level: care-level,
        mobility-score: mobility-score,
        medical-conditions: medical-conditions,
        emergency-contact: emergency-contact,
        preferred-schedule: "",
        budget-range: u0,
        registration-date: block-height,
        profile-status: STATUS_ACTIVE,
        family-members: (list)
      }
    )
    
    ;; Set up emergency contact information
    (map-set emergency-contacts
      { senior-id: tx-sender }
      {
        primary-contact: emergency-contact,
        secondary-contact: none,
        medical-provider: none,
        emergency-instructions: "",
        medical-alerts: medical-conditions,
        preferred-hospital: ""
      }
    )
    
    (ok tx-sender)
  )
)

;; Caregiver registration and profile management
(define-public (register-caregiver
    (name (string-ascii 64))
    (experience-years uint)
    (location (string-ascii 64))
    (specializations (list 10 (string-ascii 32)))
    (certifications (list 10 (string-ascii 64)))
    (max-care-level uint)
    (hourly-rate uint)
    (travel-radius uint)
  )
  (begin
    (asserts! (is-none (map-get? caregiver-profiles { caregiver-id: tx-sender })) ERR_ALREADY_REGISTERED)
    (asserts! (>= experience-years u0) ERR_INVALID_DATA)
    (asserts! (and (>= max-care-level CARE_BASIC) (<= max-care-level CARE_EMERGENCY)) ERR_INVALID_DATA)
    (asserts! (> hourly-rate u0) ERR_INVALID_DATA)
    (asserts! (<= travel-radius u50000) ERR_INVALID_DATA) ;; Max 50km radius
    
    (map-set caregiver-profiles
      { caregiver-id: tx-sender }
      {
        name: name,
        experience-years: experience-years,
        location: location,
        specializations: specializations,
        certifications: certifications,
        max-care-level: max-care-level,
        availability-schedule: "",
        hourly-rate: hourly-rate,
        travel-radius: travel-radius,
        languages: (list),
        rating: u500, ;; Start with 5.0 rating
        total-reviews: u0,
        registration-date: block-height,
        profile-status: STATUS_ACTIVE,
        background-verified: false
      }
    )
    
    (ok tx-sender)
  )
)

;; Find and create matches between seniors and caregivers
(define-public (create-care-match
    (senior-id principal)
    (caregiver-id principal)
    (service-type (string-ascii 64))
    (start-date uint)
    (end-date uint)
    (estimated-hours uint)
  )
  (let
    (
      (senior-profile (unwrap! (map-get? senior-profiles { senior-id: senior-id }) ERR_PROFILE_NOT_FOUND))
      (caregiver-profile (unwrap! (map-get? caregiver-profiles { caregiver-id: caregiver-id }) ERR_PROFILE_NOT_FOUND))
      (match-id (var-get next-match-id))
      (compatibility-score (calculate-compatibility-score 
        (get care-needs senior-profile)
        (get specializations caregiver-profile)
      ))
    )
    (asserts! (is-eq (get profile-status senior-profile) STATUS_ACTIVE) ERR_NOT_AVAILABLE)
    (asserts! (is-eq (get profile-status caregiver-profile) STATUS_ACTIVE) ERR_NOT_AVAILABLE)
    (asserts! (>= (get max-care-level caregiver-profile) (get care-level senior-profile)) ERR_INSUFFICIENT_CREDENTIALS)
    (asserts! (>= (get rating caregiver-profile) (var-get minimum-rating)) ERR_INSUFFICIENT_CREDENTIALS)
    (asserts! (< start-date end-date) ERR_INVALID_DATA)
    
    (map-set care-matches
      { match-id: match-id }
      {
        senior-id: senior-id,
        caregiver-id: caregiver-id,
        match-score: compatibility-score,
        start-date: start-date,
        end-date: end-date,
        service-type: service-type,
        hourly-rate: (get hourly-rate caregiver-profile),
        total-hours: estimated-hours,
        match-status: STATUS_ACTIVE,
        created-date: block-height,
        last-updated: block-height
      }
    )
    
    (var-set next-match-id (+ match-id u1))
    (ok match-id)
  )
)

;; Schedule care sessions
(define-public (schedule-care-session
    (match-id uint)
    (scheduled-date uint)
    (start-time uint)
    (end-time uint)
    (service-notes (string-ascii 256))
  )
  (let
    (
      (match-info (unwrap! (map-get? care-matches { match-id: match-id }) ERR_PROFILE_NOT_FOUND))
      (schedule-id (var-get next-schedule-id))
    )
    (asserts! (or (is-eq tx-sender (get senior-id match-info))
                  (is-eq tx-sender (get caregiver-id match-info))
                  (is-authorized tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get match-status match-info) STATUS_ACTIVE) ERR_NOT_AVAILABLE)
    (asserts! (< start-time end-time) ERR_INVALID_DATA)
    (asserts! (and (>= scheduled-date (get start-date match-info))
                   (<= scheduled-date (get end-date match-info))) ERR_INVALID_DATA)
    
    (map-set care-schedules
      { schedule-id: schedule-id }
      {
        match-id: match-id,
        caregiver-id: (get caregiver-id match-info),
        senior-id: (get senior-id match-info),
        scheduled-date: scheduled-date,
        start-time: start-time,
        end-time: end-time,
        service-notes: service-notes,
        status: STATUS_ACTIVE,
        completion-confirmed: false,
        emergency-flag: false
      }
    )
    
    (var-set next-schedule-id (+ schedule-id u1))
    (ok schedule-id)
  )
)

;; Submit review for caregiver
(define-public (submit-caregiver-review
    (caregiver-id principal)
    (match-id uint)
    (rating uint)
    (review-text (string-ascii 256))
    (service-quality uint)
    (punctuality uint)
    (communication uint)
  )
  (let
    (
      (match-info (unwrap! (map-get? care-matches { match-id: match-id }) ERR_PROFILE_NOT_FOUND))
      (caregiver-profile (unwrap! (map-get? caregiver-profiles { caregiver-id: caregiver-id }) ERR_PROFILE_NOT_FOUND))
      (review-id (var-get next-review-id))
    )
    (asserts! (is-eq tx-sender (get senior-id match-info)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq caregiver-id (get caregiver-id match-info)) ERR_INVALID_DATA)
    (asserts! (and (>= rating u1) (<= rating u5)) ERR_INVALID_RATING)
    (asserts! (and (>= service-quality u1) (<= service-quality u5)) ERR_INVALID_RATING)
    (asserts! (and (>= punctuality u1) (<= punctuality u5)) ERR_INVALID_RATING)
    (asserts! (and (>= communication u1) (<= communication u5)) ERR_INVALID_RATING)
    
    ;; Create review
    (map-set caregiver-reviews
      { review-id: review-id }
      {
        caregiver-id: caregiver-id,
        reviewer: tx-sender,
        match-id: match-id,
        rating: rating,
        review-text: review-text,
        review-date: block-height,
        service-quality: service-quality,
        punctuality: punctuality,
        communication: communication,
        verified: true
      }
    )
    
    ;; Update caregiver rating
    (let
      (
        (current-total-reviews (get total-reviews caregiver-profile))
        (current-rating (get rating caregiver-profile))
        (new-total-reviews (+ current-total-reviews u1))
        (new-average-rating (/ (+ (* current-rating current-total-reviews) (* rating u100)) new-total-reviews))
      )
      (map-set caregiver-profiles
        { caregiver-id: caregiver-id }
        (merge caregiver-profile {
          rating: new-average-rating,
          total-reviews: new-total-reviews
        })
      )
    )
    
    (var-set next-review-id (+ review-id u1))
    (ok review-id)
  )
)

;; Emergency response functions
(define-public (trigger-emergency-response
    (senior-id principal)
    (emergency-type (string-ascii 64))
    (emergency-notes (string-ascii 256))
  )
  (let
    (
      (senior-profile (unwrap! (map-get? senior-profiles { senior-id: senior-id }) ERR_PROFILE_NOT_FOUND))
      (emergency-info (unwrap! (map-get? emergency-contacts { senior-id: senior-id }) ERR_PROFILE_NOT_FOUND))
    )
    (asserts! (or (is-eq tx-sender senior-id)
                  (is-eq tx-sender (get emergency-contact senior-profile))
                  (is-authorized tx-sender)) ERR_NOT_AUTHORIZED)
    
    ;; In a real implementation, this would trigger alerts to:
    ;; - Emergency contacts
    ;; - Assigned caregivers
    ;; - Medical providers
    ;; - Emergency services if needed
    
    (ok { emergency-type: emergency-type, timestamp: block-height, senior: senior-id })
  )
)

;; Verify caregiver credentials
(define-public (verify-caregiver-credentials (caregiver-id principal))
  (let
    (
      (caregiver-profile (unwrap! (map-get? caregiver-profiles { caregiver-id: caregiver-id }) ERR_PROFILE_NOT_FOUND))
    )
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    
    (map-set caregiver-profiles
      { caregiver-id: caregiver-id }
      (merge caregiver-profile { 
        background-verified: true,
        profile-status: STATUS_VERIFIED 
      })
    )
    
    (ok caregiver-id)
  )
)

;; Read-only functions
(define-read-only (get-senior-profile (senior-id principal))
  (map-get? senior-profiles { senior-id: senior-id })
)

(define-read-only (get-caregiver-profile (caregiver-id principal))
  (map-get? caregiver-profiles { caregiver-id: caregiver-id })
)

(define-read-only (get-care-match (match-id uint))
  (map-get? care-matches { match-id: match-id })
)

(define-read-only (get-care-schedule (schedule-id uint))
  (map-get? care-schedules { schedule-id: schedule-id })
)

(define-read-only (get-caregiver-review (review-id uint))
  (map-get? caregiver-reviews { review-id: review-id })
)

(define-read-only (get-emergency-contacts (senior-id principal))
  (map-get? emergency-contacts { senior-id: senior-id })
)

(define-read-only (get-contract-stats)
  {
    total-matches: (- (var-get next-match-id) u1),
    total-schedules: (- (var-get next-schedule-id) u1),
    total-reviews: (- (var-get next-review-id) u1),
    matching-fee: (var-get matching-fee),
    minimum-rating: (var-get minimum-rating)
  }
)

;; Admin functions
(define-public (set-matching-fee (new-fee uint))
  (begin
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (var-set matching-fee new-fee)
    (ok new-fee)
  )
)

(define-public (set-minimum-rating (new-rating uint))
  (begin
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (and (>= new-rating u100) (<= new-rating u500)) ERR_INVALID_RATING)
    (var-set minimum-rating new-rating)
    (ok new-rating)
  )
)

(define-public (suspend-profile (user principal) (user-type (string-ascii 16)))
  (begin
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    
    (if (is-eq user-type "senior")
      (match (map-get? senior-profiles { senior-id: user })
        profile (map-set senior-profiles { senior-id: user } (merge profile { profile-status: STATUS_SUSPENDED }))
        false
      )
      (match (map-get? caregiver-profiles { caregiver-id: user })
        profile (map-set caregiver-profiles { caregiver-id: user } (merge profile { profile-status: STATUS_SUSPENDED }))
        false
      )
    )
    
    (ok user)
  )
)


;; title: caregiver-matching-system
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

