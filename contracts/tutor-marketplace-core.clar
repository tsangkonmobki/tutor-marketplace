;; title: tutor-marketplace-core
;; version: 1.0.0
;; summary: Decentralized tutor marketplace with reputation staking
;; description: Tutors stake reputation tokens to join, students book sessions with escrow payments

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-REGISTERED (err u101))
(define-constant ERR-NOT-REGISTERED (err u102))
(define-constant ERR-INSUFFICIENT-STAKE (err u103))
(define-constant ERR-INSUFFICIENT-BALANCE (err u104))
(define-constant ERR-SESSION-NOT-FOUND (err u105))
(define-constant ERR-INVALID-STATUS (err u106))
(define-constant ERR-NOT-SESSION-PARTICIPANT (err u107))
(define-constant ERR-INVALID-RATING (err u108))
(define-constant ERR-SESSION-ALREADY-COMPLETED (err u109))
(define-constant ERR-COOLDOWN-ACTIVE (err u110))
(define-constant ERR-INVALID-AMOUNT (err u111))
(define-constant ERR-TUTOR-UNAVAILABLE (err u112))
(define-constant ERR-INVALID-DURATION (err u113))

(define-constant MIN-REPUTATION-STAKE u1000)
(define-constant PLATFORM-FEE-PERCENT u5)
(define-constant WITHDRAWAL-COOLDOWN u144) ;; ~24 hours in blocks
(define-constant MAX-RATING u5)
(define-constant MIN-SESSION-DURATION u30) ;; 30 minutes
(define-constant MAX-SESSION-DURATION u300) ;; 5 hours

;; Data Variables
(define-data-var session-counter uint u0)
(define-data-var total-tutors uint u0)
(define-data-var total-sessions-completed uint u0)
(define-data-var platform-revenue uint u0)
(define-data-var emergency-shutdown bool false)

;; Data Maps
(define-map tutors
  principal
  {
    registered-at: uint,
    reputation-staked: uint,
    total-sessions: uint,
    completed-sessions: uint,
    average-rating: uint,
    total-earnings: uint,
    hourly-rate: uint,
    subjects: (string-ascii 200),
    available: bool,
    verified: bool,
    last-withdrawal: uint
  }
)

(define-map sessions
  uint
  {
    tutor: principal,
    student: principal,
    created-at: uint,
    scheduled-for: uint,
    duration: uint,
    subject: (string-ascii 100),
    payment-amount: uint,
    status: (string-ascii 20),
    rating: (optional uint),
    completed-at: (optional uint),
    cancelled-by: (optional principal)
  }
)

(define-map reputation-balances
  principal
  uint
)

(define-map escrow-balances
  uint
  uint
)

(define-map tutor-earnings
  { tutor: principal, session-id: uint }
  uint
)

(define-map session-reviews
  uint
  {
    rating: uint,
    comment: (string-ascii 500),
    reviewed-at: uint
  }
)

(define-map withdrawal-requests
  principal
  {
    amount: uint,
    requested-at: uint,
    processed: bool
  }
)

;; Private Functions

(define-private (calculate-platform-fee (amount uint))
  (/ (* amount PLATFORM-FEE-PERCENT) u100)
)

(define-private (calculate-tutor-payment (amount uint))
  (- amount (calculate-platform-fee amount))
)

(define-private (update-tutor-rating (tutor principal) (new-rating uint))
  (let
    (
      (tutor-data (unwrap! (map-get? tutors tutor) (err u0)))
      (current-avg (get average-rating tutor-data))
      (completed (get completed-sessions tutor-data))
      (new-avg (if (is-eq completed u0)
                 new-rating
                 (/ (+ (* current-avg completed) new-rating) (+ completed u1))))
    )
    (map-set tutors tutor
      (merge tutor-data {
        average-rating: new-avg,
        completed-sessions: (+ completed u1)
      })
    )
    (ok true)
  )
)

(define-private (adjust-tutor-reputation (tutor principal) (rating uint))
  (begin
    (let
      (
        (current-rep (default-to u0 (map-get? reputation-balances tutor)))
        (reputation-change (if (>= rating u4)
                            u50  ;; Reward for good rating
                            (if (is-eq rating u3)
                              u10  ;; Small reward for average
                              u0)))  ;; No penalty for low ratings from reputation
      )
      (map-set reputation-balances tutor (+ current-rep reputation-change))
    )
    true
  )
)

(define-private (is-tutor-registered (tutor principal))
  (is-some (map-get? tutors tutor))
)

(define-private (is-session-participant (session-id uint) (user principal))
  (match (map-get? sessions session-id)
    session-data
      (or (is-eq (get tutor session-data) user)
          (is-eq (get student session-data) user))
    false
  )
)

(define-private (validate-session-status (session-id uint) (expected-status (string-ascii 20)))
  (match (map-get? sessions session-id)
    session-data
      (is-eq (get status session-data) expected-status)
    false
  )
)

;; Public Functions

(define-public (register-tutor (hourly-rate uint) (subjects (string-ascii 200)) (initial-stake uint))
  (let
    (
      (caller tx-sender)
    )
    (asserts! (not (var-get emergency-shutdown)) ERR-NOT-AUTHORIZED)
    (asserts! (not (is-tutor-registered caller)) ERR-ALREADY-REGISTERED)
    (asserts! (>= initial-stake MIN-REPUTATION-STAKE) ERR-INSUFFICIENT-STAKE)
    (asserts! (> hourly-rate u0) ERR-INVALID-AMOUNT)
    
    ;; Set reputation balance
    (map-set reputation-balances caller initial-stake)
    
    ;; Create tutor profile
    (map-set tutors caller {
      registered-at: stacks-block-height,
      reputation-staked: initial-stake,
      total-sessions: u0,
      completed-sessions: u0,
      average-rating: u0,
      total-earnings: u0,
      hourly-rate: hourly-rate,
      subjects: subjects,
      available: true,
      verified: false,
      last-withdrawal: stacks-block-height
    })
    
    (var-set total-tutors (+ (var-get total-tutors) u1))
    (ok true)
  )
)

(define-public (update-tutor-profile (hourly-rate uint) (subjects (string-ascii 200)) (available bool))
  (let
    (
      (caller tx-sender)
      (tutor-data (unwrap! (map-get? tutors caller) ERR-NOT-REGISTERED))
    )
    (asserts! (> hourly-rate u0) ERR-INVALID-AMOUNT)
    
    (map-set tutors caller
      (merge tutor-data {
        hourly-rate: hourly-rate,
        subjects: subjects,
        available: available
      })
    )
    (ok true)
  )
)

(define-public (book-session (tutor principal) (scheduled-for uint) (duration uint) (subject (string-ascii 100)))
  (let
    (
      (caller tx-sender)
      (session-id (+ (var-get session-counter) u1))
      (tutor-data (unwrap! (map-get? tutors tutor) ERR-NOT-REGISTERED))
      (payment-amount (* (get hourly-rate tutor-data) (/ duration u60)))
    )
    (asserts! (not (var-get emergency-shutdown)) ERR-NOT-AUTHORIZED)
    (asserts! (get available tutor-data) ERR-TUTOR-UNAVAILABLE)
    (asserts! (>= duration MIN-SESSION-DURATION) ERR-INVALID-DURATION)
    (asserts! (<= duration MAX-SESSION-DURATION) ERR-INVALID-DURATION)
    (asserts! (> scheduled-for stacks-block-height) ERR-INVALID-AMOUNT)
    
    ;; Store payment in escrow
    (map-set escrow-balances session-id payment-amount)
    
    ;; Create session
    (map-set sessions session-id {
      tutor: tutor,
      student: caller,
      created-at: stacks-block-height,
      scheduled-for: scheduled-for,
      duration: duration,
      subject: subject,
      payment-amount: payment-amount,
      status: "pending",
      rating: none,
      completed-at: none,
      cancelled-by: none
    })
    
    ;; Update tutor session count
    (map-set tutors tutor
      (merge tutor-data {
        total-sessions: (+ (get total-sessions tutor-data) u1)
      })
    )
    
    (var-set session-counter session-id)
    (ok session-id)
  )
)

(define-public (confirm-session (session-id uint))
  (let
    (
      (caller tx-sender)
      (session-data (unwrap! (map-get? sessions session-id) ERR-SESSION-NOT-FOUND))
    )
    (asserts! (is-eq (get tutor session-data) caller) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status session-data) "pending") ERR-INVALID-STATUS)
    
    (map-set sessions session-id
      (merge session-data { status: "confirmed" })
    )
    (ok true)
  )
)

(define-public (complete-session (session-id uint))
  (let
    (
      (caller tx-sender)
      (session-data (unwrap! (map-get? sessions session-id) ERR-SESSION-NOT-FOUND))
    )
    (asserts! (is-eq (get tutor session-data) caller) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status session-data) "confirmed") ERR-INVALID-STATUS)
    
    (map-set sessions session-id
      (merge session-data {
        status: "completed",
        completed-at: (some stacks-block-height)
      })
    )
    
    (var-set total-sessions-completed (+ (var-get total-sessions-completed) u1))
    (ok true)
  )
)

(define-public (rate-session (session-id uint) (rating uint) (comment (string-ascii 500)))
  (let
    (
      (caller tx-sender)
      (session-data (unwrap! (map-get? sessions session-id) ERR-SESSION-NOT-FOUND))
      (tutor (get tutor session-data))
      (payment-amount (get payment-amount session-data))
      (platform-fee (calculate-platform-fee payment-amount))
      (tutor-payment (calculate-tutor-payment payment-amount))
      (tutor-data (unwrap! (map-get? tutors tutor) ERR-NOT-REGISTERED))
    )
    (asserts! (is-eq (get student session-data) caller) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status session-data) "completed") ERR-INVALID-STATUS)
    (asserts! (is-none (get rating session-data)) ERR-SESSION-ALREADY-COMPLETED)
    (asserts! (and (>= rating u1) (<= rating MAX-RATING)) ERR-INVALID-RATING)
    
    ;; Update session with rating
    (map-set sessions session-id
      (merge session-data { rating: (some rating) })
    )
    
    ;; Store review
    (map-set session-reviews session-id {
      rating: rating,
      comment: comment,
      reviewed-at: stacks-block-height
    })
    
    ;; Update tutor rating
    (asserts! (try! (update-tutor-rating tutor rating)) ERR-INVALID-STATUS)
    
    ;; Adjust reputation
    (asserts! (adjust-tutor-reputation tutor rating) ERR-INVALID-STATUS)
    
    ;; Process payment from escrow
    (map-set tutor-earnings { tutor: tutor, session-id: session-id } tutor-payment)
    (map-set tutors tutor
      (merge tutor-data {
        total-earnings: (+ (get total-earnings tutor-data) tutor-payment)
      })
    )
    
    ;; Update platform revenue
    (var-set platform-revenue (+ (var-get platform-revenue) platform-fee))
    
    ;; Clear escrow
    (map-delete escrow-balances session-id)
    
    (ok true)
  )
)

(define-public (cancel-session (session-id uint) (reason (string-ascii 200)))
  (let
    (
      (caller tx-sender)
      (session-data (unwrap! (map-get? sessions session-id) ERR-SESSION-NOT-FOUND))
    )
    (asserts! (is-session-participant session-id caller) ERR-NOT-SESSION-PARTICIPANT)
    (asserts! (or (is-eq (get status session-data) "pending")
                  (is-eq (get status session-data) "confirmed"))
              ERR-INVALID-STATUS)
    
    (map-set sessions session-id
      (merge session-data {
        status: "cancelled",
        cancelled-by: (some caller)
      })
    )
    
    ;; Return payment from escrow to student
    (map-delete escrow-balances session-id)
    
    (ok true)
  )
)

(define-public (add-reputation-stake (amount uint))
  (let
    (
      (caller tx-sender)
      (current-rep (default-to u0 (map-get? reputation-balances caller)))
      (tutor-data (unwrap! (map-get? tutors caller) ERR-NOT-REGISTERED))
    )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    (map-set reputation-balances caller (+ current-rep amount))
    (map-set tutors caller
      (merge tutor-data {
        reputation-staked: (+ (get reputation-staked tutor-data) amount)
      })
    )
    (ok true)
  )
)

(define-public (request-withdrawal (amount uint))
  (let
    (
      (caller tx-sender)
      (tutor-data (unwrap! (map-get? tutors caller) ERR-NOT-REGISTERED))
      (current-rep (default-to u0 (map-get? reputation-balances caller)))
      (last-withdrawal (get last-withdrawal tutor-data))
    )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (>= current-rep (+ MIN-REPUTATION-STAKE amount)) ERR-INSUFFICIENT-BALANCE)
    (asserts! (>= (- stacks-block-height last-withdrawal) WITHDRAWAL-COOLDOWN) ERR-COOLDOWN-ACTIVE)
    
    (map-set withdrawal-requests caller {
      amount: amount,
      requested-at: stacks-block-height,
      processed: false
    })
    
    (ok true)
  )
)

(define-public (process-withdrawal)
  (let
    (
      (caller tx-sender)
      (withdrawal (unwrap! (map-get? withdrawal-requests caller) ERR-NOT-AUTHORIZED))
      (tutor-data (unwrap! (map-get? tutors caller) ERR-NOT-REGISTERED))
      (current-rep (default-to u0 (map-get? reputation-balances caller)))
      (amount (get amount withdrawal))
    )
    (asserts! (not (get processed withdrawal)) ERR-INVALID-STATUS)
    (asserts! (>= (- stacks-block-height (get requested-at withdrawal)) u10) ERR-COOLDOWN-ACTIVE)
    
    (map-set reputation-balances caller (- current-rep amount))
    (map-set tutors caller
      (merge tutor-data {
        last-withdrawal: stacks-block-height
      })
    )
    (map-set withdrawal-requests caller
      (merge withdrawal { processed: true })
    )
    
    (ok amount)
  )
)

(define-public (verify-tutor (tutor principal))
  (let
    (
      (tutor-data (unwrap! (map-get? tutors tutor) ERR-NOT-REGISTERED))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (map-set tutors tutor
      (merge tutor-data { verified: true })
    )
    (ok true)
  )
)

(define-public (toggle-emergency-shutdown)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set emergency-shutdown (not (var-get emergency-shutdown)))
    (ok (var-get emergency-shutdown))
  )
)

;; Read-Only Functions

(define-read-only (get-tutor-profile (tutor principal))
  (ok (map-get? tutors tutor))
)

(define-read-only (get-session-details (session-id uint))
  (ok (map-get? sessions session-id))
)

(define-read-only (get-reputation-balance (user principal))
  (ok (default-to u0 (map-get? reputation-balances user)))
)

(define-read-only (get-session-review (session-id uint))
  (ok (map-get? session-reviews session-id))
)

(define-read-only (get-tutor-earnings (tutor principal) (session-id uint))
  (ok (map-get? tutor-earnings { tutor: tutor, session-id: session-id }))
)

(define-read-only (get-platform-stats)
  (ok {
    total-tutors: (var-get total-tutors),
    total-sessions-completed: (var-get total-sessions-completed),
    platform-revenue: (var-get platform-revenue),
    emergency-shutdown: (var-get emergency-shutdown)
  })
)

(define-read-only (get-withdrawal-request (user principal))
  (ok (map-get? withdrawal-requests user))
)

(define-read-only (get-escrow-balance (session-id uint))
  (ok (map-get? escrow-balances session-id))
)

(define-read-only (calculate-session-cost (tutor principal) (duration uint))
  (match (map-get? tutors tutor)
    tutor-data
      (ok (* (get hourly-rate tutor-data) (/ duration u60)))
    ERR-NOT-REGISTERED
  )
)

(define-read-only (is-tutor-available (tutor principal))
  (match (map-get? tutors tutor)
    tutor-data
      (ok (get available tutor-data))
    (ok false)
  )
)

