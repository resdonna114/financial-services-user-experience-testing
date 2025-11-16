
(define-map test-sessions
  { session-id: uint }
  {
    test-participant: principal,
    product-being-tested: (string-ascii 100),
    test-duration-minutes: uint,
    difficulty-rating: uint,
    usability-score: uint,
    session-date: uint,
    status: (string-ascii 20)
  }
)

(define-map design-prototypes
  { prototype-id: uint }
  {
    prototype-name: (string-ascii 100),
    version: uint,
    feature-set: (string-ascii 150),
    target-users: (string-ascii 50),
    iteration-count: uint,
    completion-status: (string-ascii 20)
  }
)

(define-map user-feedback
  { feedback-id: uint }
  {
    session-id: uint,
    feedback-category: (string-ascii 30),
    feedback-text: (string-ascii 200),
    sentiment: (string-ascii 20),
    actionability-score: uint
  }
)

(define-map design-iterations
  { iteration-id: uint }
  {
    prototype-id: uint,
    iteration-number: uint,
    changes-made: (string-ascii 150),
    approved: bool,
    reviewed-by: principal
  }
)

(define-data-var session-counter uint u0)
(define-data-var prototype-counter uint u0)
(define-data-var feedback-counter uint u0)
(define-data-var iteration-counter uint u0)
(define-data-var test-manager principal tx-sender)

(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-SESSION-NOT-FOUND (err u404))
(define-constant ERR-PROTOTYPE-NOT-FOUND (err u405))
(define-constant ERR-INVALID-SCORE (err u400))
(define-constant ERR-SESSION-EXISTS (err u409))

(define-public (create-test-session (product-name (string-ascii 100)) (duration-minutes uint) (difficulty-rating uint) (usability-score uint))
  (begin
    (asserts! (and (<= difficulty-rating u100) (<= usability-score u100)) ERR-INVALID-SCORE)
    (asserts! (> duration-minutes u0) ERR-INVALID-SCORE)
    (let ((session-id (var-get session-counter)))
      (map-set test-sessions
        { session-id: session-id }
        {
          test-participant: tx-sender,
          product-being-tested: product-name,
          test-duration-minutes: duration-minutes,
          difficulty-rating: difficulty-rating,
          usability-score: usability-score,
          session-date: u0,
          status: "completed"
        }
      )
      (var-set session-counter (+ session-id u1))
      (ok session-id)
    )
  )
)

(define-public (register-design-prototype (prototype-name (string-ascii 100)) (feature-set (string-ascii 150)) (target-users (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender (var-get test-manager)) ERR-UNAUTHORIZED)
    (let ((prototype-id (var-get prototype-counter)))
      (map-set design-prototypes
        { prototype-id: prototype-id }
        {
          prototype-name: prototype-name,
          version: u1,
          feature-set: feature-set,
          target-users: target-users,
          iteration-count: u0,
          completion-status: "in-development"
        }
      )
      (var-set prototype-counter (+ prototype-id u1))
      (ok prototype-id)
    )
  )
)

(define-public (submit-user-feedback (session-id uint) (feedback-category (string-ascii 30)) (feedback-text (string-ascii 200)) (sentiment (string-ascii 20)) (actionability-score uint))
  (let ((session (map-get? test-sessions { session-id: session-id })))
    (match session
      session-data
        (begin
          (asserts! (<= actionability-score u100) ERR-INVALID-SCORE)
          (let ((feedback-id (var-get feedback-counter)))
            (map-set user-feedback
              { feedback-id: feedback-id }
              {
                session-id: session-id,
                feedback-category: feedback-category,
                feedback-text: feedback-text,
                sentiment: sentiment,
                actionability-score: actionability-score
              }
            )
            (var-set feedback-counter (+ feedback-id u1))
            (ok feedback-id)
          )
        )
      ERR-SESSION-NOT-FOUND
    )
  )
)

(define-public (record-design-iteration (prototype-id uint) (iteration-number uint) (changes-made (string-ascii 150)) (approved bool))
  (begin
    (asserts! (is-eq tx-sender (var-get test-manager)) ERR-UNAUTHORIZED)
    (let ((prototype (map-get? design-prototypes { prototype-id: prototype-id })))
      (match prototype
        prototype-data
          (begin
            (let ((iteration-id (var-get iteration-counter)))
              (map-set design-iterations
                { iteration-id: iteration-id }
                {
                  prototype-id: prototype-id,
                  iteration-number: iteration-number,
                  changes-made: changes-made,
                  approved: approved,
                  reviewed-by: tx-sender
                }
              )
              (map-set design-prototypes
                { prototype-id: prototype-id }
                (merge prototype-data {
                  version: (+ (get version prototype-data) u1),
                  iteration-count: (+ (get iteration-count prototype-data) u1),
                  completion-status: (if approved "approved" "pending-review")
                })
              )
              (var-set iteration-counter (+ iteration-id u1))
              (ok iteration-id)
            )
          )
        ERR-PROTOTYPE-NOT-FOUND
      )
    )
  )
)

(define-public (update-session-status (session-id uint) (new-status (string-ascii 20)))
  (let ((session (map-get? test-sessions { session-id: session-id })))
    (match session
      session-data
        (begin
          (asserts! (is-eq tx-sender (var-get test-manager)) ERR-UNAUTHORIZED)
          (map-set test-sessions
            { session-id: session-id }
            (merge session-data { status: new-status })
          )
          (ok true)
        )
      ERR-SESSION-NOT-FOUND
    )
  )
)

(define-read-only (get-test-session (session-id uint))
  (map-get? test-sessions { session-id: session-id })
)

(define-read-only (get-design-prototype (prototype-id uint))
  (map-get? design-prototypes { prototype-id: prototype-id })
)

(define-read-only (get-user-feedback (feedback-id uint))
  (map-get? user-feedback { feedback-id: feedback-id })
)

(define-read-only (get-design-iteration (iteration-id uint))
  (map-get? design-iterations { iteration-id: iteration-id })
)

(define-read-only (get-session-count)
  (var-get session-counter)
)

