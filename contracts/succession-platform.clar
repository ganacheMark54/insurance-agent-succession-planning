
(define-data-var contract-owner principal tx-sender)
(define-data-var platform-active bool true)

(define-map agents
  { agent-id: uint }
  {
    principal: principal,
    agency-name: (string-ascii 50),
    book-value: uint,
    clients-count: uint,
    valuation-completed: bool
  }
)

(define-map valuations
  { agent-id: uint }
  {
    valuation-amount: uint,
    methodology: (string-ascii 40),
    completion-date: uint,
    certified: bool
  }
)

(define-map buyer-matches
  { match-id: uint }
  {
    seller-id: uint,
    buyer-principal: principal,
    match-status: (string-ascii 20),
    offer-amount: uint,
    created-at: uint
  }
)

(define-map transitions
  { transition-id: uint }
  {
    seller-id: uint,
    buyer-principal: principal,
    transition-stage: (string-ascii 20),
    client-retention-percentage: uint,
    completion-date: uint
  }
)

(define-data-var next-agent-id uint u1)
(define-data-var next-match-id uint u1)
(define-data-var next-transition-id uint u1)

(define-constant ERR-NOT-OWNER (err u100))
(define-constant ERR-PLATFORM-INACTIVE (err u101))
(define-constant ERR-AGENT-NOT-FOUND (err u102))
(define-constant ERR-INSUFFICIENT-BOOK-VALUE (err u103))
(define-constant ERR-INVALID-PERCENTAGE (err u104))

(define-public (register-agent (agency-name (string-ascii 50)) (book-value uint))
  (begin
    (asserts! (is-eq (var-get platform-active) true) ERR-PLATFORM-INACTIVE)
    (asserts! (> book-value u0) (err u105))
    (map-set agents
      { agent-id: (var-get next-agent-id) }
      {
        principal: tx-sender,
        agency-name: agency-name,
        book-value: book-value,
        clients-count: u0,
        valuation-completed: false
      }
    )
    (var-set next-agent-id (+ (var-get next-agent-id) u1))
    (ok (var-get next-agent-id))
  )
)

(define-public (submit-valuation (agent-id uint) (valuation-amount uint) (methodology (string-ascii 40)))
  (begin
    (asserts! (is-eq (var-get platform-active) true) ERR-PLATFORM-INACTIVE)
    (let ((agent (unwrap! (map-get? agents { agent-id: agent-id }) ERR-AGENT-NOT-FOUND)))
      (asserts! (is-eq (get principal agent) tx-sender) (err u106))
      (map-set valuations
        { agent-id: agent-id }
        {
          valuation-amount: valuation-amount,
          methodology: methodology,
          completion-date: burn-block-height,
          certified: false
        }
      )
      (map-set agents
        { agent-id: agent-id }
        {
          principal: (get principal agent),
          agency-name: (get agency-name agent),
          book-value: (get book-value agent),
          clients-count: (get clients-count agent),
          valuation-completed: true
        }
      )
      (ok true)
    )
  )
)

(define-public (create-buyer-match (seller-id uint) (buyer-principal principal) (offer-amount uint))
  (begin
    (asserts! (is-eq (var-get platform-active) true) ERR-PLATFORM-INACTIVE)
    (asserts! (is-some (map-get? agents { agent-id: seller-id })) ERR-AGENT-NOT-FOUND)
    (map-set buyer-matches
      { match-id: (var-get next-match-id) }
      {
        seller-id: seller-id,
        buyer-principal: buyer-principal,
        match-status: "pending",
        offer-amount: offer-amount,
        created-at: burn-block-height
      }
    )
    (var-set next-match-id (+ (var-get next-match-id) u1))
    (ok (var-get next-match-id))
  )
)

(define-public (approve-match (match-id uint))
  (begin
    (asserts! (is-eq (var-get platform-active) true) ERR-PLATFORM-INACTIVE)
    (let ((match (unwrap! (map-get? buyer-matches { match-id: match-id }) (err u107))))
      (map-set buyer-matches
        { match-id: match-id }
        {
          seller-id: (get seller-id match),
          buyer-principal: (get buyer-principal match),
          match-status: "approved",
          offer-amount: (get offer-amount match),
          created-at: (get created-at match)
        }
      )
      (ok true)
    )
  )
)

(define-public (initiate-transition (seller-id uint) (buyer-principal principal) (client-retention uint))
  (begin
    (asserts! (is-eq (var-get platform-active) true) ERR-PLATFORM-INACTIVE)
    (asserts! (>= client-retention u0) ERR-INVALID-PERCENTAGE)
    (asserts! (<= client-retention u100) ERR-INVALID-PERCENTAGE)
    (map-set transitions
      { transition-id: (var-get next-transition-id) }
      {
        seller-id: seller-id,
        buyer-principal: buyer-principal,
        transition-stage: "initiated",
        client-retention-percentage: client-retention,
        completion-date: u0
      }
    )
    (var-set next-transition-id (+ (var-get next-transition-id) u1))
    (ok (var-get next-transition-id))
  )
)

(define-public (complete-transition (transition-id uint))
  (begin
    (asserts! (is-eq (var-get platform-active) true) ERR-PLATFORM-INACTIVE)
    (let ((trans (unwrap! (map-get? transitions { transition-id: transition-id }) (err u108))))
      (map-set transitions
        { transition-id: transition-id }
        {
          seller-id: (get seller-id trans),
          buyer-principal: (get buyer-principal trans),
          transition-stage: "completed",
          client-retention-percentage: (get client-retention-percentage trans),
          completion-date: burn-block-height
        }
      )
      (ok true)
    )
  )
)

(define-read-only (get-agent-info (agent-id uint))
  (map-get? agents { agent-id: agent-id })
)

(define-read-only (get-valuation (agent-id uint))
  (map-get? valuations { agent-id: agent-id })
)

(define-read-only (get-buyer-match (match-id uint))
  (map-get? buyer-matches { match-id: match-id })
)

(define-read-only (get-transition (transition-id uint))
  (map-get? transitions { transition-id: transition-id })
)

