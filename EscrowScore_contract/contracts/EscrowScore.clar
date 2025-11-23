;; title: EscrowScore
;; version: 1.0.0
;; summary: Escrow agent reputation contract measuring transaction completion rates, dispute resolution fairness, and fund handling security with time-locked scoring
;; description: This contract tracks escrow agent performance metrics including successful transactions, dispute resolutions, and security practices with time-weighted scoring

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_AGENT_NOT_FOUND (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_INVALID_RATING (err u103))
(define-constant ERR_ALREADY_REGISTERED (err u104))
(define-constant ERR_TIME_LOCK_ACTIVE (err u105))
(define-constant ERR_INVALID_SCORE (err u106))

;; Time lock period (in blocks) - approximately 144 blocks per day
(define-constant SCORE_UPDATE_LOCK_PERIOD u144)
(define-constant REPUTATION_DECAY_PERIOD u4320) ;; ~30 days

;; data vars
(define-data-var total-agents uint u0)

;; data maps

;; Main escrow agent profile
(define-map escrow-agents
    principal
    {
        registered-at: uint,
        total-transactions: uint,
        completed-transactions: uint,
        disputed-transactions: uint,
        resolved-disputes: uint,
        total-volume-handled: uint,
        security-score: uint,
        last-score-update: uint,
        is-active: bool
    }
)

;; Time-locked score updates
(define-map pending-score-updates
    principal
    {
        new-security-score: uint,
        unlock-block: uint,
        proposed-by: principal
    }
)

;; Individual transaction records
(define-map transaction-records
    {agent: principal, tx-id: uint}
    {
        amount: uint,
        completed: bool,
        disputed: bool,
        resolved: bool,
        resolution-fair: bool,
        timestamp: uint
    }
)

;; Agent transaction counter
(define-map agent-tx-counter
    principal
    uint
)

;; Dispute resolution ratings
(define-map dispute-ratings
    {agent: principal, dispute-id: uint}
    {
        fairness-rating: uint, ;; 0-100
        rated-by: principal,
        timestamp: uint
    }
)

;; read only functions

;; Get agent profile
(define-read-only (get-agent-profile (agent principal))
    (ok (map-get? escrow-agents agent))
)

;; Calculate completion rate (returns percentage 0-100)
(define-read-only (get-completion-rate (agent principal))
    (match (map-get? escrow-agents agent)
        agent-data
            (if (> (get total-transactions agent-data) u0)
                (ok (/ (* (get completed-transactions agent-data) u100) (get total-transactions agent-data)))
                (ok u0)
            )
        (err ERR_AGENT_NOT_FOUND)
    )
)

;; Calculate dispute resolution rate (returns percentage 0-100)
(define-read-only (get-dispute-resolution-rate (agent principal))
    (match (map-get? escrow-agents agent)
        agent-data
            (if (> (get disputed-transactions agent-data) u0)
                (ok (/ (* (get resolved-disputes agent-data) u100) (get disputed-transactions agent-data)))
                (ok u100) ;; No disputes means perfect record
            )
        (err ERR_AGENT_NOT_FOUND)
    )
)

;; Calculate overall reputation score (0-1000 scale)
(define-read-only (get-reputation-score (agent principal))
    (match (map-get? escrow-agents agent)
        agent-data
            (let
                (
                    (completion-rate (unwrap-panic (get-completion-rate agent)))
                    (dispute-rate (unwrap-panic (get-dispute-resolution-rate agent)))
                    (security-score (get security-score agent-data))
                    (age-blocks (- stacks-block-height (get registered-at agent-data)))
                    (age-bonus (if (> age-blocks REPUTATION_DECAY_PERIOD) u50 (/ (* age-blocks u50) REPUTATION_DECAY_PERIOD)))
                    ;; Weighted scoring: 40% completion, 30% dispute resolution, 25% security, 5% age
                    (weighted-score (+
                        (/ (* completion-rate u400) u100)
                        (/ (* dispute-rate u300) u100)
                        (/ (* security-score u250) u100)
                        age-bonus
                    ))
                )
                (ok weighted-score)
            )
        (err ERR_AGENT_NOT_FOUND)
    )
)

;; Get transaction record
(define-read-only (get-transaction (agent principal) (tx-id uint))
    (ok (map-get? transaction-records {agent: agent, tx-id: tx-id}))
)

;; Get pending score update
(define-read-only (get-pending-score-update (agent principal))
    (ok (map-get? pending-score-updates agent))
)

;; Check if agent is registered
(define-read-only (is-registered (agent principal))
    (ok (is-some (map-get? escrow-agents agent)))
)

;; Get total number of agents
(define-read-only (get-total-agents)
    (ok (var-get total-agents))
)

;; public functions

;; Register as an escrow agent
(define-public (register-agent)
    (let
        (
            (caller tx-sender)
        )
        (asserts! (is-none (map-get? escrow-agents caller)) ERR_ALREADY_REGISTERED)
        (map-set escrow-agents caller
            {
                registered-at: stacks-block-height,
                total-transactions: u0,
                completed-transactions: u0,
                disputed-transactions: u0,
                resolved-disputes: u0,
                total-volume-handled: u0,
                security-score: u50, ;; Start with neutral security score
                last-score-update: stacks-block-height,
                is-active: true
            }
        )
        (var-set total-agents (+ (var-get total-agents) u1))
        (ok true)
    )
)

;; Record a new transaction
(define-public (record-transaction (amount uint))
    (let
        (
            (agent tx-sender)
            (agent-data (unwrap! (map-get? escrow-agents agent) ERR_AGENT_NOT_FOUND))
            (current-tx-count (default-to u0 (map-get? agent-tx-counter agent)))
            (new-tx-id (+ current-tx-count u1))
        )
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)

        ;; Update agent stats
        (map-set escrow-agents agent
            (merge agent-data {
                total-transactions: (+ (get total-transactions agent-data) u1),
                total-volume-handled: (+ (get total-volume-handled agent-data) amount)
            })
        )

        ;; Record transaction
        (map-set transaction-records
            {agent: agent, tx-id: new-tx-id}
            {
                amount: amount,
                completed: false,
                disputed: false,
                resolved: false,
                resolution-fair: false,
                timestamp: stacks-block-height
            }
        )

        ;; Update counter
        (map-set agent-tx-counter agent new-tx-id)

        (ok new-tx-id)
    )
)

;; Complete a transaction successfully
(define-public (complete-transaction (tx-id uint))
    (let
        (
            (agent tx-sender)
            (agent-data (unwrap! (map-get? escrow-agents agent) ERR_AGENT_NOT_FOUND))
            (tx-data (unwrap! (map-get? transaction-records {agent: agent, tx-id: tx-id}) ERR_INVALID_AMOUNT))
        )
        ;; Update transaction record
        (map-set transaction-records
            {agent: agent, tx-id: tx-id}
            (merge tx-data {completed: true})
        )

        ;; Update agent stats
        (map-set escrow-agents agent
            (merge agent-data {
                completed-transactions: (+ (get completed-transactions agent-data) u1)
            })
        )

        (ok true)
    )
)

;; Report a dispute
(define-public (report-dispute (agent principal) (tx-id uint))
    (let
        (
            (agent-data (unwrap! (map-get? escrow-agents agent) ERR_AGENT_NOT_FOUND))
            (tx-data (unwrap! (map-get? transaction-records {agent: agent, tx-id: tx-id}) ERR_INVALID_AMOUNT))
        )
        ;; Update transaction record
        (map-set transaction-records
            {agent: agent, tx-id: tx-id}
            (merge tx-data {disputed: true})
        )

        ;; Update agent stats
        (map-set escrow-agents agent
            (merge agent-data {
                disputed-transactions: (+ (get disputed-transactions agent-data) u1)
            })
        )

        (ok true)
    )
)

;; Resolve a dispute with fairness rating
(define-public (resolve-dispute (tx-id uint) (fairness-rating uint))
    (let
        (
            (agent tx-sender)
            (agent-data (unwrap! (map-get? escrow-agents agent) ERR_AGENT_NOT_FOUND))
            (tx-data (unwrap! (map-get? transaction-records {agent: agent, tx-id: tx-id}) ERR_INVALID_AMOUNT))
        )
        (asserts! (<= fairness-rating u100) ERR_INVALID_RATING)

        ;; Update transaction record
        (map-set transaction-records
            {agent: agent, tx-id: tx-id}
            (merge tx-data {
                resolved: true,
                resolution-fair: (>= fairness-rating u50)
            })
        )

        ;; Update agent stats
        (map-set escrow-agents agent
            (merge agent-data {
                resolved-disputes: (+ (get resolved-disputes agent-data) u1)
            })
        )

        (ok true)
    )
)

;; Propose security score update (time-locked)
(define-public (propose-security-score-update (agent principal) (new-score uint))
    (let
        (
            (agent-data (unwrap! (map-get? escrow-agents agent) ERR_AGENT_NOT_FOUND))
        )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (<= new-score u100) ERR_INVALID_SCORE)

        ;; Set pending update with time lock
        (map-set pending-score-updates agent
            {
                new-security-score: new-score,
                unlock-block: (+ stacks-block-height SCORE_UPDATE_LOCK_PERIOD),
                proposed-by: tx-sender
            }
        )

        (ok true)
    )
)

;; Execute pending security score update (after time lock)
(define-public (execute-security-score-update (agent principal))
    (let
        (
            (agent-data (unwrap! (map-get? escrow-agents agent) ERR_AGENT_NOT_FOUND))
            (pending-update (unwrap! (map-get? pending-score-updates agent) ERR_AGENT_NOT_FOUND))
        )
        (asserts! (>= stacks-block-height (get unlock-block pending-update)) ERR_TIME_LOCK_ACTIVE)

        ;; Update security score
        (map-set escrow-agents agent
            (merge agent-data {
                security-score: (get new-security-score pending-update),
                last-score-update: stacks-block-height
            })
        )

        ;; Clear pending update
        (map-delete pending-score-updates agent)

        (ok true)
    )
)

;; Toggle agent active status (by contract owner)
(define-public (set-agent-status (agent principal) (active bool))
    (let
        (
            (agent-data (unwrap! (map-get? escrow-agents agent) ERR_AGENT_NOT_FOUND))
        )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)

        (map-set escrow-agents agent
            (merge agent-data {is-active: active})
        )

        (ok true)
    )
)

;; Rate dispute resolution fairness
(define-public (rate-dispute-resolution (agent principal) (dispute-id uint) (fairness-rating uint))
    (begin
        (asserts! (<= fairness-rating u100) ERR_INVALID_RATING)
        (asserts! (unwrap! (is-registered agent) ERR_AGENT_NOT_FOUND) ERR_AGENT_NOT_FOUND)

        (map-set dispute-ratings
            {agent: agent, dispute-id: dispute-id}
            {
                fairness-rating: fairness-rating,
                rated-by: tx-sender,
                timestamp: stacks-block-height
            }
        )

        (ok true)
    )
)
