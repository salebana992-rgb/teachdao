;; TeachDAO - Teacher Reward DAO
;; Single-contract DAO for proposing and voting to reward excellent teachers.
;; No cross-contract calls or traits. Rewards tracked as internal uSTX ledger.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants and error codes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant ERR-NOT-OWNER u100)
(define-constant ERR-NOT-MEMBER u101)
(define-constant ERR-TEACHER-NOT-FOUND u102)
(define-constant ERR-TEACHER-INACTIVE u103)
(define-constant ERR-PROPOSAL-NOT-FOUND u104)
(define-constant ERR-ALREADY-VOTED u105)
(define-constant ERR-NOT-IN-WINDOW u106)
(define-constant ERR-ALREADY-EXECUTED u107)
(define-constant ERR-CANCELED u108)
(define-constant ERR-NO-AUTH u109)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data variables (DAO parameters and state counters)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-data-var next-teacher-id uint u1)
(define-data-var next-proposal-id uint u1)

;; DAO admin (must be initialized once); optional to allow a one-time setup
(define-data-var admin (optional principal) none)

;; Default voting period (in blocks) and quorum (minimum for-votes required)
(define-data-var voting-period uint u144)    ;; ~24 hours on 10-minute blocks
(define-data-var quorum uint u1)

;; Simulated height counter for proposal windows (no chain dependency)
(define-data-var current-height uint u0)

;; Optional global pause switch
(define-data-var paused bool false)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Teachers indexed by monotonically increasing id
(define-map teachers
  { id: uint }
  { name: (string-utf8 64)
    , account: principal
    , url: (string-utf8 128)
    , active: bool
    , total-rewards: uint })

;; Members: voting-power drives weight of votes
(define-map members
  { who: principal }
  { voting-power: uint
    , joined-at: uint })

;; Proposals to reward teachers
(define-map proposals
  { id: uint }
  { title: (string-utf8 100)
    , description: (string-utf8 256)
    , teacher-id: uint
    , reward: uint
    , proposer: principal
    , start-height: uint
    , end-height: uint
    , executed: bool
    , canceled: bool
    , for-votes: uint
    , against-votes: uint })

;; Vote receipts to prevent double voting
(define-map receipts
  { proposal-id: uint, voter: principal }
  { voted: bool
    , support: bool
    , weight: uint })

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers and guards
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (get-admin)
  (var-get admin)
)

(define-read-only (is-admin (who principal))
  (match (var-get admin)
    a (is-eq a who)
    false)
)

(define-read-only (is-paused)
  (var-get paused)
)

(define-read-only (is-member (who principal))
  (is-some (map-get? members { who: who }))
)

(define-private (assert-admin)
  (match (var-get admin)
    a (if (is-eq tx-sender a) (ok true) (err ERR-NOT-OWNER))
    (err ERR-NOT-OWNER)))

(define-private (assert-not-paused)
  (if (var-get paused)
      (err ERR-NO-AUTH)
      (ok true)))

(define-private (assert-member (who principal))
  (match (map-get? members { who: who })
    m (ok true)
    (err ERR-NOT-MEMBER)))

(define-read-only (get-params)
  { voting-period: (var-get voting-period)
    , quorum: (var-get quorum)
    , paused: (var-get paused) })

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Admin functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; One-time initializer to set the DAO admin. Fails if already set.
(define-public (init-admin (who principal))
  (match (var-get admin)
    a (err ERR-NO-AUTH)
    (begin (var-set admin (some who)) (ok true))))

(define-public (set-paused (flag bool))
  (begin
    (unwrap! (assert-admin) (err ERR-NOT-OWNER))
    (var-set paused flag)
    (ok true)))

;; Advance the internal height counter by delta (admin only)
(define-public (tick (delta uint))
  (begin
    (unwrap! (assert-admin) (err ERR-NOT-OWNER))
    (var-set current-height (+ (var-get current-height) delta))
    (ok (var-get current-height))))

(define-public (set-member (who principal) (voting-power uint))
  (begin
    (unwrap! (assert-admin) (err ERR-NOT-OWNER))
    (unwrap! (assert-not-paused) (err ERR-NO-AUTH))
    (map-set members { who: who }
      { voting-power: voting-power, joined-at: (var-get current-height) })
    (ok true)))

(define-public (remove-member (who principal))
  (begin
    (unwrap! (assert-admin) (err ERR-NOT-OWNER))
    (map-delete members { who: who })
    (ok true)))

(define-public (set-voting-params (new-period uint) (new-quorum uint))
  (begin
    (unwrap! (assert-admin) (err ERR-NOT-OWNER))
    (var-set voting-period new-period)
    (var-set quorum new-quorum)
    (ok true)))

(define-public (add-teacher (name (string-utf8 64)) (account principal) (url (string-utf8 128)))
  (begin
    (unwrap! (assert-admin) (err ERR-NOT-OWNER))
    (unwrap! (assert-not-paused) (err ERR-NO-AUTH))
    (let ((id (var-get next-teacher-id)))
      (map-set teachers { id: id }
        { name: name
          , account: account
          , url: url
          , active: true
          , total-rewards: u0 })
      (var-set next-teacher-id (+ id u1))
      (ok id))))

(define-public (deactivate-teacher (teacher-id uint))
  (begin
    (unwrap! (assert-admin) (err ERR-NOT-OWNER))
    (match (map-get? teachers { id: teacher-id })
      teacher
        (begin
          (map-set teachers { id: teacher-id }
            { name: (get name teacher)
              , account: (get account teacher)
              , url: (get url teacher)
              , active: false
              , total-rewards: (get total-rewards teacher) })
          (ok true))
      (err ERR-TEACHER-NOT-FOUND))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Governance: proposals and voting
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (make-proposal
    (teacher-id uint)
    (reward uint)
    (title (string-utf8 100))
    (description (string-utf8 256)))
  (begin
    (unwrap! (assert-member tx-sender) (err ERR-NOT-MEMBER))
    (unwrap! (assert-not-paused) (err ERR-NO-AUTH))
    (let ((t (map-get? teachers { id: teacher-id })))
      (match t
        teacher
          (if (get active teacher)
              (let ((id (var-get next-proposal-id))
                    (start (var-get current-height))
                    (end (+ (var-get current-height) (var-get voting-period))))
                (map-set proposals { id: id }
                  { title: title
                    , description: description
                    , teacher-id: teacher-id
                    , reward: reward
                    , proposer: tx-sender
                    , start-height: start
                    , end-height: end
                    , executed: false
                    , canceled: false
                    , for-votes: u0
                    , against-votes: u0 })
                (var-set next-proposal-id (+ id u1))
                (ok id))
              (err ERR-TEACHER-INACTIVE))
        (err ERR-TEACHER-NOT-FOUND)))))

(define-private (proposal-window-open? (p {start-height: uint, end-height: uint}))
  (let ((bh (var-get current-height)))
    (and (>= bh (get start-height p)) (<= bh (get end-height p)))))

(define-read-only (get-proposal-window (proposal-id uint))
  (match (map-get? proposals { id: proposal-id })
    p { start: (get start-height p), end: (get end-height p), now: (var-get current-height) }
    { start: u0, end: u0, now: (var-get current-height) }))

(define-public (vote (proposal-id uint) (support bool))
  (begin
    (unwrap! (assert-member tx-sender) (err ERR-NOT-MEMBER))
    (match (map-get? proposals { id: proposal-id })
      p
        (if (or (get executed p) (get canceled p))
            (err ERR-ALREADY-EXECUTED)
            (if (proposal-window-open? { start-height: (get start-height p), end-height: (get end-height p) })
                (let ((existing (map-get? receipts { proposal-id: proposal-id, voter: tx-sender })))
                  (match existing
                    r (if (get voted r)
                          (err ERR-ALREADY-VOTED)
                          (err ERR-ALREADY-VOTED)) ;; should not happen
                    (let ((m (unwrap! (map-get? members { who: tx-sender }) (err ERR-NOT-MEMBER)))
                          (w (get voting-power m)))
                      (map-set receipts { proposal-id: proposal-id, voter: tx-sender }
                        { voted: true, support: support, weight: w })
                      (if support
                          (map-set proposals { id: proposal-id }
                            { title: (get title p)
                              , description: (get description p)
                              , teacher-id: (get teacher-id p)
                              , reward: (get reward p)
                              , proposer: (get proposer p)
                              , start-height: (get start-height p)
                              , end-height: (get end-height p)
                              , executed: (get executed p)
                              , canceled: (get canceled p)
                              , for-votes: (+ (get for-votes p) w)
                              , against-votes: (get against-votes p) })
                          (map-set proposals { id: proposal-id }
                            { title: (get title p)
                              , description: (get description p)
                              , teacher-id: (get teacher-id p)
                              , reward: (get reward p)
                              , proposer: (get proposer p)
                              , start-height: (get start-height p)
                              , end-height: (get end-height p)
                              , executed: (get executed p)
                              , canceled: (get canceled p)
                              , for-votes: (get for-votes p)
                              , against-votes: (+ (get against-votes p) w) }))
                      (ok true))))
                (err ERR-NOT-IN-WINDOW)))
      (err ERR-PROPOSAL-NOT-FOUND))))

(define-public (cancel-proposal (proposal-id uint))
  (match (map-get? proposals { id: proposal-id })
    p (if (get executed p)
          (err ERR-ALREADY-EXECUTED)
          (let ((is-admin-sender (match (var-get admin) a (is-eq tx-sender a) false)))
            (if (or (is-eq tx-sender (get proposer p)) is-admin-sender)
                (begin
                  (map-set proposals { id: proposal-id }
                    { title: (get title p)
                      , description: (get description p)
                      , teacher-id: (get teacher-id p)
                      , reward: (get reward p)
                      , proposer: (get proposer p)
                      , start-height: (get start-height p)
                      , end-height: (get end-height p)
                      , executed: false
                      , canceled: true
                      , for-votes: (get for-votes p)
                      , against-votes: (get against-votes p) })
                  (ok true))
                (err ERR-NO-AUTH))))
    (err ERR-PROPOSAL-NOT-FOUND)))

(define-public (execute-proposal (proposal-id uint))
  (match (map-get? proposals { id: proposal-id })
    p (if (or (get executed p) (get canceled p))
          (err ERR-ALREADY-EXECUTED)
          (if (> (var-get current-height) (get end-height p))
              (let ((q (var-get quorum))
                    (for (get for-votes p)))
                (if (>= for q)
                    (let ((t (unwrap! (map-get? teachers { id: (get teacher-id p) }) (err ERR-TEACHER-NOT-FOUND))))
                      ;; mark executed
                      (map-set proposals { id: proposal-id }
                        { title: (get title p)
                          , description: (get description p)
                          , teacher-id: (get teacher-id p)
                          , reward: (get reward p)
                          , proposer: (get proposer p)
                          , start-height: (get start-height p)
                          , end-height: (get end-height p)
                          , executed: true
                          , canceled: false
                          , for-votes: (get for-votes p)
                          , against-votes: (get against-votes p) })
                      ;; increment teacher's internal reward ledger
                      (map-set teachers { id: (get teacher-id p) }
                        { name: (get name t)
                          , account: (get account t)
                          , url: (get url t)
                          , active: (get active t)
                          , total-rewards: (+ (get total-rewards t) (get reward p)) })
                      (ok true))
                    (err ERR-NO-AUTH)))
              (err ERR-NOT-IN-WINDOW)))
    (err ERR-PROPOSAL-NOT-FOUND)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-only views
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (get-teacher (teacher-id uint))
  (match (map-get? teachers { id: teacher-id })
    t (some t)
    none))

(define-read-only (get-proposal (proposal-id uint))
  (match (map-get? proposals { id: proposal-id })
    p (some p)
    none))

(define-read-only (get-receipt (proposal-id uint) (voter principal))
  (match (map-get? receipts { proposal-id: proposal-id, voter: voter })
    r (some r)
    none))

(define-read-only (get-member (who principal))
  (match (map-get? members { who: who })
    m (some m)
    none))

(define-read-only (next-ids)
  { next-teacher-id: (var-get next-teacher-id)
    , next-proposal-id: (var-get next-proposal-id) })

(define-read-only (can-execute (proposal-id uint))
  (match (map-get? proposals { id: proposal-id })
    p (and (> (var-get current-height) (get end-height p))
           (not (get executed p))
           (not (get canceled p))
           (>= (get for-votes p) (var-get quorum)))
    false))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; End of contract
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
