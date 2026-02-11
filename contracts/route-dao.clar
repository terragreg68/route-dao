;; RouteDAO - Blockchain Bus Route DAO
;; A simple, self-contained DAO for proposing and voting on community bus routes.
;; - No traits
;; - No cross-contract calls
;; - Single-file implementation

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Token definition
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-fungible-token route)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants and error codes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant ERR-NOT-AUTH                 u100)
(define-constant ERR-ALREADY-BOOTSTRAPPED     u101)
(define-constant ERR-PROPOSAL-NOT-FOUND       u200)
(define-constant ERR-PROPOSAL-ACTIVE          u201)
(define-constant ERR-PROPOSAL-CLOSED          u202)
(define-constant ERR-ALREADY-VOTED            u203)
(define-constant ERR-VOTING-NOT-STARTED       u204)
(define-constant ERR-VOTING-ENDED             u205)
(define-constant ERR-NO-QUORUM                u206)
(define-constant ERR-NOT-PROPOSER             u207)
(define-constant ERR-ALREADY-EXECUTED         u208)
(define-constant ERR-CANCELED                 u209)
(define-constant ERR-INVALID-PARAMS           u210)
(define-constant ERR-NOT-MEMBER               u211)
(define-constant ERR-INSUFFICIENT-BAL         u212)

(define-constant DEFAULT-VOTE-LENGTH          u720)  ;; blocks (approx ~5h @ 25s)
(define-constant MAX-VOTE-LENGTH              u10080) ;; ~1 week
(define-constant DEFAULT-MIN-QUORUM           u100)
(define-constant MAX-QUORUM                   u1000000000)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data variables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Owner is set once via bootstrap; kept optional to avoid deployment ambiguity.
(define-data-var owner (optional principal) none)

(define-data-var next-proposal-id uint u1)
(define-data-var default-vote-length uint DEFAULT-VOTE-LENGTH)
(define-data-var default-min-quorum uint DEFAULT-MIN-QUORUM)
(define-data-var active-route-count uint u0)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-map members principal bool)

(define-map proposals
  { id: uint }
  {
    proposer: principal,
    title: (string-utf8 80),
    description: (string-utf8 280),
    start-block: uint,
    end-block: uint,
    min-quorum: uint,
    for-votes: uint,
    against-votes: uint,
    executed: bool,
    canceled: bool,
    approved: bool,
    created-at: uint
  }
)

(define-map votes
  { id: uint, voter: principal }
  { weight: uint, support: bool }
)

(define-map active-routes
  { id: uint }
  { title: (string-utf8 80), description: (string-utf8 280), set-block: uint }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Private helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (is-owner (who principal))
  (match (var-get owner)
    owner-opt (is-eq who owner-opt)
    false)
)

(define-private (assert-owner)
  (if (is-owner tx-sender)
      (ok true)
      (err ERR-NOT-AUTH)))

(define-private (now) u0)

(define-private (proposal-exists (pid uint))
  (is-some (map-get? proposals { id: pid }))
)

(define-private (get-proposal! (pid uint))
  (match (map-get? proposals { id: pid })
    p (ok p)
    (err ERR-PROPOSAL-NOT-FOUND))
)

(define-private (is-vote-open (p { proposer: principal,
                                   title: (string-utf8 80),
                                   description: (string-utf8 280),
                                   start-block: uint,
                                   end-block: uint,
                                   min-quorum: uint,
                                   for-votes: uint,
                                   against-votes: uint,
                                   executed: bool,
                                   canceled: bool,
                                   approved: bool,
                                   created-at: uint }))
  (let ((n (now)))
    (and (>= n (get start-block p)) (<= n (get end-block p))))
)

(define-private (has-voted (pid uint) (who principal))
  (is-some (map-get? votes { id: pid, voter: who }))
)

(define-private (only-proposer-or-owner (pid uint))
(let ((p (unwrap! (get-proposal! pid) (err ERR-PROPOSAL-NOT-FOUND))))
    (if (or (is-owner tx-sender) (is-eq tx-sender (get proposer p)))
        (ok true)
        (err ERR-NOT-PROPOSER)))
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public admin/setup
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (bootstrap)
  (begin
    (if (is-some (var-get owner))
        (err ERR-ALREADY-BOOTSTRAPPED)
        (let ()
          (var-set owner (some tx-sender))
          (ok true))))
)

(define-public (set-defaults (vote-length uint) (min-quorum uint))
  (begin
    (unwrap! (assert-owner) (err ERR-NOT-AUTH))
    (if (or (> vote-length MAX-VOTE-LENGTH) (is-eq vote-length u0))
        (err ERR-INVALID-PARAMS)
        (if (or (is-eq min-quorum u0) (> min-quorum MAX-QUORUM))
            (err ERR-INVALID-PARAMS)
            (begin
              (var-set default-vote-length vote-length)
              (var-set default-min-quorum min-quorum)
              (ok true)))))
)

(define-public (register-member)
  (begin
    (map-set members tx-sender true)
    (ok true))
)

(define-public (mint (recipient principal) (amount uint))
  (begin
    (unwrap! (assert-owner) (err ERR-NOT-AUTH))
    (unwrap! (ft-mint? route amount recipient) (err ERR-INVALID-PARAMS))
    (ok true))
)

(define-public (burn (from principal) (amount uint))
  (begin
    (unwrap! (assert-owner) (err ERR-NOT-AUTH))
    (unwrap! (ft-burn? route amount from) (err ERR-INVALID-PARAMS))
    (ok true))
)

(define-public (transfer (sender principal) (recipient principal) (amount uint))
  (if (is-eq sender tx-sender)
      (ft-transfer? route amount sender recipient)
      (err ERR-NOT-AUTH))
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Governance: proposals and voting
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (propose-route
    (title (string-utf8 80))
    (description (string-utf8 280))
    (maybe-vote-length (optional uint))
    (maybe-min-quorum (optional uint)))
  (let (
        (pid (var-get next-proposal-id))
        (bal (ft-get-balance route tx-sender))
        (len (default-to (var-get default-vote-length) maybe-vote-length))
        (quorum (default-to (var-get default-min-quorum) maybe-min-quorum))
        (start (+ (now) u1))
        (end (+ (now) (default-to (var-get default-vote-length) maybe-vote-length)))
      )
    (begin
      (if (or (is-eq bal u0) (not (default-to false (map-get? members tx-sender))))
          (err ERR-INSUFFICIENT-BAL)
          (if (or (is-eq len u0) (> len MAX-VOTE-LENGTH) (is-eq quorum u0) (> quorum MAX-QUORUM))
              (err ERR-INVALID-PARAMS)
              (begin
                (map-set proposals { id: pid }
                  {
                    proposer: tx-sender,
                    title: title,
                    description: description,
                    start-block: start,
                    end-block: (+ start len),
                    min-quorum: quorum,
                    for-votes: u0,
                    against-votes: u0,
                    executed: false,
                    canceled: false,
                    approved: false,
                    created-at: (now)
                  })
                (var-set next-proposal-id (+ pid u1))
                (ok pid))))))
)

(define-public (vote (pid uint) (support bool))
  (let (
        (p (unwrap! (get-proposal! pid) (err ERR-PROPOSAL-NOT-FOUND)))
        (n (now))
        (w (ft-get-balance route tx-sender))
      )
    (begin
      (try! (if (is-eq w u0) (err ERR-INSUFFICIENT-BAL) (ok true)))
      (try! (if (get canceled p) (err ERR-CANCELED) (ok true)))
      (try! (if (get executed p) (err ERR-ALREADY-EXECUTED) (ok true)))
      (try! (if (< n (get start-block p)) (err ERR-VOTING-NOT-STARTED) (ok true)))
      (try! (if (> n (get end-block p)) (err ERR-VOTING-ENDED) (ok true)))
      (try! (if (has-voted pid tx-sender) (err ERR-ALREADY-VOTED) (ok true)))
      (begin
        (map-set votes { id: pid, voter: tx-sender } { weight: w, support: support })
        (if support
            (let ((new-for (+ (get for-votes p) w)))
              (map-set proposals { id: pid } (merge p { for-votes: new-for })))
            (let ((new-against (+ (get against-votes p) w)))
              (map-set proposals { id: pid } (merge p { against-votes: new-against }))))
        (ok true))))
)

(define-public (cancel-proposal (pid uint))
  (let ((p (unwrap! (get-proposal! pid) (err ERR-PROPOSAL-NOT-FOUND))))
    (begin
      (unwrap! (only-proposer-or-owner pid) (err ERR-NOT-PROPOSER))
      (try! (if (get executed p) (err ERR-ALREADY-EXECUTED) (ok true)))
      (map-set proposals { id: pid } (merge p { canceled: true }))
      (ok true)))
)

(define-public (execute-proposal (pid uint))
  (let ((p (unwrap! (get-proposal! pid) (err ERR-PROPOSAL-NOT-FOUND)))
        (n (now)))
    (begin
      (try! (if (get executed p) (err ERR-ALREADY-EXECUTED) (ok true)))
      (try! (if (get canceled p) (err ERR-CANCELED) (ok true)))
      (try! (if (<= n (get end-block p)) (err ERR-PROPOSAL-ACTIVE) (ok true)))
      (let (
            (total (+ (get for-votes p) (get against-votes p)))
            (passed (> (get for-votes p) (get against-votes p)))
          )
        (if (< total (get min-quorum p))
            (err ERR-NO-QUORUM)
            (begin
              (map-set proposals { id: pid } (merge p { executed: true, approved: passed }))
              (if passed
                  (let ((cnt (var-get active-route-count)))
                    (begin
                      (map-set active-routes { id: pid }
                        { title: (get title p), description: (get description p), set-block: n })
                      (var-set active-route-count (+ cnt u1))
                      (ok true)))
                  (ok true)))))))
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-only helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (get-owner) (var-get owner))

(define-read-only (get-defaults)
  { vote-length: (var-get default-vote-length), min-quorum: (var-get default-min-quorum) }
)

(define-read-only (is-member (who principal))
  (default-to false (map-get? members who))
)

(define-read-only (get-balance (who principal))
  (ft-get-balance route who)
)

(define-read-only (get-total-supply)
  (ft-get-supply route)
)

(define-read-only (get-proposal (pid uint))
  (map-get? proposals { id: pid })
)

(define-read-only (get-vote (pid uint) (who principal))
  (map-get? votes { id: pid, voter: who })
)

(define-read-only (get-next-proposal-id)
  (var-get next-proposal-id)
)

(define-read-only (is-open (pid uint))
  (match (map-get? proposals { id: pid })
    p (is-vote-open p)
    false)
)

(define-read-only (can-execute (pid uint))
  (match (map-get? proposals { id: pid })
    p (let ((n (now)))
        (and (not (get executed p)) (not (get canceled p)) (> n (get end-block p))))
    false)
)

(define-read-only (get-active-route (pid uint))
  (map-get? active-routes { id: pid })
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Convenience: multi-getters (to help front-ends in a single call)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (get-proposal-with-status (pid uint))
  (match (map-get? proposals { id: pid })
    p (let (
            (n (now))
            (open (and (>= (now) (get start-block p)) (<= (now) (get end-block p))))
            (total (+ (get for-votes p) (get against-votes p)))
          )
        (ok {
          id: pid,
          proposer: (get proposer p),
          title: (get title p),
          description: (get description p),
          start-block: (get start-block p),
          end-block: (get end-block p),
          min-quorum: (get min-quorum p),
          for-votes: (get for-votes p),
          against-votes: (get against-votes p),
          executed: (get executed p),
          canceled: (get canceled p),
          approved: (get approved p),
          open: open,
          total: total,
          now: n
        }))
    (err ERR-PROPOSAL-NOT-FOUND))
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; End of contract
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
