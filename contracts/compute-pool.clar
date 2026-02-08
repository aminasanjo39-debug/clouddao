;; CloudDAO - Decentralized AI Compute Pool
;; A single-contract implementation that tokenizes distributed compute for AI tasks.
;; - Internal fungible token: Compute Credits (CC)
;; - Providers stake CC to register, claim jobs, and get paid on acceptance
;; - Clients escrow CC as job rewards
;; - Disputes are resolved by the contract owner
;;
;; Design constraints:
;; - No cross-contract calls
;; - No trait usage
;; - Single .clar file, simple and clean

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants & Error Codes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant ERR-NOT-OWNER u100)
(define-constant ERR-INSUFFICIENT-BALANCE u101)
(define-constant ERR-NOT-PROVIDER u102)
(define-constant ERR-ALREADY-PROVIDER u103)
(define-constant ERR-NO-SUCH-JOB u104)
(define-constant ERR-ALREADY-CLAIMED u105)
(define-constant ERR-NOT-CLAIMED u106)
(define-constant ERR-NOT-CLIENT u107)
(define-constant ERR-NOT-JOB-PROVIDER u108)
(define-constant ERR-INVALID-STATUS u109)
(define-constant ERR-DEADLINE-PASSED u110)
(define-constant ERR-CANNOT-CANCEL u112)
(define-constant ERR-ALREADY-SUBMITTED u113)
(define-constant ERR-NO-RESULT u114)
(define-constant ERR-NOT-DISPUTED u115)
(define-constant ERR-NOT-UNCLAIMED u116)
(define-constant ERR-ZERO-AMOUNT u117)
(define-constant ERR-STAKE-LOW u118)
(define-constant ERR-ACTIVE-JOBS u119)

(define-constant JOB-STATUS-OPEN u0)
(define-constant JOB-STATUS-CLAIMED u1)
(define-constant JOB-STATUS-SUBMITTED u2)
(define-constant JOB-STATUS-COMPLETED u3)
(define-constant JOB-STATUS-DISPUTED u4)
(define-constant JOB-STATUS-CANCELLED u5)

(define-constant TOKEN-NAME (some "Compute Credits"))
(define-constant TOKEN-SYMBOL (some "CC"))
(define-constant TOKEN-DECIMALS u6)
(define-constant MIN-STAKE u1000)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data Vars & Maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-data-var contract-owner principal tx-sender)
(define-data-var total-supply uint u0)
(define-data-var next-job-id uint u0)

;; balances: amount of CC held by a principal
(define-map balances
  (tuple (owner principal))
  (tuple (balance uint)))

;; providers: registered workers and their state
(define-map providers
  (tuple (addr principal))
  (tuple (registered bool)
         (stake uint)
         (active-jobs uint)
         (reputation uint)))

;; jobs: metadata and lifecycle info
(define-map jobs
  (tuple (id uint))
  (tuple (client principal)
         (provider (optional principal))
         (reward uint)
         (description-hash (buff 32))
         (result-hash (optional (buff 32)))
         (status uint)
         (created-at uint)
         (deadline uint)
         (disputed bool)))

;; escrow: locked reward per job-id
(define-map escrow
  (tuple (id uint))
  (tuple (amount uint)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Internal helpers (read-only)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (is-owner (who principal))
  (is-eq who (var-get contract-owner)))

(define-read-only (balance-of (who principal))
  (let ((entry (map-get? balances {owner: who})))
    (match entry e (get balance e) u0)))

(define-read-only (total-supply-read)
  (var-get total-supply))

(define-read-only (get-next-job-id)
  (var-get next-job-id))

(define-read-only (get-provider (who principal))
  (map-get? providers {addr: who}))

(define-read-only (get-job (job-id uint))
  (map-get? jobs {id: job-id}))

(define-read-only (get-escrow (job-id uint))
  (let ((e (map-get? escrow {id: job-id})))
    (match e v (get amount v) u0)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Token: Compute Credits (internal, no trait)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (token-name) TOKEN-NAME)
(define-read-only (token-symbol) TOKEN-SYMBOL)
(define-read-only (token-decimals) TOKEN-DECIMALS)

(define-public (mint (to principal) (amount uint))
  (if (not (is-owner tx-sender))
      (err ERR-NOT-OWNER)
      (if (is-eq amount u0)
          (err ERR-ZERO-AMOUNT)
          (let ((old (balance-of to)))
            (begin
              (var-set total-supply (+ (var-get total-supply) amount))
              (map-set balances {owner: to} {balance: (+ old amount)})
              (ok true))))))

(define-public (burn (amount uint))
  (if (is-eq amount u0)
      (err ERR-ZERO-AMOUNT)
      (let ((bal (balance-of tx-sender)))
        (if (< bal amount)
            (err ERR-INSUFFICIENT-BALANCE)
            (begin
              (map-set balances {owner: tx-sender} {balance: (- bal amount)})
              (var-set total-supply (- (var-get total-supply) amount))
              (ok true))))))

(define-public (transfer (to principal) (amount uint))
  (let ((from tx-sender)
        (from-bal (balance-of tx-sender)))
    (if (or (is-eq amount u0) (> amount from-bal))
        (err ERR-INSUFFICIENT-BALANCE)
        (begin
          (map-set balances {owner: from} {balance: (- from-bal amount)})
          (map-set balances {owner: to} {balance: (+ (balance-of to) amount)})
          (ok true)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Provider lifecycle
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (register-provider (stake-amount uint))
  (let ((p tx-sender)
        (bal (balance-of tx-sender))
        (existing (map-get? providers {addr: tx-sender})))
    (if (< stake-amount MIN-STAKE)
        (err ERR-STAKE-LOW)
        (if (< bal stake-amount)
            (err ERR-INSUFFICIENT-BALANCE)
            (match existing e
              (if (get registered e)
                  (err ERR-ALREADY-PROVIDER)
                  (begin
                    (map-set balances {owner: p} {balance: (- bal stake-amount)})
                    (map-set providers {addr: p}
                      {registered: true, stake: stake-amount, active-jobs: u0, reputation: u0})
                    (ok true)))
              (begin
                (map-set balances {owner: p} {balance: (- bal stake-amount)})
                (map-set providers {addr: p}
                  {registered: true, stake: stake-amount, active-jobs: u0, reputation: u0})
                (ok true))))))
)

(define-public (unregister-provider)
  (let ((p tx-sender)
        (e (unwrap! (map-get? providers {addr: tx-sender}) (err ERR-NOT-PROVIDER))))
    (if (not (get registered e))
        (err ERR-NOT-PROVIDER)
        (if (not (is-eq (get active-jobs e) u0))
            (err ERR-ACTIVE-JOBS)
            (let ((stake (get stake e))
                  (bal (balance-of p)))
              (begin
                (map-set providers {addr: p}
                  {registered: false, stake: u0, active-jobs: u0, reputation: (get reputation e)})
                (map-set balances {owner: p} {balance: (+ bal stake)})
                (ok true))))))
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Jobs lifecycle
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (submit-job (description-hash (buff 32)) (reward uint) (deadline uint))
  (let ((client tx-sender)
        (bal (balance-of tx-sender)))
    (if (or (is-eq reward u0) (> reward bal))
        (err ERR-INSUFFICIENT-BALANCE)
        (let ((new-id (+ (var-get next-job-id) u1)))
          (begin
            (var-set next-job-id new-id)
            (map-set balances {owner: client} {balance: (- bal reward)})
            (map-set escrow {id: new-id} {amount: reward})
            (map-set jobs {id: new-id}
              {client: client,
               provider: none,
               reward: reward,
               description-hash: description-hash,
               result-hash: none,
               status: JOB-STATUS-OPEN,
               created-at: new-id,
               deadline: deadline,
               disputed: false})
            (ok new-id)))))
)

(define-public (cancel-job (job-id uint))
  (let ((j (unwrap! (map-get? jobs {id: job-id}) (err ERR-NO-SUCH-JOB))))
    (if (not (is-eq (get client j) tx-sender))
        (err ERR-NOT-CLIENT)
        (if (not (is-eq (get status j) JOB-STATUS-OPEN))
            (err ERR-CANNOT-CANCEL)
            (let ((amt (get-escrow job-id)))
              (begin
                (map-set jobs {id: job-id}
                  {client: (get client j),
                   provider: none,
                   reward: (get reward j),
                   description-hash: (get description-hash j),
                   result-hash: none,
                   status: JOB-STATUS-CANCELLED,
                   created-at: (get created-at j),
                   deadline: (get deadline j),
                   disputed: false})
                (map-set escrow {id: job-id} {amount: u0})
                (map-set balances {owner: tx-sender} {balance: (+ (balance-of tx-sender) amt)})
                (ok true))))))
)

(define-public (claim-job (job-id uint))
  (let ((p (unwrap! (map-get? providers {addr: tx-sender}) (err ERR-NOT-PROVIDER)))
        (j (unwrap! (map-get? jobs {id: job-id}) (err ERR-NO-SUCH-JOB))))
    (if (not (get registered p))
        (err ERR-NOT-PROVIDER)
        (if (not (is-eq (get status j) JOB-STATUS-OPEN))
            (err ERR-ALREADY-CLAIMED)
            (let ((new-active (+ (get active-jobs p) u1)))
              (begin
                (map-set jobs {id: job-id}
                  {client: (get client j),
                   provider: (some tx-sender),
                   reward: (get reward j),
                   description-hash: (get description-hash j),
                   result-hash: none,
                   status: JOB-STATUS-CLAIMED,
                   created-at: (get created-at j),
                   deadline: (get deadline j),
                   disputed: false})
                (map-set providers {addr: tx-sender}
                  {registered: true,
                   stake: (get stake p),
                   active-jobs: new-active,
                   reputation: (get reputation p)})
                (ok true))))))
)

(define-public (submit-result (job-id uint) (result-hash (buff 32)))
  (let ((j (unwrap! (map-get? jobs {id: job-id}) (err ERR-NO-SUCH-JOB))))
    (let ((pp (unwrap! (get provider j) (err ERR-NOT-CLAIMED))))
      (if (not (is-eq pp tx-sender))
          (err ERR-NOT-JOB-PROVIDER)
          (if (not (is-eq (get status j) JOB-STATUS-CLAIMED))
              (err ERR-NOT-CLAIMED)
              (begin
                (map-set jobs {id: job-id}
                  {client: (get client j),
                   provider: (some pp),
                   reward: (get reward j),
                   description-hash: (get description-hash j),
                   result-hash: (some result-hash),
                   status: JOB-STATUS-SUBMITTED,
                   created-at: (get created-at j),
                   deadline: (get deadline j),
                   disputed: false})
                (ok true)))))))

(define-public (accept-result (job-id uint))
  (let ((job-opt (map-get? jobs {id: job-id})))
    (let ((j (unwrap! job-opt (err ERR-NO-SUCH-JOB))))
      (if (not (is-eq (get client j) tx-sender))
          (err ERR-NOT-CLIENT)
          (if (not (is-eq (get status j) JOB-STATUS-SUBMITTED))
              (err ERR-INVALID-STATUS)
              (let ((pp-opt (get provider j))
                    (amt (get-escrow job-id)))
                (let ((pp (unwrap! pp-opt (err ERR-NOT-CLAIMED))))
                  (let ((pbal (balance-of pp))
                        (prov-entry-opt (map-get? providers {addr: pp})))
                    (let ((pe (unwrap! prov-entry-opt (err ERR-NOT-PROVIDER))))
                      (let ((new-active (- (get active-jobs pe) u1)))
                        (begin
                          (map-set balances {owner: pp} {balance: (+ pbal amt)})
                          (map-set escrow {id: job-id} {amount: u0})
                          (map-set providers {addr: pp}
                            {registered: (get registered pe),
                             stake: (get stake pe),
                             active-jobs: new-active,
                             reputation: (+ (get reputation pe) u1)})
                          (map-set jobs {id: job-id}
                            {client: (get client j),
                             provider: (some pp),
                             reward: (get reward j),
                             description-hash: (get description-hash j),
                             result-hash: (get result-hash j),
                             status: JOB-STATUS-COMPLETED,
                             created-at: (get created-at j),
                             deadline: (get deadline j),
                             disputed: false})
                          (ok true))))))))))))

(define-public (dispute-result (job-id uint))
  (let ((j (unwrap! (map-get? jobs {id: job-id}) (err ERR-NO-SUCH-JOB))))
    (if (not (is-eq (get client j) tx-sender))
        (err ERR-NOT-CLIENT)
        (if (not (is-eq (get status j) JOB-STATUS-SUBMITTED))
            (err ERR-INVALID-STATUS)
            (begin
              (map-set jobs {id: job-id}
                {client: (get client j),
                 provider: (get provider j),
                 reward: (get reward j),
                 description-hash: (get description-hash j),
                 result-hash: (get result-hash j),
                 status: JOB-STATUS-DISPUTED,
                 created-at: (get created-at j),
                 deadline: (get deadline j),
                 disputed: true})
              (ok true))))))

(define-public (resolve-dispute (job-id uint) (uphold-provider bool) (slash-amount uint))
  (if (not (is-owner tx-sender))
      (err ERR-NOT-OWNER)
      (let ((j (unwrap! (map-get? jobs {id: job-id}) (err ERR-NO-SUCH-JOB))))
        (if (not (is-eq (get status j) JOB-STATUS-DISPUTED))
            (err ERR-NOT-DISPUTED)
            (let ((prov (unwrap! (get provider j) (err ERR-NOT-CLAIMED)))
                  (amt (get-escrow job-id)))
              (let ((pe (unwrap! (map-get? providers {addr: prov}) (err ERR-NOT-PROVIDER))))
                (if uphold-provider
                    (let ((pbal (balance-of prov))
                          (new-active (- (get active-jobs pe) u1)))
                      (begin
                        (map-set balances {owner: prov} {balance: (+ pbal amt)})
                        (map-set escrow {id: job-id} {amount: u0})
                        (map-set providers {addr: prov}
                          {registered: (get registered pe),
                           stake: (get stake pe),
                           active-jobs: new-active,
                           reputation: (+ (get reputation pe) u1)})
                        (map-set jobs {id: job-id}
                          {client: (get client j),
                           provider: (some prov),
                           reward: (get reward j),
                           description-hash: (get description-hash j),
                           result-hash: (get result-hash j),
                           status: JOB-STATUS-COMPLETED,
                           created-at: (get created-at j),
                           deadline: (get deadline j),
                           disputed: false})
                        (ok true)))
                    (let ((c (get client j))
                          (cbal (balance-of (get client j)))
                          (stake0 (get stake pe))
                          (slash (if (> slash-amount stake0) stake0 slash-amount)))
                      (begin
                        (map-set balances {owner: c} {balance: (+ cbal amt)})
                        (map-set escrow {id: job-id} {amount: u0})
                        (map-set providers {addr: prov}
                          {registered: (get registered pe),
                           stake: (- stake0 slash),
                           active-jobs: (get active-jobs pe),
                           reputation: (get reputation pe)})
                        (var-set total-supply (- (var-get total-supply) slash))
                        (map-set jobs {id: job-id}
                          {client: c,
                           provider: (some prov),
                           reward: (get reward j),
                           description-hash: (get description-hash j),
                           result-hash: (get result-hash j),
                           status: JOB-STATUS-CANCELLED,
                           created-at: (get created-at j),
                           deadline: (get deadline j),
                           disputed: false})
                        (ok true)))))))))
)

(define-public (extend-deadline (job-id uint) (new-deadline uint))
  (let ((j (unwrap! (map-get? jobs {id: job-id}) (err ERR-NO-SUCH-JOB))))
    (if (not (is-eq (get client j) tx-sender))
        (err ERR-NOT-CLIENT)
        (begin
          (map-set jobs {id: job-id}
            {client: (get client j),
             provider: (get provider j),
             reward: (get reward j),
             description-hash: (get description-hash j),
             result-hash: (get result-hash j),
             status: (get status j),
             created-at: (get created-at j),
             deadline: new-deadline,
             disputed: (get disputed j)})
          (ok true)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Owner controls
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (set-owner (new-owner principal))
  (if (not (is-owner tx-sender))
      (err ERR-NOT-OWNER)
      (begin (var-set contract-owner new-owner) (ok true))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-only helpers & views
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (job-status (job-id uint))
  (let ((j (map-get? jobs {id: job-id})))
    (match j v (get status v) u999)))

(define-read-only (job-provider (job-id uint))
  (let ((j (map-get? jobs {id: job-id})))
    (match j v (get provider v) none)))

(define-read-only (provider-info (who principal))
  (map-get? providers {addr: who}))

(define-read-only (job-info (job-id uint))
  (map-get? jobs {id: job-id}))

(define-read-only (escrowed (job-id uint))
  (get-escrow job-id))
