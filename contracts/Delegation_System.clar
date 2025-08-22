;; Vote Delegation System
;; A smart contract for delegating voting power with revocation capabilities

;; Define the delegation structure
(define-map delegations 
  principal ;; delegator (who delegates their vote)
  {
    delegate: principal, ;; who receives the delegated vote
    block-height: uint,  ;; when the delegation was made
    active: bool         ;; whether the delegation is currently active
  })

;; Track delegation history for transparency
(define-map delegation-history
  {delegator: principal, nonce: uint}
  {
    delegate: principal,
    action: (string-ascii 10), ;; "DELEGATE" or "REVOKE"
    block-height: uint
  })

;; Track nonce for each delegator to maintain history
(define-map delegator-nonce principal uint)

;; Constants
(define-constant err-self-delegation (err u200))
(define-constant err-no-active-delegation (err u201))
(define-constant err-already-delegated (err u202))
(define-constant err-invalid-delegate (err u203))

;; Events
(define-data-var contract-initialized bool false)

;; Function 1: Delegate vote to another principal
(define-public (delegate-vote (delegate principal))
  (let (
    (delegator tx-sender)
    (current-delegation (map-get? delegations delegator))
    (current-nonce (default-to u0 (map-get? delegator-nonce delegator)))
  )
    (begin
      ;; Ensure delegator is not trying to delegate to themselves
      (asserts! (not (is-eq delegator delegate)) err-self-delegation)
      
      ;; Check if there's already an active delegation
      (asserts! 
        (match current-delegation
          delegation (not (get active delegation))
          true) 
        err-already-delegated)
      
      ;; Create the delegation
      (map-set delegations delegator {
        delegate: delegate,
        block-height: block-height,
        active: true
      })
      
      ;; Record in history
      (map-set delegation-history 
        {delegator: delegator, nonce: current-nonce}
        {
          delegate: delegate,
          action: "DELEGATE",
          block-height: block-height
        })
      
      ;; Increment nonce
      (map-set delegator-nonce delegator (+ current-nonce u1))
      
      ;; Print delegation event
      (print {
        event: "vote-delegated",
        delegator: delegator,
        delegate: delegate,
        block-height: block-height
      })
      
      (ok true))))

;; Function 2: Revoke existing delegation
(define-public (revoke-delegation)
  (let (
    (delegator tx-sender)
    (current-delegation (map-get? delegations delegator))
    (current-nonce (default-to u0 (map-get? delegator-nonce delegator)))
  )
    (begin
      ;; Ensure there is an active delegation to revoke
      (asserts! 
        (match current-delegation
          delegation (get active delegation)
          false)
        err-no-active-delegation)
      
      ;; Get the current delegate for history
      (let ((current-delegate (get delegate (unwrap! current-delegation err-no-active-delegation))))
        
        ;; Deactivate the delegation
        (map-set delegations delegator {
          delegate: current-delegate,
          block-height: (get block-height (unwrap! current-delegation err-no-active-delegation)),
          active: false
        })
        
        ;; Record revocation in history
        (map-set delegation-history 
          {delegator: delegator, nonce: current-nonce}
          {
            delegate: current-delegate,
            action: "REVOKE",
            block-height: block-height
          })
        
        ;; Increment nonce
        (map-set delegator-nonce delegator (+ current-nonce u1))
        
        ;; Print revocation event
        (print {
          event: "delegation-revoked",
          delegator: delegator,
          delegate: current-delegate,
          block-height: block-height
        })
        
        (ok true)))))

;; Read-only functions for querying delegation status

;; Get current delegation for a delegator
(define-read-only (get-delegation (delegator principal))
  (map-get? delegations delegator))

;; Get delegation history for a delegator
(define-read-only (get-delegation-history (delegator principal) (nonce uint))
  (map-get? delegation-history {delegator: delegator, nonce: nonce}))

;; Check if a delegation is currently active
(define-read-only (is-delegation-active (delegator principal))
  (match (map-get? delegations delegator)
    delegation (get active delegation)
    false))

;; Get the current delegate for a delegator
(define-read-only (get-current-delegate (delegator principal))
  (match (map-get? delegations delegator)
    delegation 
      (if (get active delegation)
        (some (get delegate delegation))
        none)
    none))

;; Get total number of delegation actions by a delegator
(define-read-only (get-delegator-nonce (delegator principal))
  (default-to u0 (map-get? delegator-nonce delegator)))