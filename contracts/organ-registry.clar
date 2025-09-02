;; Organ Donation Registry Smart Contract
;; A transparent organ matching system with donor registration, recipient waiting lists,
;; compatibility scoring, and transplant coordination while maintaining privacy.

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED (err u102))
(define-constant ERR-INVALID-ORGAN (err u103))
(define-constant ERR-ALREADY-REGISTERED (err u104))
(define-constant ERR-INVALID-STATUS (err u105))
(define-constant ERR-COMPATIBILITY-FAILED (err u106))

;; Data Variables
(define-data-var next-donor-id uint u1)
(define-data-var next-recipient-id uint u1)
(define-data-var next-match-id uint u1)
(define-data-var contract-enabled bool true)

;; Organ types
(define-constant ORGAN-HEART u1)
(define-constant ORGAN-KIDNEY u2)
(define-constant ORGAN-LIVER u3)
(define-constant ORGAN-LUNG u4)
(define-constant ORGAN-PANCREAS u5)

;; Status constants
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-MATCHED u2)
(define-constant STATUS-COMPLETED u3)
(define-constant STATUS-INACTIVE u4)

;; Data Maps

;; Donor registry - stores donor information with privacy protection
(define-map donors
  { donor-id: uint }
  {
    owner: principal,
    organ-type: uint,
    blood-type: (string-ascii 3),
    medical-hash: (buff 32), ;; Hash of medical records for privacy
    status: uint,
    registration-block: uint,
    last-updated: uint
  }
)

;; Recipient waiting list
(define-map recipients
  { recipient-id: uint }
  {
    owner: principal,
    organ-type: uint,
    blood-type: (string-ascii 3),
    urgency-score: uint, ;; 1-10, 10 being most urgent
    medical-hash: (buff 32),
    status: uint,
    registration-block: uint,
    wait-time: uint
  }
)

;; Compatibility matches
(define-map compatibility-matches
  { match-id: uint }
  {
    donor-id: uint,
    recipient-id: uint,
    compatibility-score: uint, ;; 0-100
    match-block: uint,
    status: uint,
    coordinator: principal
  }
)

;; Active coordinators (medical professionals authorized to coordinate)
(define-map coordinators
  { coordinator: principal }
  { active: bool, registration-block: uint }
)

;; Donor ownership mapping
(define-map donor-ownership
  { owner: principal }
  { donor-ids: (list 10 uint) }
)

;; Recipient ownership mapping
(define-map recipient-ownership
  { owner: principal }
  { recipient-ids: (list 10 uint) }
)

;; Read-only functions

;; Get donor information
(define-read-only (get-donor (donor-id uint))
  (map-get? donors { donor-id: donor-id })
)

;; Get recipient information
(define-read-only (get-recipient (recipient-id uint))
  (map-get? recipients { recipient-id: recipient-id })
)

;; Get compatibility match
(define-read-only (get-match (match-id uint))
  (map-get? compatibility-matches { match-id: match-id })
)

;; Check if user is coordinator
(define-read-only (is-coordinator (user principal))
  (default-to false (get active (map-get? coordinators { coordinator: user })))
)

;; Get donor IDs for owner
(define-read-only (get-donor-ids (owner principal))
  (default-to (list) (get donor-ids (map-get? donor-ownership { owner: owner })))
)

;; Get recipient IDs for owner
(define-read-only (get-recipient-ids (owner principal))
  (default-to (list) (get recipient-ids (map-get? recipient-ownership { owner: owner })))
)

;; Calculate compatibility score based on blood type and organ type
(define-read-only (calculate-compatibility (donor-blood-type (string-ascii 3)) 
                                          (recipient-blood-type (string-ascii 3))
                                          (organ-type uint))
  (let
    ((base-score (if (is-eq donor-blood-type recipient-blood-type) u80 u0))
     (universal-donor (if (is-eq donor-blood-type "O") u20 u0))
     (universal-recipient (if (is-eq recipient-blood-type "AB") u15 u0))
     (organ-bonus (if (or (is-eq organ-type ORGAN-KIDNEY) (is-eq organ-type ORGAN-LIVER)) u10 u5)))
    (+ base-score universal-donor universal-recipient organ-bonus)
  )
)

;; Public functions

;; Register as donor
(define-public (register-donor (organ-type uint) 
                              (blood-type (string-ascii 3))
                              (medical-hash (buff 32)))
  (let
    ((donor-id (var-get next-donor-id))
     (current-ids (get-donor-ids tx-sender)))
    (asserts! (var-get contract-enabled) ERR-INVALID-STATUS)
    (asserts! (and (>= organ-type u1) (<= organ-type u5)) ERR-INVALID-ORGAN)
    (asserts! (< (len current-ids) u10) ERR-ALREADY-REGISTERED)
    
    ;; Register donor
    (map-set donors
      { donor-id: donor-id }
      {
        owner: tx-sender,
        organ-type: organ-type,
        blood-type: blood-type,
        medical-hash: medical-hash,
        status: STATUS-ACTIVE,
        registration-block: stacks-block-height,
        last-updated: stacks-block-height
      }
    )
    
    ;; Update ownership mapping
    (map-set donor-ownership
      { owner: tx-sender }
      { donor-ids: (unwrap! (as-max-len? (append current-ids donor-id) u10) ERR-ALREADY-REGISTERED) }
    )
    
    ;; Increment next donor ID
    (var-set next-donor-id (+ donor-id u1))
    (ok donor-id)
  )
)

;; Register as recipient
(define-public (register-recipient (organ-type uint)
                                  (blood-type (string-ascii 3))
                                  (urgency-score uint)
                                  (medical-hash (buff 32)))
  (let
    ((recipient-id (var-get next-recipient-id))
     (current-ids (get-recipient-ids tx-sender)))
    (asserts! (var-get contract-enabled) ERR-INVALID-STATUS)
    (asserts! (and (>= organ-type u1) (<= organ-type u5)) ERR-INVALID-ORGAN)
    (asserts! (and (>= urgency-score u1) (<= urgency-score u10)) ERR-INVALID-STATUS)
    (asserts! (< (len current-ids) u10) ERR-ALREADY-REGISTERED)
    
    ;; Register recipient
    (map-set recipients
      { recipient-id: recipient-id }
      {
        owner: tx-sender,
        organ-type: organ-type,
        blood-type: blood-type,
        urgency-score: urgency-score,
        medical-hash: medical-hash,
        status: STATUS-ACTIVE,
        registration-block: stacks-block-height,
        wait-time: u0
      }
    )
    
    ;; Update ownership mapping
    (map-set recipient-ownership
      { owner: tx-sender }
      { recipient-ids: (unwrap! (as-max-len? (append current-ids recipient-id) u10) ERR-ALREADY-REGISTERED) }
    )
    
    ;; Increment next recipient ID
    (var-set next-recipient-id (+ recipient-id u1))
    (ok recipient-id)
  )
)

;; Create compatibility match (coordinator only)
(define-public (create-match (donor-id uint) (recipient-id uint))
  (let
    ((match-id (var-get next-match-id))
     (donor-data (unwrap! (get-donor donor-id) ERR-NOT-FOUND))
     (recipient-data (unwrap! (get-recipient recipient-id) ERR-NOT-FOUND))
     (compatibility-score (calculate-compatibility 
                          (get blood-type donor-data)
                          (get blood-type recipient-data)
                          (get organ-type donor-data))))
    
    (asserts! (is-coordinator tx-sender) ERR-UNAUTHORIZED)
    (asserts! (var-get contract-enabled) ERR-INVALID-STATUS)
    (asserts! (is-eq (get organ-type donor-data) (get organ-type recipient-data)) ERR-INVALID-ORGAN)
    (asserts! (is-eq (get status donor-data) STATUS-ACTIVE) ERR-INVALID-STATUS)
    (asserts! (is-eq (get status recipient-data) STATUS-ACTIVE) ERR-INVALID-STATUS)
    (asserts! (>= compatibility-score u50) ERR-COMPATIBILITY-FAILED) ;; Minimum 50% compatibility
    
    ;; Create match
    (map-set compatibility-matches
      { match-id: match-id }
      {
        donor-id: donor-id,
        recipient-id: recipient-id,
        compatibility-score: compatibility-score,
        match-block: stacks-block-height,
        status: STATUS-ACTIVE,
        coordinator: tx-sender
      }
    )
    
    ;; Update donor and recipient status to matched
    (map-set donors
      { donor-id: donor-id }
      (merge donor-data { status: STATUS-MATCHED, last-updated: stacks-block-height })
    )
    
    (map-set recipients
      { recipient-id: recipient-id }
      (merge recipient-data { status: STATUS-MATCHED, wait-time: (- stacks-block-height (get registration-block recipient-data)) })
    )
    
    ;; Increment next match ID
    (var-set next-match-id (+ match-id u1))
    (ok match-id)
  )
)

;; Complete transplant (coordinator only)
(define-public (complete-transplant (match-id uint))
  (let
    ((match-data (unwrap! (get-match match-id) ERR-NOT-FOUND))
     (donor-data (unwrap! (get-donor (get donor-id match-data)) ERR-NOT-FOUND))
     (recipient-data (unwrap! (get-recipient (get recipient-id match-data)) ERR-NOT-FOUND)))
    
    (asserts! (is-coordinator tx-sender) ERR-UNAUTHORIZED)
    (asserts! (var-get contract-enabled) ERR-INVALID-STATUS)
    (asserts! (is-eq (get status match-data) STATUS-ACTIVE) ERR-INVALID-STATUS)
    
    ;; Update match status
    (map-set compatibility-matches
      { match-id: match-id }
      (merge match-data { status: STATUS-COMPLETED })
    )
    
    ;; Update donor and recipient status to completed
    (map-set donors
      { donor-id: (get donor-id match-data) }
      (merge donor-data { status: STATUS-COMPLETED, last-updated: stacks-block-height })
    )
    
    (map-set recipients
      { recipient-id: (get recipient-id match-data) }
      (merge recipient-data { status: STATUS-COMPLETED })
    )
    
    (ok true)
  )
)

;; Update donor status (donor only)
(define-public (update-donor-status (donor-id uint) (new-status uint))
  (let
    ((donor-data (unwrap! (get-donor donor-id) ERR-NOT-FOUND)))
    (asserts! (is-eq (get owner donor-data) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (and (>= new-status u1) (<= new-status u4)) ERR-INVALID-STATUS)
    (asserts! (not (is-eq (get status donor-data) STATUS-MATCHED)) ERR-INVALID-STATUS) ;; Cannot change status if matched
    
    (map-set donors
      { donor-id: donor-id }
      (merge donor-data { status: new-status, last-updated: stacks-block-height })
    )
    (ok true)
  )
)

;; Update recipient urgency (recipient only)
(define-public (update-recipient-urgency (recipient-id uint) (new-urgency uint))
  (let
    ((recipient-data (unwrap! (get-recipient recipient-id) ERR-NOT-FOUND)))
    (asserts! (is-eq (get owner recipient-data) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (and (>= new-urgency u1) (<= new-urgency u10)) ERR-INVALID-STATUS)
    
    (map-set recipients
      { recipient-id: recipient-id }
      (merge recipient-data { urgency-score: new-urgency })
    )
    (ok true)
  )
)

;; Admin functions

;; Add coordinator (owner only)
(define-public (add-coordinator (new-coordinator principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (map-set coordinators
      { coordinator: new-coordinator }
      { active: true, registration-block: stacks-block-height }
    )
    (ok true)
  )
)

;; Remove coordinator (owner only)
(define-public (remove-coordinator (coordinator principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (map-set coordinators
      { coordinator: coordinator }
      { active: false, registration-block: stacks-block-height }
    )
    (ok true)
  )
)

;; Toggle contract enabled status (owner only)
(define-public (toggle-contract (enabled bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (var-set contract-enabled enabled)
    (ok true)
  )
)
