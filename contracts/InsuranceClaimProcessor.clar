;; Insurance Claim Processor Contract
;; Automated insurance claim verification and processing system

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-unauthorized (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-claim-not-found (err u103))
(define-constant err-claim-already-processed (err u104))
(define-constant err-insufficient-funds (err u105))

;; Claim status constants
(define-constant status-pending u1)
(define-constant status-approved u2)
(define-constant status-rejected u3)

;; Data structures
(define-map claims 
  uint 
  {
    claimant: principal,
    amount: uint,
    description: (string-ascii 256),
    status: uint,
    timestamp: uint,
    processed-at: (optional uint)
  })

(define-data-var next-claim-id uint u1)
(define-data-var total-claims uint u0)
(define-data-var total-approved-amount uint u0)

;; Function 1: Submit Insurance Claim
;; Allows users to submit insurance claims for verification
(define-public (submit-claim (amount uint) (description (string-ascii 256)))
  (let ((claim-id (var-get next-claim-id))
        (current-block stacks-block-height))
    (begin
      ;; Validate input
      (asserts! (> amount u0) err-invalid-amount)
      (asserts! (> (len description) u0) err-invalid-amount)
      
      ;; Store the claim
      (map-set claims claim-id
        {
          claimant: tx-sender,
          amount: amount,
          description: description,
          status: status-pending,
          timestamp: current-block,
          processed-at: none
        })
      
      ;; Update counters
      (var-set next-claim-id (+ claim-id u1))
      (var-set total-claims (+ (var-get total-claims) u1))
      
      ;; Print event for external monitoring
      (print {
        event: "claim-submitted",
        claim-id: claim-id,
        claimant: tx-sender,
        amount: amount,
        timestamp: current-block
      })
      
      (ok claim-id))))

;; Function 2: Process Insurance Claim
;; Allows contract owner to approve/reject claims and process payments
(define-public (process-claim (claim-id uint) (approve bool))
  (let ((claim-data (unwrap! (map-get? claims claim-id) err-claim-not-found))
        (current-block stacks-block-height)
        (claim-amount (get amount claim-data))
        (claimant-address (get claimant claim-data)))
    (begin
      ;; Only contract owner can process claims
      (asserts! (is-eq tx-sender contract-owner) err-owner-only)
      
      ;; Check if claim is still pending
      (asserts! (is-eq (get status claim-data) status-pending) err-claim-already-processed)
      
      ;; Process based on approval decision
      (if approve
        (begin
          ;; Check if contract has sufficient balance for payment
          (asserts! (>= (stx-get-balance (as-contract tx-sender)) claim-amount) err-insufficient-funds)
          
          ;; Update claim status to approved
          (map-set claims claim-id
            (merge claim-data {
              status: status-approved,
              processed-at: (some current-block)
            }))
          
          ;; Transfer payment to claimant
          (try! (as-contract (stx-transfer? claim-amount tx-sender claimant-address)))
          
          ;; Update total approved amount
          (var-set total-approved-amount (+ (var-get total-approved-amount) claim-amount))
          
          ;; Print approval event
          (print {
            event: "claim-approved",
            claim-id: claim-id,
            claimant: claimant-address,
            amount: claim-amount,
            processed-at: current-block
          })
          
          (ok {status: "approved", amount-paid: claim-amount}))
        
        (begin
          ;; Reject the claim
          (map-set claims claim-id
            (merge claim-data {
              status: status-rejected,
              processed-at: (some current-block)
            }))
          
          ;; Print rejection event
          (print {
            event: "claim-rejected",
            claim-id: claim-id,
            claimant: claimant-address,
            processed-at: current-block
          })
          
          (ok {status: "rejected", amount-paid: u0}))))))

;; Read-only functions for data retrieval

;; Get claim details by ID
(define-read-only (get-claim (claim-id uint))
  (map-get? claims claim-id))

;; Get total number of claims
(define-read-only (get-total-claims)
  (ok (var-get total-claims)))

;; Get total approved amount
(define-read-only (get-total-approved-amount)
  (ok (var-get total-approved-amount)))

;; Get contract balance
(define-read-only (get-contract-balance)
  (ok (stx-get-balance (as-contract tx-sender))))

;; Fund contract (only owner can add funds)
(define-public (fund-contract (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> amount u0) err-invalid-amount)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (print {
      event: "contract-funded",
      amount: amount,
      funded-by: tx-sender
    })
    (ok true)))