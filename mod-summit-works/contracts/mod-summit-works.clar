;; ModSummit - Decentralized API Gateway Smart Contract
;; A simplified implementation focusing on core functionality

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-unauthorized (err u105))

;; Data Variables
(define-data-var total-nodes uint u0)
(define-data-var service-fee uint u1000) ;; Base service fee in microSTX

;; Data Maps
(define-map nodes
    { node-id: uint }
    {
        owner: principal,
        endpoint: (string-ascii 256),
        reputation-score: uint,
        total-requests: uint,
        successful-requests: uint,
        stake-amount: uint,
        is-active: bool
    }
)

(define-map node-owners
    { owner: principal }
    { node-id: uint }
)

(define-map api-requests
    { request-id: uint }
    {
        requester: principal,
        node-id: uint,
        amount-paid: uint,
        timestamp: uint,
        is-completed: bool,
        is-successful: bool
    }
)

(define-map user-balances
    { user: principal }
    { balance: uint }
)

(define-data-var next-request-id uint u1)

;; Read-only functions
(define-read-only (get-node (node-id uint))
    (map-get? nodes { node-id: node-id })
)

(define-read-only (get-user-balance (user principal))
    (default-to u0 (get balance (map-get? user-balances { user: user })))
)

(define-read-only (get-total-nodes)
    (var-get total-nodes)
)

(define-read-only (get-service-fee)
    (var-get service-fee)
)

(define-read-only (get-node-reputation (node-id uint))
    (match (map-get? nodes { node-id: node-id })
        node-data (let ((total (get total-requests node-data))
                        (successful (get successful-requests node-data)))
                    (if (> total u0)
                        (/ (* successful u100) total)
                        u0))
        u0
    )
)

;; Public functions

;; Register a new validator node
(define-public (register-node (endpoint (string-ascii 256)) (stake-amount uint))
    (let ((node-id (+ (var-get total-nodes) u1)))
        (asserts! (> stake-amount u0) err-invalid-amount)
        (asserts! (is-none (map-get? node-owners { owner: tx-sender })) err-already-exists)
        
        ;; Transfer stake to contract
        (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
        
        ;; Register node
        (map-set nodes
            { node-id: node-id }
            {
                owner: tx-sender,
                endpoint: endpoint,
                reputation-score: u100,
                total-requests: u0,
                successful-requests: u0,
                stake-amount: stake-amount,
                is-active: true
            }
        )
        
        (map-set node-owners { owner: tx-sender } { node-id: node-id })
        (var-set total-nodes node-id)
        
        (ok node-id)
    )
)

;; Deposit funds for API usage
(define-public (deposit-funds (amount uint))
    (begin
        (asserts! (> amount u0) err-invalid-amount)
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        
        (let ((current-balance (get-user-balance tx-sender)))
            (map-set user-balances
                { user: tx-sender }
                { balance: (+ current-balance amount) }
            )
        )
        (ok amount)
    )
)

;; Create an API request
(define-public (create-api-request (node-id uint))
    (let ((request-id (var-get next-request-id))
          (fee (var-get service-fee))
          (user-balance (get-user-balance tx-sender)))
        
        (asserts! (>= user-balance fee) err-insufficient-balance)
        (asserts! (is-some (map-get? nodes { node-id: node-id })) err-not-found)
        
        ;; Deduct fee from user balance
        (map-set user-balances
            { user: tx-sender }
            { balance: (- user-balance fee) }
        )
        
        ;; Create request record
        (map-set api-requests
            { request-id: request-id }
            {
                requester: tx-sender,
                node-id: node-id,
                amount-paid: fee,
                timestamp: block-height,
                is-completed: false,
                is-successful: false
            }
        )
        
        (var-set next-request-id (+ request-id u1))
        (ok request-id)
    )
)

;; Complete an API request (called by node owner)
(define-public (complete-request (request-id uint) (success bool))
    (match (map-get? api-requests { request-id: request-id })
        request-data
        (let ((node-id (get node-id request-data)))
            (match (map-get? nodes { node-id: node-id })
                node-data
                (begin
                    (asserts! (is-eq tx-sender (get owner node-data)) err-unauthorized)
                    (asserts! (not (get is-completed request-data)) err-already-exists)
                    
                    ;; Update request status
                    (map-set api-requests
                        { request-id: request-id }
                        (merge request-data { is-completed: true, is-successful: success })
                    )
                    
                    ;; Update node statistics
                    (let ((new-total (+ (get total-requests node-data) u1))
                          (new-successful (if success
                                            (+ (get successful-requests node-data) u1)
                                            (get successful-requests node-data))))
                        (map-set nodes
                            { node-id: node-id }
                            (merge node-data {
                                total-requests: new-total,
                                successful-requests: new-successful
                            })
                        )
                    )
                    
                    ;; If successful, pay the node owner
                    (if success
                        (as-contract (stx-transfer? (get amount-paid request-data) tx-sender (get owner node-data)))
                        ;; If failed, refund the requester
                        (let ((current-balance (get-user-balance (get requester request-data))))
                            (map-set user-balances
                                { user: (get requester request-data) }
                                { balance: (+ current-balance (get amount-paid request-data)) }
                            )
                            (ok true)
                        )
                    )
                )
                err-not-found
            )
        )
        err-not-found
    )
)

;; Withdraw funds from user balance
(define-public (withdraw-funds (amount uint))
    (let ((current-balance (get-user-balance tx-sender)))
        (asserts! (>= current-balance amount) err-insufficient-balance)
        (asserts! (> amount u0) err-invalid-amount)
        
        (map-set user-balances
            { user: tx-sender }
            { balance: (- current-balance amount) }
        )
        
        (as-contract (stx-transfer? amount tx-sender tx-sender))
    )
)

;; Deactivate node (only by node owner)
(define-public (deactivate-node (node-id uint))
    (match (map-get? nodes { node-id: node-id })
        node-data
        (begin
            (asserts! (is-eq tx-sender (get owner node-data)) err-unauthorized)
            (map-set nodes
                { node-id: node-id }
                (merge node-data { is-active: false })
            )
            (ok true)
        )
        err-not-found
    )
)

;; Admin function to update service fee
(define-public (set-service-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set service-fee new-fee)
        (ok true)
    )
)