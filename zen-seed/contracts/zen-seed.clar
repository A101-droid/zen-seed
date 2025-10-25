;; ZenSeed - Decentralized Microfinance with Impact Tokens
;; A smart contract for community-validated microfinance with social impact tracking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-loan-active (err u105))
(define-constant err-invalid-amount (err u106))
(define-constant err-already-validated (err u107))
(define-constant err-not-enough-validators (err u108))

;; Data Variables
(define-data-var loan-id-nonce uint u0)
(define-data-var milestone-id-nonce uint u0)
(define-data-var base-interest-rate uint u1000) ;; 10% (basis points)
(define-data-var regenerative-pool-balance uint u0)
(define-data-var min-validators-required uint u3)

;; Data Maps
(define-map loans
    uint
    {
        borrower: principal,
        amount: uint,
        interest-rate: uint,
        repaid-amount: uint,
        status: (string-ascii 20),
        impact-score: uint,
        created-at: uint
    }
)

(define-map milestones
    uint
    {
        loan-id: uint,
        description: (string-ascii 256),
        impact-value: uint,
        validated: bool,
        validator-count: uint,
        created-at: uint
    }
)

(define-map milestone-validations
    {milestone-id: uint, validator: principal}
    {validated: bool, timestamp: uint}
)

(define-map community-validators
    principal
    {
        reputation-score: uint,
        total-validations: uint,
        is-active: bool
    }
)

(define-map impact-tokens
    {owner: principal, loan-id: uint}
    {amount: uint, milestone-count: uint}
)

(define-map lender-investments
    {lender: principal, loan-id: uint}
    uint
)

(define-map community-dividend-tokens
    principal
    uint
)

;; Private Functions

(define-private (calculate-dynamic-interest (base-rate uint) (impact-score uint))
    (let
        (
            (reduction (/ (* base-rate impact-score) u1000))
        )
        (if (>= reduction base-rate)
            u100 ;; Minimum 1% interest
            (- base-rate reduction)
        )
    )
)

;; Public Functions - Loan Management

(define-public (create-loan (amount uint))
    (let
        (
            (loan-id (+ (var-get loan-id-nonce) u1))
            (interest-rate (var-get base-interest-rate))
        )
        (asserts! (> amount u0) err-invalid-amount)
        (map-set loans loan-id {
            borrower: tx-sender,
            amount: amount,
            interest-rate: interest-rate,
            repaid-amount: u0,
            status: "active",
            impact-score: u0,
            created-at: block-height
        })
        (var-set loan-id-nonce loan-id)
        (ok loan-id)
    )
)

(define-public (fund-loan (loan-id uint) (fund-amount uint))
    (let
        (
            (loan (unwrap! (map-get? loans loan-id) err-not-found))
        )
        (asserts! (> fund-amount u0) err-invalid-amount)
        (try! (stx-transfer? fund-amount tx-sender (get borrower loan)))
        (map-set lender-investments
            {lender: tx-sender, loan-id: loan-id}
            (+ (default-to u0 (map-get? lender-investments {lender: tx-sender, loan-id: loan-id})) fund-amount)
        )
        (ok true)
    )
)

(define-public (repay-loan (loan-id uint) (repay-amount uint))
    (let
        (
            (loan (unwrap! (map-get? loans loan-id) err-not-found))
            (new-repaid (+ (get repaid-amount loan) repay-amount))
            (total-due (+ (get amount loan) (/ (* (get amount loan) (get interest-rate loan)) u10000)))
            (regenerative-contribution (/ (* repay-amount u5) u100)) ;; 5% to regenerative pool
        )
        (asserts! (is-eq tx-sender (get borrower loan)) err-unauthorized)
        (asserts! (> repay-amount u0) err-invalid-amount)
        
        ;; Transfer repayment
        (try! (stx-transfer? repay-amount tx-sender contract-owner))
        
        ;; Update regenerative pool
        (var-set regenerative-pool-balance 
            (+ (var-get regenerative-pool-balance) regenerative-contribution))
        
        ;; Update loan
        (map-set loans loan-id
            (merge loan {
                repaid-amount: new-repaid,
                status: (if (>= new-repaid total-due) "completed" "active")
            })
        )
        
        ;; Issue community dividend tokens
        (if (is-eq (get status (merge loan {status: (if (>= new-repaid total-due) "completed" "active")})) "completed")
            (map-set community-dividend-tokens 
                (get borrower loan)
                (+ (default-to u0 (map-get? community-dividend-tokens (get borrower loan))) u100)
            )
            true
        )
        
        (ok true)
    )
)

;; Public Functions - Milestone Management

(define-public (create-milestone (loan-id uint) (description (string-ascii 256)) (impact-value uint))
    (let
        (
            (loan (unwrap! (map-get? loans loan-id) err-not-found))
            (milestone-id (+ (var-get milestone-id-nonce) u1))
        )
        (asserts! (is-eq tx-sender (get borrower loan)) err-unauthorized)
        (map-set milestones milestone-id {
            loan-id: loan-id,
            description: description,
            impact-value: impact-value,
            validated: false,
            validator-count: u0,
            created-at: block-height
        })
        (var-set milestone-id-nonce milestone-id)
        (ok milestone-id)
    )
)

(define-public (validate-milestone (milestone-id uint))
    (let
        (
            (milestone (unwrap! (map-get? milestones milestone-id) err-not-found))
            (validator (unwrap! (map-get? community-validators tx-sender) err-unauthorized))
            (validation-key {milestone-id: milestone-id, validator: tx-sender})
            (new-validator-count (+ (get validator-count milestone) u1))
        )
        (asserts! (get is-active validator) err-unauthorized)
        (asserts! (is-none (map-get? milestone-validations validation-key)) err-already-validated)
        
        ;; Record validation
        (map-set milestone-validations validation-key {
            validated: true,
            timestamp: block-height
        })
        
        ;; Update milestone
        (map-set milestones milestone-id
            (merge milestone {
                validator-count: new-validator-count,
                validated: (>= new-validator-count (var-get min-validators-required))
            })
        )
        
        ;; Update validator reputation
        (map-set community-validators tx-sender
            (merge validator {
                total-validations: (+ (get total-validations validator) u1),
                reputation-score: (+ (get reputation-score validator) u10)
            })
        )
        
        ;; If milestone validated, update loan and issue impact tokens
        (if (>= new-validator-count (var-get min-validators-required))
            (begin
                (let
                    (
                        (loan (unwrap! (map-get? loans (get loan-id milestone)) err-not-found))
                        (new-impact-score (+ (get impact-score loan) (get impact-value milestone)))
                        (new-interest-rate (calculate-dynamic-interest (var-get base-interest-rate) new-impact-score))
                    )
                    (map-set loans (get loan-id milestone)
                        (merge loan {
                            impact-score: new-impact-score,
                            interest-rate: new-interest-rate
                        })
                    )
                    ;; Issue impact tokens to borrower
                    (let
                        (
                            (token-key {owner: (get borrower loan), loan-id: (get loan-id milestone)})
                            (current-tokens (default-to {amount: u0, milestone-count: u0} 
                                (map-get? impact-tokens token-key)))
                        )
                        (map-set impact-tokens token-key {
                            amount: (+ (get amount current-tokens) (get impact-value milestone)),
                            milestone-count: (+ (get milestone-count current-tokens) u1)
                        })
                    )
                )
            )
            true
        )
        
        (ok true)
    )
)

;; Public Functions - Validator Management

(define-public (register-as-validator)
    (begin
        (asserts! (is-none (map-get? community-validators tx-sender)) err-already-exists)
        (map-set community-validators tx-sender {
            reputation-score: u100,
            total-validations: u0,
            is-active: true
        })
        (ok true)
    )
)

(define-public (deactivate-validator (validator principal))
    (let
        (
            (validator-data (unwrap! (map-get? community-validators validator) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set community-validators validator
            (merge validator-data {is-active: false})
        )
        (ok true)
    )
)

;; Public Functions - Regenerative Pool

(define-public (allocate-regenerative-funds (recipient principal) (amount uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= amount (var-get regenerative-pool-balance)) err-insufficient-funds)
        (var-set regenerative-pool-balance (- (var-get regenerative-pool-balance) amount))
        (try! (as-contract (stx-transfer? amount tx-sender recipient)))
        (ok true)
    )
)

;; Read-only Functions

(define-read-only (get-loan (loan-id uint))
    (map-get? loans loan-id)
)

(define-read-only (get-milestone (milestone-id uint))
    (map-get? milestones milestone-id)
)

(define-read-only (get-validator (validator principal))
    (map-get? community-validators validator)
)

(define-read-only (get-impact-tokens (owner principal) (loan-id uint))
    (map-get? impact-tokens {owner: owner, loan-id: loan-id})
)

(define-read-only (get-lender-investment (lender principal) (loan-id uint))
    (default-to u0 (map-get? lender-investments {lender: lender, loan-id: loan-id}))
)

(define-read-only (get-community-dividend-tokens (owner principal))
    (default-to u0 (map-get? community-dividend-tokens owner))
)

(define-read-only (get-regenerative-pool-balance)
    (ok (var-get regenerative-pool-balance))
)

(define-read-only (get-loan-with-impact (loan-id uint))
    (let
        (
            (loan (unwrap! (map-get? loans loan-id) err-not-found))
        )
        (ok {
            loan-data: loan,
            dynamic-interest: (calculate-dynamic-interest (var-get base-interest-rate) (get impact-score loan))
        })
    )
)
