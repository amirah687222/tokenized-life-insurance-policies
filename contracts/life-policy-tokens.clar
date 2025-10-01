;; Tokenized Life Insurance Policies Smart Contract
;; Enables fractional ownership trading of life insurance policies

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-invalid-policy (err u101))
(define-constant err-insufficient-funds (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-policy-expired (err u104))
(define-constant err-invalid-amount (err u105))
(define-constant err-claim-processing (err u106))

;; Data Variables
(define-data-var next-policy-id uint u1)
(define-data-var next-investor-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var total-policies-tokenized uint u0)
(define-data-var total-death-benefits-paid uint u0)
(define-data-var platform-fee-rate uint u300) ;; 3%

;; Data Maps
(define-map life-insurance-policies
    uint
    {
        policyholder: principal,
        policy-value: uint,
        death-benefit: uint,
        premium-payments: uint,
        policy-age: uint,
        insured-age: uint,
        health-rating: (string-ascii 10),
        total-tokens: uint,
        tokens-sold: uint,
        active: bool,
        tokenization-date: uint,
        last-premium-payment: uint
    }
)

(define-map policy-investors
    uint
    {
        owner: principal,
        name: (string-ascii 100),
        total-invested: uint,
        active-investments: uint,
        total-returns: uint,
        risk-tolerance: uint,
        verified: bool
    }
)

(define-map policy-tokens
    { policy-id: uint, investor-id: uint }
    {
        token-amount: uint,
        purchase-price: uint,
        ownership-percentage: uint,
        purchase-date: uint,
        expected-return: uint,
        status: (string-ascii 20)
    }
)

(define-map actuarial-data
    uint
    {
        policy-id: uint,
        life-expectancy: uint,
        mortality-rate: uint,
        policy-lapse-probability: uint,
        current-surrender-value: uint,
        projected-returns: uint,
        risk-assessment: (string-ascii 20),
        last-updated: uint
    }
)

(define-map death-benefit-claims
    uint
    {
        policy-id: uint,
        claim-amount: uint,
        claimed-by: principal,
        death-certificate: (string-ascii 200),
        claim-status: (string-ascii 20),
        filed-at: uint,
        processed-at: (optional uint),
        verified: bool
    }
)

(define-map premium-payments
    { policy-id: uint, payment-id: uint }
    {
        amount: uint,
        paid-by: principal,
        payment-date: uint,
        coverage-period: uint
    }
)

;; Private Functions
(define-private (calculate-actuarial-value (policy-value uint) (age uint) (health-rating (string-ascii 10)))
    (let
        (
            (base-multiplier (if (is-eq health-rating "excellent") u120
                               (if (is-eq health-rating "good") u110
                                 (if (is-eq health-rating "fair") u100 u90))))
            (age-factor (if (< age u50) u120
                          (if (< age u65) u100 u80)))
        )
        (/ (* policy-value base-multiplier age-factor) u10000)
    )
)

(define-private (calculate-ownership-percentage (token-amount uint) (total-tokens uint))
    (if (> total-tokens u0)
        (/ (* token-amount u100) total-tokens)
        u0
    )
)

(define-private (validate-policy-active (policy-id uint))
    (match (map-get? life-insurance-policies policy-id)
        policy (get active policy)
        false
    )
)

;; Public Functions

;; Tokenize Life Insurance Policy
(define-public (tokenize-policy
    (policy-value uint)
    (death-benefit uint)
    (premium-amount uint)
    (policy-age uint)
    (insured-age uint)
    (health-rating (string-ascii 10))
    (total-tokens uint))
    (let
        (
            (policy-id (var-get next-policy-id))
        )
        (asserts! (> policy-value u0) err-invalid-amount)
        (asserts! (> death-benefit policy-value) err-invalid-amount)
        (asserts! (> total-tokens u0) err-invalid-amount)
        
        (map-set life-insurance-policies policy-id {
            policyholder: tx-sender,
            policy-value: policy-value,
            death-benefit: death-benefit,
            premium-payments: premium-amount,
            policy-age: policy-age,
            insured-age: insured-age,
            health-rating: health-rating,
            total-tokens: total-tokens,
            tokens-sold: u0,
            active: true,
            tokenization-date: block-height,
            last-premium-payment: block-height
        })
        
        ;; Create actuarial assessment
        (map-set actuarial-data policy-id {
            policy-id: policy-id,
            life-expectancy: (if (< insured-age u50) u30 u15),
            mortality-rate: (if (< insured-age u65) u2 u5),
            policy-lapse-probability: u10,
            current-surrender-value: (/ (* policy-value u80) u100),
            projected-returns: (calculate-actuarial-value policy-value insured-age health-rating),
            risk-assessment: (if (< insured-age u50) "low" "medium"),
            last-updated: block-height
        })
        
        (var-set total-policies-tokenized (+ (var-get total-policies-tokenized) u1))
        (var-set next-policy-id (+ policy-id u1))
        (ok policy-id)
    )
)

;; Register Policy Investor
(define-public (register-investor
    (name (string-ascii 100))
    (risk-tolerance uint))
    (let
        (
            (investor-id (var-get next-investor-id))
        )
        (asserts! (<= risk-tolerance u100) err-invalid-amount)
        (map-set policy-investors investor-id {
            owner: tx-sender,
            name: name,
            total-invested: u0,
            active-investments: u0,
            total-returns: u0,
            risk-tolerance: risk-tolerance,
            verified: false
        })
        (var-set next-investor-id (+ investor-id u1))
        (ok investor-id)
    )
)

;; Purchase Policy Tokens
(define-public (purchase-tokens
    (policy-id uint)
    (investor-id uint)
    (token-amount uint)
    (purchase-price uint))
    (let
        (
            (policy (unwrap! (map-get? life-insurance-policies policy-id) err-invalid-policy))
            (investor (unwrap! (map-get? policy-investors investor-id) err-invalid-policy))
            (remaining-tokens (- (get total-tokens policy) (get tokens-sold policy)))
            (ownership-pct (calculate-ownership-percentage token-amount (get total-tokens policy)))
        )
        (asserts! (validate-policy-active policy-id) err-policy-expired)
        (asserts! (is-eq tx-sender (get owner investor)) err-unauthorized)
        (asserts! (<= token-amount remaining-tokens) err-insufficient-funds)
        (asserts! (> token-amount u0) err-invalid-amount)
        
        ;; Record token purchase
        (map-set policy-tokens { policy-id: policy-id, investor-id: investor-id } {
            token-amount: token-amount,
            purchase-price: purchase-price,
            ownership-percentage: ownership-pct,
            purchase-date: block-height,
            expected-return: (/ (* (get death-benefit policy) ownership-pct) u100),
            status: "active"
        })
        
        ;; Update policy tokens sold
        (map-set life-insurance-policies policy-id
            (merge policy {
                tokens-sold: (+ (get tokens-sold policy) token-amount)
            })
        )
        
        ;; Update investor stats
        (map-set policy-investors investor-id
            (merge investor {
                total-invested: (+ (get total-invested investor) purchase-price),
                active-investments: (+ (get active-investments investor) u1)
            })
        )
        
        (ok ownership-pct)
    )
)

;; File Death Benefit Claim
(define-public (file-death-claim
    (policy-id uint)
    (death-certificate (string-ascii 200)))
    (let
        (
            (claim-id (var-get next-claim-id))
            (policy (unwrap! (map-get? life-insurance-policies policy-id) err-invalid-policy))
        )
        (asserts! (validate-policy-active policy-id) err-policy-expired)
        (asserts! (is-eq tx-sender (get policyholder policy)) err-unauthorized)
        
        (map-set death-benefit-claims claim-id {
            policy-id: policy-id,
            claim-amount: (get death-benefit policy),
            claimed-by: tx-sender,
            death-certificate: death-certificate,
            claim-status: "pending",
            filed-at: block-height,
            processed-at: none,
            verified: false
        })
        
        (var-set next-claim-id (+ claim-id u1))
        (ok claim-id)
    )
)

;; Process Death Benefit Distribution
(define-public (process-death-benefit (claim-id uint))
    (match (map-get? death-benefit-claims claim-id)
        claim
        (let
            (
                (policy-id (get policy-id claim))
                (policy (unwrap! (map-get? life-insurance-policies policy-id) err-invalid-policy))
                (death-benefit (get death-benefit policy))
                (platform-fee (/ (* death-benefit (var-get platform-fee-rate)) u10000))
                (net-benefit (- death-benefit platform-fee))
            )
            (asserts! (is-eq tx-sender contract-owner) err-owner-only)
            (asserts! (is-eq (get claim-status claim) "pending") err-claim-processing)
            
            ;; Update claim status
            (map-set death-benefit-claims claim-id
                (merge claim {
                    claim-status: "approved",
                    processed-at: (some block-height),
                    verified: true
                })
            )
            
            ;; Deactivate policy
            (map-set life-insurance-policies policy-id
                (merge policy { active: false })
            )
            
            (var-set total-death-benefits-paid (+ (var-get total-death-benefits-paid) net-benefit))
            (ok net-benefit)
        )
        err-invalid-policy
    )
)

;; Make Premium Payment
(define-public (make-premium-payment
    (policy-id uint)
    (payment-id uint)
    (amount uint)
    (coverage-period uint))
    (let
        (
            (policy (unwrap! (map-get? life-insurance-policies policy-id) err-invalid-policy))
        )
        (asserts! (validate-policy-active policy-id) err-policy-expired)
        (asserts! (> amount u0) err-invalid-amount)
        
        (map-set premium-payments { policy-id: policy-id, payment-id: payment-id } {
            amount: amount,
            paid-by: tx-sender,
            payment-date: block-height,
            coverage-period: coverage-period
        })
        
        ;; Update policy last payment
        (map-set life-insurance-policies policy-id
            (merge policy {
                last-premium-payment: block-height
            })
        )
        
        (ok amount)
    )
)

;; Update Actuarial Data
(define-public (update-actuarial-assessment
    (policy-id uint)
    (life-expectancy uint)
    (mortality-rate uint)
    (surrender-value uint))
    (match (map-get? actuarial-data policy-id)
        data
        (begin
            (asserts! (is-eq tx-sender contract-owner) err-owner-only)
            (map-set actuarial-data policy-id
                (merge data {
                    life-expectancy: life-expectancy,
                    mortality-rate: mortality-rate,
                    current-surrender-value: surrender-value,
                    last-updated: block-height
                })
            )
            (ok true)
        )
        err-invalid-policy
    )
)

;; Read-only Functions
(define-read-only (get-policy (policy-id uint))
    (map-get? life-insurance-policies policy-id)
)

(define-read-only (get-investor (investor-id uint))
    (map-get? policy-investors investor-id)
)

(define-read-only (get-token-ownership (policy-id uint) (investor-id uint))
    (map-get? policy-tokens { policy-id: policy-id, investor-id: investor-id })
)

(define-read-only (get-actuarial-data (policy-id uint))
    (map-get? actuarial-data policy-id)
)

(define-read-only (get-death-claim (claim-id uint))
    (map-get? death-benefit-claims claim-id)
)

(define-read-only (get-premium-payment (policy-id uint) (payment-id uint))
    (map-get? premium-payments { policy-id: policy-id, payment-id: payment-id })
)

(define-read-only (get-platform-stats)
    {
        total-policies-tokenized: (var-get total-policies-tokenized),
        total-death-benefits-paid: (var-get total-death-benefits-paid),
        platform-fee-rate: (var-get platform-fee-rate)
    }
)


;; title: life-policy-tokens
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

