;; Digital Art Supply Share - Creative Materials Lending System
;; A decentralized platform for sharing art supplies with condition tracking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-item-unavailable (err u103))
(define-constant err-insufficient-deposit (err u104))
(define-constant err-invalid-condition (err u105))
(define-constant err-already-exists (err u106))
(define-constant err-invalid-duration (err u107))
(define-constant err-loan-active (err u108))
(define-constant err-loan-expired (err u109))

;; Item condition scale (1-5)
(define-constant condition-poor u1)
(define-constant condition-fair u2)
(define-constant condition-good u3)
(define-constant condition-very-good u4)
(define-constant condition-excellent u5)

;; Maximum loan duration (30 days in blocks, ~144 blocks per day)
(define-constant max-loan-blocks u4320)

;; Data Variables
(define-data-var next-item-id uint u1)
(define-data-var next-loan-id uint u1)
(define-data-var platform-fee-rate uint u250) ;; 2.5% in basis points

;; Data Maps
(define-map items
    uint
    {
        owner: principal,
        name: (string-ascii 100),
        category: (string-ascii 50),
        description: (string-ascii 500),
        condition: uint,
        replacement-cost: uint,
        daily-rate: uint,
        available: bool,
        total-loans: uint,
        created-at: uint
    }
)

(define-map loans
    uint
    {
        item-id: uint,
        borrower: principal,
        lender: principal,
        start-block: uint,
        duration-blocks: uint,
        daily-rate: uint,
        deposit: uint,
        condition-at-loan: uint,
        active: bool,
        returned: bool,
        condition-at-return: (optional uint),
        late-fee: uint
    }
)

(define-map user-profiles
    principal
    {
        total-items-owned: uint,
        total-items-borrowed: uint,
        reputation-score: uint,
        total-earnings: uint,
        total-spent: uint,
        created-at: uint
    }
)

(define-map item-ratings
    uint
    {
        total-ratings: uint,
        rating-sum: uint,
        average-rating: uint
    }
)

;; Authorization check
(define-private (is-contract-owner)
    (is-eq tx-sender contract-owner)
)

;; Validation functions
(define-private (is-valid-condition (condition uint))
    (and (>= condition condition-poor) (<= condition condition-excellent))
)

(define-private (calculate-deposit (replacement-cost uint))
    (+ replacement-cost (/ (* replacement-cost u20) u100)) ;; 120% of replacement cost
)

(define-private (calculate-platform-fee (amount uint))
    (/ (* amount (var-get platform-fee-rate)) u10000)
)

;; Public Functions

;; Add new item to the platform
(define-public (add-item
    (name (string-ascii 100))
    (category (string-ascii 50))
    (description (string-ascii 500))
    (condition uint)
    (replacement-cost uint)
    (daily-rate uint))
    (let
        (
            (item-id (var-get next-item-id))
            (current-block stacks-block-height)
        )
        (asserts! (is-valid-condition condition) err-invalid-condition)
        (asserts! (> replacement-cost u0) (err u110))
        (asserts! (> daily-rate u0) (err u111))

        ;; Create item
        (map-set items item-id
            {
                owner: tx-sender,
                name: name,
                category: category,
                description: description,
                condition: condition,
                replacement-cost: replacement-cost,
                daily-rate: daily-rate,
                available: true,
                total-loans: u0,
                created-at: current-block
            }
        )

        ;; Update user profile
        (match (map-get? user-profiles tx-sender)
            existing-profile
                (map-set user-profiles tx-sender
                    (merge existing-profile
                        { total-items-owned: (+ (get total-items-owned existing-profile) u1) }
                    )
                )
            (map-set user-profiles tx-sender
                {
                    total-items-owned: u1,
                    total-items-borrowed: u0,
                    reputation-score: u100,
                    total-earnings: u0,
                    total-spent: u0,
                    created-at: current-block
                }
            )
        )

        ;; Initialize item ratings
        (map-set item-ratings item-id
            {
                total-ratings: u0,
                rating-sum: u0,
                average-rating: u0
            }
        )

        (var-set next-item-id (+ item-id u1))
        (ok item-id)
    )
)

;; Borrow an item
(define-public (borrow-item (item-id uint) (duration-blocks uint))
    (let
        (
            (item (unwrap! (map-get? items item-id) err-not-found))
            (loan-id (var-get next-loan-id))
            (current-block stacks-block-height)
            (required-deposit (calculate-deposit (get replacement-cost item)))
            (total-cost (+ (* (get daily-rate item) (/ duration-blocks u144)) required-deposit))
        )
        (asserts! (get available item) err-item-unavailable)
        (asserts! (not (is-eq tx-sender (get owner item))) err-unauthorized)
        (asserts! (<= duration-blocks max-loan-blocks) err-invalid-duration)
        (asserts! (> duration-blocks u0) err-invalid-duration)

        ;; Transfer payment from borrower
        (try! (stx-transfer? total-cost tx-sender (as-contract tx-sender)))

        ;; Create loan record
        (map-set loans loan-id
            {
                item-id: item-id,
                borrower: tx-sender,
                lender: (get owner item),
                start-block: current-block,
                duration-blocks: duration-blocks,
                daily-rate: (get daily-rate item),
                deposit: required-deposit,
                condition-at-loan: (get condition item),
                active: true,
                returned: false,
                condition-at-return: none,
                late-fee: u0
            }
        )

        ;; Update item availability
        (map-set items item-id
            (merge item
                {
                    available: false,
                    total-loans: (+ (get total-loans item) u1)
                }
            )
        )

        ;; Update borrower profile
        (match (map-get? user-profiles tx-sender)
            existing-profile
                (map-set user-profiles tx-sender
                    (merge existing-profile
                        {
                            total-items-borrowed: (+ (get total-items-borrowed existing-profile) u1),
                            total-spent: (+ (get total-spent existing-profile) (- total-cost required-deposit))
                        }
                    )
                )
            (map-set user-profiles tx-sender
                {
                    total-items-owned: u0,
                    total-items-borrowed: u1,
                    reputation-score: u100,
                    total-earnings: u0,
                    total-spent: (- total-cost required-deposit),
                    created-at: current-block
                }
            )
        )

        (var-set next-loan-id (+ loan-id u1))
        (ok loan-id)
    )
)

;; Return an item
(define-public (return-item (loan-id uint) (return-condition uint))
    (let
        (
            (loan (unwrap! (map-get? loans loan-id) err-not-found))
            (item (unwrap! (map-get? items (get item-id loan)) err-not-found))
            (current-block stacks-block-height)
            (loan-end-block (+ (get start-block loan) (get duration-blocks loan)))
            (is-late (> current-block loan-end-block))
            (condition-degradation (if (> (get condition-at-loan loan) return-condition)
                                     (- (get condition-at-loan loan) return-condition)
                                     u0))
            (damage-penalty (* condition-degradation (/ (get replacement-cost item) u10)))
            (late-penalty (if is-late
                            (/ (* (get daily-rate loan) (- current-block loan-end-block)) u144)
                            u0))
            (total-penalty (+ damage-penalty late-penalty))
            (deposit-return (if (>= (get deposit loan) total-penalty)
                              (- (get deposit loan) total-penalty)
                              u0))
            (platform-fee (calculate-platform-fee (get daily-rate loan)))
            (lender-payment (- (* (get daily-rate loan) (/ (get duration-blocks loan) u144)) platform-fee))
        )
        (asserts! (get active loan) err-not-found)
        (asserts! (is-eq tx-sender (get borrower loan)) err-unauthorized)
        (asserts! (is-valid-condition return-condition) err-invalid-condition)

        ;; Return deposit minus penalties to borrower
        (if (> deposit-return u0)
            (try! (as-contract (stx-transfer? deposit-return tx-sender (get borrower loan))))
            true
        )

        ;; Pay lender
        (try! (as-contract (stx-transfer? lender-payment tx-sender (get lender loan))))

        ;; Update loan record
        (map-set loans loan-id
            (merge loan
                {
                    active: false,
                    returned: true,
                    condition-at-return: (some return-condition),
                    late-fee: late-penalty
                }
            )
        )

        ;; Update item
        (map-set items (get item-id loan)
            (merge item
                {
                    available: true,
                    condition: return-condition
                }
            )
        )

        ;; Update lender profile
        (match (map-get? user-profiles (get lender loan))
            existing-profile
                (map-set user-profiles (get lender loan)
                    (merge existing-profile
                        { total-earnings: (+ (get total-earnings existing-profile) lender-payment) }
                    )
                )
            false
        )

        (ok {
            deposit-returned: deposit-return,
            damage-penalty: damage-penalty,
            late-penalty: late-penalty
        })
    )
)

;; Rate an item after returning it
(define-public (rate-item (item-id uint) (rating uint))
    (let
        (
            (current-ratings (unwrap! (map-get? item-ratings item-id) err-not-found))
            (new-total (+ (get total-ratings current-ratings) u1))
            (new-sum (+ (get rating-sum current-ratings) rating))
            (new-average (/ new-sum new-total))
        )
        (asserts! (and (>= rating u1) (<= rating u5)) (err u112))

        (map-set item-ratings item-id
            {
                total-ratings: new-total,
                rating-sum: new-sum,
                average-rating: new-average
            }
        )

        (ok new-average)
    )
)

;; Update platform fee rate (owner only)
(define-public (set-platform-fee-rate (new-rate uint))
    (begin
        (asserts! (is-contract-owner) err-owner-only)
        (asserts! (<= new-rate u1000) (err u113)) ;; Max 10%
        (var-set platform-fee-rate new-rate)
        (ok new-rate)
    )
)

;; Read-only functions

(define-read-only (get-item (item-id uint))
    (map-get? items item-id)
)

(define-read-only (get-loan (loan-id uint))
    (map-get? loans loan-id)
)

(define-read-only (get-user-profile (user principal))
    (map-get? user-profiles user)
)

(define-read-only (get-item-rating (item-id uint))
    (map-get? item-ratings item-id)
)

(define-read-only (get-platform-fee-rate)
    (var-get platform-fee-rate)
)

(define-read-only (calculate-loan-cost (item-id uint) (duration-blocks uint))
    (match (map-get? items item-id)
        item-data (let
            (
                (daily-cost (get daily-rate item-data))
                (rental-cost (* daily-cost (/ duration-blocks u144)))
                (deposit (calculate-deposit (get replacement-cost item-data)))
                (platform-fee (calculate-platform-fee rental-cost))
            )
            (ok {
                rental-cost: rental-cost,
                deposit: deposit,
                platform-fee: platform-fee,
                total-cost: (+ rental-cost deposit)
            })
        )
        err-not-found
    )
)

(define-read-only (is-loan-overdue (loan-id uint))
    (match (map-get? loans loan-id)
        loan-data (let
            (
                (current-block stacks-block-height)
                (due-block (+ (get start-block loan-data) (get duration-blocks loan-data)))
            )
            (ok {
                is-overdue: (and (get active loan-data) (> current-block due-block)),
                blocks-overdue: (if (> current-block due-block)
                                  (- current-block due-block)
                                  u0)
            })
        )
        err-not-found
    )
)
