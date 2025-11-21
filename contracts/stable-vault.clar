;; ----------------------------------------------------------
;; Contract: stable-vault.clar
;; Type: Collateralized Stable Token Vault (Simple Model)
;; Description: Users lock STX and mint a stable token (1:1 peg)
;; ----------------------------------------------------------


;; ---------------------------
;; Constants and Data Variables
;; ---------------------------

(define-constant ERR-NOT-OWNER u100)
(define-constant ERR-ZERO-AMOUNT u101)
(define-constant ERR-INSUFFICIENT-STX u102)
(define-constant ERR-INSUFFICIENT-TOKENS u103)
(define-constant ERR-NOT-INITIALIZED u104)

(define-data-var owner (optional principal) none)
(define-data-var total-collateral uint u0)
(define-data-var total-supply uint u0)

;; Each user vault: how much STX they locked and tokens they minted
(define-map vaults
  { user: principal }
  { collateral: uint, minted: uint })

;; ---------------------------
;; Initialization
;; ---------------------------

(define-public (initialize (admin principal))
  (let ((current-owner (var-get owner)))
    (if (is-some current-owner)
        (err ERR-NOT-INITIALIZED)
        (begin
          (var-set owner (some admin))
          (ok admin)
        )
    )
  )
)

;; ---------------------------
;; Token Info (SIP-010)
;; ---------------------------

(define-read-only (get-name) (ok "StableVault Token"))
(define-read-only (get-symbol) (ok "SVT"))
(define-read-only (get-decimals) (ok u6))
(define-read-only (get-total-supply) (ok (var-get total-supply)))

;; ---------------------------
;; Collateral Deposit (Lock STX)
;; ---------------------------

(define-public (deposit (amount uint))
  (let ((sender tx-sender))
    (if (<= amount u0)
        (err ERR-ZERO-AMOUNT)
        (let (
              (maybe-vault (map-get? vaults { user: sender }))
              (prev-collateral (match maybe-vault v (get collateral v) u0))
              (prev-minted (match maybe-vault v (get minted v) u0))
              (new-collateral (+ prev-collateral amount))
             )
          (begin
            ;; transfer STX from sender to contract
            (try! (stx-transfer? amount sender (as-contract tx-sender)))
            (map-set vaults { user: sender } { collateral: new-collateral, minted: prev-minted })
            (var-set total-collateral (+ (var-get total-collateral) amount))
            (ok new-collateral)
          )
        )
    )
  )
)

;; ---------------------------
;; Mint Stable Tokens (1:1 peg to STX)
;; ---------------------------

(define-public (mint (amount uint))
  (let ((sender tx-sender))
    (if (<= amount u0)
        (err ERR-ZERO-AMOUNT)
        (let ((vault (map-get? vaults { user: sender })))
          (if (is-none vault)
              (err ERR-INSUFFICIENT-STX)
              (let ((some-vault (unwrap! vault (err ERR-INSUFFICIENT-STX))))
                (let (
                      (collateral (get collateral some-vault))
                      (minted (get minted some-vault))
                     )
                  (if (< collateral (+ minted amount))
                      (err ERR-INSUFFICIENT-STX)
                      (begin
                        ;; increase supply
                        (var-set total-supply (+ (var-get total-supply) amount))
                        (map-set vaults { user: sender } { collateral: collateral, minted: (+ minted amount) })
                        (ok true)
                      )
                  )
                )
              )
          )
        )
    )
  )
)

;; ---------------------------
;; Burn Stable Tokens (Redeem STX)
;; ---------------------------

(define-public (burn (amount uint))
  (let ((sender tx-sender))
    (if (<= amount u0)
        (err ERR-ZERO-AMOUNT)
        (let ((vault (map-get? vaults { user: sender })))
          (if (is-none vault)
              (err ERR-INSUFFICIENT-TOKENS)
              (let ((some-vault (unwrap! vault (err ERR-INSUFFICIENT-TOKENS))))
                (let (
                      (collateral (get collateral some-vault))
                      (minted (get minted some-vault))
                     )
                  (if (< minted amount)
                      (err ERR-INSUFFICIENT-TOKENS)
                      (let (
                            (new-minted (- minted amount))
                            (new-collateral (- collateral amount))
                           )
                        (begin
                          ;; reduce totals
                          (var-set total-supply (- (var-get total-supply) amount))
                          (var-set total-collateral (- (var-get total-collateral) amount))
                          (map-set vaults { user: sender } { collateral: new-collateral, minted: new-minted })
                          ;; release STX back to user
                          (stx-transfer? amount (as-contract tx-sender) sender)
                        )
                      )
                  )
                )
              )
          )
        )
    )
  )
)

;; ---------------------------
;; Read-only Helpers
;; ---------------------------

(define-read-only (get-vault (user principal))
  (let ((vault (map-get? vaults { user: user })))
    (if (is-none vault)
        (ok { collateral: u0, minted: u0 })
        (ok (unwrap! vault (err ERR-NOT-INITIALIZED)))
    )
  )
)

(define-read-only (get-total-collateral)
  (ok (var-get total-collateral)))
