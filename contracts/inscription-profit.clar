;; By https://stacksinscription.com
(define-constant Account1 tx-sender)  ;;todo
(define-constant Account2 'ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG)  ;;todo

(define-public (withDraw)
  (let
    (
      (balance (stx-get-balance (unwrap-panic (as-contract? () tx-sender))))
    )
    (asserts! (>= balance u2) (err u101))
    (asserts! (or (is-eq contract-caller Account1) (is-eq contract-caller Account2)) (err u102))
    (unwrap-panic (as-contract?
      ((with-stx (/ balance u2)))
      (try! (stx-transfer? (/ balance u2) tx-sender Account1))
    ))
    (unwrap-panic (as-contract?
      ((with-stx (/ balance u2)))
      (try! (stx-transfer? (/ balance u2) tx-sender Account2))
    ))
    (ok true)
  )
)
