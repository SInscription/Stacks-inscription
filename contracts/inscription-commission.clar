;; By https://stacksinscription.com
(define-public (pay (id uint) (price uint))
  (begin
    (try! (stx-transfer? (/ (* price u500) u10000) tx-sender .inscription-profit))
    (ok true)
  )
)
