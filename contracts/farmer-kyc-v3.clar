;; farmer-kyc-v3.clar - Self-service farmer profile registry
;; Independent Clarity v3-friendly feature with error constants and no cross-contract calls.

(define-constant ERR-ALREADY-REGISTERED u100)
(define-constant ERR-NOT-REGISTERED u101)

(define-map farmer-profiles principal
  {
    meta-hash: (buff 32),
    active: bool,
    created-at: uint,
    updated-at: uint
  }
)

(define-read-only (is-registered (who principal))
  (is-some (map-get? farmer-profiles who))
)

(define-read-only (get-profile (who principal))
  (map-get? farmer-profiles who)
)

(define-public (register-self (meta-hash (buff 32)))
  (begin
    (asserts! (is-none (map-get? farmer-profiles tx-sender)) (err ERR-ALREADY-REGISTERED))
    (map-set farmer-profiles tx-sender
      {
        meta-hash: meta-hash,
        active: true,
        created-at: stacks-block-height,
        updated-at: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-public (update-meta (meta-hash (buff 32)))
  (match (map-get? farmer-profiles tx-sender)
    profile
      (begin
        (map-set farmer-profiles tx-sender
          {
            meta-hash: meta-hash,
            active: (get active profile),
            created-at: (get created-at profile),
            updated-at: stacks-block-height
          }
        )
        (ok true)
      )
    (err ERR-NOT-REGISTERED)
  )
)

(define-public (deactivate-self)
  (match (map-get? farmer-profiles tx-sender)
    profile
      (begin
        (map-set farmer-profiles tx-sender
          {
            meta-hash: (get meta-hash profile),
            active: false,
            created-at: (get created-at profile),
            updated-at: stacks-block-height
          }
        )
        (ok true)
      )
    (err ERR-NOT-REGISTERED)
  )
)