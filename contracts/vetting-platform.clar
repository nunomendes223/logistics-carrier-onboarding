
(define-data-var carrier-id-counter uint u0)
(define-data-var total-carriers-onboarded uint u0)

(define-map carriers
  { carrier-id: uint }
  { name: (string-ascii 100), contact: principal, status: (string-ascii 20), onboard-date: uint }
)

(define-map qualification-reviews
  { review-id: uint }
  { carrier-id: uint, reviewer: principal, score: uint, approved: bool }
)

(define-map insurance-verification
  { insurance-id: uint }
  { carrier-id: uint, policy-number: (string-ascii 50), coverage-amount: uint, expiry-date: uint }
)

(define-map performance-records
  { record-id: uint }
  { carrier-id: uint, on-time-rating: uint, damage-rate: uint, customer-satisfaction: uint }
)

(define-map compliance-checks
  { check-id: uint }
  { carrier-id: uint, check-type: (string-ascii 50), result: (string-ascii 20), checked-date: uint }
)

(define-public (register-carrier (name (string-ascii 100)) (contact principal))
  (let ((carrier-id (var-get carrier-id-counter)))
    (map-set carriers { carrier-id: carrier-id }
      { name: name, contact: contact, status: "pending", onboard-date: u0 }
    )
    (var-set carrier-id-counter (+ carrier-id u1))
    (ok carrier-id)
  )
)

(define-public (submit-qualification-review (carrier-id uint) (score uint) (approved bool))
  (if (<= score u100)
    (let ((review-id (var-get carrier-id-counter)))
      (map-set qualification-reviews { review-id: review-id }
        { carrier-id: carrier-id, reviewer: tx-sender, score: score, approved: approved }
      )
      (if approved
        (match (map-get? carriers { carrier-id: carrier-id })
          carrier
            (map-set carriers { carrier-id: carrier-id }
              (merge carrier { status: "qualified" })
            )
          true
        )
        true
      )
      (var-set carrier-id-counter (+ review-id u1))
      (ok review-id)
    )
    (err u1)
  )
)

(define-public (verify-insurance (carrier-id uint) (policy-number (string-ascii 50)) (coverage-amount uint) (expiry-date uint))
  (let ((insurance-id (var-get carrier-id-counter)))
    (map-set insurance-verification { insurance-id: insurance-id }
      { carrier-id: carrier-id, policy-number: policy-number, coverage-amount: coverage-amount, expiry-date: expiry-date }
    )
    (var-set carrier-id-counter (+ insurance-id u1))
    (ok insurance-id)
  )
)

(define-public (record-performance (carrier-id uint) (on-time-rating uint) (damage-rate uint) (customer-satisfaction uint))
  (if (and (and (<= on-time-rating u100) (<= damage-rate u100)) (<= customer-satisfaction u100))
    (let ((record-id (var-get carrier-id-counter)))
      (map-set performance-records { record-id: record-id }
        { carrier-id: carrier-id, on-time-rating: on-time-rating, damage-rate: damage-rate, customer-satisfaction: customer-satisfaction }
      )
      (var-set carrier-id-counter (+ record-id u1))
      (ok record-id)
    )
    (err u2)
  )
)

(define-public (conduct-compliance-check (carrier-id uint) (check-type (string-ascii 50)) (result (string-ascii 20)) (checked-date uint))
  (let ((check-id (var-get carrier-id-counter)))
    (map-set compliance-checks { check-id: check-id }
      { carrier-id: carrier-id, check-type: check-type, result: result, checked-date: checked-date }
    )
    (if (is-eq result "passed")
      (match (map-get? carriers { carrier-id: carrier-id })
        carrier
          (map-set carriers { carrier-id: carrier-id }
            (merge carrier { status: "active" })
          )
        true
      )
      true
    )
    (var-set carrier-id-counter (+ check-id u1))
    (ok check-id)
  )
)

(define-public (finalize-onboarding (carrier-id uint))
  (match (map-get? carriers { carrier-id: carrier-id })
    carrier
      (begin
        (map-set carriers { carrier-id: carrier-id }
          (merge carrier { status: "onboarded" })
        )
        (var-set total-carriers-onboarded (+ (var-get total-carriers-onboarded) u1))
        (ok true)
      )
    (err u3)
  )
)

(define-read-only (get-carrier (carrier-id uint))
  (map-get? carriers { carrier-id: carrier-id })
)

(define-read-only (get-qualification-review (review-id uint))
  (map-get? qualification-reviews { review-id: review-id })
)

(define-read-only (get-insurance-verification (insurance-id uint))
  (map-get? insurance-verification { insurance-id: insurance-id })
)

(define-read-only (get-performance-record (record-id uint))
  (map-get? performance-records { record-id: record-id })
)

(define-read-only (get-compliance-check (check-id uint))
  (map-get? compliance-checks { check-id: check-id })
)

(define-read-only (total-onboarded-carriers)
  (var-get total-carriers-onboarded)
)

