;; Climate Outcome Tracker
(define-constant contract-owner tx-sender)
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-data-var project-nonce uint u0)
(define-data-var bond-nonce uint u0)

(define-map climate-projects { project-id: uint }
    { issuer: principal, name: (string-ascii 100), target-outcome: uint,
      achieved-outcome: uint, verification-count: uint, is-verified: bool })

(define-map green-bonds { bond-id: uint }
    { project-id: uint, investor: principal, amount: uint, 
      interest-rate: uint, maturity: uint, paid: bool })

(define-map outcome-verifications { project-id: uint, verifier: principal }
    { verified: bool, outcome-value: uint, verified-at: uint })

(define-public (create-project (name (string-ascii 100)) (target-outcome uint))
    (let ((project-id (var-get project-nonce)))
        (map-set climate-projects { project-id: project-id }
            { issuer: tx-sender, name: name, target-outcome: target-outcome,
              achieved-outcome: u0, verification-count: u0, is-verified: false })
        (var-set project-nonce (+ project-id u1))
        (ok project-id)))

(define-public (issue-bond (project-id uint) (amount uint) (interest-rate uint) (maturity uint))
    (let ((bond-id (var-get bond-nonce)))
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (map-set green-bonds { bond-id: bond-id }
            { project-id: project-id, investor: tx-sender, amount: amount,
              interest-rate: interest-rate, maturity: maturity, paid: false })
        (var-set bond-nonce (+ bond-id u1))
        (ok bond-id)))

(define-public (verify-outcome (project-id uint) (outcome-value uint))
    (let ((project (unwrap! (map-get? climate-projects { project-id: project-id }) err-not-found)))
        (map-set outcome-verifications { project-id: project-id, verifier: tx-sender }
            { verified: true, outcome-value: outcome-value, verified-at: block-height })
        (ok (map-set climate-projects { project-id: project-id }
            (merge project { 
                achieved-outcome: outcome-value,
                verification-count: (+ (get verification-count project) u1),
                is-verified: (>= outcome-value (get target-outcome project))
            })))))

(define-public (pay-bond-return (bond-id uint))
    (let ((bond (unwrap! (map-get? green-bonds { bond-id: bond-id }) err-not-found))
          (project (unwrap! (map-get? climate-projects { project-id: (get project-id bond) }) err-not-found)))
        (asserts! (is-eq tx-sender (get issuer project)) err-unauthorized)
        (asserts! (get is-verified project) err-unauthorized)
        (let ((return-amount (+ (get amount bond) (/ (* (get amount bond) (get interest-rate bond)) u100))))
            (try! (as-contract (stx-transfer? return-amount tx-sender (get investor bond))))
            (ok (map-set green-bonds { bond-id: bond-id } (merge bond { paid: true }))))))

(define-read-only (get-project (project-id uint))
    (map-get? climate-projects { project-id: project-id }))

(define-read-only (get-bond (bond-id uint))
    (map-get? green-bonds { bond-id: bond-id }))

(define-read-only (get-verification (project-id uint) (verifier principal))
    (map-get? outcome-verifications { project-id: project-id, verifier: verifier }))
