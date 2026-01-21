
;; title: continuity-planner
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-INVALID-LEVEL u400)

;; data vars
;;

(define-data-var next-org-id uint u0)
(define-data-var next-risk-id uint u0)
(define-data-var next-plan-id uint u0)
(define-data-var plans-tested uint u0)

;; data maps
;;

(define-map organizations
  { id: uint }
  { org-name: (string-ascii 256), industry: (string-ascii 128), registered-date: uint, plan-status: (string-ascii 64) }
)

(define-map risk-assessments
  { id: uint }
  { org-id: uint, risk-type: (string-ascii 128), severity-level: uint, impact-score: uint }
)

(define-map recovery-plans
  { id: uint }
  { org-id: uint, plan-name: (string-ascii 256), rto-hours: uint, last-test-date: uint }
)

;; public functions
;;

(define-public (register-organization (name (string-ascii 256)) (industry (string-ascii 128)))
  (let ((new-id (var-get next-org-id)))
    (begin
      (map-set organizations { id: new-id }
        { org-name: name, industry: industry, registered-date: burn-block-height, plan-status: "initial" }
      )
      (var-set next-org-id (+ new-id u1))
      (ok new-id)
    )
  )
)

(define-public (assess-risk (org-id uint) (risk-type (string-ascii 128)) (severity uint) (impact uint))
  (if (> severity u10)
    (err ERR-INVALID-LEVEL)
    (match (map-get? organizations { id: org-id })
      org
        (let ((risk-id (var-get next-risk-id)))
          (begin
            (map-set risk-assessments { id: risk-id }
              { org-id: org-id, risk-type: risk-type, severity-level: severity, impact-score: impact }
            )
            (var-set next-risk-id (+ risk-id u1))
            (ok risk-id)
          )
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (document-recovery-plan (org-id uint) (plan-name (string-ascii 256)) (rto uint))
  (match (map-get? organizations { id: org-id })
    org
      (let ((plan-id (var-get next-plan-id)))
        (begin
          (map-set recovery-plans { id: plan-id }
            { org-id: org-id, plan-name: plan-name, rto-hours: rto, last-test-date: u0 }
          )
          (var-set next-plan-id (+ plan-id u1))
          (map-set organizations { id: org-id }
            (merge org { plan-status: "documented" })
          )
          (ok plan-id)
        )
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (record-plan-test (plan-id uint))
  (match (map-get? recovery-plans { id: plan-id })
    plan
      (begin
        (map-set recovery-plans { id: plan-id }
          (merge plan { last-test-date: burn-block-height })
        )
        (var-set plans-tested (+ (var-get plans-tested) u1))
        (ok true)
      )
    (err ERR-NOT-FOUND)
  )
)

;; read only functions
;;

(define-read-only (get-organization (id uint))
  (map-get? organizations { id: id })
)

(define-read-only (get-risk-assessment (id uint))
  (map-get? risk-assessments { id: id })
)

(define-read-only (get-recovery-plan (id uint))
  (map-get? recovery-plans { id: id })
)

(define-read-only (get-plans-tested)
  (ok (var-get plans-tested))
)

(define-read-only (get-org-status (org-id uint))
  (match (map-get? organizations { id: org-id })
    org (ok (get plan-status org))
    (err ERR-NOT-FOUND)
  )
)

;; private functions
;;

