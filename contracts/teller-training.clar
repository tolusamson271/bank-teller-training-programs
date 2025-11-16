;; Bank Teller Training Programs Smart Contract
;; Manages customer service, product knowledge, compliance training, and performance evaluation

(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-SCORE (err u102))
(define-constant ERR-INCOMPLETE-TRAINING (err u103))

(define-data-var employee-counter uint u0)
(define-data-var course-counter uint u0)
(define-data-var owner principal tx-sender)

(define-map employee-records
  { employee-id: uint }
  { employee-name: (string-ascii 100),
    branch-code: (string-ascii 20),
    hire-date: uint,
    training-status: (string-ascii 30),
    registered-by: principal }
)

(define-map training-courses
  { course-id: uint }
  { course-name: (string-ascii 100),
    course-type: (string-ascii 30),
    passing-score: uint,
    duration-hours: uint,
    created-by: principal }
)

(define-map course-completions
  { employee-id: uint }
  { course-id: uint,
    completion-date: uint,
    score-achieved: uint,
    instructor-feedback: (string-ascii 150),
    certified: bool }
)

(define-map performance-evaluations
  { employee-id: uint }
  { customer-service-rating: uint,
    product-knowledge-rating: uint,
    compliance-adherence: uint,
    overall-performance: uint,
    evaluated-by: principal }
)

(define-public (enroll-employee (employee-name (string-ascii 100))
                                (branch-code (string-ascii 20)))
  (let ((emp-id (var-get employee-counter)))
    (map-insert employee-records
      { employee-id: emp-id }
      { employee-name: employee-name,
        branch-code: branch-code,
        hire-date: u0,
        training-status: "enrolled",
        registered-by: tx-sender })
    (var-set employee-counter (+ emp-id u1))
    (ok emp-id)))

(define-public (register-course (course-name (string-ascii 100))
                                (course-type (string-ascii 30))
                                (passing-score uint)
                                (hours uint))
  (if (and (> passing-score u0) (<= passing-score u100))
    (let ((course-id (var-get course-counter)))
      (map-insert training-courses
        { course-id: course-id }
        { course-name: course-name,
          course-type: course-type,
          passing-score: passing-score,
          duration-hours: hours,
          created-by: tx-sender })
      (var-set course-counter (+ course-id u1))
      (ok course-id))
    ERR-INVALID-SCORE))

(define-public (record-course-completion (employee-id uint)
                                         (course-id uint)
                                         (score uint)
                                         (feedback (string-ascii 150)))
  (let ((employee (map-get? employee-records { employee-id: employee-id }))
        (course (map-get? training-courses { course-id: course-id })))
    (if (and (is-some employee) (is-some course))
      (let ((c (unwrap-panic course)))
        (if (and (>= score u0) (<= score u100))
          (begin
            (map-insert course-completions
              { employee-id: employee-id }
              { course-id: course-id,
                completion-date: u0,
                score-achieved: score,
                instructor-feedback: feedback,
                certified: (>= score (get passing-score c)) })
            (ok true))
          ERR-INVALID-SCORE))
      ERR-NOT-FOUND)))

(define-public (evaluate-performance (employee-id uint)
                                     (customer-service uint)
                                     (product-knowledge uint)
                                     (compliance uint))
  (let ((employee (map-get? employee-records { employee-id: employee-id })))
    (if (is-some employee)
      (if (and (<= customer-service u100) (<= product-knowledge u100) (<= compliance u100))
        (let ((overall (/ (+ customer-service (+ product-knowledge compliance)) u3)))
          (begin
            (map-insert performance-evaluations
              { employee-id: employee-id }
              { customer-service-rating: customer-service,
                product-knowledge-rating: product-knowledge,
                compliance-adherence: compliance,
                overall-performance: overall,
                evaluated-by: tx-sender })
            (ok true)))
        ERR-INVALID-SCORE)
      ERR-NOT-FOUND)))

(define-read-only (get-employee (employee-id uint))
  (map-get? employee-records { employee-id: employee-id }))

(define-read-only (get-course (course-id uint))
  (map-get? training-courses { course-id: course-id }))

(define-read-only (get-completion (employee-id uint))
  (map-get? course-completions { employee-id: employee-id }))

(define-read-only (get-evaluation (employee-id uint))
  (map-get? performance-evaluations { employee-id: employee-id }))

(define-read-only (get-employee-count)
  (var-get employee-counter))

(define-read-only (get-course-count)
  (var-get course-counter))

