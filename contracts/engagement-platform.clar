
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-OWNER (err u1001))
(define-constant ERR-NOT-EMPLOYEE (err u1002))
(define-constant ERR-INVALID-SCORE (err u1003))
(define-constant ERR-ALREADY-SURVEYED (err u1004))
(define-constant ERR-INVALID-EMPLOYEE (err u1005))

(define-map employees
  { employee-id: uint }
  {
    name: (string-ascii 64),
    department: (string-ascii 32),
    engagement-score: uint,
    survey-completed: bool,
    registered-at: uint,
    active: bool
  }
)

(define-map surveys
  { survey-id: uint }
  {
    employee-id: uint,
    satisfaction-level: uint,
    work-environment: uint,
    growth-opportunities: uint,
    management-support: uint,
    survey-date: uint,
    comments: (string-ascii 256)
  }
)

(define-map recognition-programs
  { program-id: uint }
  {
    program-name: (string-ascii 64),
    description: (string-ascii 128),
    reward-points: uint,
    active: bool,
    created-at: uint
  }
)

(define-map improvement-initiatives
  { initiative-id: uint }
  {
    title: (string-ascii 64),
    objective: (string-ascii 128),
    target-score: uint,
    status: (string-ascii 16),
    start-date: uint
  }
)

(define-data-var next-employee-id uint u0)
(define-data-var next-survey-id uint u0)
(define-data-var next-program-id uint u0)
(define-data-var next-initiative-id uint u0)
(define-data-var overall-engagement-score uint u50)

(define-public (register-employee (name (string-ascii 64)) (department (string-ascii 32)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    
    (let ((employee-id (var-get next-employee-id)))
      (map-set employees
        { employee-id: employee-id }
        {
          name: name,
          department: department,
          engagement-score: u50,
          survey-completed: false,
          registered-at: burn-block-height,
          active: true
        }
      )
      (var-set next-employee-id (+ employee-id u1))
      (ok employee-id)
    )
  )
)

(define-public (submit-survey (employee-id uint) (satisfaction uint) (environment uint) (growth uint) (management uint) (comments (string-ascii 256)))
  (begin
    (asserts! (<= satisfaction u100) ERR-INVALID-SCORE)
    (asserts! (<= environment u100) ERR-INVALID-SCORE)
    (asserts! (<= growth u100) ERR-INVALID-SCORE)
    (asserts! (<= management u100) ERR-INVALID-SCORE)
    (asserts! (is-some (map-get? employees { employee-id: employee-id })) ERR-NOT-EMPLOYEE)
    
    (let (
      (employee (unwrap! (map-get? employees { employee-id: employee-id }) ERR-NOT-EMPLOYEE))
      (survey-id (var-get next-survey-id))
      (avg-score (/ (+ satisfaction (+ environment (+ growth management))) u4))
    )
      (asserts! (not (get survey-completed employee)) ERR-ALREADY-SURVEYED)
      
      (map-set surveys
        { survey-id: survey-id }
        {
          employee-id: employee-id,
          satisfaction-level: satisfaction,
          work-environment: environment,
          growth-opportunities: growth,
          management-support: management,
          survey-date: burn-block-height,
          comments: comments
        }
      )
      
      (map-set employees
        { employee-id: employee-id }
        (merge employee
          {
            engagement-score: avg-score,
            survey-completed: true
          }
        )
      )
      
      (var-set next-survey-id (+ survey-id u1))
      (ok survey-id)
    )
  )
)

(define-public (create-recognition-program (name (string-ascii 64)) (description (string-ascii 128)) (reward-points uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    
    (let ((program-id (var-get next-program-id)))
      (map-set recognition-programs
        { program-id: program-id }
        {
          program-name: name,
          description: description,
          reward-points: reward-points,
          active: true,
          created-at: burn-block-height
        }
      )
      (var-set next-program-id (+ program-id u1))
      (ok program-id)
    )
  )
)

(define-public (launch-improvement-initiative (title (string-ascii 64)) (objective (string-ascii 128)) (target-score uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (asserts! (<= target-score u100) ERR-INVALID-SCORE)
    
    (let ((initiative-id (var-get next-initiative-id)))
      (map-set improvement-initiatives
        { initiative-id: initiative-id }
        {
          title: title,
          objective: objective,
          target-score: target-score,
          status: "active",
          start-date: burn-block-height
        }
      )
      (var-set next-initiative-id (+ initiative-id u1))
      (ok initiative-id)
    )
  )
)

(define-public (update-overall-score (new-score uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (asserts! (<= new-score u100) ERR-INVALID-SCORE)
    (var-set overall-engagement-score new-score)
    (ok true)
  )
)

(define-read-only (get-employee (employee-id uint))
  (map-get? employees { employee-id: employee-id })
)

(define-read-only (get-survey (survey-id uint))
  (map-get? surveys { survey-id: survey-id })
)

(define-read-only (get-program (program-id uint))
  (map-get? recognition-programs { program-id: program-id })
)

(define-read-only (get-initiative (initiative-id uint))
  (map-get? improvement-initiatives { initiative-id: initiative-id })
)

(define-read-only (get-overall-engagement-score)
  (var-get overall-engagement-score)
)

(define-read-only (get-employee-count)
  (var-get next-employee-id)
)

