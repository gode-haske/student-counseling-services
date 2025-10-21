;; Student Guidance Platform Contract
;; Manages career assessment, college planning, scholarship search, and application tracking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-data (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-already-exists (err u104))

;; Data Variables
(define-data-var next-student-id uint u1)
(define-data-var next-assessment-id uint u1)
(define-data-var next-application-id uint u1)
(define-data-var next-scholarship-id uint u1)

;; Data Maps
(define-map students
    { student-id: uint }
    {
        student-principal: principal,
        name: (string-ascii 100),
        grade: uint,
        interests: (string-ascii 200),
        gpa: uint,
        counselor-assigned: bool
    }
)

(define-map career-assessments
    { assessment-id: uint }
    {
        student-id: uint,
        assessment-type: (string-ascii 50),
        results: (string-ascii 300),
        recommendations: (string-ascii 500),
        completed-date: uint,
        counselor-principal: principal
    }
)

(define-map college-applications
    { application-id: uint }
    {
        student-id: uint,
        college-name: (string-ascii 100),
        application-status: (string-ascii 30),
        deadline-date: uint,
        requirements: (string-ascii 300),
        submitted-date: (optional uint)
    }
)

(define-map scholarships
    { scholarship-id: uint }
    {
        name: (string-ascii 100),
        provider: (string-ascii 100),
        amount: uint,
        criteria: (string-ascii 300),
        deadline: uint,
        active: bool
    }
)

(define-map scholarship-applications
    { student-id: uint, scholarship-id: uint }
    {
        application-status: (string-ascii 20),
        applied-date: uint,
        notes: (string-ascii 200)
    }
)

;; Public Functions

;; Register new student
(define-public (register-student (name (string-ascii 100)) (grade uint) (interests (string-ascii 200)) (gpa uint))
    (let ((student-id (var-get next-student-id)))
        (asserts! (> (len name) u0) err-invalid-data)
        (asserts! (and (>= grade u9) (<= grade u12)) err-invalid-data)
        (asserts! (<= gpa u400) err-invalid-data)
        (map-set students
            { student-id: student-id }
            {
                student-principal: tx-sender,
                name: name,
                grade: grade,
                interests: interests,
                gpa: gpa,
                counselor-assigned: false
            }
        )
        (var-set next-student-id (+ student-id u1))
        (ok student-id)
    )
)

;; Create career assessment
(define-public (create-assessment (student-id uint) (assessment-type (string-ascii 50)) (results (string-ascii 300)) (recommendations (string-ascii 500)))
    (let ((assessment-id (var-get next-assessment-id))
          (student-data (unwrap! (map-get? students { student-id: student-id }) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set career-assessments
            { assessment-id: assessment-id }
            {
                student-id: student-id,
                assessment-type: assessment-type,
                results: results,
                recommendations: recommendations,
                completed-date: u0,
                counselor-principal: tx-sender
            }
        )
        (var-set next-assessment-id (+ assessment-id u1))
        (ok assessment-id)
    )
)

;; Add college application
(define-public (add-college-application (student-id uint) (college-name (string-ascii 100)) (deadline-date uint) (requirements (string-ascii 300)))
    (let ((application-id (var-get next-application-id))
          (student-data (unwrap! (map-get? students { student-id: student-id }) err-not-found)))
        (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get student-principal student-data))) err-unauthorized)
        (map-set college-applications
            { application-id: application-id }
            {
                student-id: student-id,
                college-name: college-name,
                application-status: "planning",
                deadline-date: deadline-date,
                requirements: requirements,
                submitted-date: none
            }
        )
        (var-set next-application-id (+ application-id u1))
        (ok application-id)
    )
)

;; Update application status
(define-public (update-application-status (application-id uint) (new-status (string-ascii 30)))
    (let ((app-data (unwrap! (map-get? college-applications { application-id: application-id }) err-not-found))
          (student-data (unwrap! (map-get? students { student-id: (get student-id app-data) }) err-not-found)))
        (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get student-principal student-data))) err-unauthorized)
        (map-set college-applications
            { application-id: application-id }
            (merge app-data { 
                application-status: new-status,
                submitted-date: (if (is-eq new-status "submitted") (some u0) (get submitted-date app-data))
            })
        )
        (ok true)
    )
)

;; Add scholarship opportunity
(define-public (add-scholarship (name (string-ascii 100)) (provider (string-ascii 100)) (amount uint) (criteria (string-ascii 300)) (deadline uint))
    (let ((scholarship-id (var-get next-scholarship-id)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> (len name) u0) err-invalid-data)
        (asserts! (> amount u0) err-invalid-data)
        (map-set scholarships
            { scholarship-id: scholarship-id }
            {
                name: name,
                provider: provider,
                amount: amount,
                criteria: criteria,
                deadline: deadline,
                active: true
            }
        )
        (var-set next-scholarship-id (+ scholarship-id u1))
        (ok scholarship-id)
    )
)

;; Apply for scholarship
(define-public (apply-for-scholarship (student-id uint) (scholarship-id uint) (notes (string-ascii 200)))
    (let ((student-data (unwrap! (map-get? students { student-id: student-id }) err-not-found))
          (scholarship-data (unwrap! (map-get? scholarships { scholarship-id: scholarship-id }) err-not-found)))
        (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get student-principal student-data))) err-unauthorized)
        (asserts! (is-eq (get active scholarship-data) true) err-invalid-data)
        (asserts! (is-none (map-get? scholarship-applications { student-id: student-id, scholarship-id: scholarship-id })) err-already-exists)
        (map-set scholarship-applications
            { student-id: student-id, scholarship-id: scholarship-id }
            {
                application-status: "submitted",
                applied-date: u0,
                notes: notes
            }
        )
        (ok true)
    )
)

;; Assign counselor to student
(define-public (assign-counselor (student-id uint))
    (let ((student-data (unwrap! (map-get? students { student-id: student-id }) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set students
            { student-id: student-id }
            (merge student-data { counselor-assigned: true })
        )
        (ok true)
    )
)

;; Update scholarship status
(define-public (update-scholarship-status (student-id uint) (scholarship-id uint) (new-status (string-ascii 20)))
    (let ((app-data (unwrap! (map-get? scholarship-applications { student-id: student-id, scholarship-id: scholarship-id }) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set scholarship-applications
            { student-id: student-id, scholarship-id: scholarship-id }
            (merge app-data { application-status: new-status })
        )
        (ok true)
    )
)

;; Read-only functions

;; Get student details
(define-read-only (get-student (student-id uint))
    (map-get? students { student-id: student-id })
)

;; Get career assessment
(define-read-only (get-assessment (assessment-id uint))
    (map-get? career-assessments { assessment-id: assessment-id })
)

;; Get college application
(define-read-only (get-college-application (application-id uint))
    (map-get? college-applications { application-id: application-id })
)

;; Get scholarship details
(define-read-only (get-scholarship (scholarship-id uint))
    (map-get? scholarships { scholarship-id: scholarship-id })
)

;; Get scholarship application status
(define-read-only (get-scholarship-application (student-id uint) (scholarship-id uint))
    (map-get? scholarship-applications { student-id: student-id, scholarship-id: scholarship-id })
)

;; Get next student ID
(define-read-only (get-next-student-id)
    (var-get next-student-id)
)

;; Get next assessment ID
(define-read-only (get-next-assessment-id)
    (var-get next-assessment-id)
)

;; Get next application ID
(define-read-only (get-next-application-id)
    (var-get next-application-id)
)

;; Get next scholarship ID
(define-read-only (get-next-scholarship-id)
    (var-get next-scholarship-id)
)


;; title: guidance-platform
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

