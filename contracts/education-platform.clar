;; education-platform
;; Manages course enrollment, payment escrow, progress tracking, and credential issuance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-course-not-found (err u102))
(define-constant err-already-enrolled (err u103))
(define-constant err-not-enrolled (err u104))
(define-constant err-invalid-amount (err u105))
(define-constant err-course-inactive (err u106))
(define-constant err-already-completed (err u107))
(define-constant err-insufficient-progress (err u108))
(define-constant err-invalid-rating (err u109))

;; Course status
(define-constant status-draft u1)
(define-constant status-active u2)
(define-constant status-completed u3)
(define-constant status-archived u4)

;; Data Variables
(define-data-var course-nonce uint u0)
(define-data-var credential-nonce uint u0)
(define-data-var total-courses uint u0)
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee

;; Data Maps

;; Stores courses
(define-map courses
  uint
  {
    educator: principal,
    title: (string-ascii 100),
    description: (string-ascii 256),
    price: uint,
    duration-blocks: uint,
    status: uint,
    created-at: uint,
    enrolled-count: uint,
    completion-count: uint,
    rating-sum: uint,
    rating-count: uint
  }
)

;; Stores enrollments
(define-map enrollments
  { course-id: uint, student: principal }
  {
    enrolled-at: uint,
    paid-amount: uint,
    progress-percentage: uint,
    completed: bool,
    completed-at: (optional uint),
    credential-id: (optional uint)
  }
)

;; Maps student to their enrolled course IDs
(define-map student-courses
  principal
  (list 100 uint)
)

;; Maps educator to their course IDs
(define-map educator-courses
  principal
  (list 50 uint)
)

;; Stores credentials
(define-map credentials
  uint
  {
    course-id: uint,
    student: principal,
    educator: principal,
    issued-at: uint,
    grade: uint
  }
)

;; Stores educator profiles
(define-map educator-profiles
  principal
  {
    name: (string-ascii 100),
    verified: bool,
    total-students: uint,
    rating-sum: uint,
    rating-count: uint
  }
)

;; Stores course ratings
(define-map course-ratings
  { course-id: uint, student: principal }
  {
    rating: uint,
    review: (string-ascii 256),
    created-at: uint
  }
)

;; Public Functions

;; Register as educator
(define-public (register-educator (name (string-ascii 100)))
  (begin
    (asserts! (is-none (map-get? educator-profiles tx-sender)) err-already-enrolled)
    (map-set educator-profiles tx-sender {
      name: name,
      verified: false,
      total-students: u0,
      rating-sum: u0,
      rating-count: u0
    })
    (ok true)
  )
)

;; Create a course
(define-public (create-course
  (title (string-ascii 100))
  (description (string-ascii 256))
  (price uint)
  (duration-blocks uint)
)
  (let
    (
      (course-id (var-get course-nonce))
      (educator-course-list (default-to (list) (map-get? educator-courses tx-sender)))
    )
    (asserts! (is-some (map-get? educator-profiles tx-sender)) err-not-authorized)
    (asserts! (> price u0) err-invalid-amount)
    
    (map-set courses course-id {
      educator: tx-sender,
      title: title,
      description: description,
      price: price,
      duration-blocks: duration-blocks,
      status: status-draft,
      created-at: block-height,
      enrolled-count: u0,
      completion-count: u0,
      rating-sum: u0,
      rating-count: u0
    })
    
    (map-set educator-courses tx-sender
      (unwrap! (as-max-len? (append educator-course-list course-id) u50) err-not-authorized)
    )
    
    (var-set course-nonce (+ course-id u1))
    (var-set total-courses (+ (var-get total-courses) u1))
    (ok course-id)
  )
)

;; Activate course
(define-public (activate-course (course-id uint))
  (let
    ((course (unwrap! (map-get? courses course-id) err-course-not-found)))
    (asserts! (is-eq tx-sender (get educator course)) err-not-authorized)
    (map-set courses course-id (merge course { status: status-active }))
    (ok true)
  )
)

;; Enroll in course
(define-public (enroll-in-course (course-id uint))
  (let
    (
      (course (unwrap! (map-get? courses course-id) err-course-not-found))
      (student-course-list (default-to (list) (map-get? student-courses tx-sender)))
      (platform-fee (/ (* (get price course) (var-get platform-fee-percentage)) u100))
      (educator-amount (- (get price course) platform-fee))
    )
    (asserts! (is-eq (get status course) status-active) err-course-inactive)
    (asserts! (is-none (map-get? enrollments { course-id: course-id, student: tx-sender })) err-already-enrolled)
    
    ;; Transfer payment to contract (escrow)
    (try! (stx-transfer? (get price course) tx-sender (as-contract tx-sender)))
    
    ;; Create enrollment
    (map-set enrollments { course-id: course-id, student: tx-sender } {
      enrolled-at: block-height,
      paid-amount: (get price course),
      progress-percentage: u0,
      completed: false,
      completed-at: none,
      credential-id: none
    })
    
    ;; Update student courses
    (map-set student-courses tx-sender
      (unwrap! (as-max-len? (append student-course-list course-id) u100) err-not-enrolled)
    )
    
    ;; Update course enrollment count
    (map-set courses course-id
      (merge course { enrolled-count: (+ (get enrolled-count course) u1) })
    )
    
    (ok true)
  )
)

;; Update progress
(define-public (update-progress (course-id uint) (student principal) (progress-percentage uint))
  (let
    (
      (course (unwrap! (map-get? courses course-id) err-course-not-found))
      (enrollment (unwrap! (map-get? enrollments { course-id: course-id, student: student }) err-not-enrolled))
    )
    (asserts! (is-eq tx-sender (get educator course)) err-not-authorized)
    (asserts! (<= progress-percentage u100) err-invalid-amount)
    
    (map-set enrollments { course-id: course-id, student: student }
      (merge enrollment { progress-percentage: progress-percentage })
    )
    (ok true)
  )
)

;; Complete course and issue credential
(define-public (complete-course (course-id uint) (student principal) (grade uint))
  (let
    (
      (course (unwrap! (map-get? courses course-id) err-course-not-found))
      (enrollment (unwrap! (map-get? enrollments { course-id: course-id, student: student }) err-not-enrolled))
      (credential-id (var-get credential-nonce))
      (platform-fee (/ (* (get paid-amount enrollment) (var-get platform-fee-percentage)) u100))
      (educator-amount (- (get paid-amount enrollment) platform-fee))
      (educator-profile (unwrap! (map-get? educator-profiles (get educator course)) err-not-authorized))
    )
    (asserts! (is-eq tx-sender (get educator course)) err-not-authorized)
    (asserts! (not (get completed enrollment)) err-already-completed)
    (asserts! (>= (get progress-percentage enrollment) u80) err-insufficient-progress)
    
    ;; Release payment to educator
    (try! (as-contract (stx-transfer? educator-amount tx-sender (get educator course))))
    
    ;; Issue credential
    (map-set credentials credential-id {
      course-id: course-id,
      student: student,
      educator: (get educator course),
      issued-at: block-height,
      grade: grade
    })
    
    ;; Update enrollment
    (map-set enrollments { course-id: course-id, student: student }
      (merge enrollment {
        completed: true,
        completed-at: (some block-height),
        credential-id: (some credential-id),
        progress-percentage: u100
      })
    )
    
    ;; Update course stats
    (map-set courses course-id
      (merge course { completion-count: (+ (get completion-count course) u1) })
    )
    
    ;; Update educator stats
    (map-set educator-profiles (get educator course)
      (merge educator-profile { total-students: (+ (get total-students educator-profile) u1) })
    )
    
    (var-set credential-nonce (+ credential-id u1))
    (ok credential-id)
  )
)

;; Rate course
(define-public (rate-course (course-id uint) (rating uint) (review (string-ascii 256)))
  (let
    (
      (course (unwrap! (map-get? courses course-id) err-course-not-found))
      (enrollment (unwrap! (map-get? enrollments { course-id: course-id, student: tx-sender }) err-not-enrolled))
    )
    (asserts! (get completed enrollment) err-insufficient-progress)
    (asserts! (and (>= rating u1) (<= rating u5)) err-invalid-rating)
    
    (map-set course-ratings { course-id: course-id, student: tx-sender } {
      rating: rating,
      review: review,
      created-at: block-height
    })
    
    (map-set courses course-id
      (merge course {
        rating-sum: (+ (get rating-sum course) rating),
        rating-count: (+ (get rating-count course) u1)
      })
    )
    (ok true)
  )
)

;; Read-Only Functions

;; Get course details
(define-read-only (get-course (course-id uint))
  (ok (unwrap! (map-get? courses course-id) err-course-not-found))
)

;; Get enrollment
(define-read-only (get-enrollment (course-id uint) (student principal))
  (ok (unwrap! (map-get? enrollments { course-id: course-id, student: student }) err-not-enrolled))
)

;; Get credential
(define-read-only (get-credential (credential-id uint))
  (ok (map-get? credentials credential-id))
)

;; Get student courses
(define-read-only (get-student-courses (student principal))
  (ok (default-to (list) (map-get? student-courses student)))
)

;; Get educator courses
(define-read-only (get-educator-courses (educator principal))
  (ok (default-to (list) (map-get? educator-courses educator)))
)

;; Get educator profile
(define-read-only (get-educator-profile (educator principal))
  (ok (map-get? educator-profiles educator))
)

;; Get course rating
(define-read-only (get-course-rating (course-id uint) (student principal))
  (ok (map-get? course-ratings { course-id: course-id, student: student }))
)

;; Get platform stats
(define-read-only (get-platform-stats)
  (ok {
    total-courses: (var-get total-courses),
    total-credentials: (var-get credential-nonce)
  })
)
