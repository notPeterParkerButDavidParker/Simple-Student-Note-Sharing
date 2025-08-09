;; Student Note Sharing Platform
;; A decentralized platform for students to share and rate educational notes

;; Error constants
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_INVALID_RATING (err u400))
(define-constant ERR_ALREADY_RATED (err u409))
(define-constant ERR_INVALID_SUBJECT (err u422))

;; Contract owner
(define-constant CONTRACT_OWNER tx-sender)

;; Data variables
(define-data-var note-counter uint u0)
(define-data-var next-note-id uint u1)

;; Valid subjects enum
(define-constant SUBJECTS (list
    "math"
    "science"
    "english"
    "history"
    "comp-sci"
    "physics"
    "chemistry"
    "biology"
    "economics"
    "literature"
    "psychology"
    "philosophy"
    "art"
    "music"
    "other"
))

;; Note data structure
(define-map notes
    uint ;; note-id
    {
        title: (string-ascii 100),
        content-hash: (string-ascii 64), ;; IPFS hash or similar
        subject: (string-ascii 10),
        author: principal,
        created-at: uint,
        total-ratings: uint,
        sum-ratings: uint,
        average-rating: uint
    }
)

;; User ratings for notes (prevents double rating)
(define-map user-ratings
    { note-id: uint, user: principal }
    uint ;; rating value (1-5)
)

;; Class access control
(define-map class-members
    principal
    (string-ascii 50) ;; class-id
)

;; Class moderators
(define-map class-moderators
    (string-ascii 50) ;; class-id
    (list 10 principal) ;; up to 10 moderators per class
)

;; Note visibility per class
(define-map note-class-access
    uint ;; note-id
    (string-ascii 50) ;; class-id
)

;; Public functions

;; Add a student to a class
(define-public (join-class (class-id (string-ascii 50)))
    (begin
        (map-set class-members tx-sender class-id)
        (ok true)
    )
)

;; Add a class moderator (only contract owner can do this initially)
(define-public (add-class-moderator (class-id (string-ascii 50)) (moderator principal))
    (let ((current-mods (default-to (list) (map-get? class-moderators class-id))))
        (if (is-eq tx-sender CONTRACT_OWNER)
            (begin
                (map-set class-moderators class-id (unwrap-panic (as-max-len? (append current-mods moderator) u10)))
                (ok true)
            )
            ERR_UNAUTHORIZED
        )
    )
)

;; Upload a new note
(define-public (upload-note
    (title (string-ascii 100))
    (content-hash (string-ascii 64))
    (subject (string-ascii 10))
    (class-id (string-ascii 50))
)
    (let (
        (note-id (var-get next-note-id))
        (user-class (map-get? class-members tx-sender))
    )
        ;; Check if user is member of the class
        (if (is-some user-class)
            (if (is-eq (unwrap-panic user-class) class-id)
                ;; Check if subject is valid
                (if (is-some (index-of SUBJECTS subject))
                    (begin
                        ;; Create the note
                        (map-set notes note-id {
                            title: title,
                            content-hash: content-hash,
                            subject: subject,
                            author: tx-sender,
                            created-at: stacks-block-height,
                            total-ratings: u0,
                            sum-ratings: u0,
                            average-rating: u0
                        })
                        ;; Set class access
                        (map-set note-class-access note-id class-id)
                        ;; Increment counters
                        (var-set note-counter (+ (var-get note-counter) u1))
                        (var-set next-note-id (+ note-id u1))
                        (ok note-id)
                    )
                    ERR_INVALID_SUBJECT
                )
                ERR_UNAUTHORIZED
            )
            ERR_UNAUTHORIZED
        )
    )
)

;; Rate a note (1-5 stars)
(define-public (rate-note (note-id uint) (rating uint))
    (let (
        (note-data (map-get? notes note-id))
        (user-class (map-get? class-members tx-sender))
        (note-class (map-get? note-class-access note-id))
        (existing-rating (map-get? user-ratings { note-id: note-id, user: tx-sender }))
    )
        (if (and (is-some note-data) (is-some user-class) (is-some note-class))
            ;; Check if user is in the same class as the note
            (if (is-eq (unwrap-panic user-class) (unwrap-panic note-class))
                ;; Check if rating is valid (1-5)
                (if (and (>= rating u1) (<= rating u5))
                    ;; Check if user hasn't already rated this note
                    (if (is-none existing-rating)
                        (let (
                            (note (unwrap-panic note-data))
                            (new-total (+ (get total-ratings note) u1))
                            (new-sum (+ (get sum-ratings note) rating))
                            (new-average (/ new-sum new-total))
                        )
                            ;; Record the user's rating
                            (map-set user-ratings { note-id: note-id, user: tx-sender } rating)
                            ;; Update note statistics
                            (map-set notes note-id (merge note {
                                total-ratings: new-total,
                                sum-ratings: new-sum,
                                average-rating: new-average
                            }))
                            (ok true)
                        )
                        ERR_ALREADY_RATED
                    )
                    ERR_INVALID_RATING
                )
                ERR_UNAUTHORIZED
            )
            ERR_NOT_FOUND
        )
    )
)

;; Read-only functions

;; Get note details
(define-read-only (get-note (note-id uint))
    (map-get? notes note-id)
)

;; Get user's class
(define-read-only (get-user-class (user principal))
    (map-get? class-members user)
)

;; Check if user can access note
(define-read-only (can-access-note (note-id uint) (user principal))
    (let (
        (user-class (map-get? class-members user))
        (note-class (map-get? note-class-access note-id))
    )
        (if (and (is-some user-class) (is-some note-class))
            (is-eq (unwrap-panic user-class) (unwrap-panic note-class))
            false
        )
    )
)

;; Get user's rating for a specific note
(define-read-only (get-user-rating (note-id uint) (user principal))
    (map-get? user-ratings { note-id: note-id, user: user })
)

;; Get total number of notes
(define-read-only (get-note-count)
    (var-get note-counter)
)

;; Check if user is a moderator for a class
(define-read-only (is-class-moderator (class-id (string-ascii 50)) (user principal))
    (let ((moderators (default-to (list) (map-get? class-moderators class-id))))
        (is-some (index-of moderators user))
    )
)

;; Get class moderators
(define-read-only (get-class-moderators (class-id (string-ascii 50)))
    (map-get? class-moderators class-id)
)

;; Get note's class
(define-read-only (get-note-class (note-id uint))
    (map-get? note-class-access note-id)
)

;; Check if subject is valid
(define-read-only (is-valid-subject (subject (string-ascii 10)))
    (is-some (index-of SUBJECTS subject))
)

;; Get all valid subjects
(define-read-only (get-valid-subjects)
    SUBJECTS
)
