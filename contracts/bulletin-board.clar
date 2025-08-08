;; Digital Neighborhood Bulletin Board
;; A decentralized community announcement system for local events and services

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_POST_NOT_FOUND (err u101))
(define-constant ERR_INVALID_CATEGORY (err u102))
(define-constant ERR_POST_EXPIRED (err u103))
(define-constant ERR_CONTENT_TOO_LONG (err u104))
(define-constant ERR_INVALID_DURATION (err u105))

(define-constant MAX_CONTENT_LENGTH u500)
(define-constant MAX_TITLE_LENGTH u100)
(define-constant MIN_POST_DURATION u144) ;; ~1 day in blocks
(define-constant MAX_POST_DURATION u14400) ;; ~100 days in blocks

;; Data Variables
(define-data-var post-counter uint u0)
(define-data-var paused bool false)

;; Post categories enum
(define-constant CATEGORY_GENERAL u0)
(define-constant CATEGORY_EVENTS u1)
(define-constant CATEGORY_SERVICES u2)
(define-constant CATEGORY_MARKETPLACE u3)
(define-constant CATEGORY_LOST_FOUND u4)

;; Post structure
(define-map posts
    { post-id: uint }
    {
        author: principal,
        title: (string-ascii 100),
        content: (string-ascii 500),
        category: uint,
        created-at: uint,
        expires-at: uint,
        active: bool,
        priority: uint
    }
)

;; User notification preferences
(define-map user-preferences
    { user: principal }
    {
        notify-general: bool,
        notify-events: bool,
        notify-services: bool,
        notify-marketplace: bool,
        notify-lost-found: bool,
        email-notifications: bool,
        sms-notifications: bool
    }
)

;; Category statistics
(define-map category-stats
    { category: uint }
    {
        total-posts: uint,
        active-posts: uint
    }
)

;; User posting history
(define-map user-posts
    { user: principal, post-id: uint }
    { timestamp: uint }
)

;; Events
(define-map events
    { event-name: (string-ascii 50) }
    { enabled: bool }
)

;; Private Functions

(define-private (is-valid-category (category uint))
    (or (is-eq category CATEGORY_GENERAL)
        (is-eq category CATEGORY_EVENTS)
        (is-eq category CATEGORY_SERVICES)
        (is-eq category CATEGORY_MARKETPLACE)
        (is-eq category CATEGORY_LOST_FOUND)))

(define-private (increment-category-stats (category uint))
    (let ((current-stats (default-to { total-posts: u0, active-posts: u0 }
                                    (map-get? category-stats { category: category }))))
        (map-set category-stats
            { category: category }
            {
                total-posts: (+ (get total-posts current-stats) u1),
                active-posts: (+ (get active-posts current-stats) u1)
            })))

(define-private (decrement-active-posts (category uint))
    (let ((current-stats (default-to { total-posts: u0, active-posts: u0 }
                                    (map-get? category-stats { category: category }))))
        (if (> (get active-posts current-stats) u0)
            (map-set category-stats
                { category: category }
                {
                    total-posts: (get total-posts current-stats),
                    active-posts: (- (get active-posts current-stats) u1)
                })
            true)))

(define-private (is-post-expired (post-id uint))
    (match (map-get? posts { post-id: post-id })
        post-data (>= stacks-block-height (get expires-at post-data))
        true))

;; Read-only Functions

(define-read-only (get-post (post-id uint))
    (map-get? posts { post-id: post-id }))

(define-read-only (get-user-preferences (user principal))
    (default-to
        {
            notify-general: true,
            notify-events: true,
            notify-services: true,
            notify-marketplace: true,
            notify-lost-found: true,
            email-notifications: false,
            sms-notifications: false
        }
        (map-get? user-preferences { user: user })))

(define-read-only (get-category-stats (category uint))
    (map-get? category-stats { category: category }))

(define-read-only (get-total-posts)
    (var-get post-counter))

(define-read-only (is-contract-paused)
    (var-get paused))

(define-read-only (get-active-posts-by-category (category uint))
    (let ((stats (get-category-stats category)))
        (match stats
            category-data (get active-posts category-data)
            u0)))

(define-read-only (should-notify-user (user principal) (category uint))
    (let ((prefs (get-user-preferences user)))
        (if (is-eq category CATEGORY_GENERAL) (get notify-general prefs)
        (if (is-eq category CATEGORY_EVENTS) (get notify-events prefs)
        (if (is-eq category CATEGORY_SERVICES) (get notify-services prefs)
        (if (is-eq category CATEGORY_MARKETPLACE) (get notify-marketplace prefs)
        (if (is-eq category CATEGORY_LOST_FOUND) (get notify-lost-found prefs)
            false)))))))

;; Public Functions

(define-public (create-post (title (string-ascii 100))
                           (content (string-ascii 500))
                           (category uint)
                           (duration uint)
                           (priority uint))
    (let ((post-id (+ (var-get post-counter) u1))
          (current-block stacks-block-height))
        (asserts! (not (var-get paused)) ERR_UNAUTHORIZED)
        (asserts! (is-valid-category category) ERR_INVALID_CATEGORY)
        (asserts! (<= (len title) MAX_TITLE_LENGTH) ERR_CONTENT_TOO_LONG)
        (asserts! (<= (len content) MAX_CONTENT_LENGTH) ERR_CONTENT_TOO_LONG)
        (asserts! (and (>= duration MIN_POST_DURATION) (<= duration MAX_POST_DURATION)) ERR_INVALID_DURATION)

        (map-set posts
            { post-id: post-id }
            {
                author: tx-sender,
                title: title,
                content: content,
                category: category,
                created-at: current-block,
                expires-at: (+ current-block duration),
                active: true,
                priority: priority
            })

        (map-set user-posts
            { user: tx-sender, post-id: post-id }
            { timestamp: current-block })

        (increment-category-stats category)
        (var-set post-counter post-id)

        (print {
            event: "post-created",
            post-id: post-id,
            author: tx-sender,
            category: category,
            title: title
        })

        (ok post-id)))

(define-public (update-post (post-id uint)
                           (title (string-ascii 100))
                           (content (string-ascii 500))
                           (priority uint))
    (let ((post-data (unwrap! (map-get? posts { post-id: post-id }) ERR_POST_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get author post-data)) ERR_UNAUTHORIZED)
        (asserts! (get active post-data) ERR_POST_EXPIRED)
        (asserts! (not (is-post-expired post-id)) ERR_POST_EXPIRED)
        (asserts! (<= (len title) MAX_TITLE_LENGTH) ERR_CONTENT_TOO_LONG)
        (asserts! (<= (len content) MAX_CONTENT_LENGTH) ERR_CONTENT_TOO_LONG)

        (map-set posts
            { post-id: post-id }
            (merge post-data {
                title: title,
                content: content,
                priority: priority
            }))

        (print {
            event: "post-updated",
            post-id: post-id,
            author: tx-sender
        })

        (ok true)))

(define-public (deactivate-post (post-id uint))
    (let ((post-data (unwrap! (map-get? posts { post-id: post-id }) ERR_POST_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get author post-data)) ERR_UNAUTHORIZED)
        (asserts! (get active post-data) ERR_POST_EXPIRED)

        (map-set posts
            { post-id: post-id }
            (merge post-data { active: false }))

        (decrement-active-posts (get category post-data))

        (print {
            event: "post-deactivated",
            post-id: post-id,
            author: tx-sender
        })

        (ok true)))

(define-public (set-notification-preferences (notify-general bool)
                                            (notify-events bool)
                                            (notify-services bool)
                                            (notify-marketplace bool)
                                            (notify-lost-found bool)
                                            (email-notifications bool)
                                            (sms-notifications bool))
    (begin
        (map-set user-preferences
            { user: tx-sender }
            {
                notify-general: notify-general,
                notify-events: notify-events,
                notify-services: notify-services,
                notify-marketplace: notify-marketplace,
                notify-lost-found: notify-lost-found,
                email-notifications: email-notifications,
                sms-notifications: sms-notifications
            })

        (print {
            event: "preferences-updated",
            user: tx-sender
        })

        (ok true)))

(define-public (cleanup-expired-posts (post-ids (list 20 uint)))
    (begin
        (map cleanup-single-post post-ids)
        (ok true)))

(define-private (cleanup-single-post (post-id uint))
    (match (map-get? posts { post-id: post-id })
        post-data (if (and (get active post-data) (is-post-expired post-id))
                      (begin
                          (map-set posts
                              { post-id: post-id }
                              (merge post-data { active: false }))
                          (decrement-active-posts (get category post-data))
                          true)
                      true)
        true))

;; Admin Functions

(define-public (pause-contract)
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (var-set paused true)
        (print { event: "contract-paused" })
        (ok true)))

(define-public (unpause-contract)
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (var-set paused false)
        (print { event: "contract-unpaused" })
        (ok true)))

(define-public (emergency-deactivate-post (post-id uint))
    (let ((post-data (unwrap! (map-get? posts { post-id: post-id }) ERR_POST_NOT_FOUND)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)

        (map-set posts
            { post-id: post-id }
            (merge post-data { active: false }))

        (decrement-active-posts (get category post-data))

        (print {
            event: "emergency-deactivation",
            post-id: post-id,
            admin: tx-sender
        })

        (ok true)))
