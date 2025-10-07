;; title: muse-scheduling-appointment-system
;; version: 1.0.0
;; summary: Books creative epiphanies during designated innovation windows for maximum productivity alignment
;; description: A comprehensive system for scheduling creative sessions, managing muse availability,
;;              and optimizing inspiration timing for peak creative output

;; Error constants
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u404))
(define-constant err-invalid-input (err u400))
(define-constant err-already-exists (err u409))
(define-constant err-unauthorized (err u401))
(define-constant err-insufficient-balance (err u402))
(define-constant err-time-conflict (err u409))
(define-constant err-invalid-time (err u410))

;; Contract constants
(define-constant contract-owner tx-sender)
(define-constant min-session-duration u1800) ;; 30 minutes in seconds
(define-constant max-session-duration u14400) ;; 4 hours in seconds
(define-constant session-booking-fee u250)
(define-constant priority-booking-fee u500)
(define-constant cancellation-fee u100)
(define-constant productivity-bonus-threshold u80)

;; Time slot constants
(define-constant morning-peak-start u8)   ;; 8 AM
(define-constant morning-peak-end u10)    ;; 10 AM
(define-constant afternoon-peak-start u14) ;; 2 PM
(define-constant afternoon-peak-end u16)  ;; 4 PM
(define-constant evening-peak-start u19)  ;; 7 PM
(define-constant evening-peak-end u21)    ;; 9 PM

;; Data variables
(define-data-var total-sessions-booked uint u0)
(define-data-var total-sessions-completed uint u0)
(define-data-var total-cancellations uint u0)
(define-data-var system-revenue uint u0)
(define-data-var next-session-id uint u1)

;; Muse availability tracking
(define-data-var total-muses uint u7) ;; Seven muses available
(define-data-var peak-time-multiplier uint u150) ;; 50% higher productivity during peak times

;; Data maps
(define-map creative-sessions
    { session-id: uint }
    {
        creator: principal,
        session-start: uint,
        session-duration: uint,
        session-type: (string-ascii 32),
        muse-assigned: uint,
        productivity-score: uint,
        inspiration-level: uint,
        booking-timestamp: uint,
        session-status: (string-ascii 20),
        fee-paid: uint,
        completion-notes: (string-ascii 256)
    }
)

(define-map creator-profiles
    { creator: principal }
    {
        total-sessions: uint,
        completed-sessions: uint,
        cancelled-sessions: uint,
        average-productivity: uint,
        preferred-time-slots: (list 3 uint),
        creativity-score: uint,
        total-inspiration-minutes: uint,
        subscription-level: (string-ascii 20)
    }
)

(define-map muse-assignments
    { muse-id: uint, time-slot: uint }
    {
        assigned-session: uint,
        muse-type: (string-ascii 32),
        inspiration-specialty: (string-ascii 64),
        availability-status: (string-ascii 20),
        current-productivity-boost: uint
    }
)

(define-map innovation-windows
    { window-id: uint }
    {
        window-start: uint,
        window-end: uint,
        window-type: (string-ascii 32),
        productivity-multiplier: uint,
        sessions-scheduled: uint,
        max-capacity: uint
    }
)

(define-map session-analytics
    { session-id: uint }
    {
        pre-session-mood: uint,
        post-session-mood: uint,
        ideas-generated: uint,
        breakthrough-moments: uint,
        interruptions: uint,
        environmental-factors: (string-ascii 128)
    }
)

;; Public functions

;; Book a creative session
(define-public (book-creative-session (session-start uint) (duration uint) (session-type (string-ascii 32)))
    (let
        (
            (session-id (var-get next-session-id))
            (booking-fee (calculate-booking-fee session-start duration))
            (assigned-muse (assign-optimal-muse session-start session-type))
        )
        (asserts! (>= duration min-session-duration) err-invalid-input)
        (asserts! (<= duration max-session-duration) err-invalid-input)
        (asserts! (> session-start stacks-block-height) err-invalid-time)
        (asserts! (>= (stx-get-balance tx-sender) booking-fee) err-insufficient-balance)
        (asserts! (check-time-availability session-start duration) err-time-conflict)
        
        ;; Transfer booking fee
        (try! (stx-transfer? booking-fee tx-sender contract-owner))
        
        ;; Create session record
        (map-set creative-sessions
            { session-id: session-id }
            {
                creator: tx-sender,
                session-start: session-start,
                session-duration: duration,
                session-type: session-type,
                muse-assigned: assigned-muse,
                productivity-score: u0,
                inspiration-level: (calculate-initial-inspiration session-start session-type),
                booking-timestamp: stacks-block-height,
                session-status: "scheduled",
                fee-paid: booking-fee,
                completion-notes: ""
            }
        )
        
        ;; Update muse assignment
        (update-muse-assignment assigned-muse session-start session-id)
        
        ;; Update creator profile
        (update-creator-booking-stats tx-sender booking-fee)
        
        ;; Update system stats
        (var-set total-sessions-booked (+ (var-get total-sessions-booked) u1))
        (var-set next-session-id (+ session-id u1))
        (var-set system-revenue (+ (var-get system-revenue) booking-fee))
        
        (ok {
            session-id: session-id,
            muse-assigned: assigned-muse,
            estimated-productivity: (calculate-productivity-estimate session-start session-type)
        })
    )
)

;; Complete a creative session
(define-public (complete-session (session-id uint) (productivity-score uint) (ideas-generated uint) (notes (string-ascii 256)))
    (let
        (
            (session-data (unwrap! (map-get? creative-sessions { session-id: session-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get creator session-data)) err-unauthorized)
        (asserts! (is-eq (get session-status session-data) "scheduled") err-invalid-input)
        (asserts! (<= productivity-score u100) err-invalid-input)
        
        ;; Update session data
        (map-set creative-sessions
            { session-id: session-id }
            (merge session-data {
                productivity-score: productivity-score,
                session-status: "completed",
                completion-notes: notes
            })
        )
        
        ;; Create analytics record
        (create-session-analytics session-id productivity-score ideas-generated)
        
        ;; Update creator stats
        (update-creator-completion-stats tx-sender productivity-score)
        
        ;; Release muse assignment
        (release-muse-assignment (get muse-assigned session-data) (get session-start session-data))
        
        ;; Update system stats
        (var-set total-sessions-completed (+ (var-get total-sessions-completed) u1))
        
        ;; Calculate and award productivity bonus if applicable
        (let
            (
                (bonus-earned (if (>= productivity-score productivity-bonus-threshold)
                    (/ (get fee-paid session-data) u10)
                    u0
                ))
            )
            (if (> bonus-earned u0)
                (begin
                    (try! (stx-transfer? bonus-earned contract-owner tx-sender))
                    (ok { session-id: session-id, bonus-earned: bonus-earned })
                )
                (ok { session-id: session-id, bonus-earned: u0 })
            )
        )
    )
)

;; Cancel a creative session
(define-public (cancel-session (session-id uint) (reason (string-ascii 128)))
    (let
        (
            (session-data (unwrap! (map-get? creative-sessions { session-id: session-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get creator session-data)) err-unauthorized)
        (asserts! (is-eq (get session-status session-data) "scheduled") err-invalid-input)
        (asserts! (>= (stx-get-balance tx-sender) cancellation-fee) err-insufficient-balance)
        
        ;; Charge cancellation fee
        (try! (stx-transfer? cancellation-fee tx-sender contract-owner))
        
        ;; Update session status
        (map-set creative-sessions
            { session-id: session-id }
            (merge session-data {
                session-status: "cancelled",
                completion-notes: reason
            })
        )
        
        ;; Release muse assignment
        (release-muse-assignment (get muse-assigned session-data) (get session-start session-data))
        
        ;; Update stats
        (var-set total-cancellations (+ (var-get total-cancellations) u1))
        (var-set system-revenue (+ (var-get system-revenue) cancellation-fee))
        
        (ok session-id)
    )
)

;; Create innovation window
(define-public (create-innovation-window (window-start uint) (window-end uint) (window-type (string-ascii 32)) (multiplier uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (< window-start window-end) err-invalid-time)
        (asserts! (>= multiplier u100) err-invalid-input)
        
        (let
            (
                (window-id (var-get next-session-id))
            )
            (map-set innovation-windows
                { window-id: window-id }
                {
                    window-start: window-start,
                    window-end: window-end,
                    window-type: window-type,
                    productivity-multiplier: multiplier,
                    sessions-scheduled: u0,
                    max-capacity: u50
                }
            )
            
            (ok window-id)
        )
    )
)

;; Read-only functions

;; Get session details
(define-read-only (get-session-details (session-id uint))
    (map-get? creative-sessions { session-id: session-id })
)

;; Get creator profile
(define-read-only (get-creator-profile (creator principal))
    (map-get? creator-profiles { creator: creator })
)

;; Check time availability
(define-read-only (check-availability (session-start uint) (duration uint))
    (check-time-availability session-start duration)
)

;; Get muse assignment
(define-read-only (get-muse-assignment (muse-id uint) (time-slot uint))
    (map-get? muse-assignments { muse-id: muse-id, time-slot: time-slot })
)

;; Get optimal booking times
(define-read-only (get-optimal-times (session-type (string-ascii 32)))
    (calculate-optimal-booking-times session-type)
)

;; Get system statistics
(define-read-only (get-system-stats)
    {
        total-sessions-booked: (var-get total-sessions-booked),
        total-sessions-completed: (var-get total-sessions-completed),
        total-cancellations: (var-get total-cancellations),
        system-revenue: (var-get system-revenue),
        total-muses: (var-get total-muses),
        completion-rate: (if (> (var-get total-sessions-booked) u0)
            (/ (* (var-get total-sessions-completed) u100) (var-get total-sessions-booked))
            u0
        )
    }
)

;; Calculate productivity estimate
(define-read-only (calculate-productivity-estimate (session-start uint) (session-type (string-ascii 32)))
    (let
        (
            (base-productivity u60)
            (time-bonus (if (is-peak-time session-start) u20 u0))
            (type-bonus (if (is-eq session-type "deep-focus") u15 u10))
            (total-productivity (+ base-productivity time-bonus type-bonus))
        )
        (if (<= total-productivity u100) total-productivity u100)
    )
)

;; Private functions

;; Calculate booking fee based on time and duration
(define-private (calculate-booking-fee (session-start uint) (duration uint))
    (let
        (
            (base-fee session-booking-fee)
            (peak-time-fee (if (is-peak-time session-start) priority-booking-fee u0))
            (duration-multiplier (+ u100 (/ duration u1800))) ;; Additional fee per 30 min
        )
        (/ (* (+ base-fee peak-time-fee) duration-multiplier) u100)
    )
)

;; Check if time slot is available
(define-private (check-time-availability (session-start uint) (duration uint))
    ;; Simplified availability check - in real implementation would check all existing sessions
    (and 
        (> session-start stacks-block-height)
        (< duration max-session-duration)
        (>= duration min-session-duration)
    )
)

;; Assign optimal muse for session
(define-private (assign-optimal-muse (session-start uint) (session-type (string-ascii 32)))
    (let
        (
            (time-hour (mod (/ session-start u3600) u24))
            (muse-preference (if (is-eq session-type "creative-writing") u1
                            (if (is-eq session-type "visual-art") u2
                            (if (is-eq session-type "music-composition") u3
                            (if (is-eq session-type "problem-solving") u4 u1)))))
        )
        ;; Return optimal muse based on time and type
        (mod (+ muse-preference time-hour) (var-get total-muses))
    )
)

;; Calculate initial inspiration level
(define-private (calculate-initial-inspiration (session-start uint) (session-type (string-ascii 32)))
    (let
        (
            (base-inspiration u50)
            (time-boost (if (is-peak-time session-start) u25 u10))
            (type-boost (if (is-eq session-type "brainstorming") u15 u5))
            (total-inspiration (+ base-inspiration time-boost type-boost))
        )
        (if (<= total-inspiration u100) total-inspiration u100)
    )
)

;; Check if time is during peak creativity hours
(define-private (is-peak-time (timestamp uint))
    (let
        (
            (hour (mod (/ timestamp u3600) u24))
        )
        (or 
            (and (>= hour morning-peak-start) (<= hour morning-peak-end))
            (or
                (and (>= hour afternoon-peak-start) (<= hour afternoon-peak-end))
                (and (>= hour evening-peak-start) (<= hour evening-peak-end))
            )
        )
    )
)

;; Update muse assignment
(define-private (update-muse-assignment (muse-id uint) (time-slot uint) (session-id uint))
    (map-set muse-assignments
        { muse-id: muse-id, time-slot: time-slot }
        {
            assigned-session: session-id,
            muse-type: "inspiration-guide",
            inspiration-specialty: "creative-enhancement",
            availability-status: "assigned",
            current-productivity-boost: u20
        }
    )
)

;; Release muse assignment
(define-private (release-muse-assignment (muse-id uint) (time-slot uint))
    (map-delete muse-assignments { muse-id: muse-id, time-slot: time-slot })
)

;; Update creator booking statistics
(define-private (update-creator-booking-stats (creator principal) (fee-paid uint))
    (let
        (
            (current-profile (default-to
                { total-sessions: u0, completed-sessions: u0, cancelled-sessions: u0, average-productivity: u50, 
                  preferred-time-slots: (list u8 u14 u19), creativity-score: u50, total-inspiration-minutes: u0, subscription-level: "basic" }
                (map-get? creator-profiles { creator: creator })
            ))
        )
        (map-set creator-profiles
            { creator: creator }
            (merge current-profile {
                total-sessions: (+ (get total-sessions current-profile) u1)
            })
        )
    )
)

;; Update creator completion statistics
(define-private (update-creator-completion-stats (creator principal) (productivity-score uint))
    (let
        (
            (current-profile (unwrap-panic (map-get? creator-profiles { creator: creator })))
            (new-average (calculate-new-average (get average-productivity current-profile) 
                                              (get completed-sessions current-profile)
                                              productivity-score))
        )
        (map-set creator-profiles
            { creator: creator }
            (merge current-profile {
                completed-sessions: (+ (get completed-sessions current-profile) u1),
                average-productivity: new-average,
                creativity-score: (let ((new-score (+ (get creativity-score current-profile) u5)))
                                    (if (<= new-score u100) new-score u100))
            })
        )
    )
)

;; Calculate new productivity average
(define-private (calculate-new-average (current-average uint) (session-count uint) (new-score uint))
    (if (is-eq session-count u0)
        new-score
        (/ (+ (* current-average session-count) new-score) (+ session-count u1))
    )
)

;; Create session analytics
(define-private (create-session-analytics (session-id uint) (productivity-score uint) (ideas-generated uint))
    (map-set session-analytics
        { session-id: session-id }
        {
            pre-session-mood: u70,
            post-session-mood: (+ u70 (/ productivity-score u5)),
            ideas-generated: ideas-generated,
            breakthrough-moments: (if (> productivity-score u85) u3 u1),
            interruptions: (if (< productivity-score u40) u5 u1),
            environmental-factors: "optimal-conditions"
        }
    )
)

;; Calculate optimal booking times
(define-private (calculate-optimal-booking-times (session-type (string-ascii 32)))
    (if (is-eq session-type "deep-focus")
        (list morning-peak-start afternoon-peak-start)
        (if (is-eq session-type "brainstorming")
            (list afternoon-peak-start evening-peak-start)
            (list morning-peak-start afternoon-peak-start evening-peak-start)
        )
    )
)
