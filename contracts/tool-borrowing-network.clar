;; Basic Tool Borrowing Network
;; A neighborhood tool sharing system with availability calendars,
;; condition tracking, and return reminders

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-TOOL-NOT-FOUND (err u101))
(define-constant ERR-TOOL-NOT-AVAILABLE (err u102))
(define-constant ERR-TOOL-ALREADY-EXISTS (err u103))
(define-constant ERR-INVALID-BORROWER (err u104))
(define-constant ERR-TOOL-NOT-BORROWED (err u105))
(define-constant ERR-INVALID-CONDITION (err u106))
(define-constant ERR-INVALID-DURATION (err u107))
(define-constant ERR-OVERDUE-TOOL (err u108))

;; Tool conditions
(define-constant CONDITION-EXCELLENT u5)
(define-constant CONDITION-GOOD u4)
(define-constant CONDITION-FAIR u3)
(define-constant CONDITION-POOR u2)
(define-constant CONDITION-BROKEN u1)

;; Maximum borrowing duration (in blocks - approximately 30 days)
(define-constant MAX-BORROW-DURATION u4320)

;; Tool information structure
(define-map tools
  { tool-id: uint }
  {
    owner: principal,
    name: (string-ascii 50),
    description: (string-ascii 200),
    category: (string-ascii 30),
    condition: uint,
    is-available: bool,
    created-at: uint
  }
)

;; Active borrowing records
(define-map borrowing-records
  { tool-id: uint }
  {
    borrower: principal,
    borrowed-at: uint,
    due-at: uint,
    condition-at-borrow: uint
  }
)

;; Borrowing history for reputation tracking
(define-map user-stats
  { user: principal }
  {
    tools-owned: uint,
    tools-borrowed: uint,
    tools-returned-on-time: uint,
    tools-returned-late: uint,
    reputation-score: uint
  }
)

;; Tool counter for unique IDs
(define-data-var next-tool-id uint u1)

;; Contract owner
(define-data-var contract-owner principal tx-sender)

;; Read-only functions

(define-read-only (get-tool (tool-id uint))
  (map-get? tools { tool-id: tool-id })
)

(define-read-only (get-borrowing-record (tool-id uint))
  (map-get? borrowing-records { tool-id: tool-id })
)

(define-read-only (get-user-stats (user principal))
  (default-to
    { tools-owned: u0, tools-borrowed: u0, tools-returned-on-time: u0,
      tools-returned-late: u0, reputation-score: u100 }
    (map-get? user-stats { user: user })
  )
)

(define-read-only (is-tool-available (tool-id uint))
  (match (get-tool tool-id)
    tool (get is-available tool)
    false
  )
)

(define-read-only (is-tool-overdue (tool-id uint))
  (match (get-borrowing-record tool-id)
    record (> stacks-block-height (get due-at record))
    false
  )
)

(define-read-only (get-next-tool-id)
  (var-get next-tool-id)
)

(define-read-only (calculate-reputation-score (on-time uint) (late uint))
  (if (is-eq (+ on-time late) u0)
    u100
    (/ (* on-time u100) (+ on-time late))
  )
)

;; Private functions

(define-private (update-user-stats-add-tool (owner principal))
  (let ((current-stats (get-user-stats owner)))
    (map-set user-stats
      { user: owner }
      (merge current-stats { tools-owned: (+ (get tools-owned current-stats) u1) })
    )
  )
)

(define-private (update-user-stats-borrow (borrower principal))
  (let ((current-stats (get-user-stats borrower)))
    (map-set user-stats
      { user: borrower }
      (merge current-stats { tools-borrowed: (+ (get tools-borrowed current-stats) u1) })
    )
  )
)

(define-private (update-user-stats-return (borrower principal) (is-on-time bool))
  (let ((current-stats (get-user-stats borrower)))
    (let ((new-on-time (if is-on-time (+ (get tools-returned-on-time current-stats) u1) (get tools-returned-on-time current-stats)))
          (new-late (if is-on-time (get tools-returned-late current-stats) (+ (get tools-returned-late current-stats) u1))))
      (map-set user-stats
        { user: borrower }
        (merge current-stats
          {
            tools-returned-on-time: new-on-time,
            tools-returned-late: new-late,
            reputation-score: (calculate-reputation-score new-on-time new-late)
          }
        )
      )
    )
  )
)

;; Public functions

(define-public (list-tool (name (string-ascii 50)) (description (string-ascii 200))
                         (category (string-ascii 30)) (condition uint))
  (let ((tool-id (var-get next-tool-id)))
    (asserts! (and (>= condition CONDITION-BROKEN) (<= condition CONDITION-EXCELLENT)) ERR-INVALID-CONDITION)
    (asserts! (is-none (get-tool tool-id)) ERR-TOOL-ALREADY-EXISTS)

    (map-set tools
      { tool-id: tool-id }
      {
        owner: tx-sender,
        name: name,
        description: description,
        category: category,
        condition: condition,
        is-available: true,
        created-at: stacks-block-height
      }
    )

    (update-user-stats-add-tool tx-sender)
    (var-set next-tool-id (+ tool-id u1))
    (ok tool-id)
  )
)

(define-public (borrow-tool (tool-id uint) (duration uint))
  (let ((tool-info (unwrap! (get-tool tool-id) ERR-TOOL-NOT-FOUND)))
    (asserts! (get is-available tool-info) ERR-TOOL-NOT-AVAILABLE)
    (asserts! (not (is-eq tx-sender (get owner tool-info))) ERR-INVALID-BORROWER)
    (asserts! (and (> duration u0) (<= duration MAX-BORROW-DURATION)) ERR-INVALID-DURATION)

    (let ((due-block (+ stacks-block-height duration)))
      ;; Update tool availability
      (map-set tools
        { tool-id: tool-id }
        (merge tool-info { is-available: false })
      )

      ;; Create borrowing record
      (map-set borrowing-records
        { tool-id: tool-id }
        {
          borrower: tx-sender,
          borrowed-at: stacks-block-height,
          due-at: due-block,
          condition-at-borrow: (get condition tool-info)
        }
      )

      (update-user-stats-borrow tx-sender)
      (ok due-block)
    )
  )
)

(define-public (return-tool (tool-id uint) (return-condition uint))
  (let ((tool-info (unwrap! (get-tool tool-id) ERR-TOOL-NOT-FOUND))
        (borrow-record (unwrap! (get-borrowing-record tool-id) ERR-TOOL-NOT-BORROWED)))

    (asserts! (is-eq tx-sender (get borrower borrow-record)) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= return-condition CONDITION-BROKEN) (<= return-condition CONDITION-EXCELLENT)) ERR-INVALID-CONDITION)

    (let ((is-on-time (<= stacks-block-height (get due-at borrow-record))))
      ;; Update tool status
      (map-set tools
        { tool-id: tool-id }
        (merge tool-info { is-available: true, condition: return-condition })
      )

      ;; Remove borrowing record
      (map-delete borrowing-records { tool-id: tool-id })

      ;; Update borrower stats
      (update-user-stats-return tx-sender is-on-time)

      (ok is-on-time)
    )
  )
)

(define-public (update-tool-condition (tool-id uint) (new-condition uint))
  (let ((tool-info (unwrap! (get-tool tool-id) ERR-TOOL-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get owner tool-info)) ERR-NOT-AUTHORIZED)
    (asserts! (get is-available tool-info) ERR-TOOL-NOT-AVAILABLE)
    (asserts! (and (>= new-condition CONDITION-BROKEN) (<= new-condition CONDITION-EXCELLENT)) ERR-INVALID-CONDITION)

    (map-set tools
      { tool-id: tool-id }
      (merge tool-info { condition: new-condition })
    )
    (ok true)
  )
)

(define-public (remove-tool (tool-id uint))
  (let ((tool-info (unwrap! (get-tool tool-id) ERR-TOOL-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get owner tool-info)) ERR-NOT-AUTHORIZED)
    (asserts! (get is-available tool-info) ERR-TOOL-NOT-AVAILABLE)

    (map-delete tools { tool-id: tool-id })
    (ok true)
  )
)

;; Emergency functions (contract owner only)

(define-public (force-return-overdue-tool (tool-id uint))
  (let ((tool-info (unwrap! (get-tool tool-id) ERR-TOOL-NOT-FOUND))
        (borrow-record (unwrap! (get-borrowing-record tool-id) ERR-TOOL-NOT-BORROWED)))

    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (is-tool-overdue tool-id) ERR-TOOL-NOT-BORROWED)

    ;; Force return with current condition
    (map-set tools
      { tool-id: tool-id }
      (merge tool-info { is-available: true })
    )

    ;; Remove borrowing record
    (map-delete borrowing-records { tool-id: tool-id })

    ;; Update borrower stats as late return
    (update-user-stats-return (get borrower borrow-record) false)

    (ok true)
  )
)

(define-public (set-contract-owner (new-owner principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (var-set contract-owner new-owner)
    (ok true)
  )
)
