;; title: stackoverflow-tab-archaeology
;; summary: Track StackOverflow tabs saved for later; statuses and postponements per owner.
;; No cross-contract calls. No traits.

;; -----------------------
;; Errors and constants
;; -----------------------
(define-constant ERR-NOT-OWNER (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-BAD-STATUS (err u102))

;; Status enum (uint): 0=open, 1=postponed, 2=resolved, 3=archived
(define-constant STATUS-OPEN u0)
(define-constant STATUS-POSTPONED u1)
(define-constant STATUS-RESOLVED u2)
(define-constant STATUS-ARCHIVED u3)

(define-data-var next-id uint u1)

;; -----------------------
;; Storage
;; -----------------------
(define-map tabs
  { id: uint }
  { owner: principal,
    url: (string-utf8 256),
    note: (string-utf8 128),
    tags: (string-utf8 128),
    status: uint,
    created-at: uint,
    updated-at: uint })

(define-map postponements
  { id: uint }
  { count: uint,
    last-reason: (string-utf8 128),
    deadline: uint })

(define-map counters
  { owner: principal }
  { open: uint, postponed: uint, resolved: uint, archived: uint })

;; -----------------------
;; Helpers
;; -----------------------
(define-private (valid-status (s uint))
  (or (is-eq s STATUS-OPEN)
      (or (is-eq s STATUS-POSTPONED)
          (or (is-eq s STATUS-RESOLVED)
              (is-eq s STATUS-ARCHIVED)))))

(define-private (inc (x uint)) (+ x u1))
(define-private (dec (x uint)) (if (> x u0) (- x u1) u0))

(define-private (ensure-counters (who principal))
  (let ((row (map-get? counters { owner: who })))
    (if (is-some row)
        (ok (unwrap-panic row))
        (begin
          (map-set counters { owner: who } { open: u0, postponed: u0, resolved: u0, archived: u0 })
          (ok { open: u0, postponed: u0, resolved: u0, archived: u0 })))))

(define-private (bump (who principal) (from uint) (to uint))
  (let (
        (existing (unwrap! (ensure-counters who) (err u500)))
        (o (get open existing))
        (p (get postponed existing))
        (r (get resolved existing))
        (a (get archived existing))
        (o2 (if (is-eq from STATUS-OPEN) (dec o) o))
        (p2 (if (is-eq from STATUS-POSTPONED) (dec p) p))
        (r2 (if (is-eq from STATUS-RESOLVED) (dec r) r))
        (a2 (if (is-eq from STATUS-ARCHIVED) (dec a) a))
        (o3 (if (is-eq to STATUS-OPEN) (inc o2) o2))
        (p3 (if (is-eq to STATUS-POSTPONED) (inc p2) p2))
        (r3 (if (is-eq to STATUS-RESOLVED) (inc r2) r2))
        (a3 (if (is-eq to STATUS-ARCHIVED) (inc a2) a2))
      )
    (begin
      (map-set counters { owner: who } { open: o3, postponed: p3, resolved: r3, archived: a3 })
      (ok true))))

;; -----------------------
;; Public entrypoints
;; -----------------------
(define-public (add-tab (url (string-utf8 256))
                        (note (string-utf8 128))
                        (tags (string-utf8 128))
                        (now uint))
  (let ((id (var-get next-id)))
    (begin
      (var-set next-id (+ id u1))
      (map-set tabs { id: id }
        { owner: tx-sender, url: url, note: note, tags: tags,
          status: STATUS-OPEN, created-at: now, updated-at: now })
      (unwrap! (ensure-counters tx-sender) (err u500))
      (let ((row (unwrap-panic (map-get? counters { owner: tx-sender }))))
        (map-set counters { owner: tx-sender }
          { open: (inc (get open row)), postponed: (get postponed row),
            resolved: (get resolved row), archived: (get archived row) }))
      (ok id))))

(define-public (update-status (id uint) (new-status uint) (now uint))
  (if (not (valid-status new-status)) ERR-BAD-STATUS
    (match (map-get? tabs { id: id })
      row (if (is-eq (get owner row) tx-sender)
              (let ((old (get status row)))
                (begin
                  (map-set tabs { id: id } (merge row { status: new-status, updated-at: now }))
                  (unwrap! (bump tx-sender old new-status) (err u500))
                  (ok true)))
              ERR-NOT-OWNER)
      ERR-NOT-FOUND)))

(define-public (postpone (id uint) (reason (string-utf8 128)) (deadline uint) (now uint))
  (match (map-get? tabs { id: id })
    row (if (is-eq (get owner row) tx-sender)
            (begin
              (match (map-get? postponements { id: id })
                prev (map-set postponements { id: id }
                        { count: (inc (get count prev)), last-reason: reason, deadline: deadline })
                (map-set postponements { id: id }
                        { count: u1, last-reason: reason, deadline: deadline }))
              (let ((old (get status row)))
                (map-set tabs { id: id } (merge row { status: STATUS-POSTPONED, updated-at: now }))
                (unwrap! (bump tx-sender old STATUS-POSTPONED) (err u500))
                (ok true)))
            ERR-NOT-OWNER)
    ERR-NOT-FOUND))

(define-public (amend (id uint) (new-note (string-utf8 128)) (new-tags (string-utf8 128)) (now uint))
  (match (map-get? tabs { id: id })
    row (if (is-eq (get owner row) tx-sender)
            (begin
              (map-set tabs { id: id } (merge row { note: new-note, tags: new-tags, updated-at: now }))
              (ok true))
            ERR-NOT-OWNER)
    ERR-NOT-FOUND))

;; -----------------------
;; Read-only
;; -----------------------
(define-read-only (get-tab (id uint))
  (match (map-get? tabs { id: id })
    row (ok row)
    (err u404)))

(define-read-only (get-postponement (id uint))
  (map-get? postponements { id: id }))

(define-read-only (counters-of (who principal))
  (default-to { open: u0, postponed: u0, resolved: u0, archived: u0 }
    (map-get? counters { owner: who })))

(define-read-only (mine (id uint))
  (match (map-get? tabs { id: id })
    row (ok (is-eq (get owner row) tx-sender))
    (ok false)))

