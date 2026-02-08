;; title: blog-post-draft-limbo-tracker
;; summary: Track personal blog drafts and surface items stuck in limbo.
;; No cross-contract calls. No traits.

;; -----------------------
;; Errors and constants
;; -----------------------
(define-constant ERR-NOT-OWNER (err u200))
(define-constant ERR-NOT-FOUND (err u201))
(define-constant ERR-BAD-STATUS (err u202))

;; Status enum (uint): 0=draft, 1=in-review, 2=published, 3=abandoned
(define-constant S-DRAFT u0)
(define-constant S-REVIEW u1)
(define-constant S-PUB u2)
(define-constant S-ABAND u3)

(define-data-var next-id uint u1)

;; -----------------------
;; Storage
;; -----------------------
(define-map drafts
  { id: uint }
  { owner: principal,
    title: (string-utf8 80),
    outline-hash: (string-utf8 64),
    status: uint,
    created-at: uint,
    last-touched: uint })

(define-map counts
  { owner: principal }
  { draft: uint, review: uint, pub: uint, aband: uint })

;; -----------------------
;; Helpers
;; -----------------------
(define-private (valid (s uint))
  (or (is-eq s S-DRAFT)
      (or (is-eq s S-REVIEW)
          (or (is-eq s S-PUB)
              (is-eq s S-ABAND)))))

(define-private (inc (x uint)) (+ x u1))
(define-private (dec (x uint)) (if (> x u0) (- x u1) u0))

(define-private (ensure (who principal))
  (let ((row (map-get? counts { owner: who })))
    (if (is-some row)
        (ok (unwrap-panic row))
        (begin
          (map-set counts { owner: who } { draft: u0, review: u0, pub: u0, aband: u0 })
          (ok { draft: u0, review: u0, pub: u0, aband: u0 })))))

(define-private (shift (who principal) (from uint) (to uint))
  (let (
        (row (unwrap! (ensure who) (err u500)))
        (d (get draft row))
        (r (get review row))
        (p (get pub row))
        (a (get aband row))
        (d2 (if (is-eq from S-DRAFT) (dec d) d))
        (r2 (if (is-eq from S-REVIEW) (dec r) r))
        (p2 (if (is-eq from S-PUB) (dec p) p))
        (a2 (if (is-eq from S-ABAND) (dec a) a))
        (d3 (if (is-eq to S-DRAFT) (inc d2) d2))
        (r3 (if (is-eq to S-REVIEW) (inc r2) r2))
        (p3 (if (is-eq to S-PUB) (inc p2) p2))
        (a3 (if (is-eq to S-ABAND) (inc a2) a2))
      )
    (begin
      (map-set counts { owner: who } { draft: d3, review: r3, pub: p3, aband: a3 })
      (ok true))))

;; -----------------------
;; Public entrypoints
;; -----------------------
(define-public (create (title (string-utf8 80)) (outline-hash (string-utf8 64)) (now uint))
  (let ((id (var-get next-id)))
    (begin
      (var-set next-id (+ id u1))
      (map-set drafts { id: id }
        { owner: tx-sender, title: title, outline-hash: outline-hash, status: S-DRAFT,
          created-at: now, last-touched: now })
      (let ((row (unwrap! (ensure tx-sender) (err u500))))
        (map-set counts { owner: tx-sender }
          { draft: (inc (get draft row)), review: (get review row), pub: (get pub row), aband: (get aband row) }))
      (ok id))))

(define-public (touch (id uint) (now uint))
  (match (map-get? drafts { id: id })
    row (if (is-eq (get owner row) tx-sender)
            (begin
              (map-set drafts { id: id } (merge row { last-touched: now }))
              (ok true))
            ERR-NOT-OWNER)
    ERR-NOT-FOUND))

(define-public (set-status (id uint) (new uint) (now uint))
  (if (not (valid new)) ERR-BAD-STATUS
    (match (map-get? drafts { id: id })
      row (if (is-eq (get owner row) tx-sender)
              (let ((old (get status row)))
                (begin
                  (map-set drafts { id: id } (merge row { status: new, last-touched: now }))
                  (unwrap! (shift tx-sender old new) (err u500))
                  (ok true)))
              ERR-NOT-OWNER)
      ERR-NOT-FOUND)))

(define-public (rename (id uint) (title (string-utf8 80)) (now uint))
  (match (map-get? drafts { id: id })
    row (if (is-eq (get owner row) tx-sender)
            (begin
              (map-set drafts { id: id } (merge row { title: title, last-touched: now }))
              (ok true))
            ERR-NOT-OWNER)
    ERR-NOT-FOUND))

;; -----------------------
;; Read-only
;; -----------------------
(define-read-only (get-draft (id uint))
  (match (map-get? drafts { id: id })
    row (ok row)
    (err u404)))

(define-read-only (get-counts (who principal))
  (default-to { draft: u0, review: u0, pub: u0, aband: u0 }
    (map-get? counts { owner: who })))

;; Limbo score: (now - last-touched) + min(len(title), 40)
(define-read-only (limbo-score (id uint) (now uint))
  (match (map-get? drafts { id: id })
    row (let ((age (- now (get last-touched row)))
              (tlen (len (get title row)))
              (bonus (if (> tlen u40) u40 tlen)))
          (ok (+ age bonus)))
    (err u404)))

