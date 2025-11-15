(define-constant ERR-UNAUTHORIZED (err u1))
(define-constant ERR-INVALID-EPISODE (err u2))
(define-constant ERR-EPISODE-NOT-FOUND (err u3))
(define-constant ERR-INSUFFICIENT-FUNDS (err u4))
(define-constant ERR-INVALID-STATUS (err u5))

(define-data-var contract-owner principal tx-sender)
(define-data-var episode-counter { count: uint } { count: u0 })
(define-data-var transcription-counter { count: uint } { count: u0 })

(define-map episodes
  { episode-id: uint }
  {
    creator: principal,
    podcast-title: (string-ascii 128),
    episode-number: uint,
    upload-date: uint,
    duration-seconds: uint,
    language: (string-ascii 32),
    active: bool,
    fee: uint
  }
)

(define-map transcriptions
  { transcription-id: uint }
  {
    episode-id: uint,
    transcriber: principal,
    text-content: (string-ascii 2048),
    seo-keywords: (string-ascii 256),
    accuracy-score: uint,
    completion-date: uint,
    status: (string-ascii 32),
    accessible: bool
  }
)

(define-map episode-transcription-count
  { episode-id: uint }
  { count: uint }
)

(define-public (upload-episode (podcast-title (string-ascii 128)) (episode-num uint) (duration uint) (language (string-ascii 32)) (fee uint))
  (let ((ep-id (+ (get count (var-get episode-counter)) u1)))
    (var-set episode-counter { count: ep-id })
    (map-set episodes
      { episode-id: ep-id }
      {
        creator: tx-sender,
        podcast-title: podcast-title,
        episode-number: episode-num,
        upload-date: burn-block-height,
        duration-seconds: duration,
        language: language,
        active: true,
        fee: fee
      }
    )
    (map-set episode-transcription-count { episode-id: ep-id } { count: u0 })
    (ok ep-id)
  )
)

(define-public (submit-transcription (episode-id uint) (text-content (string-ascii 2048)) (seo-keywords (string-ascii 256)) (accuracy uint) (accessible bool))
  (let ((episode (unwrap! (map-get? episodes { episode-id: episode-id }) ERR-EPISODE-NOT-FOUND))
        (trans-count (default-to { count: u0 } (map-get? episode-transcription-count { episode-id: episode-id }))))
    (if (and (get active episode) (<= accuracy u100) (> accuracy u0))
      (let ((transcription-id (+ (get count (var-get transcription-counter)) u1)))
        (var-set transcription-counter { count: transcription-id })
        (map-set transcriptions
          { transcription-id: transcription-id }
          {
            episode-id: episode-id,
            transcriber: tx-sender,
            text-content: text-content,
            seo-keywords: seo-keywords,
            accuracy-score: accuracy,
            completion-date: burn-block-height,
            status: "pending-review",
            accessible: accessible
          }
        )
        (map-set episode-transcription-count
          { episode-id: episode-id }
          { count: (+ (get count trans-count) u1) }
        )
        (ok transcription-id)
      )
      ERR-INVALID-EPISODE
    )
  )
)

(define-public (approve-transcription (transcription-id uint))
  (let ((transcription (unwrap! (map-get? transcriptions { transcription-id: transcription-id }) ERR-INVALID-EPISODE)))
    (if (is-eq (get status transcription) "pending-review")
      (begin
        (map-set transcriptions
          { transcription-id: transcription-id }
          (merge transcription { status: "approved" })
        )
        (ok true)
      )
      ERR-INVALID-STATUS
    )
  )
)

(define-public (reject-transcription (transcription-id uint) (reason (string-ascii 256)))
  (let ((transcription (unwrap! (map-get? transcriptions { transcription-id: transcription-id }) ERR-INVALID-EPISODE)))
    (if (is-eq (get status transcription) "pending-review")
      (begin
        (map-set transcriptions
          { transcription-id: transcription-id }
          (merge transcription { status: "rejected" })
        )
        (ok true)
      )
      ERR-INVALID-STATUS
    )
  )
)

(define-public (archive-episode (episode-id uint))
  (let ((episode (unwrap! (map-get? episodes { episode-id: episode-id }) ERR-EPISODE-NOT-FOUND)))
    (if (is-eq (get creator episode) tx-sender)
      (begin
        (map-set episodes
          { episode-id: episode-id }
          (merge episode { active: false })
        )
        (ok true)
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-read-only (get-episode (episode-id uint))
  (map-get? episodes { episode-id: episode-id })
)

(define-read-only (get-transcription (transcription-id uint))
  (map-get? transcriptions { transcription-id: transcription-id })
)

(define-read-only (get-transcription-count (episode-id uint))
  (map-get? episode-transcription-count { episode-id: episode-id })
)

