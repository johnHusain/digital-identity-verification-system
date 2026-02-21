;; title: digital_identity_verification_system
;; version: 1.0.0
;; summary: Smart contract for Digital Identity Verification System

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-STATUS u400)

(define-data-var verification-counter uint u0)

(define-map identities
  { user-address: principal }
  { full-name: (string-ascii 100), email: (string-ascii 100), verified: bool, verification-level: uint, created-at: uint }
)

(define-map verification-documents
  { user-address: principal, doc-id: uint }
  { doc-type: (string-ascii 50), doc-hash: (string-ascii 64), verified: bool, verified-at: uint }
)

(define-map verification-requests
  { request-id: uint }
  { requester: principal, user-address: principal, status: (string-ascii 20), created-at: uint }
)

(define-read-only (get-identity (user principal))
  (map-get? identities { user-address: user })
)

(define-read-only (get-verification-document (user principal) (doc-id uint))
  (map-get? verification-documents { user-address: user, doc-id: doc-id })
)

(define-read-only (get-verification-request (request-id uint))
  (map-get? verification-requests { request-id: request-id })
)

(define-public (register-identity (full-name (string-ascii 100)) (email (string-ascii 100)))
  (let ((current-time block-height))
    (if (is-some (map-get? identities { user-address: tx-sender }))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set identities
          { user-address: tx-sender }
          { full-name: full-name, email: email, verified: false, verification-level: u0, created-at: current-time }
        )
        (ok true)
      )
    )
  )
)

(define-public (submit-verification-document (doc-type (string-ascii 50)) (doc-hash (string-ascii 64)))
  (let ((identity (map-get? identities { user-address: tx-sender }))
        (doc-count (var-get verification-counter))
        (current-time block-height))
    (if (is-none identity)
      (err ERR-NOT-FOUND)
      (begin
        (map-set verification-documents
          { user-address: tx-sender, doc-id: doc-count }
          { doc-type: doc-type, doc-hash: doc-hash, verified: false, verified-at: u0 }
        )
        (var-set verification-counter (+ doc-count u1))
        (ok doc-count)
      )
    )
  )
)

(define-public (verify-document (user principal) (doc-id uint))
  (let ((document (map-get? verification-documents { user-address: user, doc-id: doc-id }))
        (current-time block-height))
    (if (not (is-eq tx-sender CONTRACT-OWNER))
      (err ERR-UNAUTHORIZED)
      (if (is-none document)
        (err ERR-NOT-FOUND)
        (let ((doc (unwrap-panic document)))
          (begin
            (map-set verification-documents
              { user-address: user, doc-id: doc-id }
              { doc-type: (get doc-type doc), doc-hash: (get doc-hash doc), verified: true, verified-at: current-time }
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (create-verification-request (user principal))
  (let ((request-id (var-get verification-counter))
        (current-time block-height))
    (begin
      (map-set verification-requests
        { request-id: request-id }
        { requester: tx-sender, user-address: user, status: "pending", created-at: current-time }
      )
      (var-set verification-counter (+ request-id u1))
      (ok request-id)
    )
  )
)

(define-public (approve-verification-request (request-id uint) (verification-level uint))
  (let ((request (map-get? verification-requests { request-id: request-id })))
    (if (not (is-eq tx-sender CONTRACT-OWNER))
      (err ERR-UNAUTHORIZED)
      (if (is-none request)
        (err ERR-NOT-FOUND)
        (let ((req (unwrap-panic request))
              (user (get user-address req))
              (identity (map-get? identities { user-address: user })))
          (if (is-none identity)
            (err ERR-NOT-FOUND)
            (let ((id (unwrap-panic identity)))
              (begin
                (map-set verification-requests
                  { request-id: request-id }
                  { requester: (get requester req), user-address: user, status: "approved", created-at: (get created-at req) }
                )
                (map-set identities
                  { user-address: user }
                  { full-name: (get full-name id), email: (get email id), verified: true, verification-level: verification-level, created-at: (get created-at id) }
                )
                (ok true)
              )
            )
          )
        )
      )
    )
  )
)
