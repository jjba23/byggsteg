;;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

;;; The session token, read as the envelope it is.
;;;
;;; Signing in mints a token with `generate-token', and every guard opens it
;;; again through `session-payload', which asks `token-valid?' and
;;; `has-needed-permissions?' about the payload.  Nothing in byggsteg names the
;;; envelope's format: what a session is, is what the pinned bewaking writes, and
;;; that answer is the BWK5 standard -- an envelope whose header is
;;; `BWK5.<key-id>.<created-at>.<expires-at>' and whose sealing refuses a key
;;; below 32 random bytes and a pair that uses one key for both layers.  A
;;; deployment that moves to it meets the change as a sign-in that stopped
;;; working, so the readings below are of exactly that: the token the suite's own
;;; keys mint, the payload it opens to, one whose lifetime is over, the key
;;; mistakes the format refuses, and what a guard makes of a token it cannot
;;; open.
;;;
;;; They are readings of bewaking through byggsteg's own use of it -- the two
;;; keys `(byggsteg env)' hands the controllers, and the owner details the sign-in
;;; builds -- rather than of the library's internals.

(define-module (veritas unit session-token-spec)
  #:use-module (veritas veritas)
  #:use-module (byggsteg auth)
  #:use-module (byggsteg env)
  #:use-module (bewaking bewaking)
  #:export (spec))

;;; ====== The token this deployment mints ======

;; What the sign-in forms hand `generate-token': the account's id, its address,
;; its name, and the permissions of the console's ACL it signed in with.
(define owner-details
  '((id . "spec-account")
    (email . "spec@example.org")
    (name . "spec")
    (permissions byggsteg:job-create byggsteg:job-delete)))

(define* (mint #:key (e-key encryption-key) (s-key signing-key)
               (now (current-time))
               (validity (* 7 24 3600)))
  "The token a sign-in for OWNER-DETAILS answers with, sealed under E-KEY and S-KEY."
  (generate-token #:encryption-key e-key
                  #:signing-key s-key
                  #:get-owner-details (lambda () owner-details)
                  #:now now
                  #:token-validity-seconds validity))

(define* (mint-unsafe #:key (e-key encryption-key) (s-key signing-key))
  "The same seal without the wrapper that turns a refusal into #f."
  (unsafe-generate-token #:encryption-key e-key
                         #:signing-key s-key
                         #:get-owner-details (lambda () owner-details)))

(define (open token)
  "The payload TOKEN opens to under the deployment's own keys."
  (decrypt-token #:token token
                 #:encryption-key encryption-key
                 #:signing-key signing-key))

(define (refused? thunk)
  "Whether THUNK raises: a refusal of the format is an error, not a value."
  (catch #t
         (lambda ()
           (thunk)
           #f)
         (lambda (key . args) #t)))

;;; ====== The readings ======

(define (minted-token)
  "What the token a sign-in mints says about itself, once opened again."
  (let* ((token (mint))
         (payload (open token))
         (held (assoc-ref payload
                          'owner-permissions)))
    (list (list 'the-envelope (string-prefix? "BWK5." token))
          (list 'the-owner (assoc-ref payload 'owner-id))
          (list 'the-permissions held)
          (list 'the-guard (has-needed-permissions? #:needed '(byggsteg:job-create)
                                                    #:present held))
          (list 'the-session (token-valid? #:token payload)))))

(define (spent-token)
  "A token sealed two hours ago to last one, and whether it is still a session."
  (let ((payload (open (mint #:now (- (current-time) 7200)
                             #:validity 3600))))
    (list (list 'it-opens (not (equal? #f payload)))
          (list 'it-is-live (token-valid? #:token payload)))))

(define (key-readings)
  "The keys the format takes, and the two it refuses."
  (list (list 'a-key-below-32-bytes
              (refused? (lambda ()
                          (mint-unsafe #:e-key "a short key"))))
        (list 'one-key-for-both-layers
              (refused? (lambda ()
                          (mint-unsafe #:s-key encryption-key))))
        (list 'the-suite-own-two-keys
              (refused? (lambda () (mint-unsafe))))))

;;; ====== What a guard makes of the token a request carried ======

;; A deployment whose keys are not this one's: the token it mints is a token
;; this deployment cannot open, which is what every session becomes when a
;; deployment changes its keys.
(define other-encryption-key
  "1111111111111111111111111111111111111111111111111111111111111111")

(define other-signing-key
  "2222222222222222222222222222222222222222222222222222222222222222")

(define (session-readings)
  "What `session-payload' answers for the ways a token is unusable, and for one it is not."
  (list (list 'no-token (session-payload #f))
        (list 'an-empty-cookie (session-payload ""))
        (list 'not-a-token (session-payload "not a token"))
        (list 'minted-with-other-keys
              (session-payload (mint #:e-key other-encryption-key
                                     #:s-key other-signing-key)))
        (list 'this-deployment-s-own
              (assoc-ref (session-payload (mint)) 'owner-id))))

;;; ====== The suite ======

(define session-token-suite
  (suite "a session token"
         #:shuffle? #f
         #:concurrent? #f
         (test "the token a sign-in mints is a BWK5 envelope, and opens as the session it was minted for"
               #:shuffle? #f
               (assert-equal #:name
                "the envelope names its format, the payload names its owner and the permissions signed in with, the guard finds the permission it was asked about, and the session is live"
                #:expect '((the-envelope #t)
                           (the-owner "spec-account")
                           (the-permissions (byggsteg:job-create
                                             byggsteg:job-delete))
                           (the-guard #t)
                           (the-session #t))
                #:got (minted-token)))
         (test "a token whose lifetime is over is read as a payload the guard does not accept"
               #:shuffle? #f
               (assert-equal #:name
                "sealed two hours ago to last one, it still opens, and is not a live session"
                #:expect '((it-opens #t) (it-is-live #f))
                #:got (spent-token)))
         (test "the format refuses a key that cannot carry it, and one key for both layers"
               #:shuffle? #f
               (assert-equal #:name
                "a key below 32 bytes and the same key on both layers are refused where a token is sealed, while the suite's own two keys are taken"
                #:expect '((a-key-below-32-bytes #t)
                           (one-key-for-both-layers #t)
                           (the-suite-own-two-keys #f))
                #:got (key-readings)))
         (test "a token a guard cannot read is no session, rather than a failure"
               #:shuffle? #f
               (assert-equal #:name
                "no token, an emptied cookie, a value that is not a token and a token minted under other keys all answer as no session, and this deployment's own answers as the account it was minted for"
                #:expect '((no-token #f)
                           (an-empty-cookie #f)
                           (not-a-token #f)
                           (minted-with-other-keys #f)
                           (this-deployment-s-own "spec-account"))
                #:got (session-readings)))))

(define (spec)
  (veritas-run session-token-suite))
