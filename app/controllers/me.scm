;;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

(define-artanis-controller me)

(import (byggsteg html)
        (byggsteg errors)
        (web uri)
        (ice-9 string-fun)
        (byggsteg env)
        (byggsteg sqlite user)
        (byggsteg domain user)
        (byggsteg permissions)
        (byggsteg auth)
        (byggsteg mail)
        ;; The link that sets a password is made in one place (`(byggsteg
        ;; password-reset)'), which is where the JSON API under /api/v2 asks for
        ;; one too: a reset asked for from a page and one asked for from a
        ;; script have to be the same link.
        (byggsteg password-reset)
        (byggsteg domain password)
        (app views me)
        (kracht prelude)
        (uuid generate)
        (rnrs bytevectors)
        (json)
        (artanis security nss)
        (byggsteg sqlite password-reset)
        (byggsteg domain password-reset)
        (bewaking bewaking))

(get "/me"
     #:mime 'xml
     #:i18n '(cookie "lang")
     #:cookies '(names x-bewaking-byggsteg)
     (lambda (rc)
       (define (show-my-account)
         (let* ((t (decrypt-token #:token (:cookies-value rc
                                           "x-bewaking-byggsteg")
                                  #:encryption-key encryption-key
                                  #:signing-key signing-key))
                (user-repo (make-sqlite-user-repository))
                (user (get-user-by-id user-repo
                                      (assq-ref t
                                                'owner-id))))
           ;; A token outlives the account it was minted for: an account deleted
           ;; while it was signed in leaves a session that authenticates as
           ;; nobody.  There is no account to show and no form to send, so the
           ;; session is sent to sign in again rather than handed a page of
           ;; blanks.
           (if user
               (response-emit (:mime rc
                                     (me-page (:i18n rc)
                                              #:user user
                                              #:token t
                                              #:is-logged-in (:cookies-value
                                                              rc
                                                              "x-bewaking-byggsteg"))))
               (back-to-login rc))))
       ;; Every button on this page changes the reader's own account, so the
       ;; permission it asks for is a live session and nothing more: an account
       ;; holding no permissions at all still has a /me page.  Asking here, at
       ;; the door, is what keeps a session that has expired -- or a cookie this
       ;; deployment cannot read -- from being handed the forms at all, instead
       ;; of failing somewhere inside the page once they have been drawn.
       (bewaking-endpoint #:token-name 'x-bewaking-byggsteg
                          #:needed-permissions '()
                          #:rc rc
                          #:happy-flow show-my-account
                          #:unhappy-flow back-to-login)))

(get "/users/manage"
     #:mime 'xml
     #:i18n '(cookie "lang")
     #:cookies '(names x-bewaking-byggsteg)
     (lambda (rc)
       (define (go-to-users-management)
         ;; The guard has already opened the session and found the permission
         ;; this page takes, so there is nothing here to read out of the cookie
         ;; again: the page is the list, and the list is the query.
         (let* ((user-repo (make-sqlite-user-repository))
                (users (get-users user-repo)))
           (response-emit (:mime rc
                                 (users-page (:i18n rc)
                                             #:users users)))))

       (bewaking-endpoint #:token-name 'x-bewaking-byggsteg
                          #:needed-permissions '(byggsteg:modify-permissions)
                          #:rc rc
                          #:happy-flow go-to-users-management
                          #:unhappy-flow back-to-login)))

(get "/password/reset/token/:token"
     #:mime 'xml
     #:i18n '(cookie "lang")
     (lambda (rc)
       (let* ((password-reset-repo (make-sqlite-password-reset-repository))
              (token (params rc "token"))
              (tt (get-password-reset-by-token password-reset-repo token))
              ;; The token is the whole of the request, and the only thing the
              ;; page can be sent with: one that names no reset, or one issued
              ;; longer ago than the week it lives for, is a link that cannot
              ;; send the form it opens.
              (live? (password-reset-live? tt))
              ;; A reset names an account, and an account can be deleted while
              ;; its link is in an inbox: there is then no password to set.
              (u (if live?
                     (get-user-by-id (make-sqlite-user-repository)
                                     (assq-ref tt
                                               'user-id)) #f)))
         ;; A link that cannot be used is a path that answers nothing -- the
         ;; same answer the pages addressed by a job's or a profile's id give
         ;; -- rather than a form drawn for a reader who cannot send it.
         (if u
             (response-emit (:mime rc
                                   (reset-password-page (:i18n rc)
                                                        #:token token
                                                        #:email (assq-ref u
                                                                          'email')
                                                        ;; Why the last
                                                        ;; submission came back,
                                                        ;; when it did: `weak' or
                                                        ;; `mismatch', and #f on a
                                                        ;; first visit.
                                                        #:rejected (get-from-qstr
                                                                    rc
                                                                    "password-rejected"))))
             (response-emit (error-page 404)
                            #:status 404
                            #:headers '((content-type text/html)))))))

;; The sending itself is `byggsteg mail', which retries a failure and answers
;; whether the service took the mail.  A flow that asks for one has to read that
;; answer: the reset link a reader is waiting for either went out or did not, and
;; a page that says it went out either way is a page that leaves them waiting.

(define (notification-query G_ title body)
  "The query that has a page tell the reader TITLE and BODY.

The tray every page carries fills itself from these two parameters, so a
redirect that carries them is how a flow reports what it has just done -- or
that it could not do it -- on the page it lands the reader on."
  (format #f "notify-title=~a&notify-body=~a"
          (uri-encode title)
          (uri-encode body)))

;; The list of accounts, with what just happened said in the tray every page
;; carries.  A submission answered with a redirect and nothing else is a
;; submission a reader cannot tell from one that was lost, so every one of the
;; account forms below answers with this: the list, and a sentence on it.
(define (accounts-notice G_ title body)
  (format #f "~a/users/manage/?~a"
          (current-myhost)
          (notification-query G_ title body)))

(define (filled? value)
  "Whether VALUE is a string with something in it that is not whitespace.

The forms ask a browser for these fields, and a browser is not what sends them:
a field left out of a submission, or sent as an empty string, is a value this
deployment has to refuse rather than write into a column that is NOT NULL."
  (and (string? value)
       (not (string=? "" (string-trim-both value)))))

(post "/password/reset"
      #:cookies '(names x-bewaking-byggsteg)
      #:i18n '(cookie "lang")
      (lambda (rc)
        (let* ((G_ (:i18n rc))
               (existing-token (session-payload (:cookies-value rc
                                                               "x-bewaking-byggsteg")))
               (body (if (not (rc-body rc)) #f
                         (alist-from-url-encoded-body (rc-body rc))))
               (email (if (not body) #f
                          (assoc-ref body "email")))
               (user-repo (make-sqlite-user-repository))
               (password-reset-repo (make-sqlite-password-reset-repository))
               (u (if (not email)
                      (get-user-by-id user-repo
                                      (assoc-ref existing-token
                                                 'owner-id))
                      (get-user-by-email user-repo email))))
          
          ;; The answer is the same whether or not the address is on file, and
          ;; whether or not the mail was taken.  This form is the one place an
          ;; anonymous reader can ask this deployment what it knows, and an
          ;; answer that differs is an answer to the question "does this address
          ;; have an account here?".  A mail that could not be sent is said on
          ;; the error port by `(byggsteg mail)', which is where the operator
          ;; who can do something about it reads it; the administrator who is
          ;; waiting for an invitation is told, because they already know the
          ;; account exists (see `/users/new').
          (and u (request-password-reset #:user u
                                         #:password-reset-repo
                                         password-reset-repo))
          (redirect-to rc
                       (string->uri (format #f "~a/?~a"
                                            (current-myhost)
                                            (notification-query G_
                                                                (G_
                                                                 "Password reset")
                                                                (G_
                                                                 "If that address has an account here, a reset link is on its way."))))
                       #:status 302))))

(post "/password/do-reset"
      #:cookies '(names x-bewaking-byggsteg)
      #:i18n '(cookie "lang")
      (lambda (rc)
        (let* ((G_ (:i18n rc))
               (body (alist-from-url-encoded-body (rc-body rc)))
               (reset-token (assoc-ref body "reset-token"))
               (new-password (assoc-ref body "new-password"))
               (confirm-password (assoc-ref body "confirm-password"))
               (password-reset-repo (make-sqlite-password-reset-repository))
               (tt (get-password-reset-by-token password-reset-repo
                                                reset-token))
               ;; The token is the whole of what a reset carries, and so the
               ;; whole of what this submission is guarded by: one that names no
               ;; reset, or one issued longer ago than the week it lives for, is
               ;; a link that changes no password.  The page asks the same
               ;; question of the same rule, so the form it draws is one this
               ;; submission takes.
               (live? (password-reset-live? tt))
               (user-repo (make-sqlite-user-repository))
               ;; A reset names an account, and an account can be deleted while
               ;; its link is in an inbox: there is then no password to set.
               (u (if live?
                      (get-user-by-id user-repo
                                      (assq-ref tt
                                                'user-id)) #f)))
          ;; The form again, with what was wrong with the submission said on it,
          ;; is the answer to a submission this deployment will not take: the
          ;; password the reader chose is the one thing they can change, and an
          ;; error page about it is a page they can do nothing with.  REASON is
          ;; `mismatch' or `weak', and the page says it beside the fields rather
          ;; than leaving the reader to guess what to type differently.
          (define (ask-again reason)
            (redirect-to rc
                         (string->uri (format #f
                                              "~a/password/reset/token/~a?password-rejected=~a"
                                              (current-myhost)
                                              (uri-encode (if (string?
                                                               reset-token)
                                                              reset-token ""))
                                              reason))
                         #:status 302))
          (cond
            ;; A link that cannot be used is the same path that answers
            ;; nothing that the page itself is given.
            ((not u)
             (response-emit (error-page 404)
                            #:status 404
                            #:headers '((content-type text/html))))
            ((not (equal? new-password confirm-password))
             (ask-again "mismatch"))
            ;; What the page reads while a password is typed is a courtesy; this
            ;; is the deployment keeping its own rules, and the rules a password
            ;; is kept by are the ones the page listed.
            ((not (password-strong-enough? new-password))
             (ask-again "weak"))
            (else (let* ((new-salt (generate-string-uuid))
                         (h (string->sha-256 (string-append new-password
                                                            new-salt)))
                         (_ (update-user-by-id user-repo
                                               (assq-ref u
                                                         'id)
                                               `((salt unquote new-salt)
                                                 (password unquote h))))
                         (_ (delete-password-reset-by-user-id
                             password-reset-repo
                             (assq-ref u
                                       'id))))
                    (:cookies-set! rc
                                   'x-bewaking-byggsteg "x-bewaking-byggsteg"
                                   "")
                    (:cookies-setattr! rc
                                       'x-bewaking-byggsteg
                                       #:expires 1
                                       #:path "/"
                                       #:secure #t
                                       #:http-only #t)
                    (redirect-to rc
                                 (string->uri (format #f "~a/login?~a"
                                                      (current-myhost)
                                                      (notification-query G_
                                                                          (G_
                                                                           "Your password has been reset")
                                                                          (G_
                                                                           "Sign in with the password you just chose."))))
                                 #:status 302)))))))

(get "/users/new"
     #:mime 'xml
     #:i18n '(cookie "lang")
     #:cookies '(names x-bewaking-byggsteg)
     (lambda (rc)
       (define (go-to-new-user)
         ;; The guard found the permission this form takes; the form itself is
         ;; the same for every administrator, so it reads no session and no
         ;; account.
         (response-emit (:mime rc
                               (new-user-page (:i18n rc)))))

       (bewaking-endpoint #:token-name 'x-bewaking-byggsteg
                          #:needed-permissions '(byggsteg:modify-permissions)
                          #:rc rc
                          #:happy-flow go-to-new-user
                          #:unhappy-flow back-to-login)))

(get "/users/edit/:id"
     #:mime 'xml
     #:i18n '(cookie "lang")
     #:cookies '(names x-bewaking-byggsteg)
     (lambda (rc)
       (define (go-to-edit-user)
         (let* ((user-repo (make-sqlite-user-repository))
                (user (get-user-by-id user-repo
                                      (params rc "id"))))
           ;; The id names the account to change or it names none: there is
           ;; nothing to edit and no form to draw, so the reader gets the
           ;; console's page for a path that answers nothing rather than a form
           ;; about an account that is not there.
           (if user
               (response-emit (:mime rc
                                     (edit-user-page (:i18n rc) user)))
               (response-emit (error-page 404)
                              #:status 404
                              #:headers '((content-type text/html))))))

       (bewaking-endpoint #:token-name 'x-bewaking-byggsteg
                          #:needed-permissions '(byggsteg:modify-permissions)
                          #:rc rc
                          #:happy-flow go-to-edit-user
                          #:unhappy-flow back-to-login)))

(define (from-checkbox body n)
  (if (assoc-ref body
                 (symbol->string n)) n #f))

(post "/users/new"
      #:cookies '(names x-bewaking-byggsteg)
      #:i18n '(cookie "lang")
      (lambda (rc)
        (define (do-new-user)
          (let* ((G_ (:i18n rc))
                 (body (alist-from-url-encoded-body (rc-body rc)))
                 (username (assoc-ref body "username"))
                 (email (assoc-ref body "email"))
                 (user-repo (make-sqlite-user-repository))
                 ;; The email column is the table's one unique key, and saying
                 ;; so here answers the administrator with the list and a
                 ;; sentence rather than letting the index raise a 500.
                 (existing (and (filled? email)
                                (get-user-by-email user-repo email))))
            (cond
              ((not (filled? username))
               (redirect-to rc
                            (string->uri (accounts-notice G_
                                                          (G_ "No user was made")
                                                          (G_
                                                           "An account needs a username.")))
                            #:status 302))
              ((not (filled? email))
               (redirect-to rc
                            (string->uri (accounts-notice G_
                                                          (G_ "No user was made")
                                                          (G_
                                                           "An account needs an email address.")))
                            #:status 302))
              (existing
               (redirect-to rc
                            (string->uri (accounts-notice G_
                                                          (G_
                                                           "That address is already in use")
                                                          (G_
                                                           "An account already uses that email address; nothing was made.")))
                            #:status 302))
              (else
               (let* ((permissions (filter (lambda (p)
                                             (not (equal? #f p)))
                                           (map (lambda (p)
                                                  (from-checkbox body p))
                                                all-permissions)))
                      (new-id (generate-string-uuid))
                      (password-reset-repo
                       (make-sqlite-password-reset-repository))
                      (_ (insert-user user-repo
                                      `((id unquote new-id)
                                        (username unquote username)
                                        (email unquote email)
                                        (password . "")
                                        (salt . "")
                                        (permissions unquote
                                                     (permissions->column
                                                      permissions)))))
                      (u (get-user-by-id user-repo new-id))
                      ;; The account is made here and its password is not:
                      ;; what the new account needs to sign in is the reset
                      ;; link this sends, so whether that link went out is
                      ;; part of how the creation went -- a reader is told
                      ;; which of the two happened.
                      (taken? (request-password-reset
                               #:user u
                               #:password-reset-repo
                               password-reset-repo)))
                 (redirect-to rc
                              (string->uri (accounts-notice G_
                                                            (if taken?
                                                                (G_ "User created")
                                                                (G_
                                                                 "User created, but the invitation could not be sent"))
                                                            (if taken?
                                                                (G_
                                                                 "A link to set a password has been sent to them.")
                                                                (G_
                                                                 "The account has no password yet: use reset password on it to send the invitation again."))))
                              #:status 302))))))
        (bewaking-endpoint #:token-name 'x-bewaking-byggsteg
                           #:needed-permissions '(byggsteg:modify-permissions)
                           #:rc rc
                           #:happy-flow do-new-user
                           #:unhappy-flow back-to-login)))

(post "/users/delete"
      #:cookies '(names x-bewaking-byggsteg)
      #:i18n '(cookie "lang")
      (lambda (rc)
        (define (do-delete-user)
          (let* ((G_ (:i18n rc))
                 (body (alist-from-url-encoded-body (rc-body rc)))
                 (id (assoc-ref body "id"))
                 (user-repo (make-sqlite-user-repository))
                 (_ (delete-user-by-id user-repo id)))
            (redirect-to rc
                         (string->uri (accounts-notice G_
                                                       (G_ "User deleted")
                                                       (G_
                                                        "The account has been deleted.")))
                         #:status 302)))
        (bewaking-endpoint #:token-name 'x-bewaking-byggsteg
                           #:needed-permissions '(byggsteg:modify-permissions)
                           #:rc rc
                           #:happy-flow do-delete-user
                           #:unhappy-flow back-to-login)))

(post "/users/edit/:id"
      #:cookies '(names x-bewaking-byggsteg)
      #:i18n '(cookie "lang")
      (lambda (rc)
        (define (do-edit-user)
          (let* ((G_ (:i18n rc))
                 (body (alist-from-url-encoded-body (rc-body rc)))
                 (id (params rc "id"))
                 (username (assoc-ref body "username"))
                 (email (assoc-ref body "email"))
                 (user-repo (make-sqlite-user-repository))
                 ;; The address may be this account's own, and may not be
                 ;; another's: the column is unique, and a change that would
                 ;; collide is answered with the list rather than with a 500.
                 (existing (and (filled? email)
                                (get-user-by-email user-repo email))))
            (cond
              ((not (filled? username))
               (redirect-to rc
                            (string->uri (accounts-notice G_
                                                          (G_ "No change was made")
                                                          (G_
                                                           "An account needs a username.")))
                            #:status 302))
              ((not (filled? email))
               (redirect-to rc
                            (string->uri (accounts-notice G_
                                                          (G_ "No change was made")
                                                          (G_
                                                           "An account needs an email address.")))
                            #:status 302))
              ((and existing
                    (not (equal? (assq-ref existing
                                           'id)
                                 id)))
               (redirect-to rc
                            (string->uri (accounts-notice G_
                                                          (G_
                                                           "That address is already in use")
                                                          (G_
                                                           "Another account uses that email address; nothing was changed.")))
                            #:status 302))
              (else
               (let* ((permissions (filter (lambda (p)
                                             (not (equal? #f p)))
                                           (map (lambda (p)
                                                  (from-checkbox body p))
                                                all-permissions)))
                      (_ (update-user-by-id user-repo
                                            id
                                            `((username unquote username)
                                              (email unquote email)
                                              (permissions unquote
                                                           (permissions->column
                                                            permissions))))))
                 ;; A session carries the permissions it was signed in with, so
                 ;; the account picks the new ones up by signing in again --
                 ;; which is the sentence the tray carries.
                 (redirect-to rc
                              (string->uri (accounts-notice G_
                                                            (G_ "User changed")
                                                            (G_
                                                             "The account has been changed; its holder keeps the permissions of the session they are signed in with until they sign in again.")))
                              #:status 302))))))
        (bewaking-endpoint #:token-name 'x-bewaking-byggsteg
                           #:needed-permissions '(byggsteg:modify-permissions)
                           #:rc rc
                           #:happy-flow do-edit-user
                           #:unhappy-flow back-to-login)))
