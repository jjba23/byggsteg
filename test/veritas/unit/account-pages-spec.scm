;;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

;;; The pages about accounts, read as the markup a reader is handed.
;;;
;;; Four pages make up the account system: the reader's own (`/me'), the list an
;;; administrator manages (`/users/manage'), and the two forms that make and
;;; change an account (`/users/new', `/users/edit/<id>'), beside the one a reset
;;; link opens (`/password/reset/token/<token>').  What is read here is what a
;;; reader meets on them, because that is what went wrong before: the list
;;; printed an account's permissions as the Scheme datum the column holds, the
;;; confirmation of a delete named the account `#f', and a rejected password came
;;; back to a blank form with no word about why.
;;;
;;; The permissions column is read here too.  It is the one place a deployment's
;;; accounts are told what they may do, it is written by three callers and read
;;; by five, and it used to be read with `eval-string' -- a column that decides
;;; what its holder may do was read by running it.  The readings below pin the
;;; reader that replaced it: data, never code, with the quasiquote older rows
;;; carry unwrapped so nobody loses their grants to the change.

(define-module (veritas unit account-pages-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support deployment)
  #:use-module (byggsteg permissions)
  #:use-module (app views me)
  #:use-module (artanis utils)
  #:use-module (ice-9 regex)
  #:use-module (srfi srfi-1)
  #:export (spec))

;;; ====== Reading a page ======

;; The pages are translated; a reading of one is a reading of what it says, not
;; of the language it says it in.
(define (G_ string)
  string)

(define (rendered thunk)
  "THUNK's page, as the markup a reader's browser is handed."
  (as-an-unnamed-deployment
   (lambda ()
     (sxml->xml-string (thunk)))))

(define (contains? text needle)
  "Whether TEXT contains NEEDLE, as a yes or a no rather than an index."
  (if (string-contains text needle) #t #f))

(define (count-of pattern text)
  "How many times PATTERN -- a regexp -- matches TEXT."
  (length (list-matches pattern text)))

;;; ====== The rows the pages read ======

(define spec-permissions
  '(byggsteg:job-create byggsteg:job-delete))

(define spec-id
  "5f6c8a1e-0d2b-4c3a-9e7f-1a2b3c4d5e6f")

(define* (account-row permissions #:key (email "spec@example.org"))
  "An account row, as the repository hands the pages one."
  `((id . ,spec-id)
    (username . "spec-reader")
    (email unquote email)
    (password . "")
    (salt . "")
    (permissions unquote
                 (permissions->column permissions))))

(define (token-row permissions)
  "A session payload, as a token opens to."
  `((owner-id . ,spec-id)
    (owner-permissions unquote permissions)
    (token-expires-at . 1792692817)))

;;; ====== What the pages say ======

(define (my-account-readings permissions)
  "What `/me' says to a session holding PERMISSIONS, whose account holds them."
  (let ((markup (rendered (lambda ()
                            (me-page G_
                                     #:user (account-row permissions)
                                     #:token (token-row permissions)
                                     #:is-logged-in #t)))))
    (list (list 'it-names-the-account (contains? markup "spec-reader"))
          (list 'each-permission-is-its-own-term
                (count-of "byggsteg:job-delete" markup))
          (list 'the-column-is-not-printed-as-source
                (contains? markup "`("))
          (list 'a-session-that-agrees-is-not-warned-about
                (contains? markup "different permissions"))
          (list 'the-management-page-is-offered
                (contains? markup "/users/manage")))))

(define (my-account-with-older-session-readings)
  "What `/me' says when the session was minted with more than the account holds."
  (let ((markup (rendered (lambda ()
                            (me-page G_
                                     #:user (account-row spec-permissions)
                                     #:token (token-row (cons 'byggsteg:modify-permissions
                                                              spec-permissions))
                                     #:is-logged-in #t)))))
    (list (list 'the-difference-is-named
                (contains? markup "different permissions"))
          (list 'and-what-to-do-about-it
                (contains? markup "log out and log in again")))))

(define (account-list-readings)
  "What the user-management page says about the accounts it lists."
  (let ((markup (rendered (lambda ()
                            (users-page G_
                                        #:users (list (account-row spec-permissions)))))))
    (list (list 'it-names-the-account (contains? markup "spec-reader"))
          (list 'it-links-the-address (contains? markup "mailto:spec@example.org"))
          (list 'each-permission-is-its-own-term
                (count-of "byggsteg:job-delete" markup))
          (list 'the-column-is-not-printed-as-source
                (contains? markup "`("))
          (list 'the-account-can-be-edited
                (contains? markup (format #f "/users/edit/~a" spec-id)))
          (list 'and-deleted-with-a-question-that-names-it
                (contains? markup
                           "spec@example.org: are you sure you want to delete this user?")))))

(define (odd-address-readings)
  "What the delete question makes of an address that carries a quote.

An address is whatever a deployment typed into the form, and it is put inside a
script that a browser runs.  The question is therefore one double-quoted
JavaScript string, so a single quote in the address cannot end it, and a double
quote in the address is escaped rather than ending it."
  (let* ((single (account-row spec-permissions
                              #:email "o'brien@example.org"))
         (double (account-row spec-permissions
                              #:email "o\"brien@example.org"))
         (with-single (rendered (lambda ()
                                  (users-page G_ #:users (list single)))))
         (with-double (rendered (lambda ()
                                  (users-page G_ #:users (list double))))))
    (list (list 'the-question-is-one-double-quoted-string
                (contains? with-single "confirm(&quot;"))
          (list 'and-a-single-quote-in-the-address-cannot-end-it
                (contains? with-single "o'brien@example.org: are you sure"))
          (list 'and-a-double-quote-in-it-is-escaped
                (contains? with-double "o\\&quot;brien@example.org")))))

(define (empty-account-list-readings)
  "What the user-management page says when the deployment has no accounts."
  (let ((markup (rendered (lambda ()
                            (users-page G_ #:users '())))))
    (list (list 'it-says-there-are-none (contains? markup "no accounts"))
          (list 'and-still-offers-to-make-one (contains? markup "/users/new")))))

(define (edit-account-readings)
  "What the edit form ticks, for an account holding two of the permissions."
  (let ((markup (rendered (lambda ()
                            (edit-user-page G_
                                            (account-row spec-permissions))))))
    (list (list 'the-held-permissions-are-ticked
                (count-of " checked=\"\"" markup))
          (list 'a-permission-it-does-not-hold-is-offered-unticked
                (count-of "not-checked=\"\"" markup)))))

(define (reset-form-readings)
  "What the reset form says with each reason a submission can come back."
  (let ((page (lambda (rejected)
                (rendered (lambda ()
                            (reset-password-page G_
                                                 #:token "spec-token"
                                                 #:email "spec@example.org"
                                                 #:rejected rejected))))))
    (list (list 'a-mismatch-is-said
                (contains? (page "mismatch")
                           "the two passwords you typed are not the same"))
          (list 'a-weak-password-is-said
                (contains? (page "weak") "too easy to guess"))
          (list 'a-first-visit-says-neither
                (contains? (page #f)
                           "the two passwords you typed are not the same"))
          (list 'the-fields-ask-a-browser-for-a-new-password
                (count-of "autocomplete=\"new-password\"" (page #f)))
          (list 'the-form-carries-no-address-the-submission-ignores
                (contains? (page #f) "name=\"email\"")))))

;;; ====== Reading the permissions column ======

(define spec-hostile-column
  "(begin (system \"touch /tmp/byggsteg-account-pages-spec-pwned\") '())")

(define (column-readings)
  "What the one reader and the one writer of the column make of what is in it."
  (let ((pwned "/tmp/byggsteg-account-pages-spec-pwned"))
    (when (file-exists? pwned) (delete-file pwned))
    (let ((read (permissions-of-column spec-hostile-column)))
      (list (list 'the-quasiquoted-column
                  (permissions-of-column "`(byggsteg:job-create byggsteg:job-delete)"))
            (list 'a-bare-list
                  (permissions-of-column "(byggsteg:job-create)"))
            (list 'a-name-that-is-not-a-permission-is-dropped
                  (permissions-of-column "`(byggsteg:job-create nope:thing)"))
            (list 'a-column-that-is-code-returns-nothing read)
            (list 'and-runs-nothing (if (file-exists? pwned) #t #f))
            (list 'the-writer (permissions->column spec-permissions))
            (list 'and-it-round-trips
                  (permissions-of-column (permissions->column spec-permissions)))
            (list 'a-client-s-strings-are-written-the-same-way
                  (permissions->column '("byggsteg:job-create")))))))

;;; ====== The suite ======

(define account-pages-suite
  (suite "the pages about accounts"
         #:shuffle? #f
         #:concurrent? #f
         (test "the account page draws the permissions as terms, and warns only about a session that disagrees"
               #:shuffle? #f
               (assert-equal #:name
                "the account is named, its permissions are drawn once each as themselves rather than as the column, a session holding what the account holds is not warned about, and the page offers the management page to a session that may use it"
                #:expect '((it-names-the-account #t)
                           (each-permission-is-its-own-term 1)
                           (the-column-is-not-printed-as-source #f)
                           (a-session-that-agrees-is-not-warned-about #f)
                           (the-management-page-is-offered #t))
                #:got (my-account-readings all-permissions)))
         (test "a session holding different permissions is told so, and what to do"
               #:shuffle? #f
               (assert-equal #:name
                "the difference is named, and the way to pick the new grants up is said"
                #:expect '((the-difference-is-named #t)
                           (and-what-to-do-about-it #t))
                #:got (my-account-with-older-session-readings)))
         (test "the user-management page lists accounts as accounts"
               #:shuffle? #f
               (assert-equal #:name
                "each account is named, its address is a link, its permissions are drawn as themselves, it can be edited, and deleting it asks a question that names it"
                #:expect '((it-names-the-account #t)
                           (it-links-the-address #t)
                           (each-permission-is-its-own-term 1)
                           (the-column-is-not-printed-as-source #f)
                           (the-account-can-be-edited #t)
                           (and-deleted-with-a-question-that-names-it #t))
                #:got (account-list-readings)))
         (test "the delete question stays one string when the address carries a quote"
               #:shuffle? #f
               (assert-equal #:name
                "the question is a double-quoted JavaScript string, a single quote in the address cannot end it, and a double quote in it is escaped"
                #:expect '((the-question-is-one-double-quoted-string #t)
                           (and-a-single-quote-in-the-address-cannot-end-it #t)
                           (and-a-double-quote-in-it-is-escaped #t))
                #:got (odd-address-readings)))
         (test "a deployment with no accounts says so, and still offers to make one"
               #:shuffle? #f
               (assert-equal #:name
                "the list says there are none rather than drawing an empty panel, and the form that makes one is still offered"
                #:expect '((it-says-there-are-none #t)
                           (and-still-offers-to-make-one #t))
                #:got (empty-account-list-readings)))
         (test "the edit form ticks what the account holds"
               #:shuffle? #f
               (assert-equal #:name
                "the two permissions the account holds are ticked, and the rest are offered unticked beside them"
                #:expect '((the-held-permissions-are-ticked 2)
                           (a-permission-it-does-not-hold-is-offered-unticked 5))
                #:got (edit-account-readings)))
         (test "the reset form says why it came back"
               #:shuffle? #f
               (assert-equal #:name
                "a mismatch and a weak password each have their sentence on the form, a first visit has neither, both fields ask for a new password, and no address rides along that the submission ignores"
                #:expect '((a-mismatch-is-said #t)
                           (a-weak-password-is-said #t)
                           (a-first-visit-says-neither #f)
                           (the-fields-ask-a-browser-for-a-new-password 2)
                           (the-form-carries-no-address-the-submission-ignores #f))
                #:got (reset-form-readings)))
         (test "the permissions column is read as data, and written one way"
               #:shuffle? #f
               (assert-equal #:name
                "the column older rows carry is unwrapped, a bare list is read, a name that is not a permission is dropped, code in the column is no code and runs nothing, and what the writer writes the reader reads back"
                #:expect '((the-quasiquoted-column
                            (byggsteg:job-create byggsteg:job-delete))
                           (a-bare-list (byggsteg:job-create))
                           (a-name-that-is-not-a-permission-is-dropped
                            (byggsteg:job-create))
                           (a-column-that-is-code-returns-nothing ())
                           (and-runs-nothing #f)
                           (the-writer
                            "`(byggsteg:job-create byggsteg:job-delete)")
                           (and-it-round-trips
                            (byggsteg:job-create byggsteg:job-delete))
                           (a-client-s-strings-are-written-the-same-way
                            "`(byggsteg:job-create)"))
                #:got (column-readings)))))

(define (spec)
  (veritas-run account-pages-suite))
