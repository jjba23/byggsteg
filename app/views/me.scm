;;; byggsteg - free and open project management for everyone

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

(define-module (app views me)
  #:use-module (byggsteg faces)
  #:use-module (byggsteg permissions)
  #:use-module (byggsteg preferences)
  #:use-module (byggsteg domain password)
  #:use-module (byggsteg html)
  #:use-module (artanis artanis)
  #:use-module (artanis i18n)
  #:use-module (artanis i18n sxml)
  #:use-module (artanis i18n locale)
  #:use-module (hygguile hygguile)
  #:use-module (ice-9 i18n)
  #:use-module (ice-9 textual-ports)
  #:use-module (ice-9 string-fun)
  ;; `every' is what a session's permissions are compared with the account's.
  #:use-module (srfi srfi-1)
  ;; The rules a password is read against travel to the meter as JSON.
  #:use-module (json)
  #:export (me-page users-page reset-password-page new-user-page
                    edit-user-page))

;;; ====== A permission, drawn ======
;;;
;;; A permission is a name a reader acts on -- it is the word the ACL is made of
;;; -- so it is drawn as the command token the console draws every other
;;; identifier in (`terminal-code'), one token each, in a row that wraps.  The
;;; two pages that show them used to print the column they are kept in: a Scheme
;;; datum with a quasiquote in front of it, in front of the person who came to
;;; change what an account may do.

(define permission-row-classes
  "flex flex-wrap items-center gap-x-1 gap-y-2")

;; hygguile's `code' has no vertical padding on purpose -- an inline box's
;; padding does not grow its line box -- so a row of tokens is laid out as a
;; flex row, where each token gets a box of its own and `gap-y-2' keeps two rows
;; of them from touching.  The same row the job types are listed in
;; (`app/views/index.scm'), for the same reason.
(define (permission-terms G_ permissions)
  "PERMISSIONS, each drawn as the term it is, or the word for holding none."
  `(div (@ (class ,permission-row-classes))
        ,@(if (null? permissions)
              (list (em (G_ "none")
                        #:color muted-ink))
              (map terminal-code
                   (map symbol->string permissions)))))

(define (same-permissions? account session)
  "Whether ACCOUNT and SESSION name the same permissions, in whatever order.

A session carries the permissions it was signed in with and the account's column
carries the ones it holds now; the two agree when they name the same set, which
the order they are written in does not change."
  (and (= (length account)
          (length session))
       (every (lambda (permission)
                (memq permission session))
              account)))

;;; ====== The account a reader is signed in as ======
;;;
;;; The page says who the account is and what it may do, and then only the one
;;; thing that is its business to act on: the session, when it was signed in with
;;; something other than what the account holds now.  The tip that a session can
;;; be stale used to be shown to everyone, including the reader who had just
;;; signed in; it is worth saying when it is true and worth nothing when it is
;;; not.

(define* (me-page G_
                  #:key is-logged-in token user)
  (let* ((account (permissions-of-column (assq-ref user
                                                   'permissions)))
         (session (or (assq-ref token
                                'owner-permissions)
                      '()))
         (may-manage? (and (member 'byggsteg:modify-permissions
                                   session) #t))
         (expires (assq-ref token
                            'token-expires-at)))
    (html-template G_
                   #:title (format #f "byggsteg - ~a"
                                   (G_ "me"))
                   #:path "/me"
                   ;; A page about the reader's own account is nobody's search
                   ;; result, and a crawler holds no account at all.
                   #:robots "noindex, nofollow"
                   #:is-logged-in is-logged-in
                   #:body `((div (@ (class ,(page-body-class)))
                                 ,@(terminal-panel
                                    (append
                                     (list
                                      (terminal-heading (format #f "~a <~a>"
                                                                (text-from-db
                                                                 (assq-ref user
                                                                           'username))
                                                                (text-from-db
                                                                 (assq-ref user
                                                                           'email)))
                                                        #:tag 'h3
                                                        #:size '(text-xl))
                                      (dl (list
                                           (dt (G_ "my unique id:")
                                               #:color muted-ink)
                                           (dd (terminal-code (assq-ref user
                                                                        'id))
                                               #:color prose-ink
                                               #:dd-classes '(py-2 px-2 font-mono))
                                           (dt (G_ "my permissions:")
                                               #:color muted-ink)
                                           (dd (permission-terms G_ account)
                                               #:color prose-ink
                                               #:dd-classes '(py-2 px-2 font-mono))
                                           (dt (G_ "logged in until:")
                                               #:color muted-ink)
                                           (dd (if expires
                                                   (strftime "%c"
                                                             (localtime expires))
                                                   (G_ "unknown"))
                                               #:color prose-ink
                                               #:dd-classes '(py-2 px-2 font-mono)))
                                          #:dl-classes '(flex flex-col gap-1 py-2)))
                                     ;; A session holds the permissions it was
                                     ;; signed in with, so one that was changed
                                     ;; afterwards reads as its old self until it
                                     ;; signs in again.  That is worth a sentence
                                     ;; when it is true, and nothing more: it is
                                     ;; not an error, and it fixes itself.
                                     (if (same-permissions? account session)
                                         '()
                                         (list
                                          `(p (@ (role "status")
                                                 (class ,(mk-class '(max-w-prose))))
                                              ,(em (G_
                                                    "this session was signed in with different permissions than your account holds now; log out and log in again to pick them up")
                                                   #:color prose-ink)))))
                                    #:gap '(gap-4)
                                    #:classes '(my-2 sm:my-4))
                                 (div (@ (class ,(mk-class '(py-2 flex
                                                                  flex-row
                                                                  flex-wrap
                                                                  gap-4
                                                                  sm:gap-6))))
                                      ,@(if may-manage?
                                            `((a (@ (href "/users/manage"))
                                                  ,(terminal-icon-button #:icon 'user-switch
                                                                         #:content
                                                                         (G_
                                                                          "go to user management"))))
                                            '())
                                      (a (@ (href "/logout"))
                                         ,(terminal-icon-button #:icon 'sign-out
                                                                #:content (G_
                                                                           "logout")))

                                      (form (@ (action "/password/reset")
                                               (method POST))
                                            ,(terminal-icon-button #:icon 'password
                                                                   #:type 'submit
                                                                   #:content (G_
                                                                              "reset password")))))))))

;;; ====== The list of accounts ======
;;;
;;; An administrator's page of accounts: one card each, saying who the account
;;; is, what it may do, and the two things that can be done to it.  The list used
;;; to be a column of terms separated by rules, with the permissions column
;;; printed under the word "permissions", and the question a delete asks named
;;; the account by a `#f' -- the row was read by a string key it does not carry.

(define* (render-user G_ u)
  "Return U, an account row, as the card the list of accounts is made of."
  (let* ((id (assq-ref u
                       'id))
         ;; The address is read twice: escaped for the text of the page
         ;; (`text-from-db') and as it stands for the question a delete asks,
         ;; whose own escaping is the JavaScript string's (`~s' below) and then
         ;; the attribute's, which the serializer does.  Escaping it twice
         ;; would put `&apos;' in front of the reader instead of the quote.
         (address (assq-ref u
                            'email))
         (email (text-from-db address)))
    `((div (@ (class ,(terminal-frame-class
                       #:extra (append panel-body-classes
                                       '(flex flex-col gap-4 my-2 sm:my-4)))))
           (div (@ (class ,(mk-class '(flex flex-col sm:flex-row
                                             sm:items-center
                                             sm:justify-between gap-3))))
                (div (@ (class ,(mk-class '(flex flex-col gap-1 min-w-0))))
                     (h3 (@ (class ,(mk-class (append '(font-mono font-bold
                                                                     text-lg)
                                                      strong-ink))))
                         ,(text-from-db (assq-ref u
                                                  'username)))
                     (a (@ (href ,(format #f "mailto:~a" email))
                           (class ,link-face))
                        ,email))
                (div (@ (class ,(mk-class '(flex flex-row flex-wrap
                                                  items-center gap-3))))
                     (a (@ (href ,(format #f "/users/edit/~a" id)))
                        ,(terminal-icon-button #:icon 'pencil
                                               #:content (G_ "edit")))
                     (form (@ (method POST)
                              (action "/users/delete"))
                           (input (@ (name id)
                                     (value ,id)
                                     (hidden "")))
                           ,(terminal-button (G_ "delete")
                                             ;; `~s' writes a double-quoted
                                             ;; string with its quotes and
                                             ;; backslashes escaped, which is
                                             ;; both a Scheme literal and a
                                             ;; JavaScript one: an address a
                                             ;; deployment stores is data, and
                                             ;; a single quote in it must not
                                             ;; be able to end the question a
                                             ;; browser is asked.
                                             #:on-click (format #f
                                                                "return confirm(~s)"
                                                                (format #f
                                                                        "~a: ~a"
                                                                        address
                                                                        (G_
                                                                         "are you sure you want to delete this user?")))
                                             #:type 'submit
                                             ;; The red end of the palette, both
                                             ;; themes of it: a filled button
                                             ;; whose label clears the fill,
                                             ;; which is the pair the primary
                                             ;; action wears on the green ramp.
                                             #:background '(bg-redwood-700
                                                            dark:bg-redwood-300)
                                             #:color '(text-stone-100
                                                       dark:text-onyx-900)
                                             #:hover-background '(hover:bg-redwood-900
                                                                  dark:hover:bg-redwood-100)))))
           ,(dl (list (dt (G_ "id")
                          #:color muted-ink)
                      (dd (terminal-code id)
                          #:color prose-ink
                          #:dd-classes '(py-2 px-2 font-mono))
                      (dt (G_ "permissions")
                          #:color muted-ink)
                      (dd (permission-terms G_
                                            (permissions-of-column (assq-ref u
                                                                             'permissions)))
                          #:color prose-ink
                          #:dd-classes '(py-2 px-2 font-mono)))
                #:dl-classes '(flex flex-col gap-1))))))

(define* (users-page G_
                     #:key users)
  (html-template G_
                 #:title (format #f "byggsteg - ~a"
                                 (G_ "user management"))
                 #:path "/users/manage"
                 #:robots "noindex, nofollow"
                 #:is-logged-in #t
                 #:body `((div (@ (class ,(page-body-class)))
                               ,(terminal-heading (G_ "User management")
                                                  #:tag 'h2)
                               (div (@ (class ,(mk-class '(flex flex-row
                                                                  flex-wrap
                                                                  items-center
                                                                  justify-between
                                                                  gap-4 my-2))))
                                    (em (format #f "~a: ~a"
                                                (G_ "accounts")
                                                (length users))
                                        #:color prose-ink)
                                    (div (@ (class ,(mk-class '(flex flex-row
                                                                      flex-wrap
                                                                      items-center
                                                                      gap-4))))
                                         (a (@ (href "/me"))
                                            ,(terminal-icon-button #:icon 'user
                                                                   #:content
                                                                   (G_
                                                                    "back to me")))
                                         (a (@ (href "/users/new"))
                                            ,(terminal-icon-button #:icon 'user-plus
                                                                   #:content
                                                                   (G_
                                                                    "new user")))))
                               ,@(if (null? users)
                                     (list `(div (@ (class ,(terminal-frame-class
                                                             #:extra (append panel-body-classes
                                                                             '(my-2 sm:my-4)))))
                                                 ,(em (G_
                                                       "no accounts yet: make the first one")
                                                      #:color prose-ink)))
                                     (map (lambda (u)
                                            (render-user G_ u)) users))))))

;; What a password is read against while it is being typed.
;;
;; The numbers the meter counts by are the deployment's -- `minimum-password-length'
;; and `minimum-password-kinds' -- and the prose it shows is the same list the
;; page draws below it, so a change to the rules is a change to both the form and
;; the endpoint that takes it.  Only the reading of them is written again here,
;; in the browser: a form that had to ask the server how the password it holds is
;; doing would be a form that answers a page too late to be any use.  What the
;; meter says is a courtesy, and the submission is what decides.
;;
;; The reading itself is a script of the deployment's own (`resources/js/
;; password-strength.ts'), compiled and checked like every other script a page
;; runs; what the page hands it is this configuration, as JSON in a `script'
;; element of a type no browser executes -- the one place a translated word and
;; a deployment's number can travel.  A `<` is escaped because a JSON document
;; sits inside an element whose text ends at the first `</script>'.
(define (password-strength-config-json G_)
  (string-replace-substring
   (scm->json-string
    `(("minimumLength" . ,minimum-password-length)
      ("minimumKinds" . ,minimum-password-kinds)
      ("passphraseLength" . ,passphrase-length)
      ("captions" . (("empty" . ,(G_ "empty"))
                     ("weak" . ,(G_ "weak"))
                     ("fair" . ,(G_ "fair"))
                     ("good" . ,(G_ "good"))
                     ("strong" . ,(G_ "strong"))))
      ("missing" . (("length" . ,(G_ (assq-ref password-rules
                                                'length)))
                    ("variety" . ,(G_ (assq-ref password-rules
                                                 'variety)))
                    ("repetition" . ,(G_ (assq-ref password-rules
                                                    'repetition)))))
      ("needs" . ,(G_ "a password needs"))))
   "<" "\\u003c"))

(define* (password-strength-meter G_)
  "The rules a new password is read against, and a meter reading it as it is typed."
  `((div (@ (class ,(mk-class '(my-4 flex flex-col gap-2 max-w-prose))))
         (div (@ (class ,(mk-class '(flex flex-row flex-wrap items-center
                                          gap-3))))
              (span (@ (class ,(mk-class '(text-sm font-bold))))
                    ,(G_ "password strength"))
              ;; The reading in words as well as in bars: a meter that can only
              ;; be read by its colours is a meter half the readers cannot read.
              (span (@ (class ,(mk-class '(text-sm)))
                       (id "password-strength-reading"))
                    ,(G_ "empty"))
              (div (@ (class ,(mk-class '(flex flex-row gap-1))))
                   ,@(map (lambda (n)
                            `(span (@ (class ,(mk-class '(h-2 w-8 bg-stone-300
                                                          dark:bg-onyx-700)))
                                      (id ,(format #f
                                                   "password-strength-bar-~a"
                                                   n))) ""))
                          (iota 4))))
         (div (@ (class ,(mk-class '(text-sm)))
                 (id "password-strength-missing")) "")
         (ul (@ (class ,(mk-class '(text-sm flex flex-col gap-1))))
             ,@(map (lambda (rule)
                      `(li ,(format #f "~a: ~a"
                                    (G_ "a password needs")
                                    (G_ (cdr rule))))) password-rules))
         (script (@ (type "application/json")
                    (id "password-strength-config"))
                 ,(password-strength-config-json G_))
         (script (@ (type "text/javascript")
                    (defer "")
                    (src ,(asset-url "/js/password-strength.js"))) ""))))

;;; ====== The page a reset link opens ======
;;;
;;; REJECTED is the reason the last submission came back -- `weak' or `mismatch'
;;; -- and #f on a first visit.  Saying it is what makes retrying possible at
;;; all: a reader sent back to the same form with no explanation types the same
;;; password again.  The two fields ask a browser for a new password, so that a
;;; password manager offers one rather than the current one, and the address the
;;; link names is shown and not resubmitted -- the token is the whole of what the
;;; submission carries.

(define* (reset-password-page G_
                              #:key token email (rejected #f))
  (let* ((rejection (cond
                      ((equal? rejected "mismatch")
                       (G_ "the two passwords you typed are not the same"))
                      ((equal? rejected "weak")
                       (G_
                        "that password is too easy to guess, so it was not accepted; the rule below is what it has to pass"))
                      (else #f))))
    (html-template G_
                   #:title (format #f "byggsteg - ~a"
                                   (G_ "Reset your password"))
                   #:path "/password/reset"
                   ;; The page is reached by a one-time link in a mail; a crawler
                   ;; that wanders in would be resetting nothing.
                   #:robots "noindex, nofollow"
                   #:is-logged-in #f
                   #:body `((div (@ (class ,(page-body-class)))
                                 ,(terminal-heading (G_ "Reset your password")
                                                    #:tag 'h2)
                                 ,(sub-h3 (format #f "~a: ~a"
                                                  (G_
                                                   "perform a password reset for")
                                                  (text-from-db email))
                                          #:color prose-ink)
                                 (form (@ (method POST)
                                          (action "/password/do-reset"))
                                       (div (@ (class ,(terminal-frame-class
                                                        #:extra
                                                        (append
                                                         panel-body-classes
                                                         '(my-2
                                                           sm:my-4
                                                           max-w-prose)))))
                                            (input (@ (hidden true)
                                                      (name reset-token)
                                                      (value ,token)) "")
                                            ;; A submission that came back is
                                            ;; announced, not silently repeated:
                                            ;; the reader is owed the reason
                                            ;; while they retype.
                                            ,@(if rejection
                                                  `((p (@ (role alert)
                                                          (class ,(mk-class
                                                                   (append
                                                                    '(font-bold)
                                                                    job-failed-face))))
                                                        ,rejection))
                                                  '())
                                            ,(terminal-input #:label (G_
                                                                      "new password")
                                                             #:name
                                                             "new-password"
                                                             #:value ""
                                                             #:type 'password
                                                             #:required #t
                                                             #:autocomplete
                                                             "new-password")
                                            ,(terminal-input #:label (G_
                                                                      "confirm password")
                                                             #:name
                                                             "confirm-password"
                                                             #:value ""
                                                             #:type 'password
                                                             #:required #t
                                                             #:autocomplete
                                                             "new-password")
                                            ,(password-strength-meter G_)
                                            (em (G_
                                                  "this link is worth a week, and sets one password: following it again after the password is chosen changes nothing")
                                                #:color muted-ink)
                                            (div ,(terminal-submit-button (G_
                                                                           "reset"))))))))))

(define (make-permission-checkbox p)
  ;; The label a permission is read under is the console's own field label
  ;; (`label-face'), which hygguile's own would otherwise draw in the
  ;; framework's grey -- `dark:text-stone-300', a near-white on the phosphor
  ;; screen.
  `((div ,(input #:type 'checkbox
                 #:input-flex-css '(my-2 flex flex-row gap-1)
                 #:label-css label-face
                 #:label (format #f "~a" p)
                 #:name (format #f "~a" p)))))

(define (back-to-management G_)
  "The way back to the list of accounts, which every account form offers."
  `(a (@ (href "/users/manage"))
      ,(terminal-icon-button #:icon 'user-switch
                             #:content (G_ "back to user management"))))

(define* (new-user-page G_)
  (html-template G_
                 #:title (format #f "byggsteg - ~a"
                                 (G_ "new user"))
                 #:path "/users/new"
                 #:robots "noindex, nofollow"
                 #:is-logged-in #t
                 #:body `((div (@ (class ,(page-body-class)))
                               (div ,(terminal-heading (G_ "New User")
                                                       #:tag 'h2))
                               (div (@ (class ,(mk-class '(my-2))))
                                    ,(back-to-management G_))
                               (div (@ (class ,(terminal-frame-class #:extra (append
                                                                              panel-body-classes
                                                                              '
                                                                              (flex
                                                                               flex-col
                                                                               gap-4
                                                                               my-4
                                                                               sm:my-6)))))
                                    (form (@ (method POST)
                                             (action "/users/new"))
                                          (div ,(terminal-input #:label (G_
                                                                         "username")
                                                                #:name 'username
                                                                #:required #t))
                                          (div ,(terminal-input #:label (G_
                                                                         "email")
                                                                #:name 'email
                                                                #:type 'email
                                                                #:required #t))
                                          ;; An account is made without a password:
                                          ;; the person it is for chooses their
                                          ;; own, from the link this sends them.
                                          (div (@ (class ,(mk-class '(text-sm
                                                                      max-w-prose))))
                                               ,(G_
                                                 "the account is created without a password, and a link to set one is sent to the address above"))
                                          (div (@ (class ,(mk-class '(my-6))))
                                               ,(sub-h4 (G_ "user permissions")
                                                        #:color prose-ink)
                                               (div (@ (class ,(mk-class '(flex
                                                                           flex-col
                                                                           gap-1))))

                                                    ,(map
                                                      make-permission-checkbox
                                                      all-permissions))
                                               (div ,(terminal-submit-button (G_
                                                                              "create"))))))))))

(define* (make-edit-permission-checkbox p
                                        #:key label
                                        name
                                        (type 'checkbox)
                                        (checked #f)
                                        (input-css (append '(p-3 max-w-prose
                                                                rounded-none
                                                                border-asparagus-700/75
                                                                dark:border-asparagus-900/75
                                                                bg-stone-100/75
                                                                dark:bg-onyx-700/50
                                                                backdrop-blur-sm
                                                                border
                                                                font-mono
                                                                shadow-md)
                                                           prose-ink))
                                        (label-css (append '(text-md font-bold)
                                                           prose-ink))
                                        (input-flex-css '(my-2 flex flex-row
                                                               gap-1)))
  
  `((div (@ (class ,(mk-class input-flex-css)))
         (label (@ (class ,(mk-class label-css))
                   (for ,name))
                ,label)
         (input (@ (class ,(mk-class input-css))
                   (name ,name)
                   ,(if checked
                        '(checked "")
                        '(not-checked ""))
                   (type ,(symbol->string type))) ""))))

(define* (edit-user-page G_ u)
  (html-template G_
                 #:title (format #f "byggsteg - ~a"
                                 (G_ "edit user"))
                 #:path (format #f "/users/edit/~a"
                                (assq-ref u
                                          'id))
                 #:robots "noindex, nofollow"
                 #:is-logged-in #t
                 #:body `((div (@ (class ,(page-body-class)))
                               (div ,(terminal-heading (G_ "Edit User")
                                                       #:tag 'h2))
                               (div (@ (class ,(mk-class '(my-2))))
                                    ,(back-to-management G_))
                               (div (@ (class ,(terminal-frame-class #:extra (append
                                                                              panel-body-classes
                                                                              '
                                                                              (flex
                                                                               flex-col
                                                                               gap-4
                                                                               my-4
                                                                               sm:my-6)))))
                                    (form (@ (method POST)
                                             (action ,(format #f
                                                       "/users/edit/~a"
                                                       (assq-ref u
                                                                 'id))))
                                          (div ,(terminal-input #:label (G_
                                                                         "username")
                                                                #:value (text-from-db
                                                                         (assq-ref
                                                                          u
                                                                          'username))
                                                                #:name 'username
                                                                #:required #t))
                                          (div ,(terminal-input #:label (G_
                                                                         "email")
                                                                #:name 'email
                                                                #:value (text-from-db
                                                                         (assq-ref
                                                                          u
                                                                          'email))
                                                                #:type 'email
                                                                #:required #t))
                                          (div (@ (class ,(mk-class '(my-6))))
                                               ,(sub-h4 (G_ "user permissions")
                                                        #:color prose-ink)
                                               (div (@ (class ,(mk-class '(flex
                                                                           flex-col
                                                                           gap-1))))

                                                    ,(map (lambda (p)
                                                            (make-edit-permission-checkbox
                                                             p
                                                             #:label (symbol->string
                                                                      p)
                                                             #:name p
                                                             #:checked (and (memq
                                                                             p
                                                                             (permissions-of-column
                                                                              (assq-ref
                                                                               u
                                                                               'permissions)))
                                                                            #t)))
                                                          all-permissions))
                                               (div ,(terminal-submit-button (G_
                                                                              "edit"))))))))))
