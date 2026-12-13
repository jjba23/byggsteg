;;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

;;; The vocabulary of byggsteg's ACL.
;;;
;;; The names below are the whole of it: what a session may do is a list of
;;; these, held in the token its account was signed in with, and every guard and
;;; every page that draws a form asks the same question of that list.  Keeping
;;; them in one place is what makes an eighth permission a change here rather
;;; than a search for the places that stopped agreeing.
;;;
;;; The column an account's permissions are kept in is read and written here too,
;;; because three callers write it -- the user-management form, the bootstrap
;;; that makes the first account, and the JSON API -- and five read it.  Its
;;; format is a Scheme list as text, and it is read as data: the column decides
;;; what its holder may do, so reading it must never be able to run anything.

(define-module (byggsteg permissions)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:export (all-permissions may? permissions-of-column permissions->column))

;; Every permission byggsteg checks, in the order the user-management form lists
;; them.  An account holding all seven can do everything there is to do,
;; including handing them to somebody else: `byggsteg:modify-permissions' is
;; what makes a super user a super user, which is why it is one of them rather
;; than a rank above them.
(define all-permissions
  '(byggsteg:job-create byggsteg:job-delete
                        byggsteg:profile-create
                        byggsteg:profile-delete
                        byggsteg:user-create
                        byggsteg:user-delete
                        byggsteg:modify-permissions))

(define (may? permissions permission)
  "Whether a session holding PERMISSIONS may do what PERMISSION allows.

Asked of a session rather than of a user, because that is where permissions
live: a token carries the ones its account had when it was minted, so an account
whose permissions were changed keeps the ones it signed in with until it signs
in again.  A session that holds nothing -- a visitor who never signed in, or one
whose token this deployment cannot read -- is answered #f rather than an error,
since `nothing' is an answer to the question."
  (if (member permission permissions) #t #f))

;;; ====== The permissions column ======

;; The column holds the list as Scheme data -- `(byggsteg:job-create ...)' -- and
;; `read' is the reader and `eval-string' is not.  Rows written before this
;; change carry a quasiquote in front of the list, which `read' sees as the inert
;; datum it is, so the wrapper is unwrapped rather than refused: a deployment
;; upgrading does not lose anyone their grants to the change.

(define (datum-head datum)
  "Return the first element of DATUM, or #f when it has none."
  (if (pair? datum)
      (car datum)
      #f))

(define (datum-second datum)
  "Return the second element of DATUM, or the empty list when there is none."
  (if (and (pair? datum)
           (pair? (cdr datum)))
      (cadr datum)
      '()))

(define (permissions-of-column value)
  "The permissions an account's column holds, as the symbols they name.

The column holds the list as Scheme source -- that is what a sign-in reads back
out of it to put in a token -- so it is read the way a sign-in reads it, with
`read' and never with `eval-string': the column decides what its holder may do,
and reading it must not be able to run anything.

What comes out is filtered against the vocabulary of the ACL, so a row that was
written by hand, or written before a permission was renamed, reads as the
permissions it really names and no others: an account whose row carries
something that is not a permission is not thereby an account that holds it."
  (if (or (not (string? value))
          (string=? value ""))
      '()
      (let ((datum (catch #t
                          (lambda ()
                            (read (open-input-string value)))
                          (lambda (key . args)
                            #f))))
        (let ((held (cond
                      ((eq? (datum-head datum)
                            'quasiquote)
                       (datum-second datum))
                      ((list? datum) datum)
                      (else '()))))
          (filter (lambda (permission)
                    (and (symbol? permission)
                         (member permission all-permissions)))
                  held)))))

(define (permissions->column permissions)
  "PERMISSIONS, a list of names, as the permissions column holds them.

The one writer of that format, so the user-management form, the bootstrap that
makes the first account, the JSON API and the sign-in that reads it back all
agree.  A caller may hold its names as strings -- a client of the API writes
them so -- and they are written as the symbols the reader answers."
  (format #f "`~s"
          (map (lambda (permission)
                 (if (symbol? permission) permission
                     (string->symbol permission)))
               permissions)))

