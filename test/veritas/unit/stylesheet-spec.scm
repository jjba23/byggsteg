;; byggsteg - the CI/CD orchestrator you can read, run and replace
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;;
;;; The stylesheet a page links, and whether it is the pruned one.
;;;
;;; `pub/css/byggsteg.olive.min.css' is generated: `maak olive-css' fetches the
;;; release stylesheet Olive CSS ships for this project and prunes it to the
;;; classes the sources name.  The file is checked in because it is what an
;;; instance serves, so it is also a file that can be forgotten -- a stylesheet
;;; left as the generator wrote it is four megabytes a page waits for, which is
;;; what this suite is here to notice.
;;;
;;; The prune is only as good as the names it is given, and a page is drawn with
;;; more of them than its own views write: a face is a quoted list defined
;;; beside the face that hands it on, a script assigns a class by name, and the
;;; components under the page add faces of their own.  A name the prune did not
;;; hear is a rule the page is served without -- a panel with no ground, prose
;;; with no ink -- which no amount of reading the sheet can show.  So the last
;;; reading below is of a page that was really drawn, and every class on it has
;;; to be answered by a sheet this deployment serves.
;;;
;;;
;;; Code:

(define-module (veritas unit stylesheet-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support deployment)
  #:use-module (ice-9 textual-ports)
  #:use-module (ice-9 regex)
  #:use-module (srfi srfi-1)
  #:use-module (byggsteg olive-css)
  #:use-module (byggsteg html)
  #:use-module (byggsteg permissions)
  #:use-module (app views about)
  #:use-module (app views me)
  ;; `sxml->xml-string' is Artanis' own writer, the one `(:mime rc ...)' puts a
  ;; controller's page through, so the page read below is the one a reader gets.
  #:use-module (artanis utils)
  ;; `escape-class-name' is the spelling a stylesheet gives a class, which is
  ;; what `defines-class?' is asked about; the markup writes the other one.
  #:use-module (olive-css tree-shaking)
  #:export (spec))

(define sheet
  (call-with-input-file stylesheet-file
    get-string-all))

;;; ====== A page that was really drawn ======

;; The about page is the console's chrome and a page of prose: it goes through
;; the same head, the same bar, the same glass and the same components every
;; other page does, so the names on it are the names a reader's browser is
;; handed.  It is drawn as this project's own deployment (see `(veritas support
;; deployment)'), which is the page a fresh clone serves.
(define (a-page-of-the-console)
  (as-an-unnamed-deployment
   (lambda ()
     (sxml->xml-string (about-document (lambda (string)
                                         string))))))

;;; The pages about accounts are drawn too.  They are what an administrator
;;; spends their time on and what a change to a form reaches first, and a class
;;; only they wear is still a class a reader is served -- the stylesheet is
;;; pruned from the names the sources spell, and a name this suite never draws
;;; is a rule nobody notices is missing.

(define (an-account-row)
  `((id . "spec-account")
    (username . "spec-reader")
    (email . "spec@example.org")
    (password . "")
    (salt . "")
    (permissions unquote
                 (permissions->column '(byggsteg:job-create
                                        byggsteg:job-delete)))))

(define (the-account-pages)
  (let ((G_ (lambda (string) string))
        (user (an-account-row))
        (token '((owner-id . "spec-account")
                 (owner-permissions byggsteg:job-create byggsteg:job-delete)
                 (token-expires-at . 1792692817))))
    (apply string-append
           (map (lambda (page)
                  (as-an-unnamed-deployment
                   (lambda ()
                     (sxml->xml-string (page)))))
                (list (lambda ()
                        (me-page G_
                                 #:user user
                                 #:token token
                                 #:is-logged-in #t))
                      (lambda ()
                        (users-page G_
                                    #:users (list user)))
                      (lambda ()
                        (new-user-page G_))
                      (lambda ()
                        (edit-user-page G_ user))
                      (lambda ()
                        (reset-password-page G_
                                             #:token "spec-token"
                                             #:email "spec@example.org"
                                             #:rejected "mismatch")))))))

(define (classes-of markup)
  "The class names MARKUP is drawn with, as its `class' attributes write them."
  (delete-duplicates (append-map (lambda (match)
                                   (string-split (match:substring match 1)
                                                 #\space))
                                 (list-matches "class=\"([^\"]*)\""
                                               markup))
                     string=?))

;; Every sheet the document links or inlines, which is what a class is answered
;; by: the utility sheet, the typography, the icon font, and hygguile's own
;; companion sheet (which the page carries inline, so it is not a file here).
(define (served-sheets)
  (apply string-append
         (map (lambda (name)
                (call-with-input-file (string-append "pub/css/" name)
                  get-string-all))
              '("byggsteg.olive.min.css" "fonts.css" "phosphor.css"))))

;; The names a page wears that the utility sheet does not own: hygguile's own
;; classes (its companion sheet dresses them), the icon font's, and the one
;; class of the framework's own styling of a script-only control.
(define (answered-beside-the-utilities? class)
  (or (string-prefix? "hg-" class)
      (string-prefix? "ph" class)
      (string=? class "js-only")))

(define (unanswered-classes)
  "The class names a drawn page carries that no sheet it serves answers."
  (let ((sheets (served-sheets)))
    (remove (lambda (class)
              (or (string-null? class)
                  (answered-beside-the-utilities? class)
                  (defines-class? sheets (escape-class-name class))))
            (classes-of (string-append (a-page-of-the-console)
                                       (the-account-pages))))))

(define stylesheet-suite
  (suite "The stylesheet the pages read"
         (test "it is the pruned file, not the generated one"
               (assert-true (< (string-length sheet) 200000)
                            #:name "a page waits for kilobytes, not megabytes")
               (assert-true (> (string-length sheet) 1000)
                            #:name "and it is a stylesheet, not an empty file"))
         (test "it answers for the classes a page is painted with"
               (assert-true (defines-class? sheet "flex")
                            #:name "the layout a page is built with")
               (assert-true (defines-class? sheet "text-md")
                            #:name "and the type it is set in"))
         (test "the views ask for no opacity step the framework lacks"
               ;; `unsupported-steps' reads the release stylesheet, which a
               ;; build leaves in /tmp; without it the build's own report is the
               ;; guard, so the test says nothing rather than guessing.
               (assert-true (if (file-exists? shipped-stylesheet)
                                (null? (unsupported-steps))
                                #t)
                            #:name "every step a view names exists"))
         (test "a page the components drew is answered by the sheet it serves"
               #:shuffle? #f
               (assert-empty #:name
                "every class on the page is a rule, or a name the page dresses itself"
                #:got (unanswered-classes)))))

(define (spec)
  (veritas-run stylesheet-suite))
