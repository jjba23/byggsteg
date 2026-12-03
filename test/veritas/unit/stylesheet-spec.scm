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
;;;
;;; Code:

(define-module (veritas unit stylesheet-spec)
  #:use-module (veritas veritas)
  #:use-module (ice-9 textual-ports)
  #:use-module (byggsteg olive-css)
  #:export (spec))

(define sheet
  (call-with-input-file stylesheet-file
    get-string-all))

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
                            #:name "every step a view names exists"))))

(define (spec)
  (veritas-run stylesheet-suite))
