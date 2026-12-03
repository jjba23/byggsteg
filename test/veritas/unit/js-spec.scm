;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

;;; The scripts the pages run, and where they come from.
;;;
;;; A script a page runs is a file this project compiles: `resources/js' holds the
;;; TypeScript a maintainer edits, `pub/js' the JavaScript a browser is served,
;;; and `maak js' is the step between them.  Two things go wrong without a
;;; reading of it.  A source without a compiled twin is a script no page can
;;; load, and a compiled script without a source is one nobody can change.  And a
;;; block of script written into a page is JavaScript no compiler reads -- the
;;; thing this layout exists to end -- so the pages of this project name their
;;; scripts as files, and the only `script' elements of ours that carry text are
;;; the two the browser does not execute: the page-view configuration and the
;;; structured data.
;;;
;;; What the component library inlines is the library's, not this project's: it
;;; is emitted by a call to `(hygguile ...)', which `resources/js' cannot own.
;;; The source reading below is therefore of this project's own sources, and it
;;; looks for the one shape an inline script of ours had -- a `script' whose
;;; attribute list is the type alone, with the script as its child.
;;;
;;; The compiled scripts are read for the two things a browser needs and a
;;; compiler does not: the license banner (MIT asks for the notice to travel with
;;; the copy) and the strict mode every file is written in.

(define-module (veritas unit js-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support deployment)
  #:use-module (byggsteg html)
  #:use-module (app views about)
  #:use-module (artanis utils)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 format)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

;;; ====== The two directories ======

(define source-directory "resources/js")
(define served-directory "pub/js")

(define (script-names directory suffix)
  "The names under DIRECTORY that end in SUFFIX, without the suffix."
  (map (lambda (name)
         (substring name 0 (- (string-length name)
                              (string-length suffix))))
       (scandir directory
                (lambda (name)
                  (and (string-suffix? suffix name)
                       (not (string=? name ".")))))))

(define source-scripts
  (script-names source-directory ".ts"))

(define served-scripts
  (script-names served-directory ".js"))

(define (compiled-file name)
  (string-append served-directory "/" name ".js"))

(define (read-file path)
  (call-with-input-file path get-string-all))

;;; ====== No script of this project is written into a page ======

;; The one shape an inline script of ours had: a `script' element whose attribute
;; list is the type alone, with the script as its child.  A file is named in the
;; attribute list instead, which is what every script of this project is now.
(define inline-script-opening
  "(script (@ (type \"text/javascript\"))")

(define (scheme-sources directory)
  "Every `.scm' file under DIRECTORY, as the path a reading names it by."
  (file-system-fold
   (lambda (path stat result)
     (not (string-prefix? "." (basename path))))
   (lambda (path stat result)
     (if (string-suffix? ".scm" path)
         (cons path result)
         result))
   (lambda (path stat result) result)
   (lambda (path stat result) result)
   (lambda (path stat result) result)
   (lambda (name stat errno result) result)
   '()
   directory))

(define (inline-script-sources)
  "The source files of this project that still write a script into a page."
  (let ((files (append (scheme-sources "app")
                       (scheme-sources "lib/byggsteg"))))
    (filter (lambda (path)
              (string-contains (read-file path) inline-script-opening))
            files)))

;;; ====== A page names scripts as files ======

(define (a-page-of-the-console)
  (as-an-unnamed-deployment
   (lambda ()
     (sxml->xml-string (about-document (lambda (string)
                                         string))))))

(define (script-tags markup)
  "The opening tags of every `script' element MARKUP draws."
  (map (lambda (match)
         (match:substring match 0))
       (list-matches "<script[^>]*>" markup)))

(define (tag-with-src markup src)
  "The `script' tag of MARKUP that names SRC, or #f."
  (find (lambda (tag)
          (string-contains tag (string-append "src=\"" src "\"")))
        (script-tags markup)))

(define (served-script-files markup)
  "The scripts MARKUP names by their path, as the files this deployment serves."
  (delete-duplicates
   (map (lambda (match)
          (string-append "pub" (match:substring match 1)))
        (list-matches "src=\"(/js/[^\"]+)\"" markup))
   string=?))

;;; ====== The suite ======

(define js-suite
  (suite "the scripts the pages run"
         #:shuffle? #f
         (test "every source has a compiled script, and every script a source"
               #:shuffle? #f
               (assert-equal #:name
                "resources/js and pub/js name the same scripts"
                #:expect (sort source-scripts string<?)
                #:got (sort served-scripts string<?))
               (for-each (lambda (name)
                           (assert-true (file-exists? (compiled-file name))
                                        #:name (format #f "~a is served"
                                                       (compiled-file name))))
                         source-scripts))
         (test "a compiled script carries its licence and its strict mode"
               #:shuffle? #f
               (for-each (lambda (name)
                           (let ((text (read-file (compiled-file name))))
                             (assert-true (if (string-contains text
                                                              "SPDX-License-Identifier: MIT")
                                              #t #f)
                                          #:name (format #f "~a.js carries the licence banner"
                                                         name))
                             (assert-true (if (string-contains text "\"use strict\";")
                                              #t #f)
                                          #:name (format #f "~a.js is written in strict mode"
                                                         name))))
                         served-scripts))
         (test "this project writes no script into a page"
               #:shuffle? #f
               (assert-empty #:name
                "every script of ours is a file the page names"
                #:got (inline-script-sources)))
         (test "the page names the scripts it runs, and serves them"
               #:shuffle? #f
               (let ((markup (a-page-of-the-console)))
                 (assert-true (and (tag-with-src markup "/js/theme.js") #t)
                              #:name "the theme script is a file of its own")
                 (let ((theme (tag-with-src markup "/js/theme.js")))
                   ;; The theme has to be chosen before the first paint: a
                   ;; deferred script would run after it, and the reader would
                   ;; see the dark palette flash into the light one.
                   (assert-not-contains #:name "and it is not deferred"
                                        #:expect theme
                                        #:got "defer")
                   (assert-not-contains #:name "and it is not asynchronous"
                                        #:expect theme
                                        #:got "async"))
                 (for-each (lambda (file)
                             (assert-true (file-exists? file)
                                          #:name (format #f "~a is there to be served"
                                                         file)))
                           (served-script-files markup))))))

(define (spec)
  (veritas-run js-suite))
