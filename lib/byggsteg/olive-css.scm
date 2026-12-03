;; byggsteg - the CI/CD orchestrator you can read, run and replace
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; The stylesheet the pages read, and how it is kept to the classes they use.
;;;
;;; Olive CSS generates every utility a page could ask for and cannot know which
;;; ones this site does, so the release stylesheet is almost four megabytes of
;;; rules and a page reads a few hundred of them.  The pruner keeps the rules
;;; whose classes appear in the sources, and what it writes is what the pages
;;; link -- kilobytes rather than megabytes.
;;;
;;; The views hand their classes to `mk-class' as quoted symbol lists, so the
;;; scan reads sources rather than rendered pages: the `scheme' mode follows
;;; every `(mk-class '(...))' argument, and the SXML attributes beside it.  It
;;; reads `app' and `lib', the two directories a page is rendered from, one call
;;; each, rather than the whole checkout: the built manual, the vendored node
;;; modules and a saved page under a dot directory all name classes no page asks
;;; for.
;;;
;;; One place knows the file fetched, the file written and the scan between
;;; them, so the build script and its test cannot drift.

(define-module (byggsteg olive-css)
  #:declarative? #t
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (olive-css tree-shaking)
  #:export (shipped-stylesheet
            stylesheet
            stylesheet-file
            scan-directories
            scanned-classes
            defines-class?
            undefined-classes
            unsupported-steps
            prune-stylesheet!))

;;; Where `maak olive-css' put the stylesheet the Olive CSS release ships for
;;; this project.  It is a temporary file: what the site serves is the pruned
;;; one, and it is checked in.
(define shipped-stylesheet
  "/tmp/byggsteg.olive.full.css")

;;; The name the pages link, and the file that name is served from.
(define stylesheet
  "css/byggsteg.olive.min.css")

(define stylesheet-file
  "pub/css/byggsteg.olive.min.css")

;;; The directories a page is rendered from: the views that write it and the
;;; code that feeds them.
(define scan-directories
  '("app" "lib"))

(define (scanned-classes)
  "The classes this project's sources name, escaped the way CSS spells them.

The two directories are read one at a time, because the pruner takes one
directory per call and the answer is their union: a class in either is a class
a page can render."
  (delete-duplicates (append-map (lambda (directory)
                                   (parameterize ((scan-mode 'scheme))
                                     (scan-used-classes directory)))
                                 scan-directories)))

(define (defines-class? sheet class)
  "True when SHEET selects on CLASS, in a rule or in a state of one.

A stylesheet writes the name after a dot and then ends the selector, carries a
state or a combinator after it, or lists another selector beside it, so the name
is looked for at one of those boundaries: `.p-2{' and `.p-2,' are rules, while
`.p-24' is a longer name that merely starts the same way."
  (let loop
    ((from 0))
    (let ((at (string-contains sheet (string-append "." class) from)))
      (cond
        ((not at)
         #f)
        ((let ((after (+ at 1 (string-length class))))
           (or (>= after (string-length sheet))
               (memv (string-ref sheet after)
                     '(#\{ #\: #\, #\space #\newline #\tab #\> #\~))))
         #t)
        (else (loop (+ at 1)))))))

(define (sheet-text)
  "Every stylesheet this instance serves, read from the tree it serves them from.

The pages link the pruned Olive sheet and the companion sheets beside it, and a
class either of them defines is answered; reading the whole directory keeps that
list from having to be written out twice."
  (apply string-append
         (map (lambda (name)
                (call-with-input-file (string-append "pub/css/" name)
                  get-string-all))
              (scandir "pub/css" (lambda (name)
                                   (string-suffix? ".css" name))))))

(define (undefined-classes)
  "The names the views ask for that no stylesheet in `pub/css/' defines."
  (let ((sheet (sheet-text)))
    (remove (lambda (class)
              (defines-class? sheet class))
            (scanned-classes))))

(define (without-opacity-step class)
  "CLASS without the `/<step>' it carries, or CLASS itself when it has none.

The names arrive escaped - `bg-x-500\\/15' - so the backslash the escape added
goes with the step."
  (let ((slash (string-rindex class #\/)))
    (cond
      ((not slash)
       class)
      ((and (> slash 0)
            (char=? (string-ref class (- slash 1)) #\\))
       (substring class 0 (- slash 1)))
      (else (substring class 0 slash)))))

(define (release-sheet-text)
  "The stylesheet the Olive CSS release ships, as `maak olive-css' fetched it."
  (call-with-input-file shipped-stylesheet
    get-string-all))

(define (unsupported-steps)
  "The names that ask for an opacity step the release does not generate.

They are the ones worth failing on: the class without its step is in the release
stylesheet (`bg-x-500' is), so the view meant a tint of a colour the framework
knows by a step it does not have -- one of 1, 5, 10, 25, 50, 75, 90 and 95.  The
pruned sheet cannot answer this: a step nobody asked for is a rule the prune
dropped."
  (let ((sheet (release-sheet-text)))
    (filter (lambda (class)
              (and (string-index class #\/)
                   (defines-class? sheet (without-opacity-step class))
                   (not (defines-class? sheet class))))
            (scanned-classes))))

(define (prune-stylesheet!)
  "Write the stylesheet the pages read, pruned to the classes they use.

Returns what `tree-shake' reports: the files it read and wrote and the number of
classes it kept.  The stylesheet it reads is `shipped-stylesheet', so a build
fetches the release first.

The scan has already run, so the prune is a `manifest' one: the classes arrive
as the names a rule carries, and `preserved-classes' takes them the way the
markup writes them -- `bg-x-500/50', not `bg-x-500\\/50' -- so they are
unescaped on the way in and escaped again by the pruner."
  (parameterize ((artifact-path "pub")
                 (scan-mode 'manifest)
                 (preserved-classes (map unescape-class-name
                                         (scanned-classes)))
                 (base-stylesheet-path shipped-stylesheet)
                 (output-css-target stylesheet-file))
    (tree-shake)))
