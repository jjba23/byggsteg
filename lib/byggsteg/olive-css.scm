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
;;; A class is named in more shapes than a call to `mk-class' can show.  A face
;;; is a quoted list defined beside the component that hands it on, a script
;;; assigns one by name, a view appends one to a string, and the component
;;; library the pages are built with writes faces of its own above them.  A name
;;; the scan does not hear is a rule the page is served without -- a panel with
;;; no ground, prose with no ink -- and nothing about the pruned file says so.
;;;
;;; So the scan does not try to parse those shapes: it reads every word its
;;; sources are written with, and the release stylesheet decides which of them
;;; are classes.  A word the release does not define -- a command, an id, a word
;;; of prose -- is not a utility and costs nothing, and a name defined anywhere
;;; the sources spell it is kept.
;;;
;;; The trees read are the views and the code that feeds them (`app', `lib'),
;;; the scripts the pages run and the TypeScript they are compiled from
;;; (`pub/js', `resources/js'), and the component library the pages are built
;;; with, found on the load path rather than named by a store path: the release
;;; a build loads is the one whose faces the pages wear.
;;;
;;; One place knows the files fetched and written and the scan between them, so
;;; the build script and its test cannot drift.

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

;;; The trees a page is rendered from -- the views, and the code that feeds
;;; them -- which is also what the report about undefined names is taken from.
(define view-directories
  '("app" "lib"))

;;; Every tree a class is written in: the views and their code, the scripts the
;;; pages run and the TypeScript they are compiled from, and the component
;;; library whose faces they wear.
(define scan-directories
  '("app" "lib" "pub/js" "resources/js"))

;;; The files those trees are read as.  A view is a `.scm', a script a `.js', its
;;; source a `.ts', and a template a deployment adds later is the suffixes its
;;; own page carries.
(define scanned-suffixes
  '(".scm" ".sld" ".sls" ".sxml" ".html" ".js" ".ts"))

;;; What the scan answered, once it has been asked: see `named-classes'.
(define scan-cache
  (make-hash-table))

;;; A class name, as the word of a source is spelled: the characters a utility
;;; is written with and nothing else.  Read out of the middle of a line -- from
;;; `'bg-stone-300', from `href="/logs"' -- the scan does not have to know which
;;; quote or bracket the name stands inside.
(define (class-word-character? character)
  (or (char-alphabetic? character)
      (char-numeric? character)
      (memv character '(#\- #\_ #\@ #\: #\. #\/ #\%))))

;;; Every word a file is written with is added to a table rather than kept in a
;;; list: the words number in the thousands and repeat in every file, and a
;;; table answers "already read" in one step where a list would be walked.
(define (read-classes-into! table file)
  "Add every class-shaped word FILE is written with to TABLE, escaped for CSS.

The words are escaped the way a stylesheet selector escapes them
(`hover\\:bg-white'), because that is the form the pruner compares a rule's
class with.  The text is read by hand rather than by a regular expression on a
moving start index: the sum of such searches is quadratic in the file's length."
  (let* ((text (call-with-input-file file get-string-all))
         (size (string-length text)))
    (let loop
      ((from 0))
      (let ((start (string-index text class-word-character? from)))
        (when start
          (let run
            ((end start))
            (if (and (< end size)
                     (class-word-character? (string-ref text end)))
                (run (+ end 1))
                (begin
                  (hash-set! table (escape-class-name (substring text start end)) #t)
                  (loop end)))))))))

(define (component-library-directory)
  "The installed source of the component library the pages are built with.

It is found on the load path rather than named by a store path: the release a
build loads is the one whose faces the pages wear, so a pin that moves takes
the scan with it.  A build without the library on its path cannot read those
faces, and a sheet written from it would be a page drawn without them, so it is
an error rather than an empty answer."
  (let ((module (%search-load-path "hygguile/hygguile.scm")))
    (or (and module
             ;; A profile's directories are symbolic links into the store, and
             ;; the walk below does not follow a link it is handed as its root,
             ;; so the directory read is the one the link names.
             (canonicalize-path (dirname module)))
        (error "the component library the pages are built with is not on the load path"))))

(define (read-tree-into! table directory)
  "Add every class-shaped word the sources under DIRECTORY are written with.

The framework's walker is used, so a checkout's own hidden directories are left
alone and the files `scanned-suffixes' names are the ones read."
  (file-system-fold
   (lambda (path stat result)
     (not (string-prefix? "." (basename path))))
   (lambda (path stat result)
     (when (any (lambda (suffix)
                  (string-suffix? suffix path))
                scanned-suffixes)
       (read-classes-into! table path))
     result)
   (lambda (path stat result) result)
   (lambda (path stat result) result)
   (lambda (path stat result) result)
   (lambda (name stat errno result)
     ;; A tree that cannot be read is a sheet written without the classes in
     ;; it, which is a page served without them: the build stops here instead.
     (error "cannot read a source the stylesheet is pruned from" name
            (strerror errno)))
   #t
   directory))

(define (classes-in trees key)
  "Every class-shaped word the sources under TREES are written with.

Read once and remembered under KEY, because the prune and the reports beside it
all ask for the same trees and the scan reads every source there is."
  (or (hash-ref scan-cache key)
      (let ((table (make-hash-table)))
        (for-each (lambda (directory)
                    (read-tree-into! table directory))
                  trees)
        (let ((classes (hash-map->list (lambda (class present) class) table)))
          (hash-set! scan-cache key classes)
          classes))))

(define (named-classes)
  "Every class-shaped word the sources and the components are written with.

The component library the pages wear is read beside this project's own trees:
the classes it names in its code are classes a page is drawn with, and a sheet
pruned without them is a page served without them."
  (classes-in (append scan-directories
                      (list (component-library-directory)))
              'named))

(define (own-classes)
  "Every class-shaped word this project's own trees are written with.

The component library is left out here, and the reason is the one that keeps
`named-classes' broad: a library's sources are prose as well as code -- its
docstrings describe the shapes a media component accepts, its stylesheet
comments talk about logical properties -- and a report on what this project asked
for is no business of a word of the library's prose.  The prune above still reads
the library; it is the reports below that are read of this project alone."
  (classes-in scan-directories 'own))

;;; The narrower reading, kept for the report a build prints rather than for the
;;; prune: the classes a view declares as a quoted list in a class call, and the
;;; SXML attributes beside it.  The broad reading above cannot tell a class from
;;; a word of prose, so reading it as the list of names a page asks for would
;;; drown the handful that matter; here a name too many is the failure, and the
;;; prune is where a name too few is.
(define (declared-classes)
  "The classes the views declare in a class call or an SXML attribute."
  (delete-duplicates (append-map (lambda (directory)
                                   (parameterize ((scan-mode 'scheme))
                                     (scan-used-classes directory)))
                                 view-directories)))

(define (defines-class? sheet class)
  "True when SHEET selects on CLASS, in a rule or in a state of one.

A stylesheet writes the name after a dot and then ends the selector, carries a
state or a combinator after it, or lists another selector beside it, so the name
is looked for at one of those boundaries: `.p-2' opening a rule and `.p-2,' in a
list of them are rules, while `.p-24' is a longer name that merely starts the
same way."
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

;;; A selector writes a class as a dot and a name.  The name is spelled with
;;; letters, digits, a dash and an underscore; everything else the name carries
;;; -- the `:' of a state, the `/` of an opacity step -- is escaped with a
;;; backslash, and an unescaped one of those ends the name and begins the next
;;; part of the selector (`:hover{`, `,@`).
(define (class-name-character? character)
  (or (char-alphabetic? character)
      (char-numeric? character)
      (memv character '(#\- #\_))))

(define (class-name-end sheet from)
  "The index just past the class name that begins at FROM in SHEET.

A backslash escapes the character after it, so the pair is part of the name
whatever the second one is: `\\:`, `\\/`, `\\%` and `\\@` are how a selector
spells a name that has one of those."
  (let loop
    ((end from))
    (let ((size (string-length sheet)))
      (cond
        ((>= end size)
         end)
        ((char=? (string-ref sheet end) #\\)
         (loop (min size (+ end 2))))
        ((class-name-character? (string-ref sheet end))
         (loop (+ end 1)))
        (else end)))))

(define (class-names-in-sheet sheet)
  "Every class name SHEET selects on, as a table to look a name up in.

Read in one pass rather than by asking `defines-class?' about each of the
thousands of words a source is written with: that walk would read four
megabytes of stylesheet once per word, and a build waits for it.  One pass over
the same four megabytes answers every word at once.

The pass reads the name by hand rather than with a regular expression on a
moving start index, because each such search may begin at the front of the
sheet again and the sum is quadratic in its length."
  (let ((table (make-hash-table)))
    (let loop
      ((from 0))
      (let ((dot (string-index sheet #\. from)))
        (if (not dot)
            table
            (let ((end (class-name-end sheet (+ dot 1))))
              (when (> end (+ dot 1))
                (hash-set! table (substring sheet (+ dot 1) end) #t))
              (loop end)))))))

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
  "The names the views declare that no stylesheet in `pub/css/' defines.

Read from the narrow scan: a name here is one a view meant as a class -- a hook
of hygguile's, an icon, a name that should have been a face and was written as a
word -- rather than a word of prose the broad scan also saw."
  (let ((sheet (sheet-text)))
    (remove (lambda (class)
              (defines-class? sheet class))
            (declared-classes))))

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

(define (scanned-classes)
  "The classes this project names that the release stylesheet defines.

The broad scan reads every class-shaped word its trees are written with, and
the release decides which of those are utilities: a word it does not define --
a command, an id, a word of prose -- cannot paint anything, and keeping it would
only make the count a build reports about names no page asks for.  What comes
back is escaped the way a selector spells a class."
  (let ((defined (class-names-in-sheet (release-sheet-text))))
    (filter (lambda (class)
              (hash-ref defined class))
            (named-classes))))

(define (unsupported-steps)
  "The names that ask for an opacity step the release does not generate.

They are the ones worth failing on: the class without its step is in the release
stylesheet (`bg-x-500' is), so the view meant a tint of a colour the framework
knows by a step it does not have -- one of 1, 5, 10, 25, 50, 75, 90 and 95.  The
pruned sheet cannot answer this: a step nobody asked for is a rule the prune
dropped.  The reading is taken of every name this project's own trees carry
rather than of `scanned-classes', because a step the release does not generate is
exactly a name the release does not define, and that is the one kind of miss this
check exists for; the component library's trees are left out of it, since a word
of its prose is not a step this project asked for."
  (let ((sheet (release-sheet-text)))
    (filter (lambda (class)
              (let ((base (without-opacity-step class)))
                (and (string-index class #\/)
                     (> (string-length base) 0)
                     (defines-class? sheet base)
                     (not (defines-class? sheet class)))))
            (own-classes))))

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
