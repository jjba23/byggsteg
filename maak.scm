;;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

(define-module (maak)
  #:export (agents build-manual byggsteg-version-library checkout-version 
            container-check container-image container-profile container-push
            create-user default deploy deployment-db dev
            diagrams dir-install dir-uninstall docs fetch-skill fmt 
            font-file-slug fonts hot-reload hr i18n-compile i18n-compile* 
            i18n-extract* i18n-init* i18n-init-en i18n-init-es i18n-init-nl 
            i18n-merge i18n-merge* i18n-new-template i18n-update-template 
            import-production-database import-production-env init-db js js-check
            kill-server local-login migrate migrate-check olive-css production-server 
            prune-old-runs prune-tag-clones repl server slurp source-check 
            sweep-artifacts test web-font-faces version version-check 
            sync-version release)
  #:use-module (maak maak)
  ;; `scandir' is what `maak diagrams' lists the mermaid sources with.
  #:use-module (ice-9 ftw)
  #:use-module ((ice-9 rdelim) #:select (read-line))
  ;; What the release tasks read the tree with: a file that carries a copy of
  ;; the version is rewritten through a regular expression.  The DSL re-exports
  ;; the git wrappers but not the regexp procedures, so that module is named
  ;; here, and the git module is imported under a prefix so that a release's
  ;; `git' is the library's and never a task of this file.
  #:use-module (ice-9 regex)
  #:use-module ((maak git) #:prefix git:)
  ;; `filter-map' and `string-prefix?' shape the lists a task is handed -- the
  ;; files the checks read, the paths the pinned shell sets -- and are the
  ;; reference library's, not the DSL's.
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:declarative? #t)

;; ====== Maak constants ======

;; The TCP port on which the web server will listen.
(define http-port
  50002)

(define deploy-dir
  "/srv/http/jointhefreeworld.org")

;; The stylesheet the API reference is read in, served by the same host the
;; manual is published to.
(define api-docs-css-url
  "https://jointhefreeworld.org/static/css/jointhefreeworld.css")

;; The library, as dokgen is handed it.  dokgen names a module relative to the
;; parent of the root it is given, so the root is the directory the modules of
;; this library sit in -- `(byggsteg version)' is `lib/byggsteg/version.scm' --
;; and not the project root.  The Artanis web layer under `app/' is named from
;; the project root instead, and is therefore not part of this chapter.
(define library-root
  "./lib/byggsteg")

(define byggsteg-dir
  "/etc/byggsteg")

;; The file where the Byggsteg DB is located.
(define byggsteg-db
  "byggsteg.db")

;; The database the tasks act on: the file in this directory -- the one a
;; server started here uses, since `db.name' in conf/*.conf is byggsteg -- or,
;; where a deployment keeps it elsewhere, the file `BYGGSTEG_DB' names.  The
;; three tasks that touch the database read it the same way, so the database a
;; deployment makes is the database it makes users in.
(define (deployment-db)
  (let ((named (getenv "BYGGSTEG_DB")))
    (if (and named
             (positive? (string-length named))) named byggsteg-db)))

;; The file `maak container-image' writes at the root of the image: a task
;; reads it to tell that it is running inside the image, whose environment is
;; already the pinned one and which carries no Guix to ask for a shell.
(define container-marker
  "/.byggsteg-container")

(define* (environment-shell cmd-parts #:key (env '()) (verbose? #f))
  "Run CMD-PARTS in the pinned manifest shell, or directly in byggsteg's image.

On a machine with Guix the command runs inside the pinned environment of
`manifest.scm', the way every task of this project does.  The image carries
that environment and no Guix: inside it the same command runs as it stands,
which is what lets `maak migrate' and `maak create-user' be the same task on
the host and in the container."
  (if (file-exists? container-marker)
      ;; The command parts are shell words -- the tasks quote a path or a
      ;; `-c' expression for the pinned shell line -- so the image runs them
      ;; through a shell the same way, only without the Guix prefix.
      (run cmd-parts #:env env #:verbose? verbose? #:expand? #t)
      (time-machine-manifest-shell cmd-parts #:env env #:verbose? verbose?)))

;; The main copyright holders of the project.
(define copyright-holders
  '("Josep Bigorra" "Mu Lei"))

;; The path to the directory where the i18n resources are located.
(define i18n-dir
  "./sys/i18n/locale")

;; The text domain for the i18n translations.
(define i18n-textdomain
  "translate")

(define i18n-locales
  '(en_US nl_NL es_ES ja_JP))

(define hot-reload-file-types
  '(scm css js))

;; The Emacs Lisp script to run for publishing the manual, which is the
;; project's README: one document, so a reader has one place to look and the
;; two cannot come to say different things.
(define emacs-lisp-manual-publish-cmd
  '(progn (find-file "./README.org")
          (org-html-export-to-html)
          (message "finished publishing the Byggsteg manual")))

;; The SQL migrations.  Mutastructura reads this directory itself and applies
;; the files in it oldest first, as the file names sort, so this is the directory
;; rather than a shell glob.
(define migrations-dir
  "resources/migrations/sqlite")

;; ====== Maak i18n abstractions ======

(define (i18n-compile* lang)
  "Compile the translation file (.po) into a machine-readable (.mo) format

Args: lang represents the language code (e.g., en_US, nl_NL, etc.)

Use msgfmt to compile the .po file into a .mo file for the specified language
The output .mo file will be placed in the LC_MESSAGES directory under the language's folder."
  (run (list "msgfmt" "-v"
             "-o" (~ "~a/~a/LC_MESSAGES/~a.mo" i18n-dir lang i18n-textdomain)
             (~ "~a/~a/LC_MESSAGES/~a.po" i18n-dir lang i18n-textdomain))))

(define (i18n-init* lang)
  "Initialize a new translation file from a template (.pot) for a specific language.

Args: lang represents the language code (e.g., en_US, nl_NL, etc.)

Use msginit to generate a .po file from the .pot template for the specified language
The -l option sets the language, and --no-translator means no translator is pre-filled in the .po file
The generated .po file is placed in the LC_MESSAGES directory for the given language"
  (mkdir-p (~ "~a/~a/LC_MESSAGES" i18n-dir lang))
  (run (list "msginit"
             "-l" (~ "~a.UTF8" lang)
             "-o" (~ "~a/~a/LC_MESSAGES/~a.po" i18n-dir lang i18n-textdomain)
             "-i" (~ "~a/~a.pot" i18n-dir i18n-textdomain)
             "--no-translator")
       #:verbose? #t))

(define (i18n-merge* lang)
  "Merge translation updates from the template (.pot) into an existing .po file.

Args: lang represents the language code (e.g., en_US, nl_NL, etc.)

Use msgmerge to update the specified language's .po file with new translations from the template (.pot)
The -U flag updates the .po file in place
This ensures the .po file stays up-to-date with the latest changes in the template"
  (run (list "msgmerge" "-U"
             (~ "~a/~a/LC_MESSAGES/~a.po" i18n-dir lang i18n-textdomain)
             (~ "~a/~a.pot" i18n-dir i18n-textdomain))))

(define* (i18n-extract* #:key (update? #t))
  "Extract translatable strings from Scheme source files using xgettext.
Args: update? represents whether we should update a template or create a new one."
  ;; xgettext is given source globs, so the shell is asked for the file names:
  ;; `#:expand? #t' is what turns `lib/byggsteg/job/*.scm' into the files in it.
  (run (append (list "xgettext"
                     (~ "--default-domain=~a" i18n-textdomain)
                     (~ "--output=~a/~a.pot" i18n-dir i18n-textdomain)
                     "--language=Scheme" "--keyword=G_"
                     "--sort-by-file")
               (if update? (list "--join-existing") '())
               (list (~ "--copyright-holder=\"~a\""
                        (string-join copyright-holders ","))
                     (~ "--package-name=~a" i18n-textdomain)
                     "lib/byggsteg/job/*.scm"
                     "lib/byggsteg/*.scm"
                     "app/controllers/*.scm"
                     "app/views/*.scm"
                     "app/api/*.scm"
                     "ENTRY"
                     "--from-code" "UTF-8"))
       #:expand? #t
       #:verbose? #t))

;; ====== Maak tasks ======

(define (dir-install)
  "Target to prepare directories for the byggsteg project
Create the necessary directory for job cloning, if it doesn't exist
Change ownership of the byggsteg location to the current user."
  (mkdir-p (~ "~a/job-clone" byggsteg-dir))
  (run (list "chown" "-R" (or (getenv "USER") "") byggsteg-dir)))

(define (dir-uninstall)
  "Target to clean up the byggsteg installation (remove job files)
Remove all files in the byggsteg location, ignoring errors."
  (delete-file-recursively byggsteg-dir))

(define (repl)
  "Development REPL."
  (time-machine-manifest-shell
   (list "guile" "-L" "./lib" "-L" "."
         "-c" "'((@ (ares server) run-nrepl-server))'")))

(define (default)
  "Default task to be run, list available tasks."
  (list-tasks))

;; ====== The version, and its release ======
;;
;; The version is written by hand once, in lib/byggsteg/version.scm, which is
;; what `maak version' prints.  Nothing else in the tree names it: the console
;; does not say which release it is, and the Woodpecker image byggsteg's own
;; pipeline runs (the `byggsteg-woodpecker' plugin) is released on its own.  A
;; file that cannot read a Scheme module -- a spec, a manual page, a README --
;; goes in `version-sites' below, and `sync-version' writes the version into it.
;;
;; The module is loaded on demand rather than imported at the top of this file.
;; Maak puts the directory the Maak file lives in on the load path and not the
;; `lib' beside it, so an import there would stop this file loading at all --
;; every task with it -- unless each run named `-L ./lib'.  Reading the module out
;; of `./lib' is also what makes the version the checkout's: a task run by an
;; older maak, or from a shell whose load path names another byggsteg, still
;; answers for the tree it was started in.

(define version-source
  "lib/byggsteg/version.scm")

;; Each site is a file and a regular expression matching one place in it where
;; the version is written, with the version itself as the first group.  Only that
;; group is replaced, so everything around it -- a field's alignment, a page's
;; quoting, a sample's wording -- stays the file's business rather than this
;; list's.
;;
;; Nothing is listed yet: byggsteg's one reading of its version is the module
;; above.  This is the list a copy goes in, and `sync-version' rewrites whatever
;; is in it.
(define version-sites
  '())

(define (byggsteg-version-library)
  "This checkout's `(byggsteg version)' module, loaded on demand.

The load path is extended with the `lib' of the checkout rather than with one
named by the caller, so that the module these tasks read is the one the tree
holds and not one installed elsewhere."
  (unless (file-exists? version-source)
    (task-error "no ~a here; run maak from the root of a byggsteg checkout"
                #:args (list version-source)
                #:hint "Change to the root of a byggsteg checkout first."))
  (unless (member "./lib" %load-path)
    (set! %load-path (cons "./lib" %load-path)))
  (resolve-module '(byggsteg version) #:ensure #t))

(define (version)
  "Print the byggsteg version this checkout is at."
  ((module-ref (byggsteg-version-library)
               'print-version)))

(define* (checkout-version #:optional (directory "."))
  "The version the checkout in DIRECTORY is at, read from its own file.

The file is read as text rather than loaded as a module, which is what makes the
version the checkout's: the task is given a directory to work in, and the
reading has to come from there and not from whatever byggsteg a load path
happens to name."
  (let ((file (if (string=? directory ".")
                  version-source
                  (~ "~a/~a" directory version-source))))
    (unless (file-exists? file)
      (task-error "no ~a in ~a; name the checkout's root"
                  #:args (list version-source directory)
                  #:hint "Name the checkout's root as DIRECTORY."))
    (let ((found (string-match
                  "byggsteg-version[ \t\n]+\"([0-9]+\\.[0-9]+\\.[0-9]+)\""
                  (read-file file))))
      (unless found
        (task-error "~a does not define byggsteg-version as a version"
                    #:args (list file)
                    #:hint "Write (define byggsteg-version \"X.Y.Z\") in it."))
      (match:substring found 1))))

(define* (sync-version #:optional (directory "."))
  "Write the version into every file that cannot read it from the module, then
commit and tag the release.

The version is written by hand once, in lib/byggsteg/version.scm, which is what
`maak version' prints.  The files in `version-sites' cannot read a Scheme module,
so they carry copies, and this task rewrites them from that file.  Each copy is
found by a regular expression over the file and only the version inside the match
is replaced, so the rest of the file is left exactly as it was.

A release is then the whole ritual in one command: the copies are made to agree,
everything tracked that changed is committed as `chore: Release vX.Y.Z', and that
commit is tagged `vX.Y.Z'.  The commit is `git commit -am', so it takes every
tracked change in the tree rather than only the ones this task made; commit
anything unrelated first if it should not ride along.  A version whose tag
already exists is refused rather than committed again or retagged, and a tree
with nothing left to commit is tagged where it stands.

DIRECTORY is the checkout to work in, the current directory by default.  The
version is read from that checkout's own file rather than from the running
library, so the task releases the tree it was started in."
  (define repo directory)

  (define (path file)
    (if (string=? directory ".")
        file
        (~ "~a/~a" directory file)))

  (define (read-text file)
    (let ((full (path file)))
      (if (file-exists? full)
          (read-file full)
          (task-error "sync-version: no ~a in ~a; name the checkout's root"
                      #:args (list file directory)
                      #:hint "Name the checkout's root as DIRECTORY."))))

  (define (write-text file text)
    (write-file (path file) text))

  (define (rewrite text pattern version)
    "Return TEXT with the version PATTERN names replaced by VERSION."
    (regexp-substitute/global
     #f pattern text 'pre
     (lambda (match)
       (regexp-substitute/global #f "[0-9]+\\.[0-9]+\\.[0-9]+"
                                 (match:substring match 0)
                                 'pre version 'post))
     'post))

  (define (sync-copy! site version)
    "Write VERSION into the copy SITE names, and return whether it had to."
    (let* ((file (car site))
           (text (read-text file))
           (rewritten (rewrite text (cdr site) version)))
      (if (string=? text rewritten)
          #f
          (begin (write-text file rewritten) #t))))

  ;; ---- The commit and the tag --------------------------------------------
  ;;
  ;; The library wrappers take `#:directory', so a release of another checkout
  ;; commits there rather than wherever maak was started from.

  (define (changes-to-commit?)
    "Return whether anything tracked differs from the last commit."
    (not (string=? ""
                   (string-trim-both
                    (git:git-output (list "diff" "--name-only" "HEAD")
                                    #:directory repo)))))

  (define (commit-release version)
    "Commit every tracked change as the release VERSION, and return the message."
    (let ((message (~ "chore: Release v~a" version)))
      (unless (git:git (list "commit" "--all" "-m" message)
                       #:directory repo #:allow-failure? #t)
        (task-error "sync-version: git commit failed, so nothing was tagged"
                    #:hint "Commit or stash what git refuses, then run it again."))
      message))

  (define (tag-release version)
    "Tag the current commit as the release VERSION, and return the tag."
    (let ((tag (~ "v~a" version)))
      (unless (git:git (list "tag" tag)
                       #:directory repo #:allow-failure? #t)
        (task-error "sync-version: `git tag ~a' failed; the release was committed, but not tagged"
                    #:args (list tag)
                    #:hint "Tag the release by hand once the reason is fixed."))
      tag))

  (let* ((version (checkout-version directory))
         (tag (~ "v~a" version)))
    ;; A tree that is not a checkout has nothing to commit and nothing to tag,
    ;; and a release that was half made is worse than one that was refused.
    (unless (file-exists? (path ".git"))
      (task-error "sync-version: ~a is not a git checkout, so there is nothing to commit or tag"
                  #:args (list directory)
                  #:hint "Run it inside a checkout, or name one as DIRECTORY."))
    ;; The tags are read as a list rather than asked about one at a time: reading
    ;; them prints nothing, which is what a task that refuses a release wants.
    (when (member tag (git:git-tags #:directory repo))
      (task-error "sync-version: ~a is already released as ~a; bump ~a first"
                  #:args (list version tag version-source)
                  #:hint "Write the next version into that file."))
    (for-each (lambda (site)
                (when (sync-copy! site version)
                  (log-info "Wrote ~a into ~a." version (car site))))
              version-sites)
    (if (changes-to-commit?)
        (let ((message (commit-release version)))
          (tag-release version)
          (log-info "Committed `~a' and tagged ~a." message tag))
        (begin
          (tag-release version)
          (log-info "Nothing to commit; tagged ~a at the current commit." tag)))))

(define (source-check . roots)
  "Fail if a Scheme source of the tree does not read to its last form.

The suite cannot answer this on its own.  `(veritas runner)' warns that a spec
failed to compile and carries on, so a spec that cannot load is simply absent
from the run -- which is how v1.29.0 was released with `app/views/logs.scm' one
parenthesis short and every log page answering 500: the compile warning was
printed four thousand lines into the log the release was read from.

The roots are `lib', `app' and `test' unless the task is given others, and the
check reads them with the Guile on the path rather than the pinned one: what it
asks is whether a file reads, which every Guile answers the same way."
  (run (append (list "guile" "--no-auto-compile"
                     "scripts/check-sources.scm")
               roots)))

(define (test)
  "Run the project's test suite.

The specs live under test/veritas/unit.  That is where the runner looks for
suites -- given the test root ./test, the module prefix `veritas' and the suite
name `unit' -- and it is also what their own `(veritas unit ...)' module names
resolve to on the load path below.

The run names the locale it reads in rather than inheriting one, and it names it
before the runner is asked for: Guile reads a page by the locale in force, and a
pattern over a page that holds a character outside ASCII reports matches where
there are none under a locale that names no encoding.  `C.UTF-8' is that name
for a machine that has never generated a locale -- a service, a container, and
this project's own continuous integration, where the job that tests byggsteg is
run by a byggsteg daemon whose Shepherd unit names no locale at all.  The suite
reads the pages of this console, whose prose, whose marks and whose console
output are not ASCII; run without a locale it would find elements no browser
knows and fail for a reason that has nothing to do with the change it was run to
judge.  Naming it here is part of what the pinned manifest is for: a run of the
suite reads the same pages wherever the pipeline runs.

The specs are compiled rather than read from a cache.  A compiled spec outlives
the library it was compiled against -- Guile decides a compiled file is still
good by the spec's own text, and not by the macros and procedures that text was
compiled with -- so a spec compiled before `(veritas veritas)' changed shape is
loaded afterwards as if it still had the old one.  What that reads like is a
failure inside this project: `Wrong type to apply: #<syntax-transformer test>'
at the first test of a suite, on a spec whose source is untouched and whose
suite passes when compiled afresh.  Compiling from source every run costs a few
seconds and makes the reading depend on the specs alone, which is what a suite
that is run to judge a change has to be.

The scripts are read as well as the specs: the TypeScript under `resources/js' is
type-checked, and `pub/js' is compared with what it compiles to, so a type error
and a served script that has gone stale are both failures of this task.  What a
page hands a script -- the addresses, the ids, the states and a meter's
configuration -- is what the page specs read."
  ;; Read before the suite is asked anything: a file that does not read fails
  ;; the run by name, rather than leaving the specs that import it absent.
  (source-check)
  ;; The scripts are part of what the suite judges: a type error, or a checked-in
  ;; script that is not what its source compiles to, is a test failure before a
  ;; page is read.  Nothing is written here -- `maak js' is the task that writes.
  (js-check)
  (time-machine-manifest-shell
   (list "guile" "--fresh-auto-compile"
         "-L" "./lib" "-L" "." "-L" "./test"
         "-c" "'(begin (setlocale LC_ALL \"C.UTF-8\") (use-modules (veritas runner)) (run-tests))'")))

(define (container-check)
  "Say how this deployment would run a job that names an image.

Reads the same variables `(byggsteg container)' reads -- BYGGSTEG_CONTAINER_RUNTIME,
BYGGSTEG_CONTAINER_USER, BYGGSTEG_CONTAINER_IMAGE, DOCKER_HOST -- and prints what
a build would be started with, then the command it would run.  Nothing is
started: this is the reading to take when a job that names an image behaves
differently from the machine it is on, and the answer is the machine's, not the
manual's."
  (environment-shell
   (list "guile" "-L" "./lib" "-L" "."
         "-c"
         (shell-quote
          "(begin (use-modules (byggsteg container)) (display (container-description)) (newline) (newline) (display (container-command \"maak test\" #:image (or (container-image) \"docker.io/library/alpine:3\") #:workdir \"/etc/byggsteg/job-clone/example/trunk\")) (newline))"))))

(define (docs)
  "Generate the library's API reference and render it as HTML.

The reference is extracted from the loaded modules by guile-dokgen, so a name a
caller can reach is a name the reference documents, with the docstring the
module gives it.  What is documented is the library -- the domain, the storage
and the services under `lib/byggsteg' -- rather than the Artanis web layer,
whose controllers and views are named from the project root and reach into a
request rather than being called by one.

The modules are loaded, not read, so the directories they are found in have to
be on the load path.  `(byggsteg env)' is the one that is not in the
repository: a deployment keeps its keys in an `env.scm' at the root of its
checkout, and `./test' holds the suite's copy of that module with values that
are nobody's.  Reading the same stub is what lets the reference be generated
from a checkout that holds no deployment's secrets, and it is the module
`maak test' compiles the library against already.

Beside the Texinfo dokgen writes the stylesheet and the script the page is read
with, and a directory of diagrams for the commentaries that carry one; Texinfo
copies neither, so both are put beside the page that points at them."
  (delete-file-recursively "doc")
  (time-machine-manifest-shell
   (list "dokgen" "api"
         "--destination" "doc/api"
         library-root)
   #:env '("GUILE_LOAD_PATH=lib:test")
   #:verbose? #t)
  (mkdir-p "doc/api-dist")
  ;; `-I doc/api' is what finds the diagrams beside the chapter, and the head
  ;; below points the pages at the stylesheet and the script dokgen writes
  ;; there.  `--no-split' keeps the reference one page.
  (time-machine-manifest-shell
   (list "texi2any" "-v" "--html" "--no-split"
         (~ "--css-ref=~a" api-docs-css-url)
         "-I" "doc/api"
         "-c" (shell-quote
               (string-append
                "EXTRA_HEAD="
                "<link rel=\"stylesheet\" href=\"dokgen.css\">"
                "<script src=\"dokgen.js\" defer></script>"))
         "-o" "doc/api-dist/index.html"
         "./doc/api/index.texi")
   #:verbose? #t)
  ;; `dokgen' writes the stylesheet, the script, the bundled Mermaid and the
  ;; chapter's index beside the Texinfo, and `texi2any' copies none of them, so
  ;; the names are read off the directory rather than listed here.
  (for-each (lambda (name)
              (cp (~ "doc/api/~a" name) "doc/api-dist"
                  #:force? #t #:verbose? #t))
            (scandir "doc/api" (lambda (name) (string-prefix? "dokgen" name))))
  (when (file-exists? "doc/api/diagrams")
    (cp "doc/api/diagrams" "doc/api-dist" #:force? #t #:verbose? #t)))

(define (diagrams)
  "Render every mermaid source under resources/diagrams to the SVG beside it.

The images are committed, because the manual shows them and a checkout should
read without a renderer installed; this task is how they are made again after
a source changes.  The reference under `doc/api' carries its own diagrams,
drawn from the modules' commentaries by `maak docs'."
  (for-each
   (lambda (name)
     (let* ((source (in-vicinity "resources/diagrams" name))
            (image (string-append (string-drop-right source 4) ".svg")))
       (run (list "mmdc" "-i" source "-o" image
                  "--backgroundColor" "transparent")
            #:verbose? #t)))
   (scandir "resources/diagrams"
            (lambda (name)
              (and (not (member name '("." "..")))
                   (string-suffix? ".mmd" name))))))

(define (build-manual)
  "Render the project's manual -- the README -- as a single HTML page."
  (time-machine-manifest-shell
   (list "emacs" "-Q" "--batch" "--eval"
         (~ "'~s'" emacs-lisp-manual-publish-cmd))
   #:verbose? #t))

(define (deploy)
  "Deploy the project's documentation, which is its README."
  (build-manual)
  (mkdir-p (~ "~a/manuals/byggsteg" deploy-dir))
  (delete-file-recursively (~ "~a/manuals/byggsteg/index.html" deploy-dir))
  (mv "README.html"
      (~ "~a/manuals/byggsteg/index.html" deploy-dir)))

(define (fmt)
  "Format Scheme source code files according to the Guix style guide."
  (run (list "find" "." "-maxdepth" "8" "-name" "*.scm" "-type" "f"
             "-exec" "guix" "style" "-f" "{}" ";")
       #:verbose? #t))

(define (hot-reload)
  "Hot-reloading developer's setup."
  (time-machine-manifest-shell (list "watchexec"
                                     "--clear"
                                     (~ "--exts ~a"
                                        (string-join (map symbol->string
                                                      hot-reload-file-types)
                                                     ","))
                                     "--on-busy-update=restart"
                                     "--shell" "bash"
                                     "--watch" "." "--"
                                     "maak" "server")))

(define (hr)
  "Alias to hot-reloading."
  (hot-reload))

(define (dev)
  "Developer's setup."
  ;; The scripts a page runs are compiled before the server reads them, so the
  ;; tree a developer edits in is the tree the browser is served from; a change
  ;; to a script is `maak js' again, which restarts the server with it.
  (js)
  (hot-reload))

(define (kill-server)
  "Kill any running HTTP server in the same port."
  ;; A port nothing is listening on is the ordinary case, so a `fuser' that
  ;; finds nobody to kill is not a failure of the task.
  (run (list "fuser" "-k" (~ "~a/tcp" http-port))
       #:allow-failure? #t)
  (run (list "sleep" "1")))

(define (server)
  "Target to start the byggsteg server with the default configuration."
  (kill-server)
  (environment-shell (list "art" "work")))

(define (production-server)
  "Target to start the byggsteg server with the production configuration."
  (kill-server)
  (environment-shell (list "art" "work"
                           "-c" "conf/production.conf")))

(define (migrate)
  "Apply the SQL migrations to the database in this directory with mutastructura.

Mutastructura does the applying: it keeps a ledger of what it has run in the
`migrations_history' table of the database, runs only the migrations that are
not in it and records each one with a SHA256 of its file, all inside a single
transaction.  That is what makes this safe to run at any time, and it is also
the way to bring a database that one deployment made up to what the source in
front of it expects.  Mutastructura is the only thing that applies migrations;
no task reads the SQL files and hands them to sqlite3 itself.

`--out-of-order' is asked for because a migration this checkout ships is always
one a deployment that has not run it does not have yet, and a ledger written by
an older mutastructura can hold a name that sorts above ours -- its own init
script, `mutastructura-init.sql', which 0.9 no longer ships.  Without the flag
that stale name makes every later migration look older than what was applied and
holds it back, which is the one case where the order on disk is not the order a
deployment needs: see
`2026-12-07_18:00:00_forget_the_stale_mutastructura_init_ledger_row.sql', the
migration that removes it."
  (environment-shell (list "mutastructura"
                           "--database" "sqlite3"
                           "--connection" (shell-quote (deployment-db))
                           "--migrations" (shell-quote migrations-dir)
                           "--out-of-order")
                     #:verbose? #t))

(define (migrate-check)
  "Report whether the SQL migrations and the database agree, and fail if not.

Mutastructura's `validate' reads the ledger and the migration files and exits
non-zero when they disagree: a file that changed after it was applied, a row
whose file has gone, or a migration that never ran.  `maak migrate' prints the
same plan and applies what is pending; this task writes nothing and is the one a
pipeline runs, because a deployment that has drifted should stop a release rather
than be fixed by one.

It reads the same database and the same directory `maak migrate' does."
  (environment-shell (list "mutastructura"
                           "validate"
                           "--database" "sqlite3"
                           "--connection" (shell-quote (deployment-db))
                           "--migrations" (shell-quote migrations-dir))
                     #:verbose? #t))

(define (init-db)
  "Initialize a new database: the file, WAL mode, and the schema.

The database that comes out is empty and ready -- every migration under
resources/migrations/sqlite is applied to it in file order -- so this is the
first command of a new deployment.  It deletes whatever file is already there,
which is why a deployment that has data runs `maak migrate' instead."
  (delete-file-recursively (deployment-db))
  (delete-file-recursively (~ "~a-shm"
                              (deployment-db)))
  (delete-file-recursively (~ "~a-wal"
                              (deployment-db)))
  ;; The database file and the SQL, one argv word each: the PRAGMA keeps the
  ;; single quotes of a shell word, because `sqlite3' is what strips them.
  (environment-shell (list "sqlite3" (deployment-db)
                           "'PRAGMA journal_mode=WAL;'"))
  (migrate))

(define (create-user username email password . permissions)
  "Create a user, with PERMISSIONS (all of them, unless they are named).

The first account of a deployment is made here, because byggsteg's own user
management needs an account that already holds byggsteg:modify-permissions,
and the password reset it would send needs a mail service.  The account this
makes holds every permission -- it is the super user -- unless the permissions
are named after the password, comma separated, in which case it holds those:

  maak create-user alice alice@example.org 'a-strong-password'
  maak create-user bob bob@example.org 'another-one' \\
      byggsteg:job-create,byggsteg:profile-create

Once one super user exists, the rest are made at /users/new with it."
  (let* ((wanted (if (null? permissions)
                     ;; Nothing said means every permission: the account is
                     ;; the super user.
                     #f
                     ;; An empty word is not a permission.  An empty last
                     ;; argument is how a deployment asks for an account that
                     ;; holds none, which is an empty list rather than a list
                     ;; of one nameless symbol.
                     (filter (lambda (permission)
                               (positive? (string-length permission)))
                             (string-split (car permissions) #\,))))
         (expression (format #f
                      "(begin (use-modules (byggsteg user-bootstrap) (byggsteg sqlite util)) (database-path ~s) ~a)"
                      (deployment-db)
                      (format #f
                       "(create-user! #:username ~s #:email ~s #:password ~s~a)"
                       username
                       email
                       password
                       ;; The names go in as strings, turned into
                       ;; symbols where they arrive: a bare
                       ;; `byggsteg:job-create' in evaluated code
                       ;; is a variable, and there is no such
                       ;; variable to hold it.
                       (cond
                         ((not wanted)
                          "")
                         ((null? wanted)
                          " #:permissions (list)")
                         (else (format #f
                                " #:permissions (map string->symbol (list ~a))"
                                (string-join (map (lambda (permission)
                                                    (format #f "~s" permission))
                                                  wanted) " "))))))))
    (environment-shell (list "guile" "-L" "./lib" "-L" "."
                             "-c" (shell-quote expression)))))

;; ====== Maak i18n tasks ======

(define (sweep-artifacts)
  "Remove artifact files that no row in the database points at.

The queue worker does this on its own once an hour, so this task is for a
directory that has already collected orphans: tarballs left by a job removed
before deleting one took them with it, or by a deployment that was stopped
between writing a tarball and recording it."
  (environment-shell
   (list "guile" "-L" "./lib" "-L" "."
         "-c" "'(begin (use-modules (byggsteg sqlite artifact) (byggsteg artifacts)) (let ((removed (sweep-orphaned-artifacts! (make-sqlite-artifact-repository)))) (format #t \"~a orphaned artifact(s) removed~%\" (length removed)) (for-each (lambda (path) (format #t \"  ~a~%\" path)) removed)))'")))

(define (prune-old-runs)
  "Remove the runs that have outlived their retention, with their tarballs.

The queue worker does this on its own once a day, so this task is for a
deployment that has just been given a shorter retention, or one whose worker has
not been running."
  (environment-shell
   (list "guile" "-L" "./lib" "-L" "."
         "-c" "'(begin (use-modules (byggsteg job retention) (byggsteg preferences)) (format #t \"keeping runs for ~a day(s)~%\" (job-retention-days)) (let ((pruned (prune-old-runs!))) (format #t \"~a run(s) pruned~%\" (length pruned)) (for-each (lambda (run) (format #t \"  ~a  ~a~%\" (assq-ref run 'id) (assq-ref run 'title))) pruned)))'")))

(define (prune-tag-clones)
  "Remove the tag clones a project no longer builds, keeping the newest few.

The queue worker does this on its own once a day, so this task is for a clone
directory that has already collected a checkout per release, or for a deployment
whose worker has not been running.  The clones of `trunk', `main' and `master'
are never removed: a deployment may be serving from one of them."
  (environment-shell
   (list "guile" "-L" "./lib" "-L" "."
         "-c" "'(begin (use-modules (byggsteg clones) (byggsteg preferences)) (format #t \"keeping ~a tag clone(s) per project~%\" (clone-tags-kept)) (let ((removed (prune-tag-clones!))) (format #t \"~a tag clone(s) removed~%\" (length removed)) (for-each (lambda (path) (format #t \"  ~a~%\" path)) removed)))'")))

(define (i18n-compile)
  "Compile the translation files for all locales."
  (for-each i18n-compile* i18n-locales))

(define (i18n-init-en)
  "Initialize a new translation file for en_US."
  (i18n-init* 'en_US))

(define (i18n-init-nl)
  "Initialize a new translation file for nl_NL."
  (i18n-init* 'nl_NL))

(define (i18n-init-es)
  "Initialize a new translation file for es_ES."
  (i18n-init* 'es_ES))

(define (i18n-init-es)
  "Initialize a new translation file for ja_JP."
  (i18n-init* 'ja_JP))

(define (i18n-merge)
  "Merge translation updates for all locales."
  (for-each i18n-merge* i18n-locales))

(define (i18n-new-template)
  "Create a new i18n template based on strings extracted from source code."
  (i18n-extract* #:update? #f))

(define (i18n-update-template)
  "Update the i18n template based on strings extracted from source code."
  (i18n-extract* #:update? #t))

;;; The Olive CSS release this project is set in.  The stylesheet is fetched
;;; from that tag rather than from a branch, so the file a page reads is the one
;;; the release shipped, and the pruner that reads this project's classes is the
;;; same release's.
(define olive-css-version
  "2.3.1")

(define (olive-css-stylesheet)
  "The address of the byggsteg stylesheet Olive CSS THIS RELEASE ships."
  (~ "https://raw.githubusercontent.com/jjba23/olive-css/v~a/resources/css/byggsteg.olive.min.css"
     olive-css-version))

(define (olive-css)
  "Refresh the stylesheet the pages read, pruned to the classes they use.

One step, no configuration: the release stylesheet is fetched, every
class-shaped word the sources are written with is read -- the quoted lists a
face is defined as and the ones handed to `mk-class', the strings beside them,
the scripts under `pub/js' and the TypeScript they are compiled from, and the
component library the pages are built with, found on the load path -- and the
rules of the words the release defines are written to
`pub/css/byggsteg.olive.min.css'.  A stylesheet of almost four megabytes becomes
a few kilobytes, and the file is checked in because it is what an instance
serves."
  (let ((full "/tmp/byggsteg.olive.full.css"))
    (curl-download (olive-css-stylesheet) #:output full)
    (time-machine-manifest-shell (list "guile" "-L" "./lib" "-L" "."
                                       "resources/olive-css/prune.scm")
                                 #:verbose? #t)))

;;; The scripts a page runs are written in TypeScript and compiled here, the way
;;; the stylesheet is generated here: `resources/js' holds what a maintainer
;;; edits, `pub/js' holds what a browser is served, and the compiled file is
;;; checked in because it is part of what an instance answers with.  The two
;;; tasks are one build and its reading:
;;
;;   maak js         compile resources/js/*.ts into pub/js/*.js
;;   maak js-check   type-check them and write nothing
;;
;; The compiler is the release the manifest pins (`node-typescript'), not
;; whatever a machine happens to have on its path, so a checkout compiles the
;; same everywhere.  `maak test' reads the sources with `js-check' first: a type
;; error is a test failure, and a stale `pub/js' is what the suite's own
;; `js-spec' notices.
(define (js)
  "Compile the TypeScript sources into the scripts the pages read.

Writes `pub/js/<name>.js' for every `resources/js/<name>.ts', one file each:
the scripts are classic scripts wrapped in their own function, so nothing is
bundled and a page asks for the one file it runs."
  (time-machine-manifest-shell (list "tsc" "--project" "tsconfig.json")
                               #:verbose? #t))

(define (js-check)
  "Type-check the TypeScript sources, and check the served scripts are current.

The sources are compiled into a directory of their own and compared with
`pub/js': a type error fails here, and so does a checked-in script that is not
what its source compiles to.  Nothing in the tree is written, which is what a
suite that is run to judge a change needs.

`set -e` is what makes the first half of that true: without it a compiler that
fails would leave the comparison to answer for the run, and a type error with a
current `pub/js' would be read as a pass."
  (time-machine-manifest-shell
   (list "sh" "-c"
         "'set -e
rm -rf /tmp/byggsteg-js-check
tsc --project tsconfig.json --outDir /tmp/byggsteg-js-check
diff -r /tmp/byggsteg-js-check pub/js'")
   #:verbose? #t))

;; The three families `pub/css/fonts.css' declares, as the CSS itself names
;; them.  They are libre -- SIL Open Font License 1.1, all three -- so a
;; deployment ships them itself rather than fetching anything at run time:
;;
;;   maak fonts
;;
;; fetches them into `pub/fonts/' from the projects that publish them.  Work
;; Sans and Source Serif 4 are Google's, so their own stylesheet is asked for
;; and every subset it names is taken, named after the family, the style and
;; the subset it carries -- which is the name `pub/css/fonts.css' declares.
;; JuliaMono is not in the Google Fonts catalogue, so it is taken from its own
;; project at a release tag instead, and the two latin files are the regular
;; and the bold weight the terminal is set in.
(define web-font-families
  '("Work+Sans:ital,wght@0,100..900;1,100..900"
    "Source+Serif+4:ital,opsz,wght@0,8..60,200..900;1,8..60,200..900"))

;; The subsets the sheet declares, kept apart from the rest of the answer so
;; that a family with a Greek or Cyrillic range does not fetch files no sheet
;; names.
(define web-font-subsets
  '("latin" "latin-ext"))

(define juliamono-version
  "v0.63.2")

(define juliamono-font-files
  '(("juliamono-normal-latin.woff2"
     . "https://raw.githubusercontent.com/cormullion/juliamono/v0.63.2/webfonts/JuliaMono-RegularLatin.woff2")
    ("juliamono-bold-latin.woff2"
     . "https://raw.githubusercontent.com/cormullion/juliamono/v0.63.2/webfonts/JuliaMono-BoldLatin.woff2")))

;; A font service answers an ordinary browser with woff2 and answers a bare HTTP
;; client with something older, so the request wears a browser's name.
(define font-service-user-agent
  "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/126.0 Safari/537.36")

;; What a family is called in a file name: the family as the service writes it,
;; lowercased, with its spaces turned into dashes.
(define (font-file-slug family)
  (string-map (lambda (character)
                (if (char=? character #\space) #\- character))
              (string-downcase family)))

;; The faces a Google stylesheet declares, as (URL STYLE SUBSET FAMILY) lists in
;; the order it declares them.  Every block is announced by the subset it
;; carries and states its own family and slope, so each face is named while the
;; block that describes it is still in hand.
(define (web-font-faces css)
  (let loop
    ((lines (string-split css #\newline))
     (subset "")
     (family "")
     (style "normal")
     (faces '()))
    (if (null? lines)
        (reverse faces)
        (let* ((line (car lines))
               (announced (string-match "^/\\* (.+) \\*/[[:space:]]*$" line))
               (named (string-match "font-family:[[:space:]]*'([^']+)'" line))
               (sloped (string-match "font-style:[[:space:]]*italic" line))
               (straight (string-match "font-style:[[:space:]]*normal" line))
               (face (string-match "url\\((https://[^)]+\\.woff2)\\)" line)))
          (cond
           (announced (loop (cdr lines)
                            (match:substring announced 1) family style faces))
           (named (loop (cdr lines) subset (match:substring named 1) style faces))
           (sloped (loop (cdr lines) subset family "italic" faces))
           (straight (loop (cdr lines) subset family "normal" faces))
           (face (loop (cdr lines) subset family style
                       (cons (list (match:substring face 1) style subset family)
                             faces)))
           (else (loop (cdr lines) subset family style faces)))))))

(define (fonts)
  "Fetch the three families the console is set in into this deployment's pub/fonts."
  (mkdir-p "./pub/fonts")
  ;; -- The two web families ------------------------------------------------
  (for-each (lambda (family)
              (let* ((css (curl-text (~
                                      "https://fonts.googleapis.com/css2?family=~a&display=swap"
                                      family)
                                     #:user-agent font-service-user-agent))
                     (faces (filter (lambda (face)
                                      (member (caddr face)
                                              web-font-subsets))
                                    (web-font-faces css))))
                (when (null? faces)
                  (error "fonts: the font service answered with no face for"
                         family))
                (for-each (lambda (face)
                            (curl-download (car face)
                                           #:output
                                           (~ "./pub/fonts/~a-~a-~a.woff2"
                                              (font-file-slug (cadddr face))
                                              (cadr face)
                                              (caddr face))))
                          faces)))
            web-font-families)
  ;; -- The monospace family ------------------------------------------------
  (for-each (lambda (font)
              (curl-download (cdr font)
                             #:output (~ "./pub/fonts/~a" (car font))))
            juliamono-font-files))

;; ====== The container image ======
;;
;; byggsteg's own Podman image is self-contained: it carries the checkout of
;; the release, the Guix profile of `manifest.container.scm' and the load paths
;; that profile names, and `/app/serve' starts the server in it.  What a
;; deployment owns is mounted at `/etc/byggsteg` -- `env.scm', `byggsteg.db',
;; the `prv/' directory Artanis keeps its own SQLite file in, the clones the
;; jobs run in and the artifacts they collect -- and named by BYGGSTEG_ENV and
;; BYGGSTEG_DB; see `compose.yaml'.
;;
;; The image needs no Guix: the closure of the pinned profile is copied into
;; it, so a machine that runs the container needs neither a Guix store nor the
;; Guix tool.  `maak container-image' asks `guix time-machine' for the profile
;; of `manifest.container.scm' at build time -- what pins the release the image
;; is built from -- registers it as a garbage collector root so a store
;; collection keeps it, and tars its closure into the image.

(define container-image-name
  "localhost/byggsteg")

(define container-image-tar
  "byggsteg-image.tar")

(define container-staging-dir
  "tmp/byggsteg-image")

;; The manifest the image's environment comes from: the server's, which is what
;; `manifest.scm' is for a developer less the toolchain a deployment never runs.
(define container-manifest
  "manifest.container.scm")

;; Where the pinned profile is registered as a garbage collector root: a symlink
;; to its store path, kept in the checkout, so the store collection that runs on
;; a deployment's machine knows the container's environment is in use.
(define container-profile-root
  "tmp/byggsteg-profile")

(define (container-shell-argv . words)
  "The argv of the pinned Guix shell, running WORDS in the image's environment."
  (append (list "guix" "time-machine" "-C" "channels.scm" "--"
                "shell" "-m" container-manifest "--")
          words))

(define (container-shell-environment)
  "The environment the pinned shell sets, as an alist of (NAME . VALUE)."
  (let ((text (capture (string-join (map shell-quote
                                         (container-shell-argv "env"))
                                    " "))))
    (filter-map (lambda (line)
                  (let ((equals (string-index line #\=)))
                    (and equals
                         (cons (substring line 0 equals)
                               (substring line (1+ equals))))))
                (string-split text #\newline))))

(define (container-register-root profile)
  "Register `container-profile-root' as a garbage collector root to PROFILE.

A root is a symlink to a store path that `guix gc` follows, and the symlink is
made here as well so that a reader of the checkout can see what the container
runs on.  The registration is asked of the daemon, which is what a store
collection reads.

`guix shell --root' would do both and cannot on this pin: its
`register-gc-root' calls `store-lift' outside the monad, so it makes the
symlink and then raises before the command it was asked to run."
  (mkdir-p (dirname container-profile-root))
  (when (or (file-exists? container-profile-root)
            (false-if-exception (readlink container-profile-root)))
    (delete-file container-profile-root))
  (symlink profile container-profile-root)
  (let ((script (string-append container-staging-dir "-root.scm")))
    (container-write-file
     script
     (~ "(use-modules (guix store))
(with-store store
  (add-indirect-root store ~s))
"
        (string-append (getcwd) "/" container-profile-root))
     #o644)
    (run (list "guix" "repl" script))
    (delete-file-recursively script)))

(define (container-environment-value environment name)
  "The value NAME has in ENVIRONMENT, or #f."
  (let ((entry (assoc name environment)))
    (and entry (cdr entry))))

(define (container-shell-profile environment)
  "The Guix profile the pinned shell built, read from the PATH it set.

The first entry of that PATH is `<profile>/bin'.  The profile is where the
programs live -- and what the image's `/opt/byggsteg' points at."
  (let ((path (container-environment-value environment "PATH")))
    (and path
         (let ((first (car (string-split path #\:))))
           (and (string-suffix? "/bin" first)
                (> (string-length first) 4)
                (substring first 0 (- (string-length first) 4)))))))

(define (container-profile)
  "Resolve the image's pinned profile and print its store path.

The profile is the server's environment of `manifest.container.scm', built by
the pinned Guix shell of `channels.scm' and registered as a garbage collector
root at `tmp/byggsteg-profile' so a store collection keeps what the image is
built from.  `maak container-image' copies its closure into the image; this
task is the reading alone."
  (let* ((environment (container-shell-environment))
         (profile (container-shell-profile environment)))
    (unless profile
      (task-error "container-profile: the pinned shell named no Guix profile"
                  #:hint "Check `guix time-machine -C channels.scm -- shell -m manifest.container.scm -- env'."))
    (container-register-root profile)
    (format #t "~a~%" profile)
    profile))

(define (container-closure-paths profile)
  "The store paths of PROFILE's closure, named under `/gnu/store'."
  (filter-map (lambda (line)
                (let ((line (string-trim-both line)))
                  (and (string-prefix? "/gnu/store/" line)
                       (string-drop line 1))))
              (string-split
               (capture (~ "guix gc -R ~a" (shell-quote profile)))
               #\newline)))

(define container-serve-script
  "#!/bin/sh
# Run byggsteg's server in the image's own environment.
#
# The image carries the profile the server runs on and sets the load paths and
# PATH itself; everything a deployment owns is under /etc/byggsteg, the state
# directory: `env.scm', `byggsteg.db', the `prv/' Artanis opens its own SQLite
# file from, the clones the jobs run in and the artifacts they collect.
set -eu
mkdir -p /etc/byggsteg/prv /etc/byggsteg/job-clone /etc/byggsteg/artifacts
cd /app
exec art work -c conf/production.conf \"$@\"
")

(define (container-write-file path text mode)
  "Write TEXT to PATH with MODE, making the directories above it."
  (mkdir-p (dirname path))
  (write-file path text)
  (chmod path mode))

(define (container-symlink-binaries profile destination)
  "Fill DESTINATION with symlinks to every program in PROFILE's bin.

The image is a scratch file system over the store, so its root has no `/bin` at
all.  A program started through `/bin/sh` -- the script the image's entry point
is -- needs one by that name, and so does anything that looks in `/usr/bin`."
  (mkdir-p destination)
  (for-each (lambda (name)
              (let ((target (~ "~a/bin/~a" profile name)))
                (when (file-exists? target)
                  (symlink target (~ "~a/~a" destination name)))))
            (scandir (~ "~a/bin" profile)
                     (lambda (name) (not (member name '("." "..")))))))

(define (container-stage-rootfs! profile)
  "Write the image's root file system under `container-staging-dir'."
  (delete-file-recursively container-staging-dir)
  (let ((staging container-staging-dir))
    ;; The checkout as it was committed: no .git, no env.scm, no database --
    ;; what a deployment owns is the mount, not the image.
    (mkdir-p (~ "~a/app" staging))
    (run (list "git" "archive" "--format=tar"
               (~ "--output=~a/byggsteg-app.tar" staging) "HEAD"))
    (run (list "tar" "-C" (~ "~a/app" staging) "-xf"
               (~ "~a/byggsteg-app.tar" staging)))
    (delete-file-recursively (~ "~a/byggsteg-app.tar" staging))
    ;; Artanis keeps its own SQLite file under `prv/' of the toplevel it runs
    ;; in; that is the mount here, so the file lands beside the rest of what
    ;; the deployment owns.  The checkout's own `prv/' is the directory the
    ;; archive carried, and it goes.
    (delete-file-recursively (~ "~a/app/prv" staging))
    (symlink "/etc/byggsteg/prv" (~ "~a/app/prv" staging))
    ;; The profile at a fixed path the image's environment can name without
    ;; knowing the store hash: `/opt/byggsteg' is a symlink to the store path
    ;; the closure carries.
    (mkdir-p (~ "~a/opt" staging))
    (symlink profile (~ "~a/opt/byggsteg" staging))
    (container-write-file (~ "~a/app/serve" staging)
                          container-serve-script #o755)
    (container-write-file (~ "~a~a" staging container-marker)
                          "The environment is this image's own.\n" #o644)
    (container-symlink-binaries profile (~ "~a/bin" staging))
    ;; The root of the image is a scratch file system: the account the server
    ;; runs as is root inside it, which a rootless runtime maps to whoever
    ;; started the container.
    (container-write-file (~ "~a/etc/passwd" staging)
                          "root:x:0:0:root:/root:/bin/sh\n" #o644)
    (container-write-file (~ "~a/etc/group" staging)
                          "root:x:0:\n" #o644)
    (mkdir-p (~ "~a/etc/byggsteg" staging))
    (mkdir-p (~ "~a/tmp" staging))
    (chmod (~ "~a/tmp" staging) #o1777)))

(define (container-export! profile)
  "Tar the staging root and PROFILE's store closure into `container-image-tar'."
  (let ((tarball (string-append (getcwd) "/" container-image-tar))
        (staging (string-append (getcwd) "/" container-staging-dir)))
    (delete-file-recursively tarball)
    ;; Everything in the image is root's, as it is in a scratch file system:
    ;; the archive is read by a rootless build, which cannot own a file as any
    ;; account other than the one it maps to root.
    (run (append (list "tar" "--owner=0" "--group=0" "--numeric-owner"
                       "-cf" tarball "-C" "/")
                 (container-closure-paths profile)
                 (list "-C" staging
                       "app" "bin" "etc" "opt" "tmp"
                       ".byggsteg-container")))))

(define (container-image)
  "Build byggsteg's own self-contained Podman image.

What the image is: the checkout at the commit that is checked out, the closure
of the pinned profile of `manifest.container.scm' in `/gnu/store', a `/bin` of
symlinks into the profile, `/opt/byggsteg` pointing at it, `/app/serve`
starting the server and the profile's load paths set on the image itself.
Nothing is mounted from the host but the state directory -- `env.scm`,
`byggsteg.db' and the directories under `/etc/byggsteg` -- which `compose.yaml`
does; the image needs no Guix.

It is tagged `localhost/byggsteg:<version>' and `localhost/byggsteg:latest'."
  (let* ((profile (container-profile))
         (version (checkout-version ".")))
    ;; The image is of the commit, not of the tree: a reader who has just
    ;; edited something is told before the container runs the old code.
    (when (git:git-dirty?)
      (log-info "The worktree has changes; the image carries the commit, not them."))
    (log-info "Building ~a:~a on ~a." container-image-name version profile)
    (container-stage-rootfs! profile)
    (container-export! profile)
    (run (list "podman" "build" "-f" "Containerfile"
               "-t" (~ "~a:~a" container-image-name version)
               "-t" (~ "~a:latest" container-image-name)
               ".")
         #:verbose? #t)
    ;; The export is what the build was handed, not what a checkout keeps: the
    ;; image is in Podman's storage, and a copy of the checkout left under
    ;; `tmp/' is a second copy of the test suite beside the first.
    (delete-file-recursively container-image-tar)
    (delete-file-recursively container-staging-dir)
    (log-info "Built ~a:~a (~a bytes) and ~a:latest."
              container-image-name version
              (string-trim-both
               (capture (~ "podman image inspect --format '{{.Size}}' ~a:latest"
                           container-image-name)))
              container-image-name)))

(define (container-push . registry-argument)
  "Push the image to a registry as `<registry>/byggsteg:<version>' and `:latest'.

REGISTRY is a registry and the namespace in it -- `docker.io/jjba23',
`ghcr.io/<owner>' -- either as the argument or in BYGGSTEG_CONTAINER_REGISTRY.
Both tags are pushed, so a deployment can pin a release or follow `latest'."
  (let ((named (if (pair? registry-argument)
                   (car registry-argument)
                   (getenv "BYGGSTEG_CONTAINER_REGISTRY"))))
    (when (or (not named)
              (string-null? (string-trim-both named)))
      (task-error "container-push: no registry named"
                  #:hint "Pass a registry and namespace, or set BYGGSTEG_CONTAINER_REGISTRY."))
    (let* ((registry (string-trim-both named))
           (version (checkout-version "."))
           (release (~ "~a/byggsteg:~a" registry version))
           (latest (~ "~a/byggsteg:latest" registry)))
      (run (list "podman" "tag" (~ "~a:~a" container-image-name version) release)
           #:verbose? #t)
      (run (list "podman" "tag" (~ "~a:latest" container-image-name) latest)
           #:verbose? #t)
      (run (list "podman" "push" release) #:verbose? #t)
      (run (list "podman" "push" latest) #:verbose? #t)
      (log-info "Pushed ~a and ~a." release latest))))


(define (import-production-database)
  "Import production env's database to local workspace via SSH/SCP"
  ;; The `*' belongs to the remote shell: scp hands the whole remote path to
  ;; ssh, so it is quoted by nothing and expanded there.
  (run (list "scp"
             "wolk-jjba:/etc/byggsteg/job-clone/byggsteg/trunk/byggsteg.db*"
             ".")))

(define (import-production-env)
  "Import production env's database to local workspace via SSH/SCP"
  (run (list "scp"
             "wolk-jjba:/etc/byggsteg/job-clone/byggsteg/trunk/env.scm"
             ".")))

(define (local-login)
  (run (list "http" "--form" "POST"
             "http://localhost:50002/api/v1/login"
             "email=jjbigorra@gmail.com"
             "password=***")))

;; ====== Agent skills ======

;; AGENTS.md is generated, never edited by hand.  The section has two halves:
;; the data below, which is this project's, and the task itself, which is not.
;; Another repository copies the whole section and replaces the data - the
;; header, the pinned skills (repository, commit, path, licence) and the
;; practices - and `maak agents' writes its own AGENTS.md.  Regeneration is
;; deterministic: the same pins and the same text produce the same file, byte
;; for byte, and it needs nothing but curl.  The skill URLs assume GitHub, so a
;; skill hosted elsewhere needs a URL of its own.

(define ponytail-commit
  "96608e078b2d5ea607c5c3b8b5a54d1c1fba6846")

(define tdd-commit
  "22f0b463e7a5e579904dd6211a520321035526f7")

;; Name, repository, commit, the path the repository keeps the skill at and the
;; licence.  A skill arrives whole: trimming it means scanning for headings, and
;; such a scan cannot tell a heading from a `##' line inside a code fence.
(define agent-skills
  (list (list "ponytail"
              "DietrichGebert/ponytail"
              ponytail-commit
              "skills/ponytail/SKILL.md"
              "MIT")
        (list "test-driven-development"
              "obra/superpowers"
              tdd-commit
              "skills/test-driven-development/SKILL.md"
              "MIT")))

(define agent-skills-dir
  "reports/agent-skills")

(define agents-header
  "# AGENTS.md

Generated by `maak agents` from the pinned skills and the practices in
`maak.scm`; edit that task, never this file.  The pins and the text are the whole
input, so regenerating gives the same document.  The repository's own rules win
over general advice, and the narrowest rule here wins over the broadest.
")

;; Practices this project keeps.  They are short on purpose: a rule a reader
;; checks in a second is a rule that gets followed.  The pinned skills are the
;; long form of the same habits.
(define agent-practices
  (list
   "## Documentation

- Every user-visible change reaches the documentation: the page that owns the
  feature, the manual page for a flag or an environment variable, and the
  release notes under the unreleased heading.
- Keep the table of contents in step with the headings.  A section with no entry
  is a section nobody finds.
- The guide is Org: one `*` heading per page, `**` for sections, `#+TITLE` and
  `#+EMAIL` at the top, a `CUSTOM_ID` on anything linked from elsewhere, and
  `file:` links between pages.
- Explain why and when, never what: the code already says what.  A docstring's
  first line works as a summary on its own.
- Spell an identifier the way the code spells it - the exact name, not a
  description of it.
- An example must run as written, copied from a real invocation.
- No promises about the future and no changelog in the guide; history lives in
  the release notes.
"
   "## Security

- No secrets in the tree.  Tokens, keys and passwords arrive through the
  environment, and no recipe, workflow or example embeds one.
- Validate at the edge: anything from a file, a report, a path or a subprocess
  is untrusted until it has been checked.
- Never build a shell string out of data.  Tasks pass argument lists, and Guile
  calls `(system \"program\" \"arg\")` or `open-pipe*`, never a command
  assembled with `string-append`.
- Do not `eval` or `read` input you did not write; parse with `(json)` or a
  reader built for the format.
- Escape what leaves the process: a name that came from input is escaped when
  it is written to XML, HTML or a data file.
- Fail closed.  A file that cannot be read is an error, not an empty result.
- Input never chooses the path of a written file; writes stay inside the
  directory reserved for them.
- A dependency is a security decision: it must be needed, MIT compatible and
  pinned.
- Report a vulnerability privately, not in a public issue.
"
   "## Performance

- Measure first.  A before and after belongs in the benchmark, and a speedup
  claimed without a number is not a speedup.
- Prefer not doing the work: cache it, skip it, batch it, or delete the call,
  before making the call faster.
- Then the algorithm, then the data structure (hash table, vector), then the
  micro-optimisation.  In that order, for that reason.
- Guile specifics: keep module resolution and long `assoc` chains out of loops,
  use `#:declarative?` modules and compiled `.go` files at startup, and reach
  for `statprof` instead of guessing where the time goes.
- A shortcut that buys speed costs clarity; it gets a measurement and a
  `shortcut:` comment saying what it costs and when to revisit it.
- Coverage instrumentation is slow by design: iterate without it, and measure
  before finishing.
"
   "## Architecture decisions

- A decision that is expensive to reverse gets a short record: the context, the
  decision, the consequences, and the alternatives that lost.  A small decision
  belongs in the commit body instead.
- Two paragraphs beat a design document; record the choice while it is still a
  choice, not after it has become a fact.
- An accepted record is not rewritten.  Supersede it with a new one and link the
  two directions.
- The record lives next to its subject: the documentation for anything a user
  would notice, the release notes for the release-level result.
- Changes to the public API, a file format, the pipeline or the licence get this
  treatment at a minimum in the commit body.
"
   "## Semantic versioning

- The project follows SemVer 2.0.0 for its public API: the exported functions,
  the CLI flags and environment variables, and the shape of its file formats.
- A breaking change bumps MAJOR, a new feature MINOR, a fix PATCH.  A new export
  is MINOR; removing or changing one is MAJOR.
- One version string, named everywhere it appears: the source, the build
  recipes, the manual page and the packaging.
- A release is a dated release-notes section, an annotated `vX.Y.Z` tag on the
  release commit, and a packaging checksum updated afterwards from the published
  archive.
"
   "## Conventional commits

- `type(scope): summary`, imperative, lower case, no full stop, about seventy
  characters.
- Types in use: `feat`, `fix`, `perf`, `refactor`, `test`, `docs`, `build`, `ci`,
  `chore`.  A `!` after the type or a `BREAKING CHANGE:` footer marks a MAJOR
  change, and says what breaks.
- The subject says what changed.  The body says why, and what was rejected.
- One logical change per commit: a refactor and a fix travel apart, so either
  can be reverted alone.
- Run the full validation task before committing, and never commit a red suite
  without saying so in the message.
- Reference the issue in the footer - `Closes #12` - not in the subject.
"
   "## Functional programming and immutability

- Pure functions in the core, effects at the edges.  Whatever touches the file
  system or the clock sits at the edge; the core does not.
- Prefer `let` and new values to `set!`.  Build results with `map`, `filter`,
  `fold` and named `let`, not with index loops that push into a list.
- A record is a value: construct a new one instead of mutating a shared one, and
  pass configuration as arguments or parameters rather than as globals.
- Handle an exception at the boundary: catch it there, turn it into a result
  record, and let the caller decide what it means.
- A function that both computes and prints is two functions.
- Temporary effects - a changed directory, a bound environment variable - go
  through `dynamic-wind`.
- Prefer the expression style: `if` and `cond` that return a value, not a branch
  that assigns one.
"
   "## Do not reinvent the wheel

- Guile's standard library first: `(ice-9 ...)` for the runtime, `(srfi srfi-1)`
  for lists, `(srfi srfi-9)` for records, `(srfi srfi-13)` for strings, `(json)`
  for JSON.  The project already depends on all of them.
- Then this codebase: read the existing modules before writing a helper, and use
  the one that is nearly right instead of adding a second one.
- A new dependency needs a reason the standard library cannot meet, a licence
  the project can carry, and a paragraph in the commit body.
- Prefer deleting a special case to writing code that handles it.
- The best diff removes lines and keeps the behaviour; the second best is a
  small diff that is obvious a year later.
"))

(define (slurp path)
  "Return the whole of @var{path} as a string."
  (call-with-input-file path
    (lambda (port)
      (let loop ((lines '())
                 (line (read-line port)))
        (if (eof-object? line)
            (string-concatenate-reverse lines)
            (loop (cons (string-append line "\n") lines)
                  (read-line port)))))))

(define (fetch-skill name repository commit path)
  "Download one skill pinned at @var{commit}, into the reports tree.

  Returns the skill's text."
  (let ((target (~ "~a/~a.md" agent-skills-dir name))
        (url (~ "https://raw.githubusercontent.com/~a/~a/~a"
                repository commit path)))
    (run (list "curl" "--fail" "--silent" "--show-error" "--location"
               "--output" target url)
         #:verbose? #t)
    (slurp target)))

(define (agents)
  "Regenerate AGENTS.md from the pinned skills and the practices."
  (run (list "mkdir" "-p" agent-skills-dir))
  ;; Every download happens before the file is opened, so a fetch that fails
  ;; leaves the previous AGENTS.md in place rather than a half-written one.
  (let ((skills (map (lambda (skill)
                       (append skill
                               (list (fetch-skill (list-ref skill 0)
                                                  (list-ref skill 1)
                                                  (list-ref skill 2)
                                                  (list-ref skill 3)))))
                     agent-skills)))
    (call-with-output-file "AGENTS.md"
      (lambda (port)
        (display agents-header port)
        (for-each (lambda (skill)
                    (format port
                            "~%## ~a~%~%`~a` at `~a`, `~a`, ~a licensed.~%~%"
                            (list-ref skill 0)
                            (list-ref skill 1)
                            (list-ref skill 2)
                            (list-ref skill 3)
                            (list-ref skill 4))
                    (display (list-ref skill 5) port))
                  skills)
        (for-each (lambda (practice)
                    (newline port)
                    (display practice port))
                  agent-practices)))))

;; ====== Releases ======
;;
;; One ritual, the same in every repository that keeps this block:
;;
;;   maak version        the version this checkout would be released as
;;   maak version-check  do the files that name the version name the same one?
;;   maak sync-version   write the version source's version into its copies
;;   maak release [X.Y.Z] [NOTES]
;;                       the whole ritual: the copies, the notes, the gate, the
;;                       commit, the tag, the push, and the release on the forge
;;
;; The version is written by hand once, in the version source.  Every other
;; place that cannot read it carries a copy, found by a regular expression
;; rather than by a line number, and only the captured span is ever rewritten,
;; so each file keeps its own wording, quoting and alignment.  A pattern that
;; stops matching is reported instead of silently checking nothing.
;;
;; The tasks are `version', `version-check', `sync-version' and `release'; the
;; procedures they are made of are hidden from the listings.

;; ---- What this repository calls things ------------------------------------

(define package-name "byggsteg")

;; The file the version is written by hand in, and the pattern that finds it
;; there -- the first group is the version.  #f when the repository keeps no
;; version of its own; then the newest tag is the version and `maak release
;; X.Y.Z' is how it moves.
(define version-source "lib/byggsteg/version.scm")
(define version-source-pattern
  "\"([0-9]+\\.[0-9]+\\.[0-9]+)\"")

;; Every other file that carries the version, and the pattern that finds it
;; there.  The first group of each pattern is the version.
(define version-copies
  '())

;; The file the release notes are kept in, the level its release headings are
;; written at, and the heading its notes sit under.  #f when the repository
;; keeps no notes of its own.
(define changelog-file #f)
(define changelog-level "*")

;; The Debian changelog and the distribution recipe whose %changelog is a list
;; of releases.  #f where the repository has neither.
(define debian-changelog-file #f)
(define spec-file #f)

;; What has to pass before the release commit is made, as tasks of this file.
(define release-gate '("test"))

;; #t when the tag workflow publishes the release itself, with the artefacts
;; that repository ships; #f when `maak release' opens it on the forge.
(define release-by-workflow? #f)

;; Files whose *name* carries the version -- a badge that shows it, a formula
;; that is matched by it -- are listed here as the directory they live in and
;; the prefix their name carries, and `sync-version' renames them: rewriting the
;; references without renaming the file would leave a link to nothing.
(define version-paths '())

;; A file that records the version and has to be regenerated rather than
;; written -- a lock file naming the package's own version -- is refreshed by
;; this command once the copies are written.  `()' where there is none.
(define version-refresh '())

;; The library's own helpers, bound under names of this block's making: a
;; repository is free to name a task `run' or `git', and such a task would
;; otherwise be what this ritual called.
(define release-run (@ (maak maak) run))
(define release-capture (@ (maak maak) capture))
(define release-read (@ (maak maak) read-file))
(define release-write (@ (maak maak) write-file))
(define release-move (@ (maak maak) mv))
(define release-git (@ (maak maak) git))
(define release-git-output (@ (maak maak) git-output))
(define release-git-tags (@ (maak maak) git-tags))
(define release-git-tag (@ (maak maak) git-tag))
(define release-git-describe-tag (@ (maak maak) git-describe-tag))
(define release-git-dirty? (@ (maak maak) git-dirty?))

;; ---- Reading and writing the version --------------------------------------

(define (release-text file)
  "Return the whole of FILE, or #f when the checkout does not keep it."
  (and file (file-exists? file) (release-read file)))

(define (release-match pattern text)
  "Return the version PATTERN finds in TEXT, or #f."
  (let ((found (and text (string-match pattern text))))
    (and found (match:substring found 1))))

(define (release-rewrite pattern text version)
  "Return TEXT with the span PATTERN captures replaced by VERSION."
  (regexp-substitute/global
   #f pattern text 'pre
   (lambda (match)
     (regexp-substitute/global #f "[0-9]+\\.[0-9]+\\.[0-9]+"
                               (match:substring match 0)
                               'pre version 'post))
   'post))

(define (release-version)
  "Return the version this checkout would be released as.

The version source answers, and a repository that keeps none is released as
the newest tag says."
  (or (release-match version-source-pattern (release-text version-source))
      (let ((tag (release-git-describe-tag)))
        (if (and tag (not (string=? tag "")))
            (let ((bare (if (string-prefix? "v" tag)
                            (substring tag 1)
                            tag)))
              (if (release-match "([0-9]+\\.[0-9]+\\.[0-9]+)" bare)
                  (release-match "([0-9]+\\.[0-9]+\\.[0-9]+)" bare)
                  (task-error "release: the newest tag (~a) names no version"
                              #:args (list tag)
                              #:hint "Name the version source, or tag a version.")))
            (task-error "release: this checkout names no version"
                        #:hint "Write one in the version source, or tag one.")))))

(define (release-disagreements version)
  "Return the copies that do not say VERSION, as (FILE . WHAT IT SAYS)."
  (let loop ((sites version-copies) (found '()))
    (if (null? sites)
        (reverse found)
        (let* ((site (car sites))
               (file (car site))
               (text (release-text file))
               (said (release-match (cdr site) text)))
          (cond ((not text)
                 (loop (cdr sites)
                       (cons (cons file "is not in the working tree") found)))
                ((not said)
                 (loop (cdr sites)
                       (cons (cons file "has no version this task can find")
                             found)))
                ((string=? said version) (loop (cdr sites) found))
                (else (loop (cdr sites) (cons (cons file said) found))))))))

(define (release-rename-in dir prefix names version)
  "Rename the NAMES under DIR that carry PREFIX and another version."
  (let loop ((names names) (renamed '()))
    (if (null? names)
        renamed
        (let* ((name (car names))
               (wanted (~ "^~a([0-9]+\\.[0-9]+\\.[0-9]+)" (regexp-quote prefix)))
               (found (string-match wanted name)))
          (if (and found (not (string=? (match:substring found 1) version)))
              (let* ((start (match:start found 1))
                     (end (match:end found 1))
                     (target (~ "~a~a~a"
                                (substring name 0 start)
                                version
                                (substring name end))))
                (release-move (~ "~a/~a" dir name) (~ "~a/~a" dir target))
                (loop (cdr names)
                      (cons (cons (~ "~a/~a" dir name) (~ "~a/~a" dir target))
                            renamed)))
              (loop (cdr names) renamed))))))

(define (release-rename! version)
  "Rename every file whose name carries another version, and return the pairs.

A missing directory is not an error: a project that keeps no badge keeps no
directory either, and a checkout is allowed to be a source tarball."
  (let loop ((places version-paths) (renamed '()))
    (if (null? places)
        (reverse renamed)
        (let* ((place (car places))
               (dir (car place))
               (prefix (cdr place))
               (names (if (file-exists? dir)
                          (string-split
                           (string-trim-both (release-capture (~ "ls -1 ~a" dir)))
                           #\newline)
                          '())))
          (loop (cdr places)
                (append (reverse (release-rename-in dir prefix names version))
                        renamed))))))

(define (release-stale-names version)
  "Return the files whose name carries a version other than VERSION."
  (let loop ((places version-paths) (stale '()))
    (if (null? places)
        (reverse stale)
        (let* ((place (car places))
               (dir (car place))
               (prefix (cdr place))
               (names (if (file-exists? dir)
                          (string-split
                           (string-trim-both (release-capture (~ "ls -1 ~a" dir)))
                           #\newline)
                          '())))
          (loop (cdr places)
                (append (reverse
                         (release-stale-in dir prefix names version))
                        stale))))))

(define (release-stale-in dir prefix names version)
  "Return the NAMES under DIR whose PREFIX is followed by another version."
  (let loop ((names names) (stale '()))
    (if (null? names)
        stale
        (let* ((name (car names))
               (wanted (~ "^~a([0-9]+\\.[0-9]+\\.[0-9]+)" (regexp-quote prefix)))
               (found (string-match wanted name)))
          (if (and found
                   (not (string=? (match:substring found 1) version)))
              (loop (cdr names) (cons (~ "~a/~a" dir name) stale))
              (loop (cdr names) stale))))))

(define (release-sync! version)
  "Write VERSION into every copy, and return the files that changed."
  (let loop ((sites version-copies) (changed '()))
    (if (null? sites)
        (reverse changed)
        (let* ((site (car sites))
               (file (car site))
               (text (release-text file)))
          (if (not text)
              (loop (cdr sites) changed)
              (let ((rewritten (release-rewrite (cdr site) text version)))
                (if (string=? text rewritten)
                    (loop (cdr sites) changed)
                    (begin
                      (release-write file rewritten)
                      (loop (cdr sites) (cons file changed))))))))))

;; ---- The words a release carries ------------------------------------------

(define (release-refresh!)
  "Regenerate the files that record the version rather than carry a copy."
  (unless (null? version-refresh)
    (release-run version-refresh #:verbose? #t)))

(define (release-indent text)
  "Return TEXT as the body of an Org bullet, its later lines indented."
  (let ((lines (string-split (string-trim-both text) #\newline)))
    (string-join
     (cons (car lines) (map (lambda (line) (~ "  ~a" line)) (cdr lines)))
     "\n")))

(define (release-day) (string-trim-both (release-capture "date +%Y-%m-%d")))

(define (release-stamp) (string-trim-both (release-capture "date -R")))

(define (release-maintainer)
  "Return the name and address a changelog entry is signed with."
  (~ "~a <~a>"
     (string-trim-both (release-git-output (list "config" "user.name")))
     (string-trim-both (release-git-output (list "config" "user.email")))))

(define (release-changelog-heading text)
  "Return the match of the first release heading in TEXT, or #f.

A release heading is `** v1.2.3' -- the level this file says its releases are
written at, and a version that may carry the `v' the file gives it.  It is
found by walking the matches rather than by anchoring with `^', which this
regexp engine reads as the start of the whole string rather than of a line."
  (let ((pattern (~ "~a(v?)([0-9]+\\.[0-9]+\\.[0-9]+)"
                    (regexp-quote (string-append changelog-level " ")))))
    (let loop ((offset 0))
      (let ((found (string-match pattern text offset)))
        (cond ((not found) #f)
              ((or (= (match:start found) 0)
                   (char=? (string-ref text (1- (match:start found))) #\newline))
               found)
              (else (loop (+ 1 (match:start found)))))))))

(define (release-changelog! version notes)
  "Write the entry for VERSION into the changelog, where the releases begin.

Returns the file when it changed, and #f when the repository keeps no notes or
the entry was already there."
  (let ((text (release-text changelog-file)))
    (if (not text)
        #f
        (let* ((heading (release-changelog-heading text))
               (prefix (if heading (match:substring heading 1) ""))
               (wanted (~ "~a ~a~a" changelog-level prefix version))
               (entry (~ "~a ~a~a (~a)\n\n~a* Changed\n\n- ~a\n\n"
                         changelog-level prefix version (release-day)
                         changelog-level (release-indent notes))))
          (if (string-contains text wanted)
              #f
              (if heading
                  (begin
                    (release-write changelog-file
                                   (~ "~a~a~a"
                                      (substring text 0 (match:start heading))
                                      entry
                                      (substring text (match:start heading))))
                    changelog-file)
                  (task-error "release: ~a has no release heading this task can find"
                              #:args (list changelog-file)
                              #:hint "Write one as (** v0.0.1 (2026-01-01)).")))))))

(define (release-debian! version notes)
  "Write the Debian changelog entry for VERSION, signed and dated today."
  (let ((text (release-text debian-changelog-file)))
    (and text
         (let* ((package (or (release-match "^(\\S+) \\(" text) package-name))
                (entry (~ "~a (~a-1) unstable; urgency=medium\n\n  * ~a\n\n -- ~a  ~a\n\n"
                          package version (release-indent notes)
                          (release-maintainer) (release-stamp))))
           (release-write debian-changelog-file (~ "~a~a" entry text))
           debian-changelog-file))))

(define (release-spec! version notes)
  "Write the %changelog entry for VERSION into the distribution recipe."
  (let ((text (release-text spec-file))
        ;; The recipe's dates are read in the C locale whatever the machine
        ;; says, so `rpm -q --changelog' reads the same everywhere.
        (stamp (string-trim-both (release-capture "LC_ALL=C date +'%a %b %d %Y'"))))
    (and text (string-contains text "%changelog")
         (let* ((at (+ (string-contains text "%changelog")
                       (string-length "%changelog")))
                (entry (~ "\n* ~a ~a - ~a\n- ~a"
                          stamp (release-maintainer) version
                          (release-indent notes))))
           (release-write spec-file (~ "~a~a~a"
                                    (substring text 0 at)
                                    entry
                                    (substring text at)))
           spec-file))))

(define (release-notes-text version notes)
  "Return the release notes for VERSION, read from a file when NOTES names one."
  (let ((notes (and notes (string-trim-both notes))))
    (cond ((not notes) "A version bump; nothing else changed.")
          ((file-exists? notes) (string-trim-both (read-file notes)))
          (else notes))))

(define (release-body version notes)
  "Return the body the release is published with.

A repository that keeps no notes file has none to point at, so the sentence
says what that checkout does instead of describing one it does not have."
  (~ "## Changed\n\n- ~a\n\n## Notes\n\n~a ~a: ~a\n"
     (release-indent notes) package-name version
     (if changelog-file
         "the notes are the changelog's, and the tag is on the commit that wrote them."
         "no tracked file carries the version, so the tag is the version and this release is its record.")))

;; ---- The gate, the commit, the tag, the push, the release -----------------

(define (release-gate!)
  "Run every task the release has to pass, in the order they are named."
  (for-each (lambda (task) (release-run (list "maak" task) #:verbose? #t))
            release-gate))

(define (release-commit! version notes)
  "Commit the release VERSION, and return what was committed.

A repository whose version lives in the tag has nothing to write into the tree,
and the release commit is still the record the tag points at, so it is allowed
to be empty."
  (let ((message (~ "chore: Release v~a\n\nWrite ~a into the files that carry the version, and the notes\nthat say what the release is.\n\n~a"
                    version version notes)))
    (release-git (list "commit" "--allow-empty" "--all" "-m" message) #:verbose? #t)
    message))

(define (release-tag! version)
  "Tag the release commit, and return the tag."
  (let ((tag (~ "v~a" version)))
    (if (member tag (release-git-tags))
        (task-error "release: ~a is already a tag; bump the version first"
                    #:args (list tag)
                    #:hint "Write the next version into the version source.")
        (begin
          (release-git-tag tag #:message (~ "~a ~a" package-name version))
          tag))))

(define (release-publish! version notes)
  "Push the release, and open it on the forge unless the tag workflow does."
  (let* ((tag (~ "v~a" version))
         (branch (string-trim-both
                  (release-git-output (list "rev-parse" "--abbrev-ref" "HEAD")))))
    (release-git (list "push" "origin" branch) #:verbose? #t)
    (release-git (list "push" "origin" tag) #:verbose? #t)
    (if release-by-workflow?
        (log-info "Tagged ~a; the tag workflow publishes the release." tag)
        (begin
          (release-run (list "gh" "release" "create" tag
                     "--title" (~ "~a ~a" package-name version)
                     "--notes" (release-body version notes))
               #:verbose? #t)
          (log-info "Released ~a ~a." package-name version)))))

;; ---- The tasks ------------------------------------------------------------

(define (version)
  "Print the version this checkout would be released as."
  (log-info "~a ~a" package-name (release-version)))

(define (version-check)
  "Check that every file that names the version names the same one.

This is the reading half of `sync-version', and what a pipeline runs: a copy
that drifted is a release that would ship two answers to what it is."
  (let* ((version (release-version))
         (wrong (append (release-disagreements version)
                        (map (lambda (file)
                               (cons file "is named for another version"))
                             (release-stale-names version)))))
    (if (null? wrong)
        (log-info "Every file that names the version says ~a~a."
                  version
                  (if (null? version-copies)
                      ""
                      (~ " (~a file~a)"
                         (length version-copies)
                         (if (= 1 (length version-copies)) "" "s"))))
        (begin
          (for-each (lambda (each)
                      (log-error "~a says ~a" (car each) (cdr each)))
                    wrong)
          (task-error "version-check: ~a file(s) disagree with ~a"
                      #:args (list (length wrong) version)
                      #:hint "Run `maak sync-version' to write the copies.")))))

(define (sync-version)
  "Write the version source's version into every file that carries a copy."
  (let* ((version (release-version))
         (changed (release-sync! version))
         (renamed (begin (release-refresh!) (release-rename! version))))
    (when (null? changed)
      (log-info "Every copy already says ~a." version))
    (for-each (lambda (file) (log-info "Wrote ~a into ~a." version file))
              changed)
    (for-each (lambda (pair)
                (log-info "Renamed ~a to ~a." (car pair) (cdr pair)))
              renamed)))

(define* (release #:optional version notes)
  "Cut a release: the copies, the notes, the gate, the commit, the tag, the push.

With VERSION, the version moves to it first -- written into the version source
-- and without one the version already written is released.  NOTES is what the
release says about itself: a sentence, or the name of a file that holds it.
They go into the changelog, the Debian changelog, the distribution recipe, and
the release on the forge.

The worktree has to be clean before this runs, so that the release commit is
the release and not everything a reader had in progress.  A version whose tag
already exists is refused rather than retagged, and a release whose gate fails
is not committed at all."
  (when (release-git-dirty?)
    (task-error "release: the worktree is not clean"
                #:hint "Commit or stash what is in progress, then run it again."))
  (let* ((version (if version
                      (begin
                        (unless (release-match "^([0-9]+\\.[0-9]+\\.[0-9]+)$" version)
                          (task-error "release: ~a does not look like a version"
                                      #:args (list version)
                                      #:hint "Name one as X.Y.Z."))
                        (when version-source
                          (let ((text (release-text version-source)))
                            (unless text
                              (task-error "release: no ~a in the working tree"
                                          #:args (list version-source)))
                            (release-write version-source
                                        (release-rewrite version-source-pattern
                                                         text version))))
                        version)
                      (release-version)))
         (tag (~ "v~a" version))
         (notes (release-notes-text version notes)))
    (when (member tag (release-git-tags))
      (task-error "release: ~a is already a tag; bump the version first"
                  #:args (list tag)
                  #:hint "Run `maak release X.Y.Z' with the next version."))
    (log-info "Releasing ~a ~a." package-name version)
    (release-sync! version)
    (release-refresh!)
    (release-rename! version)
    (release-changelog! version notes)
    (release-debian! version notes)
    (release-spec! version notes)
    (let ((wrong (release-disagreements version)))
      (unless (null? wrong)
        (for-each (lambda (each) (log-error "~a says ~a" (car each) (cdr each)))
                  wrong)
        (task-error "release: the copies do not agree on ~a" #:args (list version))))
    (release-gate!)
    (release-commit! version notes)
    (release-tag! version)
    (release-publish! version notes)))

;; The procedures above are what the tasks are made of, not tasks of their own:
;; the module's export list names the four tasks a project runs, and maak reads
;; the task list from it.
