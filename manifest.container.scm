;;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

;;; Commentary:
;;
;; What the server image carries: the pinned environment of `manifest.scm' less
;; the toolchain a deployment does not run.
;;
;; `manifest.scm' is everything this project is developed, tested, documented
;; and released with -- Emacs to build the manual, the TypeScript compiler for
;; the pages' scripts, the test suite, the docs generator, the migrations, the
;; stylesheet pruner.  None of that is on the path of a request or a job, and
;; together it is more of the store than the server is: an image built from it
;; is 2.85 GB, of which the runtime is a few hundred megabytes.
;;
;; So this manifest is the server's: Guile and the framework, the collection's
;; modules the pages and the worker use, and the programs a container has none
;; of -- Podman to reach the machine's API socket, git for a clone step, bash,
;; coreutils, tar and gzip for a command and an artifact, the UTF-8 locales
;; ENTRY sets, GNU time for a step's usage line, make for a Makefile checkout,
;; and maak for a Maak one.
;;
;; It is the same channels and the same Artanis (`artanis.scm'), so the release
;; a deployment runs is the one this project tested.

;;; Code:

(use-modules (guix packages)
             (gnu packages)
             (gnu packages base)
             (gnu packages bash)
             (gnu packages compression)
             (gnu packages containers)
             (gnu packages gnupg)
             (gnu packages guile)
             (gnu packages sqlite)
             ((gnu packages guile-xyz)
              #:select (guile-dbi
                        guile-dbd-sqlite3
                        guile-fibers-1.4
                        guile-uuid))
             (gnu packages time)
             ((gnu packages version-control)
              #:select (git-minimal))
             (jointhefreeworld packages applications)
             (jointhefreeworld packages guile))

;; The framework this project runs on, pinned in `artanis.scm'.
(load "artanis.scm")

(packages->manifest
 (list guile-3.0-latest
       bash-minimal
       ;; The modules the server and its worker are written in: the pages
       ;; (hygguile), the sessions (bewaking), the SQL layer (kracht), the
       ;; logging (scriba) and the two bindings Artanis' own pool and
       ;; byggsteg's repositories use for SQLite.
       guile-hygguile
       guile-bewaking
       guile-kracht
       guile-scriba
       guile-sqlite3
       guile-dbi
       guile-dbd-sqlite3
       guile-uuid
       guile-gcrypt
       ;; The fibers scheduler the queue worker runs its jobs on; the release
       ;; the rest of the collection is written against.
       guile-fibers-1.4
       artanis
       ;; What a container has none of: a job's commands (bash, coreutils),
       ;; the clones the steps make (git), the artifacts they pack (tar,
       ;; gzip), the usage line a step measures (GNU time), a Makefile or
       ;; maak.scm the target asks for (make, maak), the locale ENTRY sets
       ;; (the UTF-8 locales, not the whole archive) and the Podman client a
       ;; job's build reaches the machine's API socket with.
       coreutils
       ;; git without the perl and python bindings and the docs: what a clone
       ;; step runs, at a third of the closure.
       git-minimal
       tar
       gzip
       time
       gnu-make
       glibc-utf8-locales
       podman
       maak
       ;; The database tasks the image is asked to run against the mounted
       ;; state: `maak migrate', `maak init-db' and `maak create-user' use
       ;; mutastructura and sqlite3, which a deployment may not have.
       mutastructura
       sqlite))
