;;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

(use-modules (guix packages)
             (gnu)
             (gnu packages)
             (guix git-download)
             (guix build-system gnu)
             (gnu packages guile)
             (gnu packages curl)
             (gnu packages bash)
             (gnu packages nss)
             (gnu packages password-utils)
             (gnu packages gnupg)
             (gnu packages gettext)
             ;; Only the bindings this manifest uses are named: these are the
             ;; names a running Guix may still carry copies of in
             ;; `(gnu packages guile-xyz)', and a `#:select' keeps them from
             ;; colliding with the channel's packages imported below.
             ((gnu packages guile-xyz)
              #:select (guile-ares-rs
                        guile-dbi
                        guile-dbd-sqlite3
                        guile-redis
                        guile-uuid))
             (gnu packages pkg-config)
             (gnu packages linux)
             (gnu packages rust-apps)
             (gnu packages sqlite)
             (gnu packages autotools)
             (gnu packages emacs)
             ;; The collection byggsteg is built from -- guile-kracht,
             ;; guile-scriba, guile-veritas, guile-bewaking, guile-hygguile,
             ;; guile-olive-css, mutastructura and guile-dokgen -- is taken from
             ;; the `jointhefreeworld' channel named in channels.scm, which is
             ;; what pins the release of each.  None of them is defined in this
             ;; file: a version bump is a channel pin there, not an edit here.
             ;; They come after the `(gnu ...)' imports so that, should Guix ever
             ;; carry one of the same names again, the channel's copy is the one
             ;; the name below refers to.
             (jointhefreeworld packages applications)
             (jointhefreeworld packages guile)
             ((guix licenses)
              #:prefix license:))

;; Artanis runs from the tip of upstream's master branch rather than from the
;; 1.3.0 release the pinned channel carries.  The commit below is the pin; bump
;; it (and the hash) here when a newer master is wanted.  Upstream's
;; `artanis/third-party' json and redis modules are kept: they are the
;; framework's own thin wrappers around guile-json and guile-redis, and
;; `(artanis oht)' still calls `->json-string' from the former, which the
;; release definition in Guix strips.
(define-public artanis
  (package
    (name "artanis")
    ;; Upstream's `.ARTANIS-VERSION' still says 1.3.0, so the pin is named
    ;; after the release it is based on.
    (version "1.3.0-git")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://git.savannah.gnu.org/git/artanis.git")
             (commit "4d78283306e7e276f9ab0e1bf65b84e5a1a0a81e")))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0qibd2hbswyvlhr99pgayzirjksh8ibzzmz0kxbmv0y78d9ajgzn"))))
    (build-system gnu-build-system)
    ;; guile-readline is what the REPL the `art' command opens reads with;
    ;; guile-curl is what `(artanis client)' requests with.
    (propagated-inputs (list guile-json-4 guile-curl guile-readline guile-redis))
    (inputs (list argon2 bash-minimal guile-3.0-latest nspr nss))
    (native-inputs
     (list autoconf
           automake
           gnu-gettext                 ;for 'AC_LIB_LINKFLAGS_FROM_LIBS' macro
           bash-minimal                           ;for the `source' builtin
           pkg-config
           util-linux))                           ;for the `script' command
    (arguments
     `(#:modules (((guix build guile-build-system)
                   #:select (target-guile-effective-version))
                  ,@%default-gnu-modules)
       #:imported-modules ((guix build guile-build-system)
                           ,@%default-gnu-imported-modules)
       #:make-flags
       ;; The site paths are MOD_PATH here rather than (%site-dir), and guile
       ;; is passed by path because this runs before the set-paths phase.
       (let* ((out (assoc-ref %outputs "out"))
              (effective-version (target-guile-effective-version
                                  (assoc-ref %build-inputs "guile")))
              (scm (string-append out "/share/guile/site/" effective-version))
              (go (string-append out "/lib/guile/" effective-version
                                 "/site-ccache")))
         (list (string-append "MOD_PATH=" scm)
               (string-append "MOD_COMPILED_PATH=" go)))
       #:test-target "test"
       #:phases
       (modify-phases %standard-phases
         (add-after 'unpack 'patch-site-dir
           (lambda* (#:key outputs #:allow-other-keys)
             (substitute* "artanis/commands/help.scm"
               (("\\(%site-dir\\)")
                (string-append "\""
                               (assoc-ref outputs "out")
                               "/share/guile/site/"
                               (target-guile-effective-version)
                               "\"")))))
         (add-after 'unpack 'patch-reference-to-libnss
           (lambda* (#:key inputs #:allow-other-keys)
             (substitute* "artanis/security/nss.scm"
               (("ffi-binding \"libnss3\"")
                (string-append
                 "ffi-binding \""
                 (assoc-ref inputs "nss") "/lib/nss/libnss3.so"
                 "\""))
               (("ffi-binding \"libssl3\"")
                (string-append
                 "ffi-binding \"" (assoc-ref inputs "nss") "/lib/nss/libssl3.so\"")))))
         ;; Master hashes passwords with Argon2 through a foreign call, so the
         ;; library is loaded by absolute path just as libnss3 is.
         (add-after 'unpack 'patch-reference-to-libargon2
           (lambda* (#:key inputs #:allow-other-keys)
             (substitute* "artanis/security/passwd.scm"
               (("ffi-binding \"libargon2\"")
                (string-append "ffi-binding \""
                               (assoc-ref inputs "argon2")
                               "/lib/libargon2.so\"")))))
         ;; `(artanis db)' autoloads `dbi-params-query' and
         ;; `dbi-affected-rows', which guile-dbi only grew in 3.1 (Guix carries
         ;; 2.1.8).  Guile resolves an autoload all at once, so one absent name
         ;; leaves the whole module unbound and the pool cannot open; the two are
         ;; dropped here instead.  The cost is that a `DB-query' handed
         ;; `#:params', and `DB-affected-rows', need a newer guile-dbi; a plain
         ;; finished SQL string, which is all this project asks of it, still
         ;; works.  Bumping guile-dbi would drag the guile-dbd drivers that
         ;; mutastructura migrates with along with it.
         (add-after 'unpack 'trim-dbi-autoload
           (lambda _
             (substitute* "artanis/db.scm"
               (("[[:space:]]+dbi-params-query") "")
               (("[[:space:]]+dbi-affected-rows") ""))))
         (add-before 'build 'set-shell
           (lambda _ (setenv "SHELL" "/bin/sh")))
         (add-before 'install 'substitute-root-dir
           (lambda* (#:key outputs #:allow-other-keys)
             (let ((out (assoc-ref outputs "out")))
               (substitute* "Makefile"   ;ignore the execution of bash.bashrc
                 ((" /etc/bash.bashrc") " /dev/null"))
               (substitute* "Makefile"   ;set the root of config files to OUT
                 ((" /etc") (string-append " " out "/etc")))
               (mkdir-p (string-append out "/bin")))))
         (add-after 'install 'wrap-art
           (lambda* (#:key inputs outputs #:allow-other-keys)
             (let* ((out (assoc-ref outputs "out"))
                    (effective-version (target-guile-effective-version))
                    (bin (string-append out "/bin"))
                    (scm (string-append out "/share/guile/site/" effective-version))
                    (go (string-append out "/lib/guile/" effective-version
                                       "/site-ccache")))
               (wrap-program (string-append bin "/art")
                 `("GUILE_LOAD_PATH" ":" prefix
                   (,scm ,(getenv "GUILE_LOAD_PATH")))
                 `("GUILE_LOAD_COMPILED_PATH" ":" prefix
                   (,go ,(getenv "GUILE_LOAD_COMPILED_PATH"))))))))))
    (synopsis "Web application framework written in Guile")
    (description "GNU Artanis is a web application framework written in Guile
Scheme.  A web application framework (WAF) is a software framework that is
designed to support the development of dynamic websites, web applications, web
services and web resources.  The framework aims to alleviate the overhead
associated with common activities performed in web development.  Artanis
provides several tools for web development: database access, templating
frameworks, session management, URL-remapping for RESTful, page caching, and
more.")
    (home-page "https://www.gnu.org/software/artanis/")
    (license (list license:gpl3+ license:lgpl3+)))) ;dual license

(packages->manifest (list
                          ;; `maak olive-css' prunes the stylesheet the pages
                          ;; read with this library.
                          guile-olive-css
                          ;; `maak js' compiles the TypeScript sources the pages
                          ;; run; the compiler is the pinned release, not
                          ;; whatever a machine happens to have on its path.
                          (specification->package "node-typescript")
                          (specification->package "gettext")
                          (specification->package "make")
                          ;; `time' measures a command's CPU and peak memory for
                          ;; its log; wall time is measured without it.
                          (specification->package "time")
                          guile-3.0-latest
                          ;; Scriba is the channel's, like the rest of the
                          ;; collection: its 1.2.1 is what carries
                          ;; `(scriba artanis)', the adapter `ENTRY' installs.
                          guile-scriba
                          guile-ares-rs
                          artanis
                          guile-hygguile
                          guile-uuid
                          guile-kracht
                          ;; The sqlite layer binds values through guile-sqlite3;
                          ;; guile-dbi (which Artanis uses) can only take a
                          ;; finished SQL string.
                          (specification->package "guile-sqlite3")
                          guile-dbi
                          guile-gcrypt
                          guile-bewaking
                          guile-veritas
                          ;; The reference `maak docs' generates is written by
                          ;; guile-dokgen, which is the channel's too.
                          guile-dokgen
                          (specification->package "texinfo")
                          watchexec
                          guile-curl
                          sqlite
                          emacs-no-x
                          watchexec
                          bash-minimal
                          guile-dbd-sqlite3
                          mutastructura))
