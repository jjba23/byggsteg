;;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

(use-modules (guix packages)
             (gnu)
             (gnu packages)
             (guix utils)
             (guix git-download)
             (guix download)
             (guix build-system gnu)
             (gnu packages admin)
             (gnu packages guile)
             (gnu packages curl)
             (gnu packages base)
             (gnu packages bash)
             (gnu packages nss)
             (gnu packages gnupg)
             (gnu packages guile-xyz)
             (gnu packages pkg-config)
             (guix build-system guile)
             (gnu packages linux)
             (gnu packages rust-apps)
             (gnu packages perl)
             (gnu packages compression)
             (gnu packages sqlite)
             (gnu packages texinfo)
             (gnu packages autotools)
             (gnu packages tls)
             (gnu packages emacs)
             (gnu packages vim)
             ((guix licenses)
              #:prefix license:))

(define-public guile-hygguile
  (package
    (name "guile-hygguile")
    (version "2.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://codeberg.org/jjba23/hygguile.git")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1vdqzxs2n97iqk53p0an3fzxrghh12q14v3ahm84yf7pcyyyny2d"))))
    (build-system guile-build-system)
    (native-inputs (list guile-uuid guile-3.0))
    (arguments
     (list
      #:source-directory "src"))
    (home-page "https://codeberg.org/jjba23/hygguile")
    (synopsis "Web UI component library for Guile Scheme projects")
    (description
     "Hygguile is a library that allows you to create cozy web user-interfaces
using Guile Scheme, by defining an expressive domain-specific language (DSL),
and by leveraging the power of S-expressions, SXML and TailwindCSS.

The project aims to provide reusable, professional-looking and accessible
web components, whose names resemble the HTML counterparts, thus
easing the learning curve, and reducing the cognitive load.")
    (license license:lgpl3+)))

(define-public guile-kracht
  (package
    (name "guile-kracht")
    (version "0.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://codeberg.org/jjba23/kracht.git")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ayazqxg5rcvfpabfican1a2mzix63nklj06ksdb34zlbbiqzcjr"))))
    (build-system guile-build-system)
    (native-inputs (list guile-3.0))
    (arguments
     (list
      #:source-directory "src"))
    (home-page "https://codeberg.org/jjba23/kracht")
    (synopsis
     "Good prelude for Guile Scheme, an opt-in enhancement to the standard library")
    (description
     "Good prelude for Guile Scheme, an opt-in enhancement to the standard library. kracht means power/strength in the Dutch language, and is also a recursive acronym which stands for: KRACHT Reliable And Consistent Helper Tools")
    (license license:lgpl3+)))

(define-public guile-bewaking
  (package
    (name "guile-bewaking")
    (version "0.4.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://codeberg.org/jjba23/bewaking.git")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "037czgxcpay9d7yawz2byi1y5nnpp012qpi810p5lvz3xgg1avpy"))))
    (build-system guile-build-system)
    (native-inputs (list guile-uuid guile-gcrypt guile-3.0))
    (arguments
     (list
      #:source-directory "src"))
    (home-page "https://codeberg.org/jjba23/bewaking")
    (synopsis "Authentication / Authorization library for Guile Scheme")
    (description
     "bewaking is a library that helps you with secure tokens.
It allows you to create and verify lifetime-limited encrypted digital
credentials that carry information securely.

Tokens are protected through multiple layers of cryptography techniques
and obfuscation tricks, producing secure tokens you can use for example for
user sessions on the web or authenticating API calls.")
    (license license:lgpl3+)))

(define-public guile-scriba
  (package
    (name "guile-scriba")
    (version "0.4.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://codeberg.org/jjba23/scriba.git")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06b6dqp88n10x495jqazzdb87p2968p3wqccdq2lk2291iyplg73"))))
    (build-system guile-build-system)
    (arguments
     (list
      #:source-directory "src"))
    (propagated-inputs (list guile-json-4))
    (inputs (list guile-3.0))
    (synopsis "Structured logging framework for Guile Scheme")
    (description
     "Scriba is a structured logging library for GNU Guile that prioritizes
flexibility and observability.  It provides modular log routing, formatting,
and filtering, allowing developers to generate human-readable console logs
during development and machine-readable JSON logs for production environments.
Key features include an auto-logger configured via environment variables,
dynamically scoped log contexts using Scheme parameters, ahead-of-time log
level filtering, and minimal runtime overhead achieved through memoization
and compile-time macros.")
    (home-page "https://codeberg.org/jjba23/scriba")
    (license license:lgpl3+)))

(define-public guile-veritas
  (package
    (name "guile-veritas")
    (version "1.6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jjba23/veritas.git")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1lb80y2dks68a2jlr5xix9m8pyqnzwiqiaynbl05p463xxhzs0v7"))))
    (build-system guile-build-system)
    (arguments
     (list
      #:source-directory "src"))
    (native-inputs (list guile-3.0))
    (propagated-inputs (list guile-fibers guile-json-4)) ;for versions >= 2.0.0
    (home-page "https://github.com/jjba23/veritas")
    (synopsis "Testing framework for Guile")
    (description
     "Veritas is a testing framework for Guile with an @acronym{EDSL,
embedded domain specific language} to define test suites.  Emphasis is placed
on legible, maintainable tests.  Veritas shuffles tests and runs them
concurrently by default.")
    (license license:lgpl3+)))

;; Schema migrations, applied by `maak migrate' and `maak init-db'.
;;
;; The package is defined here rather than taken from the pinned Guix channel,
;; whose `(gnu packages databases)' still carries an older mutastructura: the
;; manifest is what pins the release this project migrates with, and the version
;; is bumped in one place when a new one is wanted.  The build phases and the
;; runtime inputs mirror mutastructura's own guix.scm, which is the definition
;; the upstream tool builds and ships with.
(define-public mutastructura
  (package
    (name "mutastructura")
    (version "0.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://codeberg.org/jjba23/mutastructura.git")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "10i6rxrpfxvcwbjrr4g84d8bmy4jc1cgy24hrwrl1jbhgda47gx5"))))
    (build-system guile-build-system)
    (arguments
     (list
      #:source-directory "src"
      #:modules '((guix build guile-build-system)
                  (guix build utils)
                  (ice-9 match))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'install-program-files
            (lambda _
              (let* ((bin (string-append #$output "/bin"))
                     (share (string-append #$output "/share")))
                (copy-recursively "resources"
                                  (string-append share "/resources"))
                (install-file "scripts/mutastructura" bin)
                (chmod (string-append bin "/mutastructura") #o755))))
          (add-after 'unpack 'fix-paths
            (lambda* (#:key inputs #:allow-other-keys)
              (for-each (match-lambda
                          ((pattern program format-string)
                           (substitute* "scripts/mutastructura"
                             ((pattern)
                              (format #f format-string
                                      (search-input-file inputs
                                                         (string-append "bin/"
                                                          program)))))))
                        '(("readlink -f " "readlink" "~s -f ")
                          ("realpath " "realpath" "~s ")
                          ("dirname " "dirname" "~s ")
                          ("getopt " "getopt" "~s ")
                          ("exec guile " "guile" "exec ~s "))))))))
    (propagated-inputs (list guile-dbi guile-dbd-mysql guile-dbd-sqlite3
                             guile-dbd-postgresql guile-gcrypt))
    (inputs (list guile-3.0 bash-minimal coreutils util-linux))
    (home-page "https://codeberg.org/jjba23/mutastructura")
    (synopsis "Relational database schema migrations powered by Guile Scheme")
    (description
     "Mutastructura provides a familiar, declarative and transactional
approach to managing database states.  It exposes a user-friendly
@acronym{CLI, command-line interface} and has support for PostgreSQL, MySQL, and SQLite.
It also exposes library functions and can be imported and used directly from other Guile code.

Features include executing migrations transactionally and computing SHA256
checksums to track schema evolution in a @code{migrations_history} table.")
    (license license:agpl3+)))

;; The stylesheet this project is set in is generated and pruned by Olive CSS,
;; so its library is a build input: `maak olive-css' runs the pruner from
;; `resources/olive-css/prune.scm'.  The package is defined here rather than
;; taken from the pinned channel, whose guile-olive-css is 2.0.12: that release
;; cannot read this project's classes, which are the quoted lists `mk-class'
;; takes, and the `scheme' mode that reads them arrived in 2.3.0.
(define-public guile-olive-css
  (package
    (name "guile-olive-css")
    (version "2.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jjba23/olive-css.git")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "04lcr0lgf2nyfgfffahjsq597g3z5gpph724380b3hyf45bmls0s"))))
    (build-system guile-build-system)
    (arguments
     (list
      #:source-directory "src"
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'install-resources
            (lambda _
              (copy-recursively
               "resources"
               (string-append #$output "/share/olive-css/resources")))))))
    (native-inputs (list guile-3.0))
    (home-page "https://github.com/jjba23/olive-css")
    (synopsis "Utility-class CSS framework written in Guile Scheme")
    (description
     "Olive CSS generates a utility-class stylesheet from S-expressions.  Every
declaration is a Scheme value rather than a string, the stylesheet is produced
by the library, and the tree shaker keeps only the rules whose classes appear
in a directory of sources.  Prebuilt stylesheets for the jointhefreeworld
projects are installed under share/olive-css/resources/css.")
    (license license:expat)))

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
                          ;; guile-dokgen, which comes from the
                          ;; jointhefreeworld channel rather than from Guix.
                          (specification->package "guile-dokgen")
                          (specification->package "texinfo")
                          watchexec
                          guile-curl
                          sqlite
                          emacs-no-x
                          watchexec
                          bash-minimal
                          guile-dbd-sqlite3
                          mutastructura))
