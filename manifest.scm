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

;; The Artanis this project runs on is written out once, in `artanis.scm', and
;; loaded here and by `manifest.container.scm', so the two manifests name the
;; same package rather than two copies of it.
(load "artanis.scm")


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
