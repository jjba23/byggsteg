;;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

;;; Commentary:
;;
;; Where a deployment that is not a checkout on its own machine keeps the two
;; files that make it one: the `env.scm' its keys live in and the SQLite file
;; its runs live in.
;;
;; Both are named by the environment -- `BYGGSTEG_ENV' and `BYGGSTEG_DB' -- so
;; that a container, whose image carries the source and nothing a deployment
;; owns, can be pointed at the copies on the host.  The two readings that matter
;; are that the settings say where they default to, and that the SQLite layer
;; opens the file a deployment named rather than the one beside the server.

;;; Code:

(define-module (veritas unit deployment-paths-spec)
  #:use-module (veritas veritas)
  #:use-module (byggsteg preferences)
  #:use-module (byggsteg sqlite util)
  #:export (spec))

(define deployment-paths-suite
  (suite "Deployment Paths Suite"

         (test "The env file defaults to the checkout's own env.scm"
               (assert-equal #:expect "env.scm"
                             #:got (env-file)
                             #:name "a deployment that names none keeps env.scm")
               (assert-equal #:expect "/etc/byggsteg/env.scm"
                             #:got (parameterize ((env-file
                                                   "/etc/byggsteg/env.scm"))
                                     (env-file))
                             #:name "and one that names a file is handed it"))

         (test "The database file a deployment names is the one opened"
               (assert-equal #:expect "/etc/byggsteg/byggsteg.db"
                             #:got (parameterize ((database-path #f)
                                                  (database-file
                                                   "/etc/byggsteg/byggsteg.db"))
                                     (sqlite-database-path))
                             #:name "BYGGSTEG_DB is the file the layer opens")
               (assert-equal #:expect "byggsteg.db"
                             #:got (parameterize ((database-path #f)
                                                  (database-file ""))
                                     (sqlite-database-path))
                             #:name "an empty value names nothing, so the default stands")
               (assert-equal #:expect "/tmp/byggsteg-spec-takes-precedence.db"
                             #:got (parameterize ((database-path
                                                   "/tmp/byggsteg-spec-takes-precedence.db")
                                                  (database-file
                                                   "/etc/byggsteg/byggsteg.db"))
                                     (sqlite-database-path))
                             #:name "a caller that parameterised the path keeps it"))))

(define (spec)
  (veritas-run deployment-paths-suite))
