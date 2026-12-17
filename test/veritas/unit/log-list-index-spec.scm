;;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

;;; A page of runs is read from the log table by the moment the log was written.
;;;
;;; The log table is the one big table a deployment has: every row carries the
;;; output of a run -- a hundred and sixty kilobytes on average, a few of them
;;; megabytes -- and a deployment that has been up for a while holds a few
;;; thousand of them.  `/logs' asks for the newest twenty-four of them, and the
;;; page's poll asks again every twelve seconds.
;;;
;;; Without an index on the column the order is asked by, that reading is the
;;; whole table: SQLite read and sorted all 3374 rows of the deployment at
;;; /logs -- 540 MB of log text -- to hand back twenty-four, and did it again
;;; for every poll.  Measured there, the list was eleven to thirteen seconds a
;;; request and the same query is seventeen milliseconds read in index order:
;;; a page nobody waits for, and a server that answers nothing else while one
;;; is being read.
;;;
;;; What is read here is therefore the plan SQLite answers the two queries with
;;; rather than how long they take: a plan that sorts the table, or that walks
;;; it to find one run's logs, is the twelve seconds, wherever the machine
;;; running the suite is fast enough to hide them.  The database is built from
;;; the migration files themselves, so the index has to be one the deployment
;;; makes.

(define-module (veritas unit log-list-index-spec)
  #:use-module (veritas veritas)
  #:use-module (kracht sql)
  #:use-module (sqlite3)
  #:use-module (ice-9 textual-ports)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:export (spec))

;;; ====== The throwaway database ======

(define spec-db
  (format #f "/tmp/byggsteg-log-list-index-spec-~a.db"
          (getpid)))

;; The schema, and the migration that indexes the log table: what a database
;; that has run them is read from.
(define migrations
  '("2026-04-07_12:21:00_init_byggsteg_schema.sql"
    "2026-12-17_22:30:00_index_the_log_table.sql"))

(define (migration-path name)
  (let ((here (current-filename)))
    (string-append (if (string? here)
                       (dirname (dirname (dirname (dirname here)))) ".")
                   "/resources/migrations/sqlite/" name)))

(define (create-schema! db)
  "Run every statement of every migration over DB."
  (for-each (lambda (name)
              (for-each (lambda (statement)
                          (if (string-any char-set:graphic statement)
                              (sqlite-exec db statement)))
                        (string-split (call-with-input-file (migration-path
                                                             name)
                                        get-string-all) #\;)))
            migrations))

(if (file-exists? spec-db)
    (delete-file spec-db))
(let ((db (sqlite-open spec-db)))
  (create-schema! db)
  (sqlite-close db))

;;; ====== The two readings the console asks for ======

;; The columns `get-logs' selects, and the ones `get-logs-by-job-ids' selects
;; beside it: the same list, read for a page of runs and for the logs of the
;; runs a page names.
(define log-columns '(id title job-id log-data created-at updated-at))

;; The query a page of runs is read with: the newest logs first.
(define list-query
  (sql-select "log"
              #:columns log-columns
              #:order-by '((created-at desc))
              #:limit 24
              #:offset 0))

;; The query a page of runs reads the logs of the runs it names with.
(define logs-of-runs-query
  (sql-select "log"
              #:columns log-columns
              #:where (list (list 'job-id
                                  'in
                                  '("spec-job-1" "spec-job-2")))))

(define (plan-of query)
  "The plan SQLite answers QUERY with, one line per step it takes.

The statement is the query itself, built by the same module the repositories
build theirs with, and explained rather than run -- so the reading is of the
query a deployment issues and not of one written out here by hand."
  (let* ((db (sqlite-open spec-db))
         (stmt (sqlite-prepare db
                               (string-append "EXPLAIN QUERY PLAN "
                                              (sql-query-sql query)))))
    (apply sqlite-bind-arguments stmt (sql-query-params query))
    (let loop ((lines '()))
      (let ((row (sqlite-step stmt)))
        (if row
            (loop (cons (vector-ref row 3) lines))
            (begin (sqlite-finalize stmt)
                   (sqlite-close db)
                   (reverse lines)))))))

(define (plan-names? plan name)
  "Whether PLAN reads the index NAME."
  (any (lambda (line)
         (and (string-contains line name) #t))
       plan))

(define (plan-sorts? plan)
  "Whether PLAN sorts the table it reads rather than reading it in order."
  (any (lambda (line)
         (and (string-contains line "TEMP B-TREE") #t))
       plan))

(define (plan-scans? plan)
  "Whether PLAN walks the table rather than searching it."
  (any (lambda (line)
         (string-prefix? "SCAN" line))
       plan))

;;; ====== The suite ======

(define log-list-index-suite
  (suite "the list of runs, as SQLite reads it"
         #:shuffle? #f
         #:concurrent? #f
         #:after-all (lambda (vc)
                       (for-each (lambda (path)
                                   (if (file-exists? path)
                                       (delete-file path)))
                                 (list spec-db
                                       (string-append spec-db "-wal")
                                       (string-append spec-db "-shm"))))
         (test "The newest runs are read in the index's order, not sorted"
               (assert-false (plan-sorts? (plan-of list-query))
                             #:name
                "the page of runs does not sort the log table to find its rows")
               (assert-true (plan-names? (plan-of list-query)
                                         "log_created_at_index")
                            #:name
                "the newest runs come from the index on the log's moment"))

         (test "The logs of the runs a page names are searched, not scanned"
               (assert-true (plan-names? (plan-of logs-of-runs-query)
                                         "log_job_id_index")
                            #:name
                "the logs of a page's runs are found through the index on the run")
               (assert-false (plan-scans? (plan-of logs-of-runs-query))
                             #:name
                "and no run's logs are read by walking the whole table"))))

(define (spec)
  (veritas-run log-list-index-suite))
