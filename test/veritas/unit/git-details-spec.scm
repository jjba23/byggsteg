;;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

;;; Commentary:
;;
;; What a job's log says about the commit it built.
;;
;; The step that describes the commit is the first thing a job runs in its
;; clone, before any target, and it used to name the commit as `HEAD^..HEAD' --
;; a range that needs the commit to have a parent.  The first commit of a
;; branch has none: git answers a usage error, the step fails, and the job is
;; over before it built anything.  So a project whose branch was one commit
;; long could not be built at all, and the log of every such run said
;;
;;   fatal: ambiguous argument 'HEAD^..HEAD': unknown revision
;;
;; The fixture is made with the git a deployment runs its jobs with, in the
;; same way `(veritas unit clones-spec)' makes its throwaway clones.

;;; Code:

(define-module (veritas unit git-details-spec)
  #:use-module (veritas veritas)
  #:use-module (byggsteg job steps)
  #:use-module (byggsteg preferences)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define spec-root
  (format #f "/tmp/byggsteg-git-details-spec-~a/" (getpid)))

(define (sh command)
  "Run COMMAND, and say whether it succeeded."
  (let ((status (system command)))
    (and (number? status)
         (equal? 0 (status:exit-val status)))))

(define (write-file! path text)
  (call-with-output-file path
    (lambda (port) (display text port))))

(define (commit! path message)
  "Commit what is in PATH as MESSAGE, answering whether it worked.

The identity is given here rather than read from a machine's git
configuration, and signing is off: a fixture is not a contribution, and a
machine set up to sign every commit has no key for an imaginary one."
  (sh (format #f "git -C ~s -c commit.gpgsign=false -c user.email=spec@example.org -c user.name=spec commit -q -m ~s"
              path message)))

(define (make-branch! project commits)
  "Make PROJECT's `trunk' clone holding COMMITS, a list of (FILE . TEXT)."
  (let ((path (format #f "~a~a/trunk" spec-root project)))
    (sh (format #f "mkdir -p ~s" path))
    (sh (format #f "git -C ~s init -q -b trunk" path))
    (for-each (lambda (commit)
                (write-file! (format #f "~a/~a" path (car commit))
                             (cdr commit))
                (sh (format #f "git -C ~s add ~a" path (car commit)))
                (commit! path (format #f "add ~a" (car commit))))
              commits)
    path))

(make-branch! "fresh" '(("Makefile" . "test:\n\t@true\n")))
(make-branch! "history" '(("Makefile" . "test:\n\t@true\n")
                          ("README" . "the second commit\n")))

(define* (details project)
  "The step that describes the commit, run in PROJECT's clone."
  (parameterize ((job-clone-location spec-root))
    (git-details-step #:project project #:branch-name "trunk")))

(define git-details-suite
  (suite "Git Details Suite"

         (test "A branch whose first commit is the one built says what it added"
               (let ((step (details "fresh")))
                 (assert-true (step-result-succeeded? step)
                              #:name "the first commit of a branch does not fail the step")
                 (assert-true (and (string-contains (step-result-stdout step)
                                                    "add Makefile")
                                   #t)
                              #:name "and the log says what the commit is")
                 (assert-true (and (string-contains (step-result-stdout step)
                                                    "A\tMakefile")
                                   #t)
                              #:name "with the file it added")))

         (test "A branch with history names the commit at its tip"
               (let ((step (details "history")))
                 (assert-true (step-result-succeeded? step)
                              #:name "the step finished")
                 (assert-true (and (string-contains (step-result-stdout step)
                                                    "add README")
                                   #t)
                              #:name "the last commit is the one described")
                 (assert-true (and (string-contains (step-result-stdout step)
                                                    "A\tREADME")
                                   #t)
                              #:name "with the file that commit added")))))

(define (spec)
  (veritas-run git-details-suite))
