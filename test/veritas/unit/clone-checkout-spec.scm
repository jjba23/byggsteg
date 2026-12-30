;;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

;;; Commentary:
;;
;; Bringing a clone of a branch up to date when another git process holds a lock
;; on it.
;;
;; The clone is one directory per project and branch, and the deployments that
;; run more than one job for the same branch at once -- or a git of an operator
;; looking at the clone -- leave `index.lock' behind for as long as they run.
;; The step that updates the clone used to try the fetch three times and the
;; checkout once, so a job whose fetch won the race and whose checkout met
;; `index.lock' failed with
;;
;;   fatal: Unable to create '.../trunk/.git/index.lock': File exists.
;;
;; The reading below holds the lock for a second and lets it go: the update has
;; to wait for it and finish on the commit the branch moved to.

;;; Code:

(define-module (veritas unit clone-checkout-spec)
  #:use-module (veritas veritas)
  #:use-module (byggsteg job steps)
  #:use-module (byggsteg preferences)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define spec-root
  (format #f "/tmp/byggsteg-clone-checkout-spec-~a/" (getpid)))

;; The branch the fixture pushes to, and the clone the step updates: the step
;; names a clone by the project and the branch it belongs to.
(define origin-dir (string-append spec-root "origin.git/"))
(define work-dir (string-append spec-root "work/"))
(define clone-dir (string-append spec-root "clone/trunk/"))
(define lock-file (string-append clone-dir ".git/index.lock"))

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

The identity is given here and signing is off, for the reason the fixture of
`(veritas unit git-details-spec)' gives: a fixture is not a contribution."
  (sh (format #f "git -C ~s -c commit.gpgsign=false -c user.email=spec@example.org -c user.name=spec commit -q -m ~s"
              path message)))

(define (push-file! name text message)
  "Commit NAME holding TEXT on the fixture's `trunk', push it, and return whether it worked."
  (and (write-file! (string-append work-dir name) text)
       (sh (format #f "git -C ~s add ~a" work-dir name))
       (commit! work-dir message)
       (sh (format #f "git -C ~s push -q origin trunk" work-dir))))

(define fixture
  (and (sh (format #f "mkdir -p ~s" work-dir))
       (sh (format #f "git -C ~s init -q -b trunk" work-dir))
       (sh (format #f "git init -q --bare ~s" origin-dir))
       (sh (format #f "git -C ~s remote add origin ~s" work-dir origin-dir))
       (push-file! "Makefile" "test:\n\t@true\n" "the first commit")
       #t))

(define (update-clone)
  "Bring the fixture's clone of `trunk' up to date, as the clone step does."
  (parameterize ((job-clone-location spec-root))
    (clone-repo-step #:project "clone"
                     #:branch-name "trunk"
                     #:clone-url origin-dir)))

(define clone-suite
  (suite "updating a clone while git is locked"

         (test "the clone is made, and moved to the commit the branch went to"
               (assert-true fixture
                            #:name "the throwaway origin was made")
               (let* ((made (update-clone))
                      (moved (begin
                               (push-file! "README" "the second commit\n"
                                           "the second commit")
                               (sh (format #f "touch ~s" lock-file))
                               ;; The lock is another process's and it goes away
                               ;; a moment after the checkout meets it.
                               (sh (format #f "(sleep 1; rm -f ~s) >/dev/null 2>&1 &"
                                           lock-file))
                               (update-clone))))
                 (assert-true (step-result-succeeded? made)
                              #:name "the first run cloned the branch")
                 (assert-true (step-result-succeeded? moved)
                              #:name "a lock that clears does not fail the update")
                 (assert-true (and (string-contains (step-result-stdout moved)
                                                    "retrying")
                                   #t)
                              #:name "and the log says the lock was waited for")
                 (assert-true (file-exists? (string-append clone-dir "README"))
                              #:name "the clone is at the commit the branch moved to")))))

(define (spec)
  (veritas-run clone-suite))
