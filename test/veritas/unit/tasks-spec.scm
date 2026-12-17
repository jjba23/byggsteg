;;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

;;; Commentary:
;;
;; The vocabulary a job is written in, read the way a client reads it.
;;
;; Three kinds of reading, and each is a way the vocabulary could be wrong
;; rather than merely smaller:
;;
;;   - a name twice, which would make `GET /api/v2/tasks' answer with two
;;     readings of one task and a client pick whichever it read first;
;;   - a target with no `maak-' or `make-' spelling, or a spelling that
;;     does not parse back to the target it names, which would leave a
;;     client unable to ask for the runner it wants;
;;   - a runner chosen by the machine rather than by the checkout: `test'
;;     on a clone that has a `maak.scm' has to be `maak test', because
;;     that is the whole point of not writing `maak-test' in a job.
;;
;; The last one is read by running the target for real, in a throwaway
;; clone with a Makefile and a fake `maak' on PATH, so what is read is the
;; command the worker would run rather than the command a table says.
;;
;; The machine tasks -- the deploy, the restart -- are read the same way,
;; for the privilege they run with: they run as the account byggsteg runs
;; as, and ask the machine for root only when the job's `sudo' field says
;; so.  A fake `sudo' on the same PATH says what it was handed.

;;; Code:

(define-module (veritas unit tasks-spec)
  #:use-module (veritas veritas)
  #:use-module (byggsteg job tasks)
  #:use-module (byggsteg job steps)
  #:use-module (byggsteg preferences)
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

;;; ====== A throwaway checkout ======

(define spec-root
  (format #f "/tmp/byggsteg-tasks-spec-~a" (getpid)))

(define (write-file path text)
  (call-with-output-file path
    (lambda (port) (display text port))))

(define (make-executable path text)
  (write-file path text)
  (chmod path #o755))

(define (holds? text needle)
  (and (string-contains text needle) #t))

(define (prepare-checkout!)
  "Make one throwaway clone per runner, and one that keeps two runner files."
  (let ((make-clone (format #f "~a/make-project/trunk" spec-root))
        (maak-clone (format #f "~a/maak-project/trunk" spec-root))
        (just-clone (format #f "~a/just-project/trunk" spec-root))
        (both-clone (format #f "~a/both-project/trunk" spec-root))
        (priority-clone (format #f "~a/priority-project/trunk" spec-root))
        ;; A project whose name has a space in it: a name a job wrote is quoted
        ;; as one word, so the `cd' into its clone is still one word.
        (space-clone (format #f "~a/my project/trunk" spec-root))
        (bin (format #f "~a/bin" spec-root)))
    (for-each (lambda (dir)
                (unless (file-exists? dir)
                  (mkdir dir)))
              (list spec-root
                    (dirname make-clone)
                    make-clone
                    (dirname maak-clone)
                    maak-clone
                    (dirname just-clone)
                    just-clone
                    (dirname both-clone)
                    both-clone
                    (dirname priority-clone)
                    priority-clone
                    (dirname space-clone)
                    space-clone
                    bin))
    ;; A Makefile with the two targets the readings ask for.  `@echo' so the
    ;; recipe line is not printed as well: what is read is the target's own
    ;; output.
    (write-file (format #f "~a/Makefile" make-clone)
                "publish:\n\t@echo make-published\ntest:\n\t@echo make-tested\n")
    ;; A clone that has a maak.scm, one that has a justfile, and one that
    ;; has both a maak.scm and a Makefile, which is the case a prefix exists
    ;; for.
    (write-file (format #f "~a/maak.scm" maak-clone) "")
    (write-file (format #f "~a/justfile" just-clone) "")
    (write-file (format #f "~a/maak.scm" both-clone) "")
    (write-file (format #f "~a/Makefile" both-clone)
                "test:\n\t@echo make-tested\n")
    ;; A checkout that keeps a justfile beside a Makefile: the runner table
    ;; prefers Just, so a bare `test' is `just test'.
    (write-file (format #f "~a/justfile" priority-clone) "")
    (write-file (format #f "~a/Makefile" priority-clone)
                "test:\n\t@echo make-tested\n")
    (write-file (format #f "~a/maak.scm" space-clone) "")
    ;; A `maak' and a `just' that say which target they were asked for, so a
    ;; reading can tell `maak test' from `make test' from `just test'
    ;; without needing either tool installed.
    (make-executable (format #f "~a/maak" bin)
                     "#!/bin/sh\necho maak-ran \"$@\"\n")
    (make-executable (format #f "~a/just" bin)
                     "#!/bin/sh\necho just-ran \"$@\"\n")
    ;; A `sudo' and a `herd' of the same kind: a machine task is read by the
    ;; words it is made of, and a reading that reached the real `sudo' would
    ;; ask the account running the suite for a password.
    (make-executable (format #f "~a/sudo" bin)
                     "#!/bin/sh\necho sudo-ran \"$@\"\n")
    ;; One line per argument, so that a name handed to it as one word can be
    ;; told from a name the shell split and ran.
    (make-executable (format #f "~a/herd" bin)
                     "#!/bin/sh\nfor a in \"$@\"; do echo \"herd-arg=$a\"; done\n")))

(prepare-checkout!)

;; The throwaway bin first, then the PATH the suite was started with.
;;
;; Prepending rather than replacing is what makes the readings the same on
;; every machine: the fake `maak' and `just' shadow whatever the host has,
;; while `make' -- and the `bash' a step is spawned with -- are found where
;; the run found them.  Replacing the PATH with /usr/bin:/bin works on a
;; distribution that keeps Make there and fails on a Guix machine, where
;; `maak test' runs inside the pinned manifest and Make is in /gnu/store.
(define spec-path
  (string-append (format #f "~a/bin" spec-root)
                 ":" (or (getenv "PATH") "/usr/bin:/bin")))

(define* (run-target #:key project task)
  "Run TASK in PROJECT's clone, with the throwaway PATH, and answer the step."
  (parameterize ((job-clone-location (string-append spec-root "/")))
    (target-step #:project project
                 #:branch-name "trunk"
                 #:task task
                 #:env (list (cons "PATH" spec-path)))))

(define (command-output result)
  "The command's own output, less the completion line the runner appends."
  (let ((text (step-result-stdout result)))
    (let loop ((markers '("\n✓ command " "\n✗ command ")))
      (if (null? markers)
          text
          (let ((at (string-contains text (car markers))))
            (if at (substring text 0 at) (loop (cdr markers))))))))

(define make-publish (run-target #:project "make-project" #:task "publish"))
(define make-test (run-target #:project "make-project" #:task "test"))
(define maak-test (run-target #:project "maak-project" #:task "test"))
(define just-test (run-target #:project "just-project" #:task "test"))
(define priority-test (run-target #:project "priority-project" #:task "test"))
(define both-maak (run-target #:project "both-project" #:task "maak-test"))
(define both-make (run-target #:project "both-project" #:task "make-test"))

;;; ====== The machine tasks, and the privilege they run with ======
;;;
;;; A task that acts on the machine -- a deploy, a service restart -- is run as
;;; the account byggsteg runs as.  A deployment whose jobs need root says so in
;;; the job's own `sudo' field, which is a boolean key argument to the step, and
;;; `sudo' is added to the command there rather than being assumed here: a job
;;; that never asked for it must not be handed a command that asks the machine
;;; for a password it does not have.
;;;
;;; The words are read off the step's own command and off what the command
;;; printed -- the `sudo' in the throwaway bin says what it was handed -- so the
;;; reading is of a command that ran, not of a table.

(define (machine-environment)
  "The environment a machine task is run in: the throwaway PATH."
  (list (cons "PATH" spec-path)))

(define* (deploy-step-here #:key (sudo? #f))
  (parameterize ((job-clone-location (string-append spec-root "/")))
    (deploy-step #:project "maak-project"
                 #:branch-name "trunk"
                 #:task "maak-deploy"
                 #:env (machine-environment)
                 #:sudo? sudo?)))

(define* (restart-step-here #:key (sudo? #f))
  (parameterize ((job-clone-location (string-append spec-root "/")))
    (restart-step #:project "maak-project"
                  #:branch-name "trunk"
                  #:env (machine-environment)
                  #:sudo? sudo?)))

(define* (pull-and-deploy-step-here #:key (sudo? #f))
  (parameterize ((job-clone-location (string-append spec-root "/")))
    (pull-and-deploy-step #:project "maak-project"
                          #:branch-name "trunk"
                          #:env (machine-environment)
                          #:sudo? sudo?)))

(define (sudo-readings)
  "The commands a machine task runs, as the job's `sudo' field asks."
  (let ((deploy (deploy-step-here))
        (root-deploy (deploy-step-here #:sudo? #t))
        (restart (restart-step-here))
        (root-restart (restart-step-here #:sudo? #t))
        (pull (pull-and-deploy-step-here))
        (root-pull (pull-and-deploy-step-here #:sudo? #t)))
    (list (list 'a-deploy-asked-for-no-root
                (string-suffix? "&& maak deploy" (step-result-cmd deploy)))
          (list 'the-deploy-command-is-not-sudo
                (and (not (string-contains (step-result-cmd deploy) "sudo")) #t))
          (list 'the-deploy-ran
                (and (string-contains (step-result-stdout deploy)
                                      "maak-ran deploy")
                     #t))
          (list 'a-deploy-that-asked-for-root
                (string-suffix? "&& sudo maak deploy"
                                (step-result-cmd root-deploy)))
          (list 'the-deploy-through-sudo
                (and (string-contains (step-result-stdout root-deploy)
                                      "sudo-ran maak deploy")
                     #t))
          (list 'a-restart-asked-for-no-root
                (string-suffix? "&& herd enable 'maak-project' || true && herd restart 'maak-project' || true"
                                (step-result-cmd restart)))
          (list 'the-restart-command-is-not-sudo
                (and (not (string-contains (step-result-cmd restart) "sudo")) #t))
          (list 'a-restart-that-asked-for-root
                (string-suffix? "&& sudo herd enable 'maak-project' || true && sudo herd restart 'maak-project' || true"
                                (step-result-cmd root-restart)))
          (list 'a-pull-and-deploy-asked-for-no-root
                (string-suffix? "&& make deploy" (step-result-cmd pull)))
          (list 'the-pull-and-deploy-command-is-not-sudo
                (and (not (string-contains (step-result-cmd pull) "sudo")) #t))
          (list 'a-pull-and-deploy-that-asked-for-root
                (string-suffix? "&& sudo make deploy"
                                (step-result-cmd root-pull)))
          ;; The field is a boolean, and only a real one is root: a job that
          ;; wrote `(sudo . "yes")' -- or a list, or a symbol -- asked for
          ;; something that is not a yes, and byggsteg reads it as the no it is.
          (list 'a-string-is-not-a-yes
                (not (string-contains (step-result-cmd (deploy-step-here
                                                        #:sudo? "yes"))
                                      "sudo")))
          (list 'a-symbol-is-not-one
                (not (string-contains (step-result-cmd (deploy-step-here
                                                        #:sudo? 'yes))
                                      "sudo"))))))

;;; ====== A name a job wrote cannot run a command of its own ======
;;;
;;; A job's fields are Lisp a request sent, so a project, a branch, a daemon name,
;;; a clone URL or an artifact path is text somebody else chose.  What byggsteg
;;; builds out of them is a shell command, so each is quoted as one word -- a
;;; machine task with sudo behind it would otherwise be root for a name that
;;; holds a `;' in it.
;;;
;;; Each reading below runs the command a name with shell syntax in it makes, and
;;; asks the file it would have touched: a name that runs nothing of its own is
;;; one word, and the throwaway `herd' says what it was handed, one line per
;;; argument, so a name that arrived whole can be told from a name the shell
;;; split.  The last reading is the other side of the same rule: a project whose
;;; name has a space in it is quoted too, and its target runs.

(define injected-marker (format #f "~a/injected" spec-root))

(define (injected?)
  "Whether a command ran the `touch' a name held, and clear the file again."
  (let ((ran? (file-exists? injected-marker)))
    (if ran? (delete-file injected-marker) #t)
    (and ran? #t)))

(define (command-syntax name)
  "NAME with a command of its own after it, as an unquoted shell reads it."
  (format #f "~a; touch ~a" name injected-marker))

(define (substitution-syntax name)
  "NAME with a command of its own inside it, which a double quote still runs."
  (format #f "~a$(touch ~a)" name injected-marker))

(define* (restart-as #:key project branch-name daemon-name)
  (parameterize ((job-clone-location (string-append spec-root "/")))
    (restart-step #:project project
                  #:branch-name branch-name
                  #:daemon-name daemon-name
                  #:env (machine-environment))))

(define (quote-readings)
  "What a job's names can and cannot do to the command it is run in."
  (let* ((daemon-name (command-syntax "svc"))
         (named (restart-as #:project "maak-project" #:branch-name "trunk"
                            #:daemon-name daemon-name))
         (named-ran (injected?))
         (project-ran (begin (restart-as #:project (command-syntax "proj")
                                         #:branch-name "trunk"
                                         #:daemon-name "svc")
                             (injected?)))
         (branch-ran (begin (restart-as #:project "maak-project"
                                        #:branch-name (command-syntax "trunk")
                                        #:daemon-name "svc")
                            (injected?)))
         (url-ran (begin (parameterize ((job-clone-location
                                        (string-append spec-root "/")))
                           (clone-repo-step #:project "quote-project"
                                            #:branch-name "trunk"
                                            #:clone-url
                                            (substitution-syntax
                                             "https://example.org/x.git")))
                         (injected?)))
         (artifact-ran (begin (parameterize ((job-clone-location
                                             (string-append spec-root "/"))
                                            (artifact-location
                                             (string-append spec-root "/artifacts/")))
                                (collect-artifacts-step
                                 #:id "spec-quote"
                                 #:title "spec-quote"
                                 #:artifact-repo #f
                                 #:project "quote-project"
                                 #:branch-name "trunk"
                                 #:artifacts (list (substitution-syntax "dist"))))
                              (injected?))))
    (list (list 'the-daemon-name-is-one-word
                (holds? (step-result-stdout named)
                        (format #f "herd-arg=~a" daemon-name)))
          (list 'and-its-command-ran-nothing-of-its-own named-ran)
          (list 'so-did-the-project project-ran)
          (list 'so-did-the-branch branch-ran)
          (list 'so-did-the-clone-url url-ran)
          (list 'so-did-the-artifact-path artifact-ran)
          (list 'a-project-with-a-space-in-it-still-runs
                (holds? (step-result-stdout
                         (run-target #:project "my project" #:task "test"))
                        "maak-ran test")))))

;;; ====== The readings ======

(define names (map car pipeline-tasks))

(define target-names
  (map car (assoc-ref pipeline-task-groups 'targets)))

(define machine-names
  (map car (assoc-ref pipeline-task-groups 'machine)))

(define anything-names
  (map car (assoc-ref pipeline-task-groups 'anything)))

(define bare-target-names
  (map car target-task-readings))

(define tasks-suite
  (suite "Tasks Suite"

         (test "Every task is named once and described"
               (assert-equal #:expect (length names)
                             #:got (length (delete-duplicates names))
                             #:name "No task is named twice")
               (assert-true (every (lambda (task)
                                     (let ((reading (cdr task)))
                                       (and (string? reading)
                                            (positive? (string-length reading)))))
                                   pipeline-tasks)
                            #:name "Every task has a reading, since a client is handed it")
               (assert-true (every (lambda (name)
                                     (and (string? name)
                                          (positive? (string-length name))
                                          (not (string-any char-whitespace? name))))
                                   names)
                            #:name "A name is one word, so a job can write it"))

         (test "The three families are all there, and none is empty"
               (assert-true (and (member "test" bare-target-names) #t)
                            #:name "a target a project is likely to have")
               (assert-true (and (member "deploy" machine-names) #t)
                            #:name "a task done by the machine")
               (assert-true (and (member "trivial" anything-names) #t)
                            #:name "the one that runs anything")
               (assert-equal #:expect
                             (append target-names machine-names anything-names)
                             #:got names
                             #:name "The list is the groups, in the order they are read in"))

         (test "The container tasks are advertised, with both runtimes"
               (assert-true (and (every (lambda (name)
                                          (member name machine-names))
                                        '("container-build" "podman-build"
                                          "docker-build"
                                          "container-compose" "podman-compose"
                                          "docker-compose"
                                          "container-deploy" "podman-deploy"
                                          "docker-deploy"
                                          "container-push" "podman-push"
                                          "docker-push"
                                          "container-pull" "podman-pull"
                                          "docker-pull"))
                                 #t)
                            #:name "each container task is part of the machine family"))

         (test "Every target can also be asked for by runner"
               (assert-true (and (every (lambda (name)
                                          (every (lambda (runner)
                                                   (member (string-append runner "-" name)
                                                           target-names))
                                                 advertised-runners))
                                        bare-target-names)
                                 #t)
                            #:name "Each bare target has a spelling for every advertised runner")
               (assert-equal #:expect
                             (* (1+ (length advertised-runners))
                                (length bare-target-names))
                             #:got (length target-names)
                             #:name "The bare name and those spellings are the whole target family"))

         (test "A name is split into the runner it names and the target it wants"
               (assert-equal #:expect (cons #f "test")
                             #:got (task-prefix "test")
                             #:name "A bare name names no runner")
               (assert-equal #:expect (cons "maak" "test")
                             #:got (task-prefix "maak-test")
                             #:name "maak- names Maak")
               (assert-equal #:expect (cons "just" "test")
                             #:got (task-prefix "just-test")
                             #:name "just- names Just")
               (assert-equal #:expect (cons "make" "test")
                             #:got (task-prefix "make-test")
                             #:name "make- names Make")
               (assert-equal #:expect (cons "make" "publish")
                             #:got (task-prefix "make-publish")
                             #:name "A target nobody has heard of can still name a runner")
               (assert-equal #:expect (cons #f "pull-and-restart")
                             #:got (task-prefix "pull-and-restart")
                             #:name "A machine task is not split"))

         (test "A task is advertised, or it is a target the project invented"
               (assert-true (target-task? "test")
                            #:name "a bare target is advertised")
               (assert-true (target-task? "maak-check")
                            #:name "so is a spelling of one")
               (assert-true (target-task? "just-build")
                            #:name "and Just's spelling of one")
               (assert-false (target-task? "publish")
                             #:name "a target only the project has is not in the vocabulary")
               (assert-false (target-task? "pull-and-restart")
                             #:name "and neither is a machine task"))

         (test "The runner is the checkout's"
               (assert-equal #:expect "maak"
                             #:got (checkout-runner (format #f "~a/maak-project/trunk"
                                                            spec-root))
                             #:name "A clone with a maak.scm is a Maak checkout")
               (assert-equal #:expect "just"
                             #:got (checkout-runner (format #f "~a/just-project/trunk"
                                                            spec-root))
                             #:name "A clone with a justfile is a Just checkout")
               (assert-equal #:expect "just"
                             #:got (checkout-runner (format #f "~a/priority-project/trunk"
                                                            spec-root))
                             #:name "a justfile wins over a Makefile beside it")
               (assert-equal #:expect "make"
                             #:got (checkout-runner (format #f "~a/make-project/trunk"
                                                            spec-root))
                             #:name "A clone without one is a Make checkout")
               (assert-equal #:expect "make"
                             #:got (checkout-runner "/tmp/byggsteg-no-such-clone")
                             #:name "A clone that is not there is read as Make"))

         (test "A bare target runs with the checkout's runner"
               ;; The step's command is the whole `cd <clone> && <runner>
               ;; <target>', so the reading is of its last words: which
               ;; runner was chosen and which target it was given.
               (assert-true (string-suffix? "make test" (step-result-cmd make-test))
                            #:name "test on a Make checkout is make test")
               (assert-true (step-result-succeeded? make-test)
                            #:name "and it ran")
               (assert-true (and (string-contains (step-result-stdout make-test)
                                                  "✓ command finished")
                                 #t)
                            #:name "and its result says it finished")
               (assert-equal #:expect "make-tested"
                             #:got (command-output make-test)
                             #:name "the target the Makefile has ran")
               (assert-true (string-suffix? "maak test" (step-result-cmd maak-test))
                            #:name "test on a Maak checkout is maak test")
               (assert-true (and (string-contains (step-result-stdout maak-test)
                                                  "maak-ran test")
                                 #t)
                            #:name "with the target named, and not the project name")
               (assert-true (string-suffix? "just test" (step-result-cmd just-test))
                            #:name "test on a Just checkout is just test")
               (assert-true (and (string-contains (step-result-stdout just-test)
                                                  "just-ran test")
                                 #t)
                            #:name "and the justfile's target ran")
               (assert-true (string-suffix? "just test" (step-result-cmd priority-test))
                            #:name "a justfile beside a Makefile is still the Just checkout"))

         (test "A prefixed target runs with the runner it names"
               (assert-true (string-suffix? "maak test" (step-result-cmd both-maak))
                            #:name "maak-test asks Maak, even when a Makefile is there")
               (assert-true (string-suffix? "make test" (step-result-cmd both-make))
                            #:name "make-test asks Make on the same checkout"))

         (test "A target the vocabulary does not name is still a target"
               (assert-true (string-suffix? "make publish" (step-result-cmd make-publish))
                            #:name "publish is run as the target it names")
               (assert-equal #:expect "make-published"
                             #:got (command-output make-publish)
                             #:name "and the project's own target did the work"))))

(define sudo-suite
  (suite "Machine tasks and sudo"

         (test "A machine task runs as the account byggsteg runs as"
               #:shuffle? #f
               (assert-equal #:name
                "no command asks for root until the job says so"
                #:expect '((a-deploy-asked-for-no-root #t)
                           (the-deploy-command-is-not-sudo #t)
                           (the-deploy-ran #t)
                           (a-deploy-that-asked-for-root #t)
                           (the-deploy-through-sudo #t)
                           (a-restart-asked-for-no-root #t)
                           (the-restart-command-is-not-sudo #t)
                           (a-restart-that-asked-for-root #t)
                           (a-pull-and-deploy-asked-for-no-root #t)
                           (the-pull-and-deploy-command-is-not-sudo #t)
                           (a-pull-and-deploy-that-asked-for-root #t)
                           (a-string-is-not-a-yes #t)
                           (a-symbol-is-not-one #t))
                #:got (sudo-readings)))
         (test "A name a job wrote cannot run a command of its own"
               #:shuffle? #f
               (assert-equal #:name
                "the names a job chose are quoted as the words they are"
                #:expect '((the-daemon-name-is-one-word #t)
                           (and-its-command-ran-nothing-of-its-own #f)
                           (so-did-the-project #f)
                           (so-did-the-branch #f)
                           (so-did-the-clone-url #f)
                           (so-did-the-artifact-path #f)
                           (a-project-with-a-space-in-it-still-runs #t))
                #:got (quote-readings)))))

(define (spec)
  (veritas-run tasks-suite)
  (veritas-run sudo-suite))
