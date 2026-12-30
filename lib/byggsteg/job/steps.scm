;;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

(define-module (byggsteg job steps)
  #:use-module (byggsteg preferences)
  #:use-module (byggsteg container)
  #:use-module (byggsteg job runners)
  #:use-module (byggsteg job streaming)
  #:use-module (byggsteg artifacts)
  #:use-module (byggsteg domain artifact)
  #:use-module (fibers scheduler)
  #:use-module (uuid generate)
  #:use-module (kracht prelude)
  #:use-module (ice-9 textual-ports)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 time)
  #:use-module (ice-9 format)
  #:use-module (ice-9 iconv)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (srfi srfi-9)
  #:export (display-cmd do-in-clone-dir
                        checkout-runner
                        task-runner
                        target-step
                        deploy-step
                        restart-step
                        pull-and-deploy-step
                        container-build-step
                        container-compose-step
                        container-push-step
                        container-pull-step
                        git-details-step
                        sys-details-step
                        clone-repo-step
                        trivial-step
                        byggsteg-version-step
                        collect-artifacts-step
                        step-result
                        step-result?
                        step-result-succeeded?
                        step-result-stdout
                        step-result-cmd
                        run-steps
                        make-step-result
                        command-environment
                        job-command-environment
                        sudo-command
                        $
                        display-cmd))

(define-record-type step-result
  (make-step-result succeeded? stdout cmd) step-result?
  (succeeded? step-result-succeeded?)
  (stdout step-result-stdout)
  (cmd step-result-cmd))

;; The command banner lives in `(byggsteg job streaming)', which writes it into
;; a running job's log as the command starts; the name is kept here because
;; `run-steps' and the steps below announce their commands with it.
(define-syntax-rule (display-cmd cmd)
  (command-banner cmd))

(define (make-cooperatively-readable! port)
  "Put PORT's file descriptor in non-blocking mode when a fibers scheduler runs.

A job is run by the queue worker inside a scheduler, where a blocking read on a
command's pipe would hold the whole scheduler -- and with it every other job --
until that one command printed something.  On a non-blocking descriptor such a
read suspends the fiber instead, which is what lets several jobs print at once;
`(fibers io-wakeup)' is what Guile calls back into.  Outside a scheduler there
is no one to suspend to, so the descriptor is left alone and reads block the way
they always have -- the test suite runs pipelines that way."
  (let ((scheduler (current-scheduler)))
    (if scheduler
        (let ((fd (port->fdes port)))
          (fcntl fd F_SETFL
                 (logior (fcntl fd F_GETFL) O_NONBLOCK))) #t)))

;;; ====== The environment a command is run in ======

;; The variables that say which locale a process reads text in.  A process that
;; names none is in the `C' locale, where nothing outside ASCII can be written
;; or read at all.
(define locale-variables '("LANG" "LC_ALL" "LC_CTYPE"))

;; The locale a job's commands are given when the deployment named none: no
;; language, and the encoding this deployment's own text is in.  It is built
;; into the C library rather than generated, so it is the same name on every
;; machine a job can be run on.
(define job-locale "C.UTF-8")

(define (variable-of entry)
  "The variable the `VARIABLE=value' string ENTRY sets, or #f."
  (let ((equals (string-index entry #\=)))
    (if equals
        (substring entry 0 equals) #f)))

(define (value-of entry)
  "What the `VARIABLE=value' string ENTRY sets its variable to, or #f."
  (let ((equals (string-index entry #\=)))
    (and equals (substring entry (+ equals 1)))))

(define (names-a-locale? environment)
  "Whether ENVIRONMENT, a list of `VARIABLE=value' strings, names a locale.

An empty value names nothing: `LANG=' is how a service unit, a container or a
shell that wanted a locale and had none says so, and it selects no locale at all.
It is read the way every other setting a deployment can leave empty is read -- as
the deployment not having said."
  (any (lambda (entry)
         (and (member (variable-of entry) locale-variables)
              (let ((value (value-of entry)))
                (and value (positive? (string-length value))))))
       environment))

(define (without-overridden from job-environment)
  "FROM, less the variables the job's own environment names again.

The job's `env' is added to the deployment's, and a variable a job names is the
job's to decide.  Left as it stands, the child of a daemon that sets `LANG' and
of a job that sets the same variable would hold two answers to one question, and
which one a program reads would be settled by the order of a list rather than by
either of them having said so."
  (let ((named (delete #f (map variable-of job-environment))))
    (filter (lambda (entry)
              (not (member (variable-of entry) named))) from)))

(define* (command-environment env #:key (from (environ)))
  "The environment a job's command is run in, out of FROM and the job's ENV.

ENV is the `env' field of a job spec: a list of pairs to add to the environment
of the daemon, which is what FROM is.  A name both of them set is the job's.

A locale is named when neither of them names one, because a command has no
machine of its own: it runs where byggsteg runs, in the environment byggsteg was
started with, and a daemon started from a service, a container or a system unit
is usually started without one -- the Shepherd unit in the README names none.  A
job that runs there builds in the `C' locale, the one locale no build tool is
tested in: a compiler writes `?' where a source file held an accent, a test
suite reports a diff of question marks, and the log a reader opens says the build
printed `?' rather than what it printed.  The daemon reads that log as UTF-8
already, so what is missing is only for the command itself to have been given a
locale to write it in.

`C.UTF-8' is named rather than a language: it is what keeps this the deployment's
business and not the job's.  A deployment that wants another locale -- or none,
for a command that must be handed the environment as it stands -- names it in
the environment byggsteg is started in, or in the job's own `env'; either naming
is left as it stands, and a locale named with a language (`LANG=de_DE.UTF-8') is
one of them.

FROM is a key so that a reading of this can be taken of an environment of its
own rather than of the machine it happens to run on."
  (let* ((job (formatted-job-environment env))
         (named (append (without-overridden from job) job)))
    (if (names-a-locale? named)
        named
        (append named (list (format #f "LC_ALL=~a" job-locale))))))

(define (formatted-job-environment env)
  "ENV, the `env' field of a job spec, as the `VARIABLE=value' strings it names."
  (if (list? env)
      (map (lambda (e)
             (format #f "~a=~a"
                     (car e)
                     (cdr e))) env)
      '()))

(define (environment-names? environment name)
  "Whether ENVIRONMENT already names the variable NAME.

The container variables are added to a job's environment only when the
job did not name them itself: a job that runs against a Docker daemon of
its own says so in its `env', and nothing byggsteg computes should
quietly overrule it."
  (any (lambda (entry)
         (equal? (variable-of entry) name)) environment))

(define* (job-command-environment env #:key (from (environ)))
  "The environment a job's command is run in.

This is `command-environment' -- the deployment's own environment, the
job's `env' and a locale -- with the container runtime's variables
added: DOCKER_HOST and the testcontainers settings, which are what let
a suite that starts a database find it.  They are added here rather than
in `command-environment' so that the locale rule stays one rule about
one thing, and a job that named one of these variables keeps its own."
  (let* ((base (command-environment env #:from from))
         (extra (container-environment)))
    (append base
            (filter (lambda (entry)
                      (not (environment-names? base (variable-of entry))))
                    extra))))

(define (make-utf-8-readable! port)
  "Read PORT as UTF-8, whatever locale this process was started in.

A command's output is text, and this deployment's text is UTF-8: the log row
holds it that way, the page reads it that way and the terminal glass draws it
that way.  A port read by the locale instead -- which is what a Guile process
does, and a daemon started from a service, a container or a job has usually been
started in `C' -- turns every byte outside ASCII into a replacement character,
so a job's log would lose the accented word, the box-drawing line and the emoji
the command printed, on a machine whose pages are perfectly able to carry them.

A byte that is not UTF-8 at all is read as such rather than raising: the
conversion strategy of a port is what says so, and it is the default one."
  (set-port-encoding! port "UTF-8"))

(define (read-command-output port stream cmd)
  "Read PORT into STREAM a line at a time, and answer with all of it.

Reading as the lines arrive, rather than waiting for the command to be over, is
what makes a running job's log stream.  What is returned is what the old
`get-string-all' returned, save for one trailing newline: the lines are joined
back with the newlines the reader took off."
  (log-stream-start-command! stream cmd)
  (let loop
    ((lines '()))
    (let ((line (read-line port)))
      (if (eof-object? line)
          (string-join (reverse lines) "\n")
          (begin
            (log-stream-write! stream
                               (string-append line "\n"))
            (loop (cons line lines)))))))

;;; ====== What a command cost ======
;;;
;;; Every command is timed around its own child, so the reading belongs to the
;;; step rather than to the daemon that happens to be running several jobs at
;;; once.  GNU time is used when it is on PATH: it is the only way to read a
;;; child's CPU and peak memory without reading the process' global children,
;;; which would mix in every other job.  Without it, wall time is still
;;; measured and the page says only what was measured.

(define (time-executable)
  "GNU time on PATH, or #f when this deployment has none."
  (search-path (string-split (or (getenv "PATH") "") #\:) "time"))

(define (make-usage-file)
  "A temporary file GNU time can write one command's usage to, or #f."
  (catch #t
         (lambda ()
           (let ((port (mkstemp "/tmp/byggsteg-usage-XXXXXX")))
             (let ((path (port-filename port)))
               (close-port port)
               path)))
         (lambda args #f)))

(define (read-time-usage path wall)
  "The usage GNU time wrote to PATH, with WALL as the measured elapsed time.

GNU time writes `user system max-rss elapsed' on one line; a file it could not
write, or a line it could not parse, leaves the wall time as the only reading."
  (let* ((text (if (and path (file-exists? path))
                   (call-with-input-file path get-string-all)
                   #f))
         (fields (if text
                     (filter (lambda (field)
                               (positive? (string-length field)))
                             (string-split (string-trim text) #\space))
                     '())))
    (if (>= (length fields) 3)
        (let ((user (string->number (list-ref fields 0)))
              (system (string->number (list-ref fields 1)))
              (rss (string->number (list-ref fields 2))))
          (if (and user system rss)
              `((wall . ,wall) (cpu . ,(+ user system)) (rss . ,rss))
              `((wall . ,wall))))
        `((wall . ,wall)))))

(define (format-usage usage)
  "The measured CPU and memory USAGE, as the completion line says them."
  (let ((cpu (assq-ref usage 'cpu))
        (rss (assq-ref usage 'rss)))
    (cond
      ((and cpu rss)
       (format #f " (cpu ~,2fs, rss ~,1fMB)" cpu (/ rss 1024.0)))
      (cpu (format #f " (cpu ~,2fs)" cpu))
      (rss (format #f " (rss ~,1fMB)" (/ rss 1024.0)))
      (else ""))))

(define (usage-footer succeeded? exit-code usage)
  "The line that says how a command went, and what it cost."
  (let ((wall (assq-ref usage 'wall)))
    (format #f "\n~a command ~a~a~a\n"
            (if succeeded? "✓" "✗")
            (if succeeded?
                "finished"
                (format #f "failed (exit ~a)" exit-code))
            (if wall
                (format #f " ~a ~,2fs"
                        (if succeeded? "in" "after") wall)
                "")
            (format-usage usage))))

(define* (run-command cmd env usage-file)
  "Run CMD with GNU time writing to USAGE-FILE, or directly when there is none."
  (let* ((time (and usage-file (time-executable)))
         (timed? (and time usage-file))
         (input+output (pipe))
         (started (get-internal-real-time))
         (pid (spawn (if timed? time "bash")
                     (if timed?
                         (list time "-q" "-f" "%U %S %M %e"
                               "-o" usage-file "bash" "-c" cmd)
                         (list "bash" "-c" cmd))
                     #:output (cdr input+output)
                     #:error (cdr input+output)
                     ;; The command's environment: the daemon's, the job's own
                     ;; `env' field, a locale when neither names one (see
                     ;; `command-environment'), and the container runtime's
                     ;; socket when there is one (see
                     ;; `job-command-environment').
                     #:environment (job-command-environment env)))
         (_ (close-port (cdr input+output)))
         (in (car input+output))
         ;; A job with no log row still streams, into a buffer nobody reads, so
         ;; that every command reads its output the same cooperative way.
         (stream (or (current-log-stream)
                     (make-log-stream (lambda (text)
                                        #t))))
         (_ (make-cooperatively-readable! in))
         (_ (make-utf-8-readable! in))
         (out (read-command-output in stream cmd))
         (_ (close-port in))
         (ex (waitpid pid))
         (finished (get-internal-real-time))
         (exit-code (status:exit-val (cdr ex)))
         (succeeded? (equal? 0 exit-code))
         (wall (/ (- finished started)
                  (exact->inexact internal-time-units-per-second)))
         (usage (if timed?
                    (read-time-usage usage-file wall)
                    `((wall . ,wall))))
         (footer (usage-footer succeeded? exit-code usage)))
    (log-stream-write! stream footer)
    (make-step-result succeeded? (string-append out footer) cmd)))

(define* ($ cmd
            #:key (env #f))
  "Run CMD, measuring what it cost and writing how it went into its log."
  (let ((usage-file (and (time-executable) (make-usage-file))))
    (if usage-file
        (dynamic-wind
         (lambda () #t)
         (lambda () (run-command cmd env usage-file))
         (lambda ()
           (if (file-exists? usage-file)
               (delete-file usage-file) #t)))
        (run-command cmd env #f))))

(define* (do-in-clone-dir clone-dir cmds
                          #:key (env #f) (image #f))
  ;; The directory is a path a job named its project and branch into, so it is
  ;; quoted as the one word a `cd' takes: a name holding a `;' or a space is a
  ;; name, and not a command of its own.
  (let* ((command (format #f "cd ~a && ~a" (shell-quote clone-dir)
                          (string-join cmds " && ")))
         ;; A job that names an image runs the command there.  The clone
         ;; is mounted at the path it already has, so the `cd' above is
         ;; the same path inside the container as outside it.
         (running (container-command command
                                     #:image image
                                     #:workdir clone-dir
                                     #:env (if (list? env) env '()))))
    (display-cmd running)
    ($ running
       #:env env)))

;;; ====== The tasks a job may ask for ======
;;;
;;; A task that names a target -- `build', `test', `lint', `fmt', `docs',
;;; `package', `migrate', or any other name the project's runner knows --
;;; is run in the job's clone by the runner that checkout has: the tool
;;; whose files it keeps (see `(byggsteg job runners)') -- Maak for a
;;; maak.scm, Just for a justfile, Make for a Makefile, and Make when it
;;; has none of them.  A name prefixed with a runner's name and a dash
;;; names the runner instead of asking for it, which is what a project
;;; that keeps two of those files says.  The vocabulary itself -- the
;;; names and the readings a client is handed -- is `(byggsteg job tasks)'.

(define* (sudo-command command #:key (sudo? #f))
  "COMMAND as the job asked it run: through `sudo' when the job said so.

A machine task -- a deploy, a restart of a service -- runs as the account
byggsteg runs as, which on an unprivileged deployment is not root.  A job
whose task has to act on something only root may touch says so in its own
`sudo' field, and byggsteg borrows no privilege for a job that did not:
`sudo' in a job's command is what asks the machine for a password, and a
daemon that is never going to be given one would only hang on it.

Only `#t' is a yes.  The field is written by whatever sent the job, and a value
nobody validated -- `(sudo . \"yes\")', a list, a symbol -- is not the yes this
takes: a field that asks for root in a word it was never given is read as the
no it is."
  (if (eq? sudo? #t) (string-append "sudo " command) command))

(define (checkout-runner clone-dir)
  "Return the name of the runner CLONE-DIR's targets are run with.

The tool the checkout keeps the files of, in the order the runner table
prefers them, and Make for a clone that keeps none of them (or is not
there yet, as in a task run by hand)."
  (runner-name (runner-for-checkout clone-dir)))

(define (task-runner clone-dir task)
  "Return the runner TASK asks for, or the one CLONE-DIR has."
  (or (runner-by-name (task-runner-name task))
      (runner-for-checkout clone-dir)))

(define (runner-command-string runner target)
  "Return the command that runs TARGET with RUNNER, as a shell string."
  (string-join (runner-command-line runner target) " "))

(define* (target-step #:key project branch-name task env image)
  "Run TASK's target in the job's clone, with the runner the checkout has.

A runner's name and a dash names the runner (`just-test', `npm-test');
a bare name asks the checkout, which is what makes `test' the same
request on a Maak project, a Just one and a Make one.  An unknown name
is a target too -- `publish' runs the clone's `publish' target -- so a
project does not have to ask byggsteg to have heard of a target before it
can run it."
  (let* ((clone-dir (string-append (job-clone-location) project "/"
                                   branch-name))
         (runner (task-runner clone-dir task))
         (target (task-target task)))
    (do-in-clone-dir clone-dir
                     (list (runner-command-string runner target))
                     #:env env
                     #:image image)))

(define* (deploy-step #:key project branch-name task env (sudo? #f))
  "Deploy the job's clone, with the runner the checkout has.

The deploy acts on the machine -- it restarts what the application runs
as -- so it is never run inside a build container, and a job that names an
image for its tests and builds still deploys here.  It is run as the
account byggsteg runs as, through `sudo' only when SUDO? says the job
asked for it."
  (let* ((clone-dir (string-append (job-clone-location) project "/"
                                   branch-name))
         (runner (task-runner clone-dir (or task "deploy"))))
    (do-in-clone-dir clone-dir
                     (list (sudo-command (runner-command-string runner
                                                                "deploy")
                                         #:sudo? sudo?))
                     #:env env)))

(define* (restart-step #:key project branch-name
                       (env #f)
                       (daemon-name #f)
                       (sudo? #f))
  "Restart the GNU Shepherd service the job's project runs as.

The clone is pulled by the job's own clone step, before any task runs,
so this is the restart half of `pull-and-restart' and the whole of
`restart'.  A service that is not enabled is enabled first: a deployment
adds a daemon to config.scm and the first job after that has to enable
it, or `herd restart' would only ever say that it is not running.  Both
halves run through `sudo' only when SUDO? says the job asked for it."
  (let* ((clone-dir (string-append (job-clone-location) project "/"
                                   branch-name))
         ;; The name is the job's -- its project's, or the one it named -- so it
         ;; is quoted as the one word `herd' takes: a service named with a `;'
         ;; in it is a name, not a command of its own.
         (daemon-to-restart (shell-quote (if (not daemon-name)
                                             project daemon-name))))
    (do-in-clone-dir clone-dir
                     (list (format #f "~a || true && ~a || true"
                                   (sudo-command
                                    (format #f "herd enable ~a"
                                            daemon-to-restart)
                                    #:sudo? sudo?)
                                   (sudo-command
                                    (format #f "herd restart ~a"
                                            daemon-to-restart)
                                    #:sudo? sudo?)))
                     #:env env)))

(define* (pull-and-deploy-step #:key project branch-name
                               (env #f)
                               (sudo? #f))
  "Run `make deploy' in the job's clone, which the clone step has pulled.

Kept as its own name and its own command: the task predates the runner
being read from the checkout, and a project that has both a maak.scm and a
Makefile asked for Make with it.  `sudo' is added only when SUDO? says the
job asked for it."
  (let* ((clone-dir (string-append (job-clone-location) project "/"
                                   branch-name)))
    (do-in-clone-dir clone-dir
                     (list (sudo-command "make deploy" #:sudo? sudo?))
                     #:env env)))

(define* (container-build-step #:key project branch-name (env #f) (runtime #f))
  "Build the job's clone into an image, named for the project and branch.

The build is run where byggsteg runs and not inside the job's own `image':
it is this machine's runtime and its image store the image is built into.
The image is tagged `localhost/<project>:<branch>', and -- when the deployment
named a registry with BYGGSTEG_CONTAINER_REGISTRY -- with the reference it is
published to as well, so the `container-push' of the same job sends the image
this step just built."
  (let* ((clone-dir (string-append (job-clone-location) project "/"
                                   branch-name))
         (tags (container-image-tags project branch-name)))
    (do-in-clone-dir clone-dir
                     (list (container-build-command tags clone-dir
                                                    #:runtime runtime))
                     #:env env)))

(define* (container-push-step #:key project branch-name (env #f) (runtime #f))
  "Push the image of the project's branch to the registry the deployment named.

The image is the one the build of this job tagged -- the registry's reference
-- and what authenticates it is the runtime's own session, logged in as the
account the builds run as: a token never passes through a job."
  (let* ((clone-dir (string-append (job-clone-location) project "/"
                                   branch-name)))
    (do-in-clone-dir clone-dir
                     (list (container-push-command project branch-name
                                                    #:runtime runtime))
                     #:env env)))

(define* (container-pull-step #:key project branch-name (env #f) (runtime #f))
  "Pull the image of the project's branch from the registry a push sends it to.

For a machine that runs the image rather than building it: the pull leaves
it under the same registry reference, which is what a compose file naming
the registry's image brings up."
  (let* ((clone-dir (string-append (job-clone-location) project "/"
                                   branch-name)))
    (do-in-clone-dir clone-dir
                     (list (container-pull-command project branch-name
                                                    #:runtime runtime))
                     #:env env)))

(define* (container-compose-step #:key project branch-name
                                 (env #f)
                                 (runtime #f)
                                 (build? #f))
  "Bring the job's clone's compose stack up, on this machine.

With BUILD?, the images the clone's compose file builds are built again from
the clone as it stands: that is a deploy, and the containers whose image
changed are the new version.  Like the other machine tasks it is run where
byggsteg runs rather than inside the job's `image', because a stack is a
thing this machine keeps running."
  (let* ((clone-dir (string-append (job-clone-location) project "/"
                                   branch-name)))
    (do-in-clone-dir clone-dir
                     (list (container-compose-command clone-dir
                                                      #:runtime runtime
                                                      #:build? build?))
                     #:env env)))

(define* (git-details-step #:key project branch-name)
  "Describe the commit the job built: its message and the files it changed.

`git show' rather than a range: `HEAD^..HEAD' needs the commit to have a
parent, and the first commit of a branch -- the only one a project has until
it has two -- has none, so git answered a usage error that failed the step and
every job of such a project with it."
  (let* ((clone-dir (string-append (job-clone-location) project "/"
                                   branch-name)))
    (do-in-clone-dir clone-dir
                     '("git show --name-status HEAD"))))

(define* (sys-details-step #:key project branch-name)
  (let* ((clone-dir (string-append (job-clone-location) project "/"
                                   branch-name)))
    (do-in-clone-dir clone-dir
                     '("uname -a"))))

;;; ====== The clone, and bringing it up to date ======
;;;
;;; A job is run in a checkout of its project that outlives the run: made once
;;; with `git clone', and brought to the branch's tip before every later run.
;;; That checkout is a mirror of the branch and nothing else -- it holds no
;;; work of its own worth keeping -- which is what lets the update be a fetch
;;; and a forced checkout rather than a pull.

(define* (clone-checkout-command clone-dir branch-name)
  "Return the shell command that brings CLONE-DIR to BRANCH-NAME's tip.

The fetch is named by ref and the checkout is forced onto the branch, so the
command does not depend on the clone having an upstream, on the branch being
the one it happens to have checked out, or on the remote still having the
history the clone last saw.  A pull cannot say the last of those: when the
branch was rewritten -- a forced push to `trunk' leaves every deployment's
clone on a line the remote no longer has -- Git has to choose between merging
and rebasing and refuses when nothing has told it which, and either choice
builds something the remote does not have: a rebase replays the discarded tip
onto the new history, a merge joins the two.  What a build has to run is the
commit that was pushed, which is what the fetch's own `FETCH_HEAD' is.

The directory has to be a checkout in its own right, and is asked for its top
level before anything is run in it: a clone whose `.git' was removed is a
plain directory, and Git run in one walks up to whatever repository holds it
-- usually the deployment's own -- and would fetch and force a checkout there.
The answer is compared with the directory's physical path, which is the only
top level a clone of a project can have.

What can go wrong is said in the job's log in this project's words rather than
Git's, because the log is the only place an operator reads it.  A clone that
is no longer a checkout, a checkout with no origin (the clones page repoints
one, and a deployment may have removed it), a branch that was deleted or
renamed, a remote that is briefly unreachable -- tried three times, waiting
longer between each -- and a fetch that worked while the checkout of it did
not.  A git command that failed on a lock is tried again a couple of times,
waiting longer between each: the clone is one directory a branch's jobs share,
so another job or an operator's git can hold `index.lock' or a ref lock for as
long as it runs, and the lock is gone once that process is done.  Nothing is
written until the fetch has succeeded, so a job that cannot
reach its remote fails on the checkout it already had rather than on a tree
half-way between two commits."
  (format #f "\
dir=~a
branch=~a
if ! command -v git >/dev/null 2>&1; then
  echo 'byggsteg: git is not on this deployment PATH, so the clone cannot be updated' >&2
  exit 1
fi
if ! cd \"$dir\"; then
  echo \"byggsteg: cannot enter the clone $dir\" >&2
  exit 1
fi
root=$(git rev-parse --show-toplevel 2>/dev/null)
if [ \"$root\" != \"$(pwd -P)\" ]; then
  echo \"byggsteg: $dir is not a git checkout; remove it and the next run clones it again\" >&2
  exit 1
fi
if ! origin=$(git remote get-url origin 2>/dev/null); then
  echo \"byggsteg: $dir has no origin remote to fetch $branch from\" >&2
  exit 1
fi
before=$(git rev-parse --short HEAD 2>/dev/null) || before=none
run_git() {
  locked=1
  while :; do
    out=$(GIT_TERMINAL_PROMPT=0 \"$@\" 2>&1)
    status=$?
    if [ \"$status\" -eq 0 ]; then
      [ -z \"$out\" ] || printf '%s\\n' \"$out\" >&2
      return 0
    fi
    case \"$out\" in
      *lock*) ;;
      *)
        printf '%s\\n' \"$out\" >&2
        return \"$status\"
        ;;
    esac
    if [ \"$locked\" -ge 3 ]; then
      printf '%s\\n' \"$out\" >&2
      return \"$status\"
    fi
    echo \"byggsteg: another git process holds a lock on this clone; retrying in $((locked * 2))s\" >&2
    sleep $((locked * 2))
    locked=$((locked + 1))
  done
}
attempt=1
while :; do
  if run_git git fetch --quiet origin \"+refs/heads/$branch:refs/remotes/origin/$branch\"; then
    break
  fi
  if [ \"$attempt\" -ge 3 ]; then
    echo \"byggsteg: could not fetch $branch from $origin after 3 attempts; is the branch still there, and is the remote reachable?\" >&2
    exit 1
  fi
  echo \"byggsteg: fetching $branch from $origin failed; retrying in $((attempt * 2))s\" >&2
  sleep $((attempt * 2))
  attempt=$((attempt + 1))
done
if ! run_git git checkout --quiet --force -B \"$branch\" FETCH_HEAD; then
  echo \"byggsteg: fetched $branch from $origin but could not check it out\" >&2
  exit 1
fi
after=$(git rev-parse --short HEAD)
if [ \"$before\" = \"$after\" ]; then
  echo \"byggsteg: $branch was already at $after\"
else
  echo \"byggsteg: $branch moved from $before to $after\"
fi
"
          (shell-quote clone-dir)
          (shell-quote branch-name)))

(define* (clone-repo-step #:key project branch-name clone-url)
  (let* ((clone-dir (string-append (job-clone-location) "/" project "/"
                                   branch-name))
         (git-dir (string-append clone-dir "/.git"))
         (should-clone (not (file-exists? git-dir))))
    (if should-clone
        (let* ((parent-dir (dirname clone-dir))
               ;; Every word here is the job's -- the branch and the URL it
               ;; named -- so each is quoted as the one word git is handed.  A
               ;; URL holding `$(...)' is a URL git refuses, not a command.
               (clone-cmd (format #f
                                  "mkdir -p ~a && git clone -b ~a ~a ~a"
                                  (shell-quote parent-dir)
                                  (shell-quote branch-name)
                                  (shell-quote clone-url)
                                  (shell-quote clone-dir))))
          ($ clone-cmd))
        (let ((pull-cmd (clone-checkout-command clone-dir branch-name)))
          ($ pull-cmd)))))

(define* (collect-artifacts-step #:key id
                                 title
                                 artifact-repo
                                 project
                                 branch-name
                                 artifacts
                                 (env #f)
                                 (number 1)
                                 (name #f))
  "Tar up the ARTIFACTS a job asked for, and record the tarball in ARTIFACT-REPO.

ARTIFACTS are paths relative to the job's clone, as `tar' reads them.  NAME is
the name the bundle was given, when it was given one, and the tarball is then
offered for download under that name rather than under the job's TITLE.  The
step is run by the pipeline once the job's own steps are over, whether it passed
or failed, because a build that broke halfway is exactly when its partial output
is worth keeping; it answers as a step that succeeded either way, so a missing
path is reported in the job's log rather than turning a green job red.

The row is inserted from here because the tarball is this step's product, and
the step is where the fact that it exists is still known."
  (let* ((clone-dir (string-append (job-clone-location) project "/"
                                   branch-name))
         (tarball (artifact-path-for-job id number))
         ;; The paths the job asked for are the job's, so each is quoted as the
         ;; one word `tar' takes: an entry named `dist$(...)' is a path that is
         ;; not there, not a command of its own.
         (cmd (format #f
                      "mkdir -p ~a && tar -czf ~a -C ~a ~a"
                      (shell-quote (dirname tarball))
                      (shell-quote tarball)
                      (shell-quote clone-dir)
                      (string-join (map shell-quote artifacts)
                                   " ")))
         (result ($ cmd
                    #:env env))
         (made? (and (step-result-succeeded? result)
                     (file-exists? tarball))))
    (if made?
        (let ((size (stat:size (stat tarball)))
              ;; A named bundle is offered under its own name; one the job did
              ;; not name is offered under the job's title, as before.
              (file-name (artifact-download-name (or name title) number)))
          (insert-artifact artifact-repo
                           `((id unquote
                                 (generate-string-uuid))
                             (job-id unquote id)
                             (title unquote file-name)
                             (artifact-path unquote tarball)
                             (artifact-size unquote size)
                             (created-at unquote
                                         (current-time))))
          (make-step-result #t
                            (string-append (step-result-stdout result)
                                           (format #f
                                            "
✓ artifact ~a (~a bytes) is ready to download
"
                                            file-name size)) cmd))
        (make-step-result #t
                          (string-append (step-result-stdout result)
                                         (format #f
                                          "\n⚠ no artifact was collected: ~a\n"
                                          (if (step-result-succeeded? result)
                                           (format #f
                                                   "tar wrote nothing at ~a"
                                                   tarball)
                                           "the tar command failed, see above")))
                          cmd))))

(define* (trivial-step #:key project branch-name cmds
                       (env #f) (image #f))
  (let* ((no-errors? #t))
    (map (lambda (c)
           (if (not no-errors?)
               (make-step-result #f "" "")
               (let* ((running (container-command c
                                                  #:image image
                                                  ;; A trivial job has no
                                                  ;; clone to mount, so its
                                                  ;; commands run in the
                                                  ;; container's own
                                                  ;; scratch directory.
                                                  #:workdir (if (and image
                                                                  (string? image))
                                                               "/tmp" #f)
                                                  #:volume? #f
                                                  #:env (if (list? env) env '())))
                      (res ($ running
                              #:env env)))
                 (if (step-result-succeeded? res)
                     (set! no-errors? #t)
                     (set! no-errors? #f)) res))) cmds)))

(define* (byggsteg-version-step #:key project branch-name
                                (daemon-name #f)
                                (env #f)
                                (sudo? #f))
  (let* ((clone-dir (string-append (job-clone-location) project "/"
                                   branch-name))
         (daemon-to-restart (if (not daemon-name) project daemon-name))
         (cmd (format #f "cd ~a && ~a || true" (shell-quote clone-dir)
                      (sudo-command (format #f "herd restart ~a"
                                            (shell-quote daemon-to-restart))
                                    #:sudo? sudo?))))
    (make-step-result #t "" cmd)))

(define (flatten lst)
  (let loop
    ((lst lst)
     (acc '()))
    (cond
      ((null? lst)
       acc)
      ((pair? lst)
       (loop (car lst)
             (loop (cdr lst) acc)))
      (else (cons lst acc)))))

(define* (run-steps steps
                    #:key (outs '()))
  (let* ((outss outs)
         (no-errors? #t)
         (circuit-breaker (lambda (result)
                            (if (and (step-result? result)
                                     (step-result-succeeded? result))
                                (begin
                                  (set! no-errors? #t) result)
                                (begin
                                  (set! no-errors? #f) result))))
         (stdout-appender (lambda (r)
                            (set! outss
                                  (append outss
                                          (list (display-cmd (step-result-cmd
                                                              r))
                                                (step-result-stdout r))))))

         (do-step (lambda (step)
                    (if (not no-errors?)
                        (make-step-result #f "" "")
                        (begin
                          (let* ((result (apply step
                                                '())))
                            (cond
                              ((step-result? result)
                               (stdout-appender result)
                               (circuit-breaker result))
                              (else (map (lambda (r)
                                           (if (not no-errors?)
                                               (make-step-result #f "" "")
                                               (begin
                                                 (stdout-appender r)
                                                 (circuit-breaker r))))
                                         (flatten result)))))))))
         (rs (flatten (map do-step
                           (flatten steps))))
         (succeeded? (not (any (lambda (s)
                                 (equal? #f s))
                               (map step-result-succeeded? rs))))
         (outsss (string-join outss "\n")))
    
    (make-step-result succeeded? outsss
                      (string-join (map step-result-cmd rs) "\n"))))
