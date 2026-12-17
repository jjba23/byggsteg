;;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

;;; Commentary:
;;
;; Where a job's commands run: on this machine, or in a container.
;;
;; A job that names an `image' is built in that image.  Everything else
;; about it is unchanged -- the same clone, the same tasks, the same log
;; -- the commands are simply run by the runtime instead of by the
;; daemon, with the job's clone mounted at the path it already has (so
;; `cd <clone>' in a task keeps working) and the container's user mapped
;; to the account that owns the clone (so a file the build writes is a
;; file the daemon can read afterwards, and a tarball the job collects is
;; not full of root-owned files).
;;
;; Which runtime, and whether there is one at all, is the deployment's
;; answer, read from its environment:
;;
;;   BYGGSTEG_CONTAINER_RUNTIME   auto (the default), podman, docker or
;;                                none.  `auto' takes the runtime a socket
;;                                here is served by, and otherwise podman
;;                                when it is installed and docker after
;;                                it, and nothing when neither is.
;;
;;   BYGGSTEG_CONTAINER_USER      the account the runtime is run as.  A
;;                                deployment that runs byggsteg as root
;;                                but builds as an unprivileged user names
;;                                it here, and every container is then
;;                                that user's: rootless, no privileges
;;                                borrowed from the daemon.  Empty means
;;                                "the user byggsteg runs as".
;;
;;   BYGGSTEG_CONTAINER_IMAGE     the image a job that names none is
;;                                built in.  Empty (the default) means
;;                                "run on this machine", which is what
;;                                every byggsteg that was not asked for
;;                                containers does.
;;
;;   BYGGSTEG_CONTAINER_NETWORK   the network a build joins, passed to
;;                                the runtime as `--network'.  Empty uses
;;                                the runtime's default.
;;
;;   BYGGSTEG_CONTAINER_STORAGE_DRIVER
;;                                the storage driver a podman nested in a
;;                                container builds on.  `auto' (the
;;                                default) is vfs inside a container --
;;                                where overlay cannot be laid over the
;;                                container's own -- and the runtime's
;;                                own choice on a machine.
;;
;; byggsteg's own image is run as a container, so where it runs is often
;; another container's: `container-inside' reads which (`/.dockerenv',
;; `/run/.containerenv', the `container' variable), and the two ways to
;; have a runtime in there -- a socket mounted in from the machine that
;; holds it (docker in docker), or a runtime inside (podman in podman,
;; which needs no daemon) -- are told apart by what is there to be used.
;;
;; The Docker API socket that testcontainers and the Docker CLI connect
;; to is discovered rather than configured: DOCKER_HOST when the
;; deployment named one, and otherwise the socket of the runtime byggsteg
;; builds with (`/var/run/docker.sock' for docker, and
;; `/run/user/<uid>/podman/podman.sock' or `/run/podman/podman.sock' for
;; podman).  When that socket is there, a job's commands are handed
;; DOCKER_HOST -- and the variables testcontainers reads -- so a suite
;; that starts a database finds one whether it runs on the machine or
;; inside the build container (the socket is mounted into the container at
;; the same path).  A path that is not a socket is not handed out.
;;
;;; Code:

(define-module (byggsteg container)
  #:use-module (byggsteg preferences)
  #:use-module (ice-9 format)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (container-runtime
            container-runtime-override
            container-inside
            container-inside-markers
            container-inside-named
            container-user
            container-image
            container-program
            container-program-path
            container-socket-path
            container-docker-host
            container-environment
            container-command
            container-arguments
            container-available?
            container-description
            container-build-file
            container-compose-file
            container-image-tag
            container-image-tags
            container-published-tag
            container-build-command
            container-compose-command
            container-push-command
            container-pull-command
            container-registry
            find-executable
            shell-quote))

;;; ====== Shell quoting ======

(define (shell-quote text)
  "Return TEXT quoted the way a POSIX shell reads it back as one word.

A single quote is the one character that is literal inside single
quotes, so it is closed, escaped and reopened; everything else -- a
space, a dollar sign, a backtick, a newline -- needs no handling."
  (if (and (string? text)
           (string-null? text))
      "''"
      (string-append "'"
                     (regexp-substitute/global
                      #f "'" text 'pre "'\\''" 'post)
                     "'")))

;;; ====== Where byggsteg itself runs ======
;;;
;;; byggsteg is a container image as well as a checkout, so the machine it runs
;;; on is often another container's: the one that holds it.  What a job that
;;; names an image needs there is a runtime inside that container, and there are
;;; two ways to have one -- the socket of the runtime that holds the container,
;;; mounted in (docker in docker), or a runtime of its own inside it (podman in
;;; podman, which needs no daemon) -- and byggsteg has to know which of the two
;;; it has to make work.

;; The files that say byggsteg runs inside a container, and the container each
;; was left by.  A parameter rather than three fixed paths so that a reading of
;; "inside a container" can name its own: a suite whose answers must not depend
;; on whether it happens to run in one, and a deployment that marks itself.
(define container-inside-markers
  (make-parameter '(("/run/.containerenv" . podman)
                    ("/.dockerenv" . docker)
                    ("/.byggsteg-container" . container))))

;; What systemd's `container' variable says byggsteg is in, or #f when it names
;; none.  A parameter like the marks above, so a reading of "inside a container"
;; can say for itself what it is reading.
(define container-inside-named
  (make-parameter
   (let ((named (getenv "container")))
     (and (string? named)
          (positive? (string-length named))
          (string->symbol named)))))

(define (container-inside)
  "Return the container byggsteg itself runs in, as a symbol, or #f on a machine.

Each runtime leaves a file where the process can see it -- podman
`/run/.containerenv', docker `/.dockerenv' -- and systemd names the container
in the `container' variable.  The byggsteg image marks itself as well, so that
an image whose runtime's own mark was removed still knows it is one.

The answer is what a deployment that has to build here is told: a runtime
inside a container is a runtime nested in it, and a socket it can borrow from
the machine that holds it."
  (or (let ((marker (find (lambda (marker)
                            (file-exists? (car marker)))
                          (container-inside-markers))))
        (and marker (cdr marker)))
      (container-inside-named)))

;;; ====== Which runtime ======

;; A reading of the runtime can be overridden for a test, or by a caller
;; that has already decided: `#f' means "ask the deployment".
(define container-runtime-override (make-parameter #f))

(define (find-executable program)
  "Return the full path of PROGRAM in PATH, or #f when it is not there.

A path is returned rather than the name because a runtime started
through `sudo -u' may not inherit the PATH byggsteg has; an absolute
name is also what makes a log line say exactly which podman ran."
  (let ((path (getenv "PATH")))
    (and path
         (any (lambda (directory)
                (let ((candidate (string-append
                                  (if (string-null? directory) "." directory)
                                  "/" program)))
                  (and (file-exists? candidate)
                       (eq? 'regular (stat:type (stat candidate)))
                       candidate)))
              (string-split path #\:)))))

(define (resolve-runtime named)
  "Return the runtime NAMED, or the one `auto' would pick, or `none'."
  (cond
    ((member named '("none" "off" "host" "no")) 'none)
    ((member named '("podman" "docker")) (string->symbol named))
    (else
     ;; `auto', or a name nobody knows: a runtime a socket here is served by is
     ;; the one that can start a container, and what is installed comes after.
     ;; `socket-served-runtime' is defined with the sockets below, and reads
     ;; only what is already running.
     (or (socket-served-runtime)
         (and (find-executable "podman") 'podman)
         (and (find-executable "docker") 'docker)
         'none))))

(define (container-runtime)
  "Return the container runtime this deployment builds with.

The answer is one of the symbols `podman', `docker' and `none', and it
is read on every call rather than once: a deployment's environment does
not change under it, but a test's does, and a job that asks whether it
can start a container should be told the truth about the machine it is
on rather than a copy of it taken at load time."
  (or (container-runtime-override)
      (resolve-runtime (job-container-runtime))))

(define (container-program runtime)
  "Return the program name of RUNTIME, a symbol from `container-runtime'."
  (case runtime
    ((podman) "podman")
    ((docker) "docker")
    (else #f)))

(define (container-program-path)
  "Return the path of the runtime's command, or its name when not found."
  (let ((program (container-program (container-runtime))))
    (and program
         (or (find-executable program) program))))

(define (container-available?)
  "Whether a job that names an image can be run here."
  (not (eq? (container-runtime) 'none)))

;;; ====== Which user, which socket ======

;; The variables that say which locale a process reads text in.  A
;; process that names none is in the `C' locale, where nothing outside
;; ASCII can be written or read at all.
(define locale-variables '("LANG" "LC_ALL" "LC_CTYPE"))

(define (names-a-locale? env)
  "Whether ENV, a list of (NAME . VALUE) pairs, names a locale.

An empty value names nothing: `LANG=' is how a job that wanted a locale
and had none says so."
  (any (lambda (entry)
         (and (member (car entry) locale-variables)
              (let ((value (cdr entry)))
                (and (string? value)
                     (positive? (string-length value))))))
       env))

(define (uid-of user)
  "Return USER's uid, or #f when no such account exists."
  (let ((password (and user (getpwnam user))))
    (and password (passwd:uid password))))

(define (gid-of user)
  "Return USER's primary gid, or #f when no such account exists."
  (let ((password (and user (getpwnam user))))
    (and password (passwd:gid password))))

(define (container-user)
  "Return the account the runtime is run as, or #f when it is the caller.

BYGGSTEG_CONTAINER_USER is what a deployment that runs byggsteg as
root names, so that its builds are somebody else's containers: the user
owns the image cache, the containers and the storage, and the daemon
owns none of it."
  (let ((named (job-container-user)))
    (and (string? named)
         (positive? (string-length named))
         named)))

(define (container-image)
  "Return the image a job that names none is built in, or #f."
  (let ((named (job-container-image)))
    (and (string? named)
         (positive? (string-length named))
         named)))

;; The DOCKER_HOST a deployment set for byggsteg itself, read once at
;; load time like the settings above.  A parameter rather than a direct
;; `getenv' so that a test can name a socket of its own, and so that a
;; job's own `DOCKER_HOST' can still win over it (see
;; `job-command-environment').
(define container-docker-host
  (make-parameter (let ((named (getenv "DOCKER_HOST")))
                    (and (string? named)
                         (positive? (string-length named))
                         named))))

(define (socket-file? path)
  "Whether PATH is a socket a client can be told to connect to.

A path that is there and is not a socket -- a plain file left behind, a
directory -- is not one: a DOCKER_HOST pointing at it is a connection error
delivered to every job, which is worse than no DOCKER_HOST at all.  It is also
what makes a socket mounted into the container byggsteg runs in readable as
one: docker in docker is a socket at a path, and nothing else about it is
visible from here."
  (and (string? path)
       (file-exists? path)
       (eq? 'socket (stat:type (stat path)))))

(define (named-socket-path)
  "Return the path DOCKER_HOST names when it is a unix socket, or #f."
  (let ((named (container-docker-host)))
    (and (string? named)
         (string-prefix? "unix://" named)
         (let ((path (substring named (string-length "unix://"))))
           (and (positive? (string-length path)) path)))))

(define (podman-socket-path)
  "Return the socket a podman serves the Docker API on.

A rootless podman serves it under the runtime directory of the account its
builds run as -- `/run/user/<uid>/podman/podman.sock' -- and a rootful one at
`/run/podman/podman.sock'."
  (let* ((user (container-user))
         (uid (or (uid-of user) (getuid))))
    (if (zero? uid)
        "/run/podman/podman.sock"
        (format #f "~a/podman/podman.sock"
                (if user
                    (format #f "/run/user/~a" uid)
                    (or (getenv "XDG_RUNTIME_DIR")
                        (format #f "/run/user/~a" uid)))))))

(define (runtime-socket-path runtime)
  "Return the socket RUNTIME serves the Docker API on, or #f for no runtime.

Docker's is `/var/run/docker.sock', where a daemon leaves it -- a daemon of
this machine, and one started inside a container by docker in docker, which is
the same file seen from in there.  A rootless docker names its own socket in
DOCKER_HOST, which byggsteg reads before any of this."
  (case runtime
    ((docker) "/var/run/docker.sock")
    ((podman) (podman-socket-path))
    (else #f)))

(define (container-socket-path)
  "Return the path of the Docker API socket a client should connect to.

Three answers, in the order a deployment can be more specific than the
machine: DOCKER_HOST when it names a unix socket, the socket of the runtime
byggsteg builds with, and podman's when there is no runtime at all.  The path
is returned even when nothing is listening at it; it is the caller's business
to ask `socket-file?', which is what keeps a machine without a socket from
handing out a DOCKER_HOST that goes nowhere."
  (or (named-socket-path)
      (runtime-socket-path (container-runtime))
      (podman-socket-path)))

(define (socket-served-runtime)
  "Return the runtime a socket here is served by, or #f when none is.

A socket is the one thing a runtime inside a container can borrow from the
machine that holds it -- docker in docker is exactly a docker socket mounted
in -- so a socket that is here, and a command that can talk to it, is what
`auto' takes.  DOCKER_HOST names one when the deployment named one, and its
path says whose it is: podman keeps its socket in a `podman' directory of its
own.  Nothing is started here: this is a reading of what is already running."
  (let ((named (named-socket-path)))
    (if named
        (let ((runtime (if (string-contains named "podman") 'podman 'docker)))
          (and (socket-file? named)
               (find-executable (container-program runtime))
               runtime))
        (find (lambda (runtime)
                (and (socket-file? (runtime-socket-path runtime))
                     (find-executable (container-program runtime))))
              '(podman docker)))))

;;; ====== The environment a build is handed ======

(define (names-variable? environment name)
  "Whether ENVIRONMENT, a list of `NAME=value', already names NAME."
  (any (lambda (entry)
         (let ((equals (string-index entry #\=)))
           (and equals (string=? (substring entry 0 equals) name))))
       environment))

(define (container-environment)
  "Return the variables that let a job find a container runtime's API.

These are appended to the environment of a job's command, never put in
place of it: the daemon's own environment is what a build inherits, and
this adds the one thing it cannot know -- where the Docker API is, and
how testcontainers should behave against it.

Nothing is returned when there is no socket, because a DOCKER_HOST that
points at nothing is worse than no DOCKER_HOST at all: a client fails
with a connection error instead of saying that there is no container
runtime."

  (let ((socket (and (container-available?) (container-socket-path))))
    (if (and socket (socket-file? socket))
        (append (list (format #f "DOCKER_HOST=unix://~a" socket)
                      ;; Ryuk (testcontainers' reaper) starts a container
                      ;; of its own and mounts the socket into it; under
                      ;; rootless podman that needs the socket path to be
                      ;; the same inside and out, which it is because the
                      ;; build container mounts it there.  A deployment
                      ;; that wants the reaper anyway says so.
                      (format #f "TESTCONTAINERS_RYUK_DISABLED=~a"
                              (if (testcontainers-ryuk-disabled?) "true" "false"))
                      (format #f "TESTCONTAINERS_DOCKER_SOCKET_OVERRIDE=~a"
                              socket))
                (let ((host (testcontainers-host-override)))
                  (if (and host (positive? (string-length host)))
                      (list (format #f "TESTCONTAINERS_HOST_OVERRIDE=~a" host))
                      '())))
        '())))

;;; ====== The command ======

(define (container-user-identity)
  "Return the user and group a container's process is run as.

This is the account the runtime runs as (BYGGSTEG_CONTAINER_USER), or
the account byggsteg itself runs as -- and it is the identity the
container's user is mapped to, so a file the build writes belongs to the
same owner inside and outside."
  (let* ((user (container-user))
         (uid (or (uid-of user) (getuid)))
         (gid (or (gid-of user) (getgid))))
    (list user uid gid)))

(define* (container-arguments runtime image command
                              #:key workdir (env '()) (volume? #t))
  "Return the arguments that run COMMAND in IMAGE with RUNTIME.

The clone (WORKDIR) is mounted at the path it already has, so a task
that says `cd <path>' works unchanged, and the Docker socket is mounted
at the path the job's DOCKER_HOST names, so a testcontainers suite
started inside the build finds the same API it would have found outside.
VOLUME? #f names a working directory without mounting anything there,
which is what a job with no clone to build uses.

`--entrypoint /bin/sh' is passed rather than an image's own entrypoint:
a job is a shell command, and an image whose entrypoint is a server
would otherwise never reach it.

ENV is the job's `env' field: its pairs are added inside the container,
where the command they were meant for runs.  A locale is named when the
job named none, because a container is a machine that no locale has been
configured on, and a build tool that writes `?' where a source held an
accent is a log nobody can read."
  (let* ((identity (container-user-identity))
         ;; A rootful runtime is not in a user namespace, so there is no
         ;; id to keep and no user to name: keep-id is refused by podman
         ;; for root, and a rootful container writes its files as root,
         ;; which is the account that asked for the build.
         (root? (zero? (cadr identity)))
         (keep-id? (and (eq? runtime 'podman) (not root?)))
         (with-user? (and (eq? runtime 'docker) (not root?)))
         (socket (container-socket-path))
         (mounted-socket? (socket-file? socket))
         ;; A podman nested in a container starts its containers without the
         ;; cgroups they are normally started in: the `/sys/fs/cgroup' it
         ;; would write is the container byggsteg runs in, and is not its to
         ;; write, so `crun' is refused before the container is started at
         ;; all.  Without them the container is the outer one's guest, and
         ;; the limits it would have been given are the outer one's.
         (nested? (and (eq? runtime 'podman) (container-inside) #t))
         (env (if (or (null? env) (not (names-a-locale? env)))
                  (append env (list (cons "LC_ALL" "C.UTF-8")))
                  env))
         (base (append (list "run" "--rm")
                       (if keep-id?
                           (list "--userns=keep-id")
                           '())
                       (if with-user?
                           (list (format #f "--user=~a:~a" (cadr identity)
                                         (caddr identity)))
                           '())
                       (if nested?
                           (list "--cgroups=disabled")
                           '())
                       (append-map (lambda (entry)
                                     (list "--env"
                                           (format #f "~a=~a"
                                                   (car entry) (cdr entry))))
                                   env)
                       (list "--env" "HOME=/tmp")
                       (if workdir
                           (if volume?
                               (list "--workdir" workdir
                                     "--volume"
                                     (format #f "~a:~a" workdir workdir))
                               (list "--workdir" workdir))
                           '())
                       (if mounted-socket?
                           (list "--volume"
                                 (format #f "~a:~a" socket socket)
                                 "--env"
                                 (format #f "DOCKER_HOST=unix://~a" socket)
                                 "--env"
                                 (format #f "TESTCONTAINERS_DOCKER_SOCKET_OVERRIDE=~a"
                                         socket)
                                 "--env"
                                 (format #f "TESTCONTAINERS_RYUK_DISABLED=~a"
                                         (if (testcontainers-ryuk-disabled?)
                                             "true" "false")))
                           '())
                       (let ((host (testcontainers-host-override)))
                         (if (and host (positive? (string-length host)))
                             (list "--env"
                                   (format #f "TESTCONTAINERS_HOST_OVERRIDE=~a"
                                           host))
                             '()))
                       (let ((network (job-container-network)))
                         (if (and network (positive? (string-length network)))
                             (list "--network" network)
                             '()))
                       (list "--entrypoint" "/bin/sh"
                             image
                             "-lc" command))))
    base))

(define (container-storage-driver)
  "Return the storage driver a nested podman builds on, or #f for its own choice.

BYGGSTEG_CONTAINER_STORAGE_DRIVER names one.  Left as `auto', the answer is
`vfs' inside a container and nothing on a machine: a podman nested in a
container stores its images on the container's own filesystem, where the
overlay driver cannot lay a second overlay over the first, and vfs is the
driver that works there -- at the price of copying every layer.  A deployment
whose container is privileged enough for overlay says so."
  (let ((given (let ((named (job-container-storage-driver)))
                 (and (string? named) (string-trim-both named)))))
    (cond
      ((and given
            (positive? (string-length given))
            (not (string=? given "auto")))
       given)
      ((container-inside) "vfs")
      (else #f))))

(define (container-global-arguments runtime)
  "Return the flags RUNTIME is given here, before its subcommand.

Only podman has a storage driver to name here: docker's is the daemon's
business, and a docker told a driver it does not have refuses to run at all."
  (let ((driver (container-storage-driver)))
    (if (and driver (eq? runtime 'podman))
        (list (format #f "--storage-driver=~a" driver))
        '())))

(define (container-run-as runtime program arguments)
  "Return the shell string that runs PROGRAM with ARGUMENTS as the runtime's user.

When the deployment named BYGGSTEG_CONTAINER_USER and byggsteg is not
already that user, the runtime is started through `sudo -u': the
container is then that user's, and no part of it borrows the daemon's
privileges.  The environment is passed to the runtime explicitly for the
same reason -- sudo resets it, and HOME and XDG_RUNTIME_DIR are what tell
a rootless podman where its storage and its runtime directory are.

The answer is a string because that is what a step hands to `bash -c':
a command announces itself in the job's log, and the log should show the
whole of what ran, including which runtime it ran."
  (let* ((identity (container-user-identity))
         (user (car identity))
         (program (or (find-executable program) program)))
    (string-join
     (map shell-quote
          (append (if (and user (not (= (getuid) (cadr identity))))
                      (list "sudo" "-u" user "--" "env"
                            (format #f "HOME=~a"
                                    (or (passwd:dir (getpwnam user)) "/"))
                            (format #f "XDG_RUNTIME_DIR=~a"
                                    (format #f "/run/user/~a"
                                            (cadr identity)))
                            ;; The runtime finds its helpers through PATH --
                            ;; `newuidmap' and `newgidmap', which a rootless
                            ;; podman runs to map the subuids it was given.
                            ;; `sudo' resets it, and a reset PATH can leave
                            ;; them out (or find a copy that is not setuid),
                            ;; which fails the namespace setup.  The PATH the
                            ;; daemon was started with is the one that already
                            ;; works for it.
                            (format #f "PATH=~a"
                                    (or (getenv "PATH")
                                        "/usr/local/bin:/usr/bin:/bin")))
                      '())
                  (cons program
                        (append (container-global-arguments runtime)
                                arguments))))
     " ")))

(define* (container-command command
                            #:key
                            image
                            workdir
                            (env '())
                            (volume? #t)
                            (runtime (container-runtime)))
  "Return the shell command that runs COMMAND in IMAGE.

A job that names no image -- or a deployment with no runtime -- runs
COMMAND on the machine, unchanged."
  (if (or (eq? runtime 'none)
          (not (string? image))
          (string-null? image))
      command
      (container-run-as runtime
                        (or (container-program runtime) "podman")
                        (container-arguments runtime image command
                                             #:workdir workdir
                                             #:env env
                                             #:volume? volume?))))

;;; ====== Building, bringing up and deploying what a clone keeps ======
;;;
;;; The other half of the runtime's business: not where a job's commands run,
;;; but the images and the stacks a clone builds and brings up.  Each command
;;; is read from a file the clone keeps -- a Containerfile or a Dockerfile to
;;; build, a compose file to bring up -- so a project says what it has rather
;;; than asking byggsteg to have heard of it, the way a runner is chosen.
;;;
;;; The commands name those files relatively, because a step runs them in the
;;; clone (`do-in-clone-dir' in `(byggsteg job steps)'), and an absolute path
;;; would put the deployment's directory layout into what a job logs.

(define container-build-files
  '("Containerfile" "Dockerfile"))

(define container-compose-files
  '("compose.yaml" "compose.yml" "docker-compose.yaml" "docker-compose.yml"))

(define (file-in-directory directory names)
  "Return the first of NAMES that is a file in DIRECTORY, or #f."
  (and (string? directory)
       (find (lambda (name)
               (file-exists? (string-append directory "/" name)))
             names)))

(define (container-build-file directory)
  "Return the build file (Containerfile or Dockerfile) DIRECTORY keeps, or #f."
  (file-in-directory directory container-build-files))

(define (container-compose-file directory)
  "Return the compose file DIRECTORY keeps, or #f."
  (file-in-directory directory container-compose-files))

(define (container-reference-word text)
  "Return TEXT as one word of an image reference.

A repository name is lower case and holds neither a space nor a slash, and a
tag holds no slash either, so a project called `Build Project' and a branch
called `release/1.0' are `build-project' and `release-1.0' here: what a
reference is made of is a registry's rule, not a project's name."
  (list->string
   (map (lambda (character)
          (if (or (char-numeric? character)
                  (and (char>=? character #\a) (char<=? character #\z))
                  (memv character '(#\. #\_ #\-)))
              character
              #\-))
        (string->list (string-downcase text)))))

(define (container-image-tag project branch-name)
  "Return the tag an image built from PROJECT's BRANCH-NAME clone is given.

`localhost/' names the machine's own image store, which is where an image
that is not pushed lives."
  (format #f "localhost/~a:~a"
          (container-reference-word project)
          (container-reference-word branch-name)))

(define (container-registry)
  "Return the registry images are published to, or #f when none is named.

`BYGGSTEG_CONTAINER_REGISTRY' is a registry and the namespace in it --
`docker.io/<account>' for Docker Hub, `ghcr.io/<owner>' for GitHub Packages --
and a trailing slash is read as the same thing without one."
  (let ((named (job-container-registry)))
    (and (string? named)
         (let ((registry (string-trim-both named #\/)))
           (and (positive? (string-length registry)) registry)))))

(define (container-published-tag project branch-name)
  "Return the reference an image of PROJECT's BRANCH is published as, or #f.

It is the registry the deployment named, the project and the branch:
`ghcr.io/<owner>/<project>:<branch>'.  #f when no registry is named, which is
a deployment whose images stay in its own store."
  (let ((registry (container-registry)))
    (and registry
         (format #f "~a/~a:~a"
                 registry
                 (container-reference-word project)
                 (container-reference-word branch-name)))))

(define (container-image-tags project branch-name)
  "Return the references an image of PROJECT's BRANCH is named by.

Always the local `localhost/<project>:<branch>' -- where a build that is not
pushed lives -- and, when the deployment named a registry, the reference it is
published to.  A build tags the image with every one of them, so pushing is
the same image and not a second build of it."
  (let ((published (container-published-tag project branch-name))
        (local (container-image-tag project branch-name)))
    (if published (list local published) (list local))))

(define (container-refusal message)
  "Return the shell command that says MESSAGE and fails the step.

A task with nothing it can do -- a clone that keeps no build file, a runtime
the machine does not have -- says why in byggsteg's words in the job's log,
rather than letting the shell answer with `command not found'."
  (format #f "echo ~a >&2; exit 1"
          (shell-quote (string-append "byggsteg: " message))))

(define (no-runtime-reason)
  "Return the sentence that says why nothing can be built here.

What a deployment can do about it depends on where byggsteg runs: a machine
with no runtime wants one installed and named, and a container with no runtime
wants one installed inside it, or the socket of the runtime that holds it
mounted, which is the one thing it cannot install for itself."
  (string-append
   "no container runtime found; set BYGGSTEG_CONTAINER_RUNTIME to podman or docker"
   (let ((inside (container-inside)))
     (if inside
         (format #f "; byggsteg runs inside a ~a container, where a runtime has to be installed or borrowed from the machine that holds it -- mount that machine's Docker socket at /var/run/docker.sock"
                 inside)
         ""))))

(define (no-runtime-refusal)
  (container-refusal (no-runtime-reason)))

(define* (container-build-command tags clone-dir
                                  #:key runtime)
  "Return the shell command that builds CLONE-DIR's image, named by TAGS.

TAGS is the list `container-image-tags' answers with -- the local tag, and
the registry's reference when the deployment named one, so the image this
makes is the one a push sends and a pull fetches back.

The build file is the clone's own and the context is the clone, so a build
sees exactly what the job cloned.  Nothing is pushed or deployed here: this
makes an image and names it.  RUNTIME is the one to build with, or #f for the
deployment's."
  (let ((file (container-build-file clone-dir))
        (runtime (or runtime (container-runtime))))
    (cond
      ((eq? runtime 'none)
       (no-runtime-refusal))
      ((not file)
       (container-refusal
        (format #f "the clone keeps no Containerfile or Dockerfile, so there is nothing to build in ~a"
                clone-dir)))
      (else
       (container-run-as runtime
                         (container-program runtime)
                         (append (list "build")
                                 (append-map (lambda (tag)
                                               (list "-t" tag))
                                             tags)
                                 (list "-f" file ".")))))))

(define (no-registry-refusal)
  (container-refusal
   "no container registry named; set BYGGSTEG_CONTAINER_REGISTRY to docker.io/<account> or ghcr.io/<owner>"))

(define* (container-push-command project branch-name
                                 #:key runtime)
  "Return the shell command that pushes PROJECT's BRANCH image to the registry.

The reference is the one `container-published-tag' names, which the build
already tagged the image with.  What authenticates the push is the runtime's
own session: the account the builds run as is logged in once (see \"Building
in containers\" in the manual), and no credential passes through a job."
  (let ((runtime (or runtime (container-runtime)))
        (reference (container-published-tag project branch-name)))
    (cond
      ((eq? runtime 'none)
       (no-runtime-refusal))
      ((not reference)
       (no-registry-refusal))
      (else
       (container-run-as runtime
                         (container-program runtime)
                         (list "push" reference))))))

(define* (container-pull-command project branch-name
                                 #:key runtime)
  "Return the shell command that pulls PROJECT's BRANCH image from the registry.

The same reference a push sends, fetched back: on a machine that builds
nothing -- one that is only running the image -- this is how the image of a
release gets there."
  (let ((runtime (or runtime (container-runtime)))
        (reference (container-published-tag project branch-name)))
    (cond
      ((eq? runtime 'none)
       (no-runtime-refusal))
      ((not reference)
       (no-registry-refusal))
      (else
       (container-run-as runtime
                         (container-program runtime)
                         (list "pull" reference))))))

(define* (container-compose-command clone-dir
                                    #:key
                                    runtime
                                    (build? #f))
  "Return the shell command that brings CLONE-DIR's compose stack up.

The compose file is the clone's own.  With BUILD?, the images it builds are
built again from the clone as it stands -- which is what a deploy is: the
new version of every container whose image changed is started, and the
containers that did not change are left running.  RUNTIME is the one to
bring it up with, or #f for the deployment's."
  (let ((file (container-compose-file clone-dir))
        (runtime (or runtime (container-runtime))))
    (cond
      ((eq? runtime 'none)
       (no-runtime-refusal))
      ((not file)
       (container-refusal
        (format #f "the clone keeps no compose file (compose.yaml, compose.yml, docker-compose.yaml or docker-compose.yml) in ~a"
                clone-dir)))
      (else
       ;; shortcut: a podman nested in a container is given its storage driver
       ;; here, but `--cgroups=disabled' is a flag of `run' and compose starts
       ;; the containers itself, so a stack brought up inside a container needs
       ;; the compose provider to disable cgroups for it.  Pass it to the
       ;; provider when a job that deploys a stack from inside a container is a
       ;; case byggsteg is asked to support.
       (container-run-as runtime
                         (container-program runtime)
                         (append (list "compose" "-f" file "up" "-d")
                                 (if build? '("--build") '())))))))

;;; ====== Saying what will happen ======

(define (container-description)
  "Return the lines saying how this deployment builds, for `maak container-check'."
  (let* ((runtime (container-runtime))
         (user (container-user))
         (socket (container-socket-path))
         (inside (container-inside))
         (driver (container-storage-driver))
         (where (if inside
                    (format #f "a ~a container, so the runtime is nested in it"
                            inside)
                    "this machine")))
    (if (eq? runtime 'none)
        (format #f "~a~%inside:        ~a" (no-runtime-reason) where)
        (format #f
                "runtime:       ~a (~a)~%user:          ~a~%socket:        ~a (~a)~%inside:        ~a~%storage:       ~a~%default image: ~a~%registry:      ~a"
                runtime
                (or (container-program-path) "not found in PATH")
                (or user "the user byggsteg runs as")
                socket
                (if (socket-file? socket) "present" "absent")
                where
                (or driver "the runtime's own")
                (or (container-image)
                    "none: jobs run on the machine unless they name one")
                (or (container-registry)
                    "none: images stay in this machine's store")))))
