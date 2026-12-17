;;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

;;; Commentary:
;;
;; A job that names an image is built by a container runtime instead of by the
;; daemon, and the whole of that decision is a command line and a handful of
;; variables.  So that is what these readings are: the command a step would run,
;; read as the words it is made of, and the environment its Docker clients read.
;;
;; Three things are worth checking and each of them is a way the build could be
;; wrong rather than merely different:
;;
;;   - the clone is mounted at the path it already has, and the container's
;;     user is the account that owns it, or the build writes files the daemon
;;     cannot read afterwards (or files owned by a subuid);
;;
;;   - a job that names no image is unchanged, byte for byte, because a
;;     deployment that never asked for containers must not start handing its
;;     commands to a runtime that happens to be installed;
;;
;;   - the socket a testcontainers suite connects to is the socket that exists.
;;     DOCKER_HOST pointing at nothing is worse than no DOCKER_HOST: a client
;;     waits for a connection instead of saying there is no runtime.

(define-module (veritas unit container-spec)
  #:use-module (veritas veritas)
  #:use-module (byggsteg container)
  #:use-module (byggsteg preferences)
  #:use-module (byggsteg job steps)
  #:use-module (byggsteg job pipeline)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

;; A socket that exists, so that readings about the environment can be taken
;; without a container runtime running on the machine that runs the suite.
(define fake-socket
  (format #f "/tmp/byggsteg-container-spec-~a.sock"
          (getpid)))

(unless (file-exists? fake-socket)
  (call-with-output-file fake-socket
    (lambda (port) (display "" port))))

(define (word-list-in command)
  "The words COMMAND is made of, as far as a reading needs them.

The command is a shell string whose words are single quoted by
`shell-quote', so this answers with the words as they were quoted and
not with the quotes."
  (map (lambda (word)
         (if (and (>= (string-length word) 2)
                  (char=? (string-ref word 0) #\')
                  (char=? (string-ref word
                                      (- (string-length word)
                                         1)) #\'))
             (substring word 1 (- (string-length word) 1))
             word))
       (string-split command #\space)))

(define (has-word? command word)
  (and (member word (word-list-in command)) #t))

(define (word-before command word)
  "The word immediately before WORD in COMMAND, or #f."
  (let loop ((words (word-list-in command)))
    (cond
      ((null? words) #f)
      ((null? (cdr words)) #f)
      ((string=? (cadr words) word) (car words))
      (else (loop (cdr words))))))

(define* (command-image #:key (runtime 'podman) (image "example/build:1"))
  (container-command "maak test"
                     #:image image
                     #:workdir "/tmp/byggsteg-clone"
                     #:runtime runtime))

(define podman-command (command-image))
(define docker-command (command-image #:runtime 'docker))

(define (word-after command word)
  "The word immediately after WORD in COMMAND, or #f."
  (let loop ((words (word-list-in command)))
    (cond
      ((or (null? words) (null? (cdr words))) #f)
      ((string=? (car words) word) (cadr words))
      (else (loop (cdr words))))))

;;; ====== A throwaway clone to build and bring up ======
;;;
;;; The readings of a build, a compose and a deploy read the clone's own files
;;; (a Containerfile or a Dockerfile, a compose file) and run a runtime; a
;;; runtime that only says what it was asked is enough to check that the words
;;; are the ones a deployment would run, and needs no podman installed.

(define spec-root
  (format #f "/tmp/byggsteg-container-spec-~a" (getpid)))

(define build-clone
  (format #f "~a/build-project/trunk" spec-root))

(define docker-clone
  (format #f "~a/docker-project/trunk" spec-root))

(define bare-clone
  (format #f "~a/bare-project/trunk" spec-root))

(define fake-bin (format #f "~a/bin" spec-root))

(define (write-text path text)
  (call-with-output-file path
    (lambda (port) (display text port))))

(define (make-executable path text)
  (write-text path text)
  (chmod path #o755))

(unless (file-exists? build-clone)
  (for-each (lambda (dir) (mkdir dir))
            (list spec-root
                  (dirname build-clone)
                  build-clone
                  (dirname docker-clone)
                  docker-clone
                  (dirname bare-clone)
                  bare-clone
                  fake-bin))
  ;; One clone with a Containerfile and a compose file, one with a Dockerfile
  ;; and no compose file, and one with neither.
  (write-text (format #f "~a/Containerfile" build-clone) "FROM scratch\n")
  (write-text (format #f "~a/compose.yaml" build-clone)
              "services: {}\n")
  (write-text (format #f "~a/Dockerfile" docker-clone) "FROM scratch\n")
  (for-each (lambda (program)
              (make-executable (format #f "~a/~a" fake-bin program)
                               (format #f "#!/bin/sh\necho ~a-ran \"$@\"\n"
                                       program)))
            '("podman" "docker")))

;; The throwaway runtime first, so a reading finds it rather than whatever the
;; machine has installed; the rest of the PATH is kept, since the command is
;; run by `bash' and `echo' like any other.
(define spec-path
  (string-append fake-bin ":" (or (getenv "PATH") "/usr/bin:/bin")))

(define (with-fake-runtime thunk)
  "Call THUNK with the throwaway runtime first on the PATH."
  (let ((saved (getenv "PATH")))
    (dynamic-wind
     (lambda () (setenv "PATH" spec-path))
     thunk
     (lambda () (setenv "PATH" saved)))))

(define* (run-container-task #:key task (project "build-project"))
  "Run TASK in PROJECT's clone through the pipeline, and answer its step."
  (parameterize ((job-clone-location (string-append spec-root "/")))
    (run-pipeline-task #:project project
                       #:branch-name "trunk"
                       #:task task)))

(define (container-task-output task)
  "The output of running TASK in the throwaway clone, with the throwaway runtime."
  (with-fake-runtime
      (lambda ()
        (step-result-stdout (run-container-task #:task task)))))

(define container-suite
  (suite "Container Suite"

         (test "A job that names no image runs on the machine"
               (assert-equal #:expect "maak test"
                             #:got (container-command "maak test")
                             #:name "Nothing is wrapped when nothing asked for it")
               (assert-equal #:expect "maak test"
                             #:got (container-command "maak test" #:image #f)
                             #:name "No image, no runtime")
               (assert-equal #:expect "maak test"
                             #:got (parameterize ((container-runtime-override
                                                   'none))
                                     (container-command "maak test"
                                                        #:image "alpine"))
                             #:name "A runtime of none leaves the command alone"))

         (test "The deployment says which runtime, and none is a real answer"
               (assert-equal #:expect 'podman
                           #:got (parameterize ((job-container-runtime "podman")
                                                (container-runtime-override #f))
                                  (container-runtime))
                           #:name "podman is taken at its word")
               (assert-equal #:expect 'docker
                           #:got (parameterize ((job-container-runtime "docker")
                                                (container-runtime-override #f))
                                  (container-runtime))
                           #:name "so is docker")
               (assert-equal #:expect 'none
                           #:got (parameterize ((job-container-runtime "none")
                                                (container-runtime-override #f))
                                  (container-runtime))
                           #:name "none is a runtime a deployment may name"))

         (test "An executable is found in PATH by its full path"
               (assert-true (and (find-executable "sh") #t)
                            #:name "a program that is installed is found")
               (assert-false (find-executable "byggsteg-no-such-program")
                             #:name "a program that is not is not")
               (assert-false (find-executable "/bin/sh")
                             #:name "an absolute name is not looked up in PATH"))

         (test "The clone is mounted where it already is"
               (assert-true (has-word? podman-command
                                       "/tmp/byggsteg-clone")
                            #:name "The workdir is named")
               (assert-true (has-word? podman-command
                                       "/tmp/byggsteg-clone:/tmp/byggsteg-clone")
                            #:name "and mounted at the same path")
               (assert-true (has-word? podman-command "/bin/sh")
                            #:name "the shell is the entrypoint")
               (assert-true (has-word? podman-command "-lc")
                            #:name "the command is a login shell's -c"))

         (test "A podman build is the caller's, rootless"
               (assert-true (has-word? podman-command "--userns=keep-id")
                            #:name "keep-id maps the container's user to the caller")
               (assert-false (has-word? podman-command "--user=0:0")
                             #:name "the build is not root"))

         (test "A docker build names the user to write as"
               (assert-true (any (lambda (word)
                                   (string-prefix? "--user=" word))
                                 (word-list-in docker-command))
                            #:name "docker has no keep-id, so the identity is named")
               (assert-false (has-word? docker-command "--userns=keep-id")
                             #:name "and the podman-only flag is not passed"))

         (test "The job's environment reaches the container"
               (let ((command (container-command "maak test"
                                                 #:image "alpine"
                                                 #:workdir "/tmp/c"
                                                 #:env (list (cons "FOO" "bar")))))
                 (assert-true (has-word? command "--env")
                              #:name "variables are passed with --env")
                 (assert-true (has-word? command "FOO=bar")
                              #:name "the job's own variables are passed as written")
                 (assert-true (has-word? command "LC_ALL=C.UTF-8")
                              #:name "a locale is named when the job named none")))

         (test "A locale the job names is left as it is"
               (let ((command (container-command "maak test"
                                                 #:image "alpine"
                                                 #:env (list (cons "LANG"
                                                                   "nl_NL.UTF-8")))))
                 (assert-true (has-word? command "LANG=nl_NL.UTF-8")
                              #:name "the job's locale is passed")
                 (assert-false (has-word? command "LC_ALL=C.UTF-8")
                               #:name "and not overruled by the default")))

         (test "The image is the word before the shell's arguments"
               (assert-equal #:expect "example/build:1"
                             #:got (word-before podman-command "-lc")
                             #:name "the image is what -lc runs in")
               (assert-equal #:expect "--entrypoint"
                             #:got (word-before podman-command "/bin/sh")
                             #:name "the shell is named as the entrypoint"))

         (test "The runtime an image is built with can be named per deployment"
               (assert-equal #:expect "alpine"
                             #:got (let ((image-name "alpine"))
                                     (parameterize ((job-container-image image-name))
                                       (container-image)))
                             #:name "BYGGSTEG_CONTAINER_IMAGE is the default image")
               (assert-false (container-image)
                             #:name "and empty means no default image"))

         (test "A socket that exists is the one a client is told about"
               (assert-equal #:expect fake-socket
                             #:got (parameterize ((container-runtime-override
                                                   'podman)
                                                  (container-docker-host
                                                   (string-append "unix://"
                                                                  fake-socket))
                                                  (job-container-user "")
                                                  (job-container-network ""))
                                     (container-socket-path))
                             #:name "DOCKER_HOST wins when the deployment set it")
               (let ((environment
                      (parameterize ((container-runtime-override 'podman)
                                     (container-docker-host
                                      (string-append "unix://" fake-socket))
                                     (job-container-user "")
                                     (job-container-network ""))
                        (container-environment))))
                 (assert-true (and (member (format #f "DOCKER_HOST=unix://~a"
                                                   fake-socket)
                                           environment) #t)
                              #:name "the job is handed one DOCKER_HOST")
                 (assert-true (and (member "TESTCONTAINERS_RYUK_DISABLED=true"
                                           environment) #t)
                              #:name "the reaper is off unless a deployment wants it")
                 (assert-true (any (lambda (entry)
                                     (string-prefix? "TESTCONTAINERS_DOCKER_SOCKET_OVERRIDE="
                                                     entry))
                                   environment)
                              #:name "the reaper is told which socket is mounted")))

         (test "A socket that is not there is not handed out"
               (let ((environment
                      (parameterize ((container-runtime-override 'podman)
                                     (container-docker-host
                                      "unix:///tmp/byggsteg-no-socket")
                                     (job-container-user "")
                                     (job-container-network ""))
                        (container-environment))))
                 (assert-equal #:expect '()
                               #:got environment
                               #:name "A DOCKER_HOST that points at nothing is worse than none")))

         (test "A job that names its own runtime keeps it"
               (let ((environment
                      (parameterize ((container-runtime-override 'podman)
                                     (container-docker-host
                                      (string-append "unix://" fake-socket))
                                     (job-container-user "")
                                     (job-container-network ""))
                        (job-command-environment
                         (list (cons "DOCKER_HOST" "unix:///run/docker.sock"))))))
                 (assert-true (and (member "DOCKER_HOST=unix:///run/docker.sock"
                                           environment) #t)
                              #:name "the job's own DOCKER_HOST is what the command sees")
                 (assert-false (member (format #f "DOCKER_HOST=unix://~a"
                                               fake-socket)
                                       environment)
                               #:name "and byggsteg does not add a second one")))

         (test "A deployment that names a runner runs the runtime as it"
               (let ((command (parameterize ((job-container-user "nobody")
                                             (container-runtime-override
                                              'podman))
                               (container-command "true"
                                                  #:image "alpine"
                                                  #:workdir "/tmp"))))
                 (assert-true (has-word? command "sudo")
                              #:name "the runtime is started as the other account")
                 (assert-true (has-word? command "nobody")
                              #:name "and the account is named")
                 (assert-true (any (lambda (word)
                                     (string-prefix? "HOME=" word))
                                   (word-list-in command))
                              #:name "HOME is passed through sudo")
                 (assert-true (any (lambda (word)
                                     (string-prefix? "XDG_RUNTIME_DIR=/run/user/"
                                                     word))
                                   (word-list-in command))
                              #:name "and so is the runtime directory of that account")
                 ;; The runtime finds newuidmap/newgidmap through PATH; a
                 ;; reset PATH can leave them out and fail the namespace.
                 (assert-true (any (lambda (word)
                                     (string-prefix? "PATH=" word))
                                   (word-list-in command))
                              #:name "and the PATH the daemon was started with")))

         (test "A clone's image is built from the file the clone keeps"
               (let ((words (with-fake-runtime
                                (lambda ()
                                  (word-list-in
                                   (container-build-command
                                    (list "localhost/build-project:trunk")
                                    build-clone
                                    #:runtime 'podman))))))
                 (assert-true (string-suffix? "/podman" (car words))
                              #:name "the runtime found on PATH builds it, by full path")
                 (assert-equal #:expect "build"
                               #:got (cadr words)
                               #:name "the subcommand is a build")
                 (assert-equal #:expect "localhost/build-project:trunk"
                               #:got (word-after (string-join words " ")
                                                 "-t")
                               #:name "the image is tagged with the tag it was given")
                 (assert-equal #:expect "Containerfile"
                               #:got (word-after (string-join words " ")
                                                 "-f")
                               #:name "and built from the clone's own Containerfile"))
               (assert-equal #:expect "Dockerfile"
                             #:got (with-fake-runtime
                                       (lambda ()
                                         (word-after
                                          (container-build-command
                                           (list "localhost/docker-project:trunk")
                                           docker-clone
                                           #:runtime 'podman)
                                          "-f")))
                             #:name "a clone that keeps a Dockerfile is built from it")
               (assert-true (with-fake-runtime
                                (lambda ()
                                  (string-suffix?
                                   "/docker"
                                   (car (word-list-in
                                         (container-build-command
                                          (list "localhost/build-project:trunk")
                                          build-clone
                                          #:runtime 'docker))))))
                            #:name "and docker builds when docker is the runtime"))

         (test "A clone with nothing to build says so"
               (let ((command (container-build-command
                               (list "localhost/bare:trunk")
                               bare-clone
                               #:runtime 'podman)))
                 (assert-true (and (string-contains command "Containerfile") #t)
                              #:name "the refusal names the file that is missing")
                 (assert-true (and (string-contains command "exit 1") #t)
                              #:name "and fails the step")))

         (test "The compose file the clone keeps is what is brought up"
               (let ((command (with-fake-runtime
                                  (lambda ()
                                    (container-compose-command
                                     build-clone
                                     #:runtime 'podman)))))
                 (assert-true (string-suffix? "/podman" (car (word-list-in command)))
                              #:name "the runtime's own compose front end is used")
                 (assert-equal #:expect "compose"
                               #:got (cadr (word-list-in command))
                               #:name "through the compose subcommand")
                 (assert-equal #:expect "compose.yaml"
                               #:got (word-after command "-f")
                               #:name "the clone's compose file is named")
                 (assert-equal #:expect "up"
                               #:got (word-before command "-d")
                               #:name "the stack is brought up")
                 (assert-false (has-word? command "--build")
                               #:name "and nothing is rebuilt by it"))
               (assert-true (with-fake-runtime
                                (lambda ()
                                  (string-suffix?
                                   "/docker"
                                   (car (word-list-in
                                         (container-compose-command
                                          build-clone
                                          #:runtime 'docker))))))
                            #:name "docker compose is the same words with docker"))

         (test "A deploy builds the new images and brings the stack up"
               (let ((command (container-compose-command build-clone
                                                         #:runtime 'podman
                                                         #:build? #t)))
                 (assert-true (has-word? command "--build")
                              #:name "the images are built from the clone as it stands")
                 (assert-true (has-word? command "-d")
                              #:name "and the containers are left running")))

         (test "A clone with no compose file has nothing to deploy"
               (let ((command (container-compose-command docker-clone
                                                         #:runtime 'podman)))
                 (assert-true (and (string-contains command "compose") #t)
                              #:name "the refusal names the file that is missing")
                 (assert-true (and (string-contains command "exit 1") #t)
                              #:name "and fails the step")))

         (test "No runtime is said plainly rather than run as a shell error"
               (let ((command (container-build-command
                               (list "localhost/build-project:trunk")
                               build-clone
                               #:runtime 'none)))
                 (assert-true (and (string-contains command
                                                    "BYGGSTEG_CONTAINER_RUNTIME")
                                   #t)
                              #:name "the refusal names the setting that names one")
                 (assert-true (and (string-contains command "exit 1") #t)
                              #:name "and fails the step")))

         (test "The tag an image is built with names the project and the branch"
               (assert-equal #:expect "localhost/build-project:trunk"
                             #:got (container-image-tag "build-project" "trunk")
                             #:name "the project and branch are the tag")
               (assert-equal #:expect "localhost/build-project:feature-x"
                             #:got (container-image-tag "build-project"
                                                        "feature/x")
                             #:name "a branch with a slash is one word of a tag")
               ;; A repository name is lower case and holds neither a slash nor
               ;; a space, and a tag holds no slash either: a reference is a
               ;; thing a registry reads, so it is made one word of it here.
               (assert-equal #:expect "localhost/build-project:release-1.0"
                             #:got (container-image-tag "Build Project"
                                                        "release/1.0")
                             #:name "a project or branch that is not a word of a reference is made one"))

         (test "A deployment that names a registry builds for it too"
               (assert-equal #:expect '("localhost/build-project:trunk")
                             #:got (container-image-tags "build-project" "trunk")
                             #:name "nothing named, nothing to publish to")
               (assert-false (container-published-tag "build-project" "trunk")
                             #:name "and no reference to push or pull")
               (parameterize ((job-container-registry "ghcr.io/acme"))
                 (assert-equal #:expect '("localhost/build-project:trunk"
                                          "ghcr.io/acme/build-project:trunk")
                               #:got (container-image-tags "build-project"
                                                           "trunk")
                               #:name "a registry adds the reference it is published to")
                 (assert-equal #:expect "ghcr.io/acme/build-project:trunk"
                               #:got (container-published-tag "build-project"
                                                              "trunk")
                               #:name "which is the registry, the project and the branch")
                 (assert-true (has-word? (container-build-command
                                          (container-image-tags "build-project"
                                                                "trunk")
                                          build-clone
                                          #:runtime 'podman)
                                         "ghcr.io/acme/build-project:trunk")
                              #:name "and the build tags the image for both"))
               (parameterize ((job-container-registry "docker.io/acme/"))
                 (assert-equal #:expect "docker.io/acme/build-project:trunk"
                               #:got (container-published-tag "build-project"
                                                              "trunk")
                               #:name "a registry written with a trailing slash is read as one")))

         (test "A push sends the image to the registry, a pull fetches it back"
               (parameterize ((job-container-registry "ghcr.io/acme"))
                 (let ((push (with-fake-runtime
                                 (lambda ()
                                   (container-push-command "build-project"
                                                           "trunk"
                                                           #:runtime 'podman))))
                       (pull (with-fake-runtime
                                 (lambda ()
                                   (container-pull-command "build-project"
                                                           "trunk"
                                                           #:runtime 'docker)))))
                   (assert-true (string-suffix? "/podman"
                                                (car (word-list-in push)))
                                #:name "the deployment's runtime pushes it")
                   (assert-equal #:expect "push"
                                 #:got (cadr (word-list-in push))
                                 #:name "as a push")
                   (assert-true (has-word? push "ghcr.io/acme/build-project:trunk")
                                #:name "of the reference the registry names")
                   (assert-true (string-suffix? "/docker"
                                                (car (word-list-in pull)))
                                #:name "docker pulls when docker is asked for")
                   (assert-equal #:expect "pull"
                                 #:got (cadr (word-list-in pull))
                                 #:name "as a pull")
                   (assert-equal #:expect "ghcr.io/acme/build-project:trunk"
                                 #:got (car (reverse (word-list-in pull)))
                                 #:name "of the same reference"))))

         (test "No registry is said plainly, and nothing is pushed"
               (let ((command (container-push-command "build-project" "trunk"
                                                      #:runtime 'podman)))
                 (assert-true (and (string-contains command
                                                    "BYGGSTEG_CONTAINER_REGISTRY")
                                   #t)
                              #:name "the refusal names the setting that names one")
                 (assert-true (and (string-contains command "exit 1") #t)
                              #:name "and fails the step"))
               (assert-true (and (string-contains
                                  (container-pull-command "build-project" "trunk"
                                                          #:runtime 'docker)
                                  "BYGGSTEG_CONTAINER_REGISTRY")
                                 #t)
                            #:name "and a pull with nowhere to pull from too")
               (assert-true (and (string-contains
                                  (parameterize ((job-container-registry
                                                  "ghcr.io/acme"))
                                    (container-push-command "build-project"
                                                            "trunk"
                                                            #:runtime 'none))
                                  "BYGGSTEG_CONTAINER_RUNTIME")
                                 #t)
                            #:name "and a machine with no runtime at all"))

         (test "Publishing is a task a job asks for by name"
               (parameterize ((job-container-registry "docker.io/acme"))
                 (assert-true (and (string-contains
                                    (container-task-output "podman-push")
                                    "podman-ran push docker.io/acme/build-project:trunk")
                                   #t)
                              #:name "podman-push pushes the built image")
                 (assert-true (and (string-contains
                                    (container-task-output "docker-pull")
                                    "docker-ran pull docker.io/acme/build-project:trunk")
                                   #t)
                              #:name "docker-pull fetches it with docker")
                 (assert-true (and (string-contains
                                    (container-task-output "container-push")
                                    "podman-ran push docker.io/acme/build-project:trunk")
                                   #t)
                              #:name "and the bare name takes the deployment's runtime"))
               (assert-true (and (string-contains
                                  (container-task-output "container-pull")
                                  "BYGGSTEG_CONTAINER_REGISTRY")
                                 #t)
                            #:name "a job that pulls with no registry is refused in its log"))

         (test "A container task runs the command in the job's clone"
               ;; Through the pipeline rather than the builder: a job asks for
               ;; a name, and what it gets is a command run in its clone.
               (assert-true (and (string-contains
                                  (container-task-output "podman-build")
                                  "podman-ran build -t localhost/build-project:trunk -f Containerfile .")
                                 #t)
                            #:name "podman-build builds the clone with podman")
               (assert-true (and (string-contains
                                  (container-task-output "docker-build")
                                  "docker-ran build -t localhost/build-project:trunk -f Containerfile .")
                                 #t)
                            #:name "docker-build builds the same clone with docker")
               (assert-true (and (string-contains
                                  (container-task-output "container-compose")
                                  "podman-ran compose -f compose.yaml up -d")
                                 #t)
                            #:name "container-compose brings the stack up")
               (assert-true (and (string-contains
                                  (container-task-output "container-deploy")
                                  "podman-ran compose -f compose.yaml up -d --build")
                                 #t)
                            #:name "container-deploy builds and brings it up")
               (assert-true (and (string-contains
                                  (container-task-output "docker-deploy")
                                  "docker-ran compose -f compose.yaml up -d --build")
                                 #t)
                            #:name "and docker-deploy names docker")
               (assert-true (and (string-contains (step-result-cmd
                                                   (run-container-task
                                                    #:task "container-deploy"))
                                                  (string-append "cd "
                                                                 build-clone
                                                                 " &&"))
                                 #t)
                            #:name "the command runs in the job's clone"))))

(define (spec)
  (veritas-run container-suite))
