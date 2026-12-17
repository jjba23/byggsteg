;;; byggsteg - the CI/CD orchestrator written in Guile Scheme

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
;; Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

(define-module (byggsteg job pipeline)
  #:use-module (byggsteg preferences)
  #:use-module (byggsteg artifacts)
  ;; `shell-quote' is what keeps a job's own names -- its project and its
  ;; branch, which name its clone -- one word of the command it is run in.
  #:use-module (byggsteg container)
  #:use-module (byggsteg job steps)
  #:use-module (byggsteg job tasks)
  #:use-module (byggsteg job streaming)
  #:use-module (byggsteg domain job)
  #:use-module (byggsteg domain log)
  #:use-module (byggsteg domain artifact)
  #:use-module (byggsteg log)
  #:use-module (byggsteg sqlite job)
  #:use-module (byggsteg sqlite log)
  #:use-module (byggsteg sqlite artifact)
  ;; `(fibers)' and `(ice-9 threads)' both name `sleep'.  A job runs on a
  ;; scheduler, where sleeping has to suspend the fiber rather than the thread,
  ;; but the sweep paces itself between schedulers -- so the fiber one is hidden
  ;; and every `sleep' below is the thread's, which is the blocking one.
  #:use-module ((fibers)
                #:hide (sleep))
  #:use-module (fibers conditions)
  #:use-module (ice-9 atomic)
  #:use-module (kracht prelude)
  #:use-module (srfi srfi-1)
  #:use-module (artanis artanis)
  #:use-module (byggsteg domain job)
  #:use-module (byggsteg sqlite job)
  #:use-module (web request)
  #:use-module (web uri)
  #:use-module (rnrs io ports)
  #:use-module (ice-9 string-fun)
  #:use-module (ice-9 threads)
  ;; The vocabulary the dispatch below is written in, and the list this
  ;; module hands a client of the pipeline: re-exported rather than
  ;; exported, because it is `(byggsteg job tasks)' that defines it.
  #:re-export (pipeline-tasks)
  #:export (run-pipeline-task job-pipeline
                              job-specs
                              job-title-prefix
                              expand-job-matrix
                              fail-job
                              run-one-job
                              run-jobs-concurrently
                              run-fallible-pipeline
                              run-infallible-pipeline
                              request-service-restart!
                              run-requested-restart!))

;;;
;;; What a job asks for
;;;

;;;
;;; Restarting byggsteg from inside a job
;;;

;; A version update job ends by restarting the daemon that is running it, so the
;; job cannot outlive the restart: the process that would write down how the job
;; went is the process the restart stops.  Asking for the restart, and having the
;; worker make it once the job's row is written, is what keeps the two apart.
;;
;; It used to be a thread of the job's own that waited two seconds and then
;; restarted byggsteg -- a race with the job's own recording, which it usually
;; lost, since a job clones and describes its project before it gets to its task.
;; The row was then still marked in progress when the daemon came back, so the
;; worker found the version update unfinished, ran it again, and restarted
;; byggsteg again: a deployment that restarted itself for as long as it was up.
(define *restart-request*
  (make-atomic-box #f))

(define (request-service-restart! command)
  "Ask that COMMAND -- a restart of byggsteg's own service -- be run once this
job has been recorded, and answer whether one was not already asked for."
  (atomic-box-set! *restart-request* command) #t)

(define (run-requested-restart!)
  "Run the restart a job asked for, if one did, and answer the command it ran.

The call is made after the job's row says how the job went, so a deployment
stopped here comes back to a queue that does not still hold this job."
  (let ((command (atomic-box-ref *restart-request*)))
    (if command
        (begin
          (atomic-box-set! *restart-request* #f)
          (log-warning! "restarting byggsteg: ~a" command)
          ($ command) command) #f)))

(define (container-task-runtime task)
  "The container runtime TASK's prefix names, or #f for the deployment's.

`podman-build' and `docker-build' name the runtime to build with;
`container-build' takes the one `BYGGSTEG_CONTAINER_RUNTIME' names, as the
bare target spellings take the checkout's runner."
  (cond
    ((string-prefix? "podman-" task) 'podman)
    ((string-prefix? "docker-" task) 'docker)
    (else #f)))

(define* (run-pipeline-task #:key project
                            branch-name
                            task
                            (env #f)
                            (image #f)
                            (daemon-name #f)
                            (sudo? #f)
                            (trivial-cmds '()))
  "Run TASK for the job whose project is PROJECT, and answer a step result.

A task is one of the names `(byggsteg job tasks)' lists, or any other
name, which is run as a target in the clone.  Some names are done by
the worker itself rather than by a runner -- `byggsteg-version',
`trivial', the restart, and the container tasks -- because they are not
a command in a clone: they stop and start services, run the commands the
job wrote, or build and bring up the containers the clone declares.
Everything else is a target, and the runner is the checkout's choice or
the task's prefix.

SUDO? is the job's `sudo' field, and reaches the tasks that act on the
machine: they run as the account byggsteg runs as, and through `sudo' only
when the job asked for it."
  (cond
    ;; Byggsteg version update: the clone is updated by the clone step,
    ;; and the restart is asked for here so that it happens after the
    ;; job's row is written (see `request-service-restart!').
    ((equal? task "byggsteg-version")
     (request-service-restart! (format #f "cd ~a && ~a || true"
                                (shell-quote
                                 (string-append (job-clone-location) project
                                                "/" branch-name))
                                (sudo-command "herd restart byggsteg-daemon"
                                              #:sudo? sudo?)))
     (byggsteg-version-step #:project project
                            #:branch-name branch-name
                            #:daemon-name daemon-name
                            #:env env
                            #:sudo? sudo?))

    ;; The clone has already been pulled by the job's clone step, so
    ;; these two are the restart half of their names.
    ((member task '("restart" "pull-and-restart"))
     (restart-step #:project project
                   #:branch-name branch-name
                   #:daemon-name daemon-name
                   #:env env
                   #:sudo? sudo?))

    ;; Kept as its own task and its own command: it predates the runner
    ;; being read from the checkout, and runs `make deploy'.
    ((equal? task "pull-and-deploy")
     (pull-and-deploy-step #:project project
                           #:branch-name branch-name
                           #:env env
                           #:sudo? sudo?))

    ;; The deploy family: `deploy' asks the checkout which runner to use,
    ;; and the two prefixed spellings answer for it.
    ((member task '("deploy" "maak-deploy" "make-deploy"))
     (deploy-step #:project project
                  #:branch-name branch-name
                  #:task task
                  #:env env
                  #:sudo? sudo?))

    ;; Anything a job writes, as it is.
    ((equal? task "trivial")
     (trivial-step #:project project
                   #:branch-name branch-name
                   #:cmds trivial-cmds
                   #:env env
                   #:image image))

    ;; The containers a clone declares: the image it builds, the stack its
    ;; compose file brings up, or that stack built again and brought up,
    ;; which is a deploy.  Like the deploy and restart tasks these act on
    ;; the machine, so a job that names an `image' for its tests still
    ;; builds and deploys on the host.
    ((member task '("container-build" "podman-build" "docker-build"))
     (container-build-step #:project project
                           #:branch-name branch-name
                           #:env env
                           #:runtime (container-task-runtime task)))

    ((member task '("container-compose" "podman-compose" "docker-compose"))
     (container-compose-step #:project project
                             #:branch-name branch-name
                             #:env env
                             #:runtime (container-task-runtime task)))

    ((member task '("container-deploy" "podman-deploy" "docker-deploy"))
     (container-compose-step #:project project
                             #:branch-name branch-name
                             #:env env
                             #:runtime (container-task-runtime task)
                             #:build? #t))

    ;; Publishing: the image the clone's build tagged, sent to the registry
    ;; the deployment named, and the same reference fetched back on a machine
    ;; that runs it rather than builds it.
    ((member task '("container-push" "podman-push" "docker-push"))
     (container-push-step #:project project
                          #:branch-name branch-name
                          #:env env
                          #:runtime (container-task-runtime task)))

    ((member task '("container-pull" "podman-pull" "docker-pull"))
     (container-pull-step #:project project
                          #:branch-name branch-name
                          #:env env
                          #:runtime (container-task-runtime task)))

    ;; Everything else is a target in the clone -- a known one, or one
    ;; the project invented.  A name nobody has heard of is not a
    ;; fallback to `make build' any more: it is the target it names, and
    ;; a runner that has no such target says so in the job's log.
    (else (target-step #:project project
                       #:branch-name branch-name
                       #:task task
                       #:env env
                       #:image image))))

;;; ====== The tasks a job may ask for ======
;;;
;;; The vocabulary -- the names, the readings a client is handed, and the
;;; three families they are read in -- is `(byggsteg job tasks)', and the
;;; dispatch above reads the same names.  The list is re-exported here
;;; because this is the module a client of the pipeline already reads,
;;; and the JSON API (`GET /api/v2/tasks') answers with it.
;;;
;;; The readings are written in the language of this source, and the page
;;; writes its own in the reader's -- four of them, with GNU gettext -- so
;;; translating a reading is a page's own business.

(define (job-spec? value)
  "Is VALUE one job: the alist of fields a job describes itself with?

The fields are named by symbols, and that is what tells one job from a list of
them: a list of jobs is a list of lists of pairs as much as a job is a list of
pairs, so a predicate that only looked for pairs would read a pipeline as the
single job whose fields are the jobs it is made of."
  (and (pair? value)
       (list? value)
       (every (lambda (field)
                (and (pair? field)
                     (symbol? (car field)))) value)))

(define (job-specs-of-value value)
  "The jobs VALUE -- the value of a job's thunk -- asks byggsteg to run.

A job used to be one alist of fields.  A pipeline is a list of those, run in the
order they are written and stopping at the first one that fails, so both
readings are one list of specs here and everything below works from that."
  (cond
    ((job-spec? value)
     (list value))
    ((and (pair? value)
          (list? value)
          (every job-spec? value))
     value)
    (else (error
           "byggsteg: job data did not evaluate to a job or a list of jobs"
           value))))

(define (job-specs job)
  "The jobs the row JOB asks for, read from its `job_data' column.

The column holds a thunk a request sent; a value that is not one -- an empty or
malformed `job_data', say -- is a broken job, and saying so beats letting Guile
report \"Wrong type to apply\" from somewhere further in."
  (let ((thunk (eval-string (assoc-ref-or-empty-str job
                                                    'job-data))))
    (unless (procedure? thunk)
      (error "byggsteg: job data did not evaluate to a procedure"
             (assq-ref job
                       'id)))
    (job-specs-of-value (thunk))))

(define (job-title-prefix value)
  "What a job submitted with VALUE is titled after.

The title of a job is its project and the first characters of its log id, so
this is the project it names -- or `pipeline' for a chain of jobs none of which
names one first -- or `trivial' for a job that runs bare commands rather than a
clone."
  (let ((first (car (job-specs-of-value value))))
    (cond
      ((assq-ref first
                 'trivial-cmds)
       "trivial")
      ((assq-ref first
                 'project)
       (assq-ref first
                 'project))
      (else "pipeline"))))

;;; ====== A job's matrix ======
;;;
;;; `(matrix . ((lang . ("guile" "python")) (os . ("linux" "musl"))))'
;;; is how a job asks for the same steps once per combination.  The field is
;;; read before any step is built: each combination becomes a spec of its own,
;;; with its values as `MATRIX_<DIMENSION>' variables and a label the log can
;;; announce.  Nothing below the expansion knows there was a matrix, so a
;;; combination is a job like any other -- and a retry of the run runs the
;;; matrix again rather than a remembered one, which is what a retry is for.
;;;
;;; The combinations are run one after another, in the order the values are
;;; written, because that is what a job's stages already are: a pipeline that
;;; stopped at the first failure must stop a matrix there too.

(define (matrix-dimension? field)
  "Whether FIELD is a matrix dimension: a name and the values it may take."
  (and (pair? field)
       (symbol? (car field))
       (list? (cdr field))))

(define (matrix-combinations dimensions)
  "Every combination of DIMENSIONS, in the order its values are written."
  (if (null? dimensions)
      '(())
      (let* ((dimension (car dimensions))
             (name (car dimension))
             (values (cdr dimension))
             (rest (matrix-combinations (cdr dimensions))))
        (if (null? values)
            (error "byggsteg: matrix dimension has no values" name)
            (append-map (lambda (value)
                          (map (lambda (combination)
                                 (cons (cons name value) combination))
                               rest))
                        values)))))

(define (matrix-variable pair)
  "The environment variable PAIR is read as: its name in upper case, with a
`MATRIX_' prefix so that a job's own variables are never overruled by it."
  (string-append "MATRIX_"
                 (string-upcase (symbol->string (car pair)))))

(define (matrix-label combination)
  "COMBINATION written the way the log announces it."
  (string-join (map (lambda (pair)
                      (format #f "~a=~a" (car pair) (cdr pair)))
                    combination)
               ", "))

(define (replace-job-field spec name value)
  "SPEC with FIELD NAME set to VALUE, and the old one gone."
  (cons (cons name value)
        (filter (lambda (field)
                  (not (eq? (car field) name))) spec)))

(define (expand-job-matrix spec)
  "SPEC as the specs its `matrix' field asks for.

A spec with no matrix -- or one with no dimensions -- answers with itself, so
this is safe to call on every job.  The `matrix' field is replaced rather than
kept, so reading an expanded spec again expands nothing."
  (let ((matrix (assq-ref spec 'matrix)))
    (if (or (not (list? matrix)) (null? matrix))
        (list spec)
        (let* ((dimensions (filter matrix-dimension? matrix))
               (env (let ((given (assq-ref spec 'env)))
                      (if (list? given) given '()))))
          (map (lambda (combination)
                 (let* ((with-env (append env
                                          (map (lambda (pair)
                                                 (cons (matrix-variable pair)
                                                       (format #f "~a"
                                                               (cdr pair))))
                                               combination)))
                        (spec (replace-job-field spec 'env with-env))
                        (spec (replace-job-field spec 'matrix-label
                                                 (matrix-label combination))))
                   (filter (lambda (field)
                             (not (eq? (car field) 'matrix))) spec)))
               (matrix-combinations dimensions))))))

(define (announce-matrix-step label)
  "Put LABEL in the running job's log, and answer a step with no output.

The announcement is a step of its own so that a reader of the log sees which
combination the commands under it belong to, and so that a graph of the run has
a node between the combinations rather than two identical chains."
  (let ((cmd (format #f "matrix ~a" label)))
    (if (current-log-stream)
        (log-stream-start-command! (current-log-stream) cmd))
    (make-step-result #t "" cmd)))

(define* (job-spec-steps spec job artifact-repo)
  "The steps of one job SPEC of the job row JOB.

A spec that names no `trivial-cmds' is cloned and described first; one that does
is taken to mean its commands run as they are, in whatever directory byggsteg
was started in."
  (let* ((project (assq-ref spec
                            'project))
         (branch-name (assq-ref spec
                                'branch-name))
         (clone-url (assq-ref spec
                              'clone-url))
         (daemon-name (assq-ref spec
                                'daemon-name))
         (task-or-tasks (assq-ref spec
                                  'task))
         (env (assq-ref spec
                        'env))
         ;; The job's own answer to whether the tasks that act on this
         ;; machine ask it for root: they run as the account byggsteg runs
         ;; as unless the job says `sudo'.
         (sudo? (assq-ref spec
                          'sudo))
         ;; A job may name the image its build and test steps run in.
         ;; The deploy and restart tasks are not run there -- they act on
         ;; this machine, through `herd' and `maak deploy' -- so a
         ;; pipeline can build in a container and deploy on the host in
         ;; the same run.
         (image (assq-ref spec
                          'image))
         (tasks (cond
                  ((list? task-or-tasks)
                   task-or-tasks)
                  ((string? task-or-tasks)
                   (list task-or-tasks))
                  (else task-or-tasks)))
         (trivial-cmds (assq-ref spec
                                 'trivial-cmds))
         (cloning? (nil? trivial-cmds))
         (matrix-steps
          (let ((label (assq-ref spec 'matrix-label)))
            (if label
                (list (lambda ()
                        (announce-matrix-step label)))
                '())))
         (clone-steps (if cloning?
                          (list (lambda ()
                                  (clone-repo-step #:project project
                                                   #:branch-name branch-name
                                                   #:clone-url clone-url)))
                          '()))
         (sys-steps (if cloning?
                        (list (lambda ()
                                (sys-details-step #:project project
                                                  #:branch-name branch-name)))
                        '()))
         (git-details-steps (if cloning?
                                (list (lambda ()
                                        (git-details-step #:project project
                                                          #:branch-name
                                                          branch-name)))
                                '()))
         ;; One task is one step, rather than one step that runs the whole list.
         ;;
         ;; A single step wrapping the `map' below would run every task in the
         ;; list before `run-steps' ever saw a result, so its circuit breaker --
         ;; which stops at the first step that fails by not applying the steps
         ;; behind it -- could never stop at a failed task: the tasks behind it
         ;; had already run.  A byggsteg deployment of this project is exactly
         ;; such a job, `maak-test' followed by `byggsteg-version' and
         ;; `maak-deploy', and it used to deploy after its own tests had failed.
         (pipe-steps (map (lambda (task)
                            (lambda ()
                              (run-pipeline-task #:project project
                                                 #:branch-name branch-name
                                                 #:task task
                                                 #:daemon-name daemon-name
                                                 #:env env
                                                 #:image image
                                                 #:sudo? sudo?
                                                 #:trivial-cmds
                                                 trivial-cmds)))
                          tasks)))
    (append matrix-steps clone-steps sys-steps git-details-steps pipe-steps)))

;;;
;;; A job's artifacts
;;;

(define* (collect-job-artifacts job specs artifact-repo)
  "Tar up what JOB's SPECS ask for, and answer with what to add to its log.

Every spec that names an `artifacts' field is collected from its own clone, and
every bundle a spec asks for is packed into a tarball of its own and recorded
against the job.  A pipeline whose first stage builds one thing and whose second
builds another therefore keeps both, and a stage that names several bundles --
`(artifacts . ((\"binaries\" . (\"dist\")) (\"docs\" . (\"docs/manual\"))))' --
keeps one tarball for each.

The tarballs are numbered in the order they are packed, so the first one a job
asks for is the one that keeps the unnumbered name; a spec that names bundles
the job has no clone to collect from is reported once rather than once per
bundle."
  (let loop
    ((specs specs)
     (number 1)
     (text ""))
    (if (null? specs) text
        (let* ((spec (car specs))
               (bundles (artifact-bundles (assq-ref spec
                                                    'artifacts)))
               (project (assq-ref spec
                                  'project))
               (branch-name (assq-ref spec
                                      'branch-name)))
          (cond
            ((null? bundles)
             (loop (cdr specs) number text))
            ((or (not project)
                 (not branch-name))
             (loop (cdr specs)
                   (+ number
                      (length bundles))
                   (string-append text
                    "
⚠ no artifact was collected: the job has no clone to collect from
")))
            (else (let bundle-loop
                    ((bundles bundles)
                     (number number)
                     (text text))
                    (if (null? bundles)
                        (loop (cdr specs) number text)
                        (bundle-loop (cdr bundles)
                                     (+ number 1)
                                     (string-append text
                                                    (step-result-stdout (collect-artifacts-step
                                                                         #:id (assq-ref
                                                                               job
                                                                               'id)
                                                                         #:number
                                                                         number
                                                                         #:name
                                                                         (car (car
                                                                               bundles))
                                                                         #:title
                                                                         (assq-ref
                                                                          job
                                                                          'title)
                                                                         #:artifact-repo
                                                                         artifact-repo
                                                                         #:project
                                                                         project
                                                                         #:branch-name
                                                                         branch-name
                                                                         #:artifacts
                                                                         (cdr (car
                                                                               bundles))
                                                                         #:env
                                                                         (assq-ref
                                                                          spec
                                                                          'env)))))))))))))

;;;
;;; One job, from its data to its row
;;;

;; Mark JOB as finished and failed, so that a job whose pipeline raised an
;; exception does not stay `in-progress' and get retried by every later sweep.
(define* (fail-job #:key job-repo job)
  (update-job-by-id job-repo
                    (assq-ref job
                              'id)
                    `((job-success . 0) (job-in-progress . 0)
                      (job-failed . 1)
                      (updated-at unquote
                                  (current-time)))))

(define* (job-pipeline #:key job-repo
                       log-repo
                       (artifact-repo #f)
                       job
                       log)
  "Run the job row JOB, streaming its output into LOG's row as it is produced.

Everything the pipeline writes about the run while it runs -- the database
layer's own debug lines included -- is written as a line about this run: the job
id and the log id are bound for the whole of it, so a reader who greps one id in
the deployment's log has the run and what was said about it."
  (with-job-context job log
    (let* ((specs (append-map expand-job-matrix (job-specs job)))
         (log-id (if log
                     (assq-ref log
                               'id) #f))
         ;; What the running job reports through.  A job with no log row runs
         ;; without one: there is nowhere to stream to, and the pipeline still
         ;; has to run it rather than crash the worker over the missing row.
         (stream (if log-id
                     (stream-to-log-row log-repo log-id) #f))
         (artifact-repo (or artifact-repo
                            (make-sqlite-artifact-repository)))
         (outcome (parameterize ((current-log-stream stream))
                    (let* ((result (run-steps (append-map (lambda (spec)
                                                            (job-spec-steps
                                                             spec job
                                                             artifact-repo))
                                                          specs)
                                              #:outs (list (format #f
                                                                   "\n~a...\n"
                                                                   (gettext
                                                                    "starting new job")))))
                           ;; Artifacts are collected once the job's own steps
                           ;; are over -- whether or not they passed, since a job
                           ;; that broke halfway is when its partial output is
                           ;; worth keeping -- and their report joins the log.
                           (artifacts (collect-job-artifacts job specs
                                                             artifact-repo)))
                      (cons (step-result-succeeded? result)
                            (string-append (step-result-stdout result)
                                           artifacts)))))
         (succeeded? (car outcome))
         (log-text (cdr outcome)))
    ;; The run's own log row has what the steps printed; this line is for the
    ;; deployment's log, where a reader asks what the worker did -- so it names
    ;; the run, its log and how it went, at the level that deserves.
    (if succeeded?
        (log-success! "the job finished: ~a"
                      (assq-ref job
                                'title))
        (log-error! "the job failed: ~a"
                    (assq-ref job
                              'title)))
    ;; Only refresh the log when the job actually has one, and let the stream
    ;; hand over whatever it was still holding before the last write goes in.
    (if log-id
        (begin
          (if stream
              (log-stream-flush! stream) #t)
          (update-log-by-id log-repo log-id
                            `((log_data unquote
                                        log-text)
                              (updated_at unquote
                                          (current-time))))))
    (update-job-by-id job-repo
                      (assq-ref job
                                'id)
                      `((job-success unquote
                                     (if succeeded? 1 0))
                        (job-in-progress . 0)
                        (job-failed unquote
                                    (if succeeded? 0 1))
                        (updated-at unquote
                                    (current-time))))
    ;; A job that version updates byggsteg -- and so stops the daemon running it
    ;; -- is only restarted once its row says how it went.  Written after the
    ;; update above: a job that this stops has still been recorded.
    (run-requested-restart!))))

;;;
;;; The queue worker's sweep
;;;

(define (note-worker-stopped! stopped workers finished)
  "Count a stopped worker, and wake the sweep once the last one stops."
  (let ((stopped-count (+ 1
                          (atomic-box-ref stopped))))
    (atomic-box-set! stopped stopped-count)
    (if (>= stopped-count workers)
        (signal-condition! finished) #t)))

(define* (run-jobs-concurrently jobs concurrency run-one)
  "Run RUN-ONE over JOBS with at most CONCURRENCY of them at a time.

A worker that finishes a job takes the next one, rather than a share of the
list, and the call returns once every job has been run to the end; each run-one
is expected to see to its own failures, and a job that raises is reported
without taking its worker down.

The queue is a plain list that the workers take their next job from.  Reading
its head and moving it on is not an operation, and this scheduler only switches
fibers at operations -- a read of a command's output, a sleep -- so no two
workers can take the same job.  That is the whole of the claim: there is one
worker process, and it makes one visit to the queue at a time."
  (if (null? jobs) #t
      (let* ((workers (min concurrency
                           (length jobs)))
             (finished (make-condition))
             (stopped (make-atomic-box 0))
             (queue jobs))
        (define (next-job)
          (let ((job (car queue)))
            (set! queue
                  (cdr queue)) job))
        (define (work-through-queue)
          "Run jobs until the queue this sweep was given is empty."
          (if (null? queue) #t
              (begin
                (run-one (next-job))
                (work-through-queue))))
        (for-each (lambda (n)
                    (spawn-fiber (lambda ()
                                   ;; A worker has to be counted as stopped even if it
                                   ;; raises, or the sweep below would wait for it for
                                   ;; ever; the jobs behind it wait for the next visit
                                   ;; to the queue.
                                   (catch #t work-through-queue
                                          (lambda (key . args)
                                            (log-error! "a worker stopped: ~a ~s"
                                                        key args)))
                                   (note-worker-stopped! stopped workers
                                                         finished))))
                  (iota workers))
        (wait finished))))

(define* (run-one-job #:key job-repo
                      log-repo
                      artifact-repo
                      job
                      log)
  "Run JOB, and see to it that its row says how it went whatever happens."
  (catch #t
         (lambda ()
           (job-pipeline #:job-repo job-repo
                         #:log-repo log-repo
                         #:artifact-repo artifact-repo
                         #:job job
                         #:log log))
         (lambda (key . args)
           ;; The run raised, so this line is the one that says so: it carries
           ;; the job and its log, which is what a reader has to hand.
           (with-job-context job log
                             (log-error! "could not run job ~a: ~a ~s"
                                         (assq-ref job
                                                   'id)
                                         key args))
           (fail-job #:job-repo job-repo
                     #:job job))))

(define* (run-fallible-pipeline #:key job-repo
                                log-repo
                                (artifact-repo #f)
                                (concurrency (job-concurrency))
                                (limit (job-sweep-limit)))
  "One visit to the queue: run what is in progress, CONCURRENCY jobs at a time.

Jobs are claimed by their `job_in_progress' flag, which a running job keeps
raised, so two sweeps at once would both claim the same job.  There is one
worker, and it makes its visits one at a time; that is what stands in for a
claim a database could hand out."
  (let* ((sleep-seconds (worker-pause-seconds))
         (jobs-in-progress (get-jobs-in-progress job-repo
                                                 #:limit limit))
         (job-ids-in-progress (map (lambda (j)
                                     (assq-ref j
                                               'id)) jobs-in-progress))
         (logs-of-in-progress (cond
                                ((nil? jobs-in-progress)
                                 '())
                                (else (get-logs-by-job-ids log-repo
                                       job-ids-in-progress))))
         ;; Map each in-progress job id to its log row, if one exists.
         ;; A plain `cons' is used rather than a backquoted `unquote', which
         ;; produced a malformed entry and made the lookup below return #f.
         (job-log-map (map (lambda (l)
                             (cons (assq-ref l
                                             'job-id) l)) logs-of-in-progress))
         (artifact-repo (or artifact-repo
                            (make-sqlite-artifact-repository))))
    (if (nil? jobs-in-progress)
        (sleep sleep-seconds)
        (begin
          ;; The scheduler is made here and drained at the end of the visit, so
          ;; the worker thread that runs sweeps stays an ordinary thread and
          ;; nothing of a finished sweep is left behind.
          (run-fibers (lambda ()
                        (run-jobs-concurrently jobs-in-progress concurrency
                                               (lambda (j)
                                                 (run-one-job #:job-repo
                                                              job-repo
                                                              #:log-repo
                                                              log-repo
                                                              #:artifact-repo
                                                              artifact-repo
                                                              #:job j
                                                              #:log (assoc-ref
                                                                     job-log-map
                                                                     (assq-ref
                                                                      j
                                                                      'id))))))
                      #:drain? #t)
          (sleep sleep-seconds)))))

(define* (run-infallible-pipeline #:key job-repo log-repo)
  (catch #t
         (lambda ()
           (run-fallible-pipeline #:job-repo job-repo
                                  #:log-repo log-repo))
         (lambda (key . args)
           (log-error! "the queue worker's sweep raised: ~a ~a"
                       key args)
           (sleep 1))))
