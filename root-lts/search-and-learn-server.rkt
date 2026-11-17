#lang racket/base
#| Copyright 2026 DeepMind Technologies Limited.

Licensed under the Apache License, Version 2.0 (the "License");
you may not use this file except in compliance with the License.
You may obtain a copy of the License at

https://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.|#

(require racket/date
         racket/dict
         racket/file
         racket/flonum
         racket/list
         racket/math
         racket/path
         racket/string
         jobsched
         "from-lts-cm/misc.rkt"
         "from-lts-cm/date.rkt"
         timev
         text-block
         global
         "assoc-logger.rkt"
         "cdb.rkt"
         "domain.rkt"
         "optimization.rkt"
         "optimizers/adam.rkt"
         "misc.rkt"
         (only-in "root-lts.rkt" result-solved?)
         "server-utils.rkt"
         "xp-base.rkt"
         define2)

(provide (all-defined-out))

;=============;
;=== Flags ===;
;=============;

;; MUST be before all global definitions.
(define prev-globals (get-globals))

(define-global:string *comments* "" "Ignored — use this field to store comments")
(define-global *cdb* #f "Path to input CDB (read only)" false-or-existing-file? values)
(define-global *test-from* #f
  "Initialize test-only mode and all defaults from a .rktd log file (can still be overridden by CLI flags)"
  false-or-existing-file?
  values
  '("--log"))
(define-global:boolean *save-cdb?* #true "Save the learnt CDBs? (different from input CDBs). Requires an output directory to be set (see --output-dir or ROOT_LTS_OUTPUT_DIR).")
(define-global:boolean *lts?* #false "Run Levin Tree Search (LTS) with d/π cost function and unnormalized trajectory log-loss" '("--lts-rerooter"))
(define-global:boolean *wt-robust?* #true "Use robust rerooting wt = vt / v≤t")
(define-global:boolean *pruning?* #true "Use state-equivalence pruning")
(define-global:boolean *soft-pruning?* #false
  "Use soft pruning vt' = vt / qt(s_hat) on duplicate domain-get-visited-key visits (implies --no-pruning)")
(define-global:boolean *test-only?* #false "Test only?")
(define-global *save-results* #false '("File path where to save (by appending) the test results. Requires --test-only."
                                       "On unix, saving to /dev/tty prints to screen.")
  (λ (f) (cond [(not f) #true]
               [(existing-file? f)
                (printf "Warning: File ~a already exists. Results will be appended. Are you sure? [y/n]: " f)
                (define res (read-line))
                (string=? res "y")]
               [else (path-string? f)]))
  values)
(define-global:natural1 *bootstrap-iterations* 3 "Number of bootstrap iterations")
(define-global:natural1 *test-after-bootstrap-iteration* 1 "Bootstrap iteration number after which to start testing")
(define-global:natural1 *n-workers* (max 1 (quotient (processor-count) 2)) "Number of parallel worker processes")
(define-global:natural1 *batch-size* 1000 "Number of problems to search before an optimization pass")
(define-global:natural1 *max-visits* 20000 "Maximum number of node visits during training searches" '("--budget"))
(define-global:natural1 *max-visits-test* 300000 "Maximum number of node visits during test searches" '("--budget-test"))
(define-global:real *visits-slack-factor* 2. "Search for this factor longer for shorter solutions during training" '("--slack"))
(define-global:real *visits-slack-factor-test* 1. "Search for this factor longer for shorter solutions during testing" '("--slack-test"))
(define-global *log-file* #false
  "File where to log information"
  (λ (str) (or (not str) (and (path-string? str) (not (file-exists? str)))))
  values)
(define default-root-lts-policy-η0 2.)
(define default-lts-policy-η0 8.)
(define policy-η0-cli-flags '("--policy-η0" "--policy-eta0" "--πη"))

(define-global:real *rerooter-η0* 1.
  '("Rerooter base learning rate."
    "Will be scaled by 1/n-mutex-sets."
    "Note: to learn only the policy, setting rerooter-η0=0 is incorrect. Use --lts instead.")
  '("--rerooter-eta0" "--wη"))
(define-global:real *policy-η0* default-root-lts-policy-η0
  '("Policy base learning rate (defaults to 8.0 when --lts is enabled)."
    "Will be scaled by 1/n-mutex-sets."
    "Note: To learn the rerooter only, set --policy-η0 0.")
  '("--policy-eta0" "--πη"))
(define-global:real *policy-decay*  0.01 "Policy weight decay. Will be scaled by η0/n-mutex-sets."
  '("--πdecay"))
(define-global:real *rerooter-decay* 0.  "Rerooter weight decay. Will be scaled by η0/n-mutex-sets."
  '("--wdecay"))
(define-global:real *adam-β1* 0.7 "Adam momentum parameter" '("--adam-beta1"))
(define-global:real *adam-β2* 0.9 "Adam second moment parameter" '("--adam-beta2"))
(define-global:real *expansions-power* 0. "Power of problem weights. Problems are weighted by expansions^power / avg." '("--γ" "--gamma"))
(define-global:real *βw-depth-init* 0.5
  "Initial rerooter depth parameter β^w_depth in log-ut = sum-βt - lnBtrain - β^w_depth ln(d)."
  '("--beta-w-depth-init" "--βw-depth" "--wγ"))
(define-global:real *βw-depth-η0* 0.01
  "Scalar Adam learning rate for β^w_depth (set it to 0 to keep β^w_depth fixed at --βw-depth-init)."
  '("--beta-w-depth-eta0" "--βw-depth-η" "--wγ-η"))
(define-global *collect-contexts*
  'collect-contexts
  "Identifier of the collect-contexts function as exported by the domain module"
  symbol?
  string->symbol
  '("--ctx"))

(define-global:real *policy-ε-mix* 0.001 "every action has minimum probability ε-mix/n-actions")
(define-global:real *ε-low* 0.0001 "every β parameter is bounded in [ln(ε-low), -ln(ε-low)]")

(define-global:natural0 *shuffle-seed* #false
  "Random seed to shuffle the training set. Leave to #f for no shuffling.")

(define-global:string *log-file-prefix* #false "Prefix of the names of the log files")

(define-global *output-dir* #false
  '("Base directory for saving logs, CDBs, and generated problem sets."
    "Takes precedence over ROOT_LTS_OUTPUT_DIR environment variable."
    "Defaults to xp_results/ in the repository root.")
  values
  values)

(define-global:boolean *long-results?* #false
  "Display verbose multi-line tables for every training mini-batch (default: compact 1-line summary per optim-iter)?")

;; MUST be after all global definitions
(define root-lts-globals-init (list* *timev?* (remove* prev-globals (get-globals))))
(define root-lts-globals root-lts-globals-init)
(*timev?* #false)

;; Tracks whether --βw-depth-init / --βw-depth / --wγ, --rerooter-η0 / --wη, or --policy-η0 / --πη
;; was explicitly passed on the CLI.
(define cli-βw-depth-set? #false)
(define cli-rerooter-η0-set? #false)
(define cli-policy-η0-set? #false)

(define (apply-lts-default-policy-η0!)
  (when (and (*lts?*) (not cli-policy-η0-set?))
    (*policy-η0* default-lts-policy-η0)))

;=============;
;=== Utils ===;
;=============;

;; Looks up a required test hyperparameter `id` in a log's info dict, raising an error if missing.
(define (hp-ref hps id)
  (if (dict-has-key? hps id)
      (dict-ref hps id)
      (error 'hp-ref "Required hyperparameter '~a not found in log file info" id)))

;; Validates an optional file path from a log's info dictionary without rewriting it.
(define (resolve-log-path path-str)
  (cond
    [(not path-str) #f]
    [(path? path-str) path-str]
    [(path-string? path-str) (string->path path-str)]
    [else
     (raise-argument-error 'resolve-log-path "(or/c #f path-string?)" path-str)]))

;; Extracts and normalizes all test hyperparameters from a log's info dict.
(define (extract-test-hps hps)
  (define raw-domain-file (hp-ref hps 'domain-file))
  (define domain-file (resolve-domain-file raw-domain-file))
  (define collect-contexts-id (hp-ref hps 'collect-contexts-id))
  (define max-visits (hp-ref hps 'max-visits))
  (define max-visits-test (hp-ref hps 'max-visits-test))
  (define visits-slack-factor-test (hp-ref hps 'visits-slack-factor-test))
  (define policy-ε-mix (hp-ref hps 'policy-ε-mix))
  ;; Backward compatibility with logs recorded under legacy 'wt-gamma key:
  (define βw-depth
    (cond [(dict-has-key? hps 'βw-depth) (dict-ref hps 'βw-depth)]
          [(dict-has-key? hps 'wt-gamma) (dict-ref hps 'wt-gamma)]
          [else (error 'hp-ref "Required hyperparameter 'βw-depth not found in log file info")]))
  (define wt-robust? (hp-ref hps 'wt-robust?))
  (unless (boolean? wt-robust?)
    (error 'extract-test-hps "Expected boolean for 'wt-robust?, got: ~v" wt-robust?))
  ;; Backward compatibility with logs recorded under legacy 'lts-rerooter? key:
  (define lts?
    (cond [(dict-has-key? hps 'lts?) (dict-ref hps 'lts?)]
          [(dict-has-key? hps 'lts-rerooter?) (dict-ref hps 'lts-rerooter?)]
          [else (error 'hp-ref "Required hyperparameter 'lts? not found in log file info")]))
  (define pruning? (hp-ref hps 'pruning?))
  ;; Backward compatibility with logs created before soft-pruning? was added:
  (define soft-pruning? (if (dict-has-key? hps 'soft-pruning?) (dict-ref hps 'soft-pruning?) #false))
  (unless (boolean? soft-pruning?)
    (error 'extract-test-hps "Expected boolean for 'soft-pruning?, got: ~v" soft-pruning?))
  (define test-only? (hp-ref hps 'test-only?))
  (define cdb-in (resolve-log-path (hp-ref hps 'cdb-in)))
  (define cdb-out (resolve-log-path (hp-ref hps 'cdb-out)))
  (define test-file (resolve-log-path (hp-ref hps 'test-file)))
  (define problems-file (resolve-log-path (hp-ref hps 'problems-file)))
  (list (cons 'domain-file domain-file)
        (cons 'collect-contexts-id collect-contexts-id)
        (cons 'max-visits max-visits)
        (cons 'max-visits-test max-visits-test)
        (cons 'visits-slack-factor-test visits-slack-factor-test)
        (cons 'policy-ε-mix policy-ε-mix)
        (cons 'βw-depth βw-depth)
        (cons 'wt-robust? wt-robust?)
        (cons 'lts? lts?)
        (cons 'pruning? pruning?)
        (cons 'soft-pruning? soft-pruning?)
        (cons 'test-only? test-only?)
        (cons 'cdb-in cdb-in)
        (cons 'cdb-out cdb-out)
        (cons 'test-file test-file)
        (cons 'problems-file problems-file)))

;; Populates global parameters from a log info dict or extracted test-hps (prior to CLI flag parsing).
(define (apply-test-hps-to-globals! raw-hps #:? [set-test-only? #true])
  (define test-hps (extract-test-hps raw-hps))
  (when set-test-only?
    (*test-only?* #true))
  (*collect-contexts* (dict-ref test-hps 'collect-contexts-id))
  (*max-visits* (dict-ref test-hps 'max-visits))
  (*max-visits-test* (dict-ref test-hps 'max-visits-test))
  (*visits-slack-factor-test* (dict-ref test-hps 'visits-slack-factor-test))
  (*policy-ε-mix* (dict-ref test-hps 'policy-ε-mix))
  (*βw-depth-init* (dict-ref test-hps 'βw-depth))
  (*wt-robust?* (dict-ref test-hps 'wt-robust?))
  (*lts?* (dict-ref test-hps 'lts?))
  (*pruning?* (dict-ref test-hps 'pruning?))
  (*soft-pruning?* (dict-ref test-hps 'soft-pruning?))
  (define cdb-file
    (if (dict-ref test-hps 'test-only?)
        (dict-ref test-hps 'cdb-in)
        (dict-ref test-hps 'cdb-out)))
  (when (existing-file? cdb-file)
    (*cdb* (if (path? cdb-file) (path->string cdb-file) cdb-file))))

(define (cli-flag-value flag-names [argv (current-command-line-arguments)])
  (define len (vector-length argv))
  (let loop ([i 0])
    (cond
      [(>= i len) #f]
      [(member (vector-ref argv i) flag-names)
       (unless (< (+ i 1) len)
         (error 'cli-flag-value "Missing value after CLI flag ~a" (vector-ref argv i)))
       (vector-ref argv (+ i 1))]
      [else (loop (+ i 1))])))

(define (cli-has-flag? flag-names [argv (current-command-line-arguments)])
  (for/or ([arg (in-vector argv)])
    (and (member arg flag-names) #t)))

;========================;
;=== Search and Learn ===;
;========================;

(define (search-and-learn-server
         #:! domain-file
         #:! problems-file
         #:! test-file
         ;; Options
         #:? [files-prefix (or (*log-file-prefix*) (date-iso-file))]
         #:? [log-file (or (*log-file*) (and log-dir (build-path log-dir (string-append files-prefix ".rktd"))))]
         #:? [collect-contexts-id (*collect-contexts*)]
         #:? [cdb-in (*cdb*)]
         #:? [cdb-out (and (*save-cdb?*)
                           cdb-dir
                           (build-path cdb-dir (format "~a.cdb" files-prefix)))]
         #:? [test-only? (*test-only?*)]
         #:? [policy-ε-mix (*policy-ε-mix*)]
         #:? [wt-robust? (*wt-robust?*)]
         #:? [soft-pruning? (*soft-pruning?*)]
         #:? [pruning? (and (not soft-pruning?) (*pruning?*))]
         #:? [lts? (*lts?*)]
         #:? [rerooter-η0 (*rerooter-η0*)]
         #:? [policy-η0   (*policy-η0*)]
         #:? [adam-β1 (*adam-β1*)]
         #:? [adam-β2 (*adam-β2*)]
         #:? [expansions-power (*expansions-power*)]
         #:? [policy-decay (*policy-decay*)]
         #:? [rerooter-decay (*rerooter-decay*)]
         #:? [ε-low (*ε-low*)]
         #:? [n-workers (*n-workers*)]
         #:? [max-visits (*max-visits*)]
         #:? [βw-depth-init (*βw-depth-init*)]
         #:? [βw-depth-η0 (*βw-depth-η0*)]
         #:? [visits-slack-factor (*visits-slack-factor*)]
         #:? [visits-slack-factor-test (*visits-slack-factor-test*)]
         #:? [max-visits-test (*max-visits-test*)]
         #:? [mini-batch-size (*batch-size*)]
         #:? [bootstrap-iterations (*bootstrap-iterations*)]
         #:? [test-after-bootstrap-iter (*test-after-bootstrap-iteration*)]
         #:? [shuffle-seed (*shuffle-seed*)]
         #:? [globals root-lts-globals])
  (assert (flonum? policy-η0))
  (assert (flonum? rerooter-η0))
  (assert (>= visits-slack-factor 1.))
  (assert (>= visits-slack-factor-test 1.))
  (unless (boolean? soft-pruning?)
    (error 'search-and-learn-server "Expected boolean for soft-pruning?, got: ~v" soft-pruning?))
  (when (and pruning? soft-pruning?)
    (error 'search-and-learn-server
           "Cannot enable both state-equivalence pruning (pruning?=#t) and soft pruning (soft-pruning?=#t)"))
  (when (and lts? soft-pruning?)
    (error 'search-and-learn-server
           "Cannot combine --lts (no internal rerooting) with --soft-pruning"))
  (when lts?
    (when (and cli-rerooter-η0-set? (> rerooter-η0 0.))
      (eprintf "\nWARNING: --rerooter-η0 / --wη is ignored when --lts is enabled.\n\n"))
    (set! rerooter-η0 0.0))
  (define learn-βw-depth? (and (not lts?) (> βw-depth-η0 0.0)))
  (define βw-depth βw-depth-init)

  ;::::::::::::::::::::;
  ;:: Initialization ::;
  ;::::::::::::::::::::;

  (set! domain-file (resolve-domain-file domain-file))
  (define the-domain (dynamic-require-domain domain-file))
  (when (and soft-pruning? (not (domain-get-visited-key the-domain)))
    (error 'search-and-learn-server
           "soft-pruning?=#t requires domain-get-visited-key to be defined on domain ~a"
           domain-file))

  (define start-seconds (current-seconds))
  (define cdb (if cdb-in
                  (timev "load-cdb" (load-CDB cdb-in))
                  (make-empty-CDB (domain-n-actions the-domain)
                                  #:lnBtrain (log (exact->inexact max-visits))
                                  #:βw-depth (real->double-flonum βw-depth))))

  ;; When loading an existing CDB, use its stored βw-depth unless explicitly overridden on CLI
  (cond
    [(and cdb-in (not cli-βw-depth-set?) (CDB-βw-depth cdb))
     (set! βw-depth (CDB-βw-depth cdb))
     (*βw-depth-init* βw-depth)]
    [else
     (set-CDB-βw-depth! cdb (real->double-flonum βw-depth))])
  (define lnBtrain (CDB-lnBtrain cdb))

  (assert (= (CDB-rerooter-n-cols cdb) 1))
  (unless (= (CDB-policy-n-cols cdb) (domain-n-actions the-domain))
    (error 'search-and-learn-server
           (string-append
            "Domain action count mismatch: the CDB has ~a policy columns (actions), but domain ~a has ~a.\n"
            "Possible cause: the CDB was trained on a different domain or action space.")
           (CDB-policy-n-cols cdb)
           domain-file
           (domain-n-actions the-domain)))

  (when log-file
    (make-directory* (path-only log-file))
    (current-assoc-logger (assoc-logger/kw #:file log-file))
    (printf "\nFollow progress:\nracket -l- root-lts/log-analysis ~v\n\n"
            (path->string (simple-form-path log-file))))

  (unless (false-or-existing-file? test-file)
    (error 'search-and-learn-server "Test problems file does not exist: ~v" test-file))
  (when (and test-only? (not test-file))
    (error 'search-and-learn-server "test-only? is #true, but no test problems file was provided"))
  (when (and (not test-only?) (not (existing-file? problems-file)))
    (error 'search-and-learn-server "Training problems file does not exist: ~v" problems-file))

  (define test-problems
    (and test-file (apply vector (timev "Load test file" (file->value test-file)))))

  (assoc-log! 'state 'init)
  (let ()
    (define info
      (let ([problems-file (path-string->string problems-file)]
            [test-file (and test-file (path-string->string test-file))]
            [cdb-in    (and cdb-in    (path-string->string cdb-in))]
            [cdb-out   (and cdb-out   (path-string->string cdb-out))]
            [domain-file (path-string->string domain-file)]
            [time-s (current-seconds)]
            [git-commit-id (git-current-commit-id)])
        (append
         (for/list ([(k v) (in-dict (globals->assoc globals))])
           (cons k (if (path? v) (path->string v) v)))
         (ids->assoc
          pruning? soft-pruning? lts? wt-robust?
          policy-decay rerooter-decay policy-ε-mix rerooter-η0 policy-η0 ε-low mini-batch-size
          adam-β1 adam-β2
          n-workers max-visits max-visits-test expansions-power
          lnBtrain βw-depth βw-depth-init learn-βw-depth? βw-depth-η0
          visits-slack-factor visits-slack-factor-test
          bootstrap-iterations test-after-bootstrap-iter
          cdb-in cdb-out test-only?
          shuffle-seed
          domain-file collect-contexts-id problems-file test-file time-s git-commit-id))))
    (assoc-log! 'info info)
    (when (*long-results?*)
      (printf "Config: ~v\n\n" info)))
  (date-display-format 'rfc2822)
  (printf "~a\n\n" (date->string (current-date) #t))

  (assoc-log! 'cdb-n-rows (CDB-n-rows cdb))
  (assoc-log! 'cdb-policy-n-cols (CDB-policy-n-cols cdb))
  (assoc-log! 'start-seconds start-seconds)

  (define sched
    (make-search-and-learn-server #:n-workers n-workers
                                  #:domain-file domain-file
                                  #:collect-contexts-id collect-contexts-id))

  (define βw-depth-optim
    (and learn-βw-depth?
         (make-scalar-adam #:init-val (CDB-βw-depth cdb)
                           #:η0 βw-depth-η0
                           #:γ1 adam-β1
                           #:γ2 adam-β2
                           #:ε 1.e-8)))

  (define (run-tests #:! bootstrap-iter)
    (run-test-problems #:sched sched
                       #:cdb cdb
                       #:test-problems test-problems
                       #:max-visits-test max-visits-test
                       #:visits-slack-factor-test visits-slack-factor-test
                       #:policy-ε-mix policy-ε-mix
                       #:wt-robust? wt-robust?
                       #:lts? lts?
                       #:pruning? pruning?
                       #:soft-pruning? soft-pruning?
                       #:save-results (*save-results*)
                       #:long-results? (*long-results?*)
                       #:bootstrap-iter bootstrap-iter
                       #:start-seconds start-seconds))

  ;::::::::::::::::::::;
  ;:: Bootstrap Loop ::;
  ;::::::::::::::::::::;

  ;; For each bootstrap iteration:
  ;;   For each mini-batch:
  ;;     1. solve-batch-and-extend-cdb! : search problems, collect solutions & new contexts, extend CDB
  ;;     2. collect-gradients-and-optimize! : re-search solved problems, collect gradients, update β with Adam
  (define (bootstrap-loop #:! problems #:optim-pair optims #:! max-visits)
    (define optim-iter 1)
    (define n-problems (vector-length problems))
    (define n-batches (exact-ceiling (/ n-problems mini-batch-size)))

    (let loop ([bootstrap-iter 1])
      (unless (*long-results?*)
        (print-train-summary-header #:max-batch-size mini-batch-size))
      (for ([(pb-idx-start pb-idx-end) (in-segments n-problems n-batches)])
        (assoc-log! 'state 'train)
        (when (*long-results?*)
          (displayln
           (frame (format "Bootstrap iter: ~a Optim iter: ~a Batch: ~a — ~a"
                          bootstrap-iter optim-iter pb-idx-start pb-idx-end))))
        (assoc-log-assoc! (ids->assoc bootstrap-iter optim-iter pb-idx-start pb-idx-end max-visits))

        ;; Minipass 0: parallel search and CDB context extension
        (define solved-pb.results*
          (timev
           "solve-batch"
           (solve-batch-and-extend-cdb!
            #:sched sched
            #:cdb cdb
            #:optims optims
            #:problems problems
            #:pb-idx-start pb-idx-start
            #:pb-idx-end pb-idx-end
            #:max-visits max-visits
            #:visits-slack-factor visits-slack-factor
            #:policy-ε-mix policy-ε-mix
            #:learn-βw-depth? learn-βw-depth?
            #:wt-robust? wt-robust?
            #:lts? lts?
            #:pruning? pruning?
            #:soft-pruning? soft-pruning?
            #:optim-iter optim-iter
            #:long-results? (*long-results?*))))

        ;; Minipass 1: collect gradients and run Adam optimization pass
        (timev
         "collect-gradients-and-optimize"
         (collect-gradients-and-optimize!
          #:sched sched
          #:cdb cdb
          #:optims optims
          #:problems problems
          #:solved-pb.results* solved-pb.results*
          #:expansions-power expansions-power
          #:max-visits max-visits
          #:visits-slack-factor visits-slack-factor
          #:policy-ε-mix policy-ε-mix
          #:learn-βw-depth? learn-βw-depth?
          #:βw-depth-optim βw-depth-optim
          #:wt-robust? wt-robust?
          #:lts? lts?
          #:pruning? pruning?
          #:soft-pruning? soft-pruning?
          #:optim-iter optim-iter
          #:long-results? (*long-results?*)))

        (assoc-log! 'βw-depth (CDB-βw-depth cdb))
        (define seconds-since-start (- (current-seconds) start-seconds))
        (if (*long-results?*)
            (printf "\nTime since start: ~a\n" (seconds->time-string seconds-since-start))
            (print-train-summary-line #:bootstrap-iter bootstrap-iter
                                      #:optim-iter optim-iter
                                      #:solved-pb.results* solved-pb.results*
                                      #:n-pb-batch (- pb-idx-end pb-idx-start)
                                      #:max-batch-size mini-batch-size
                                      #:seconds seconds-since-start))
        (assoc-log! 'seconds seconds-since-start)
        (flush-assoc-logger!)
        (++ optim-iter))

      ;; Save CDB at the end of each bootstrap iteration
      (when cdb-out
        (make-directory* (path-only cdb-out))
        (timev "save-cdb" (save-CDB cdb cdb-out #:exists 'replace)))

      ;; Run test evaluation if scheduled
      (when (and test-problems (>= bootstrap-iter test-after-bootstrap-iter))
        (timev "collect-garbage" (collect-garbage) (collect-garbage) (collect-garbage))
        (run-tests #:bootstrap-iter bootstrap-iter))
      (flush-output)

      (unless (>= bootstrap-iter bootstrap-iterations)
        (loop (+ 1 bootstrap-iter)))))

  ;:::::::::::::::;
  ;:: Main loop ::;
  ;:::::::::::::::;

  (flush-assoc-logger!)
  (cond
    [test-only?
     (printf "Number of test problems: ~a\n" (vector-length test-problems))
     (define results (run-tests #:bootstrap-iter 0))
     (when (*save-results*)
       (printf "Saving results to: ~a\n" (*save-results*))
       (with-output-to-file (*save-results*) #:exists 'append
         (λ () (for-each writeln results))))]
    [else
     (define problems
       (timev "load training file"
              (apply vector (if shuffle-seed
                                (call-with-random-seed shuffle-seed
                                                       (λ _ (shuffle (file->value problems-file))))
                                (file->value problems-file)))))
     (define n-problems (vector-length problems))
     (printf "Number of training problems: ~a\n\n" n-problems)

     (define rerooter-optim
       (and (not lts?)
            (make-adam-optimizer #:matrix (CDB-rerooter-matrix cdb)
                                 #:η0 rerooter-η0 #:γ1 adam-β1 #:γ2 adam-β2
                                 #:ε-low ε-low #:decay rerooter-decay)))
     (define policy-optim
       (make-adam-optimizer #:matrix (CDB-policy-matrix cdb)
                            #:η0 policy-η0 #:γ1 adam-β1 #:γ2 adam-β2
                            #:ε-low ε-low #:decay policy-decay))
     (define optims (optim-pair/kw #:rerooter rerooter-optim #:policy policy-optim))

     (timev "optimization loop"
            (bootstrap-loop #:problems problems
                            #:optim-pair optims
                            #:max-visits max-visits))])

  ;===============;
  ;=== Closing ===;
  ;===============;

  ;; Closes the workers gracefully so as to give them time to clean up all the shared vectors.
  (server-close sched)
  ;; NOTICE: The workers memory maps to the CDB are *not* unlinked at this point, but they will be unmapped
  ;; when the process closes.
  (close-CDB cdb)

  (when (and (not test-only?) cdb-out log-file (file-exists? cdb-out))
    (unless (and test-problems (>= bootstrap-iterations test-after-bootstrap-iter))
      (newline))
    (printf "To visualize test solutions found by the agent, run:\nracket -l- root-lts/replay-gui --log ~v\n\n"
            (path->string (simple-form-path log-file)))))

;==============================;
;=== Helpers for call sites ===;
;==============================;

(define (server-command-line #:? [more-globals '()]
                             #:? [argv (current-command-line-arguments)])
  (set! root-lts-globals (append root-lts-globals-init more-globals))
  (define test-from-file (cli-flag-value '("--test-from" "--log") argv))
  (when test-from-file
    (unless (file-exists? test-from-file)
      (error 'server-command-line "--test-from file does not exist: ~a" test-from-file))
    (define hps (log-file-info test-from-file))
    (unless hps
      (error 'server-command-line "No info dictionary found in log file: ~a" test-from-file))
    (unless (cli-has-flag? '("--cdb") argv)
      (define test-hps (extract-test-hps hps))
      (define log-cdb
        (if (dict-ref test-hps 'test-only?)
            (dict-ref test-hps 'cdb-in)
            (dict-ref test-hps 'cdb-out)))
      (unless log-cdb
        (error 'server-command-line
               "Log file ~a has no recorded CDB file; pass --cdb <file> explicitly"
               test-from-file))
      (unless (file-exists? log-cdb)
        (error 'server-command-line
               (string-append
                "CDB file recorded in ~a does not exist: ~a\n"
                "Pass --cdb <file> explicitly, or convert foreign log paths with:\n"
                "  racket -l- root-lts/relocate-log --in-place ~v")
               test-from-file
               log-cdb
               test-from-file)))
    (apply-test-hps-to-globals! hps #:set-test-only? #true))
  (when (and (cli-has-flag? '("--soft-pruning") argv)
             (cli-has-flag? '("--pruning") argv))
    (error 'server-command-line "Cannot enable both --pruning and --soft-pruning"))
  (set! cli-βw-depth-set? (cli-has-flag? '("--βw-depth-init" "--beta-w-depth-init" "--βw-depth" "--wγ") argv))
  (set! cli-rerooter-η0-set? (cli-has-flag? '("--rerooter-η0" "--rerooter-eta0" "--wη") argv))
  (set! cli-policy-η0-set? (cli-has-flag? policy-η0-cli-flags argv))
  (define rst (globals->command-line #:globals root-lts-globals #:argv argv))
  (assert (empty? rst))
  (when test-from-file
    (assert (*cdb*)))
  (apply-lts-default-policy-η0!)
  (cond
    [(and (*soft-pruning?*) (not (cli-has-flag? '("--pruning") argv)))
     (*pruning?* #false)]
    [(and (cli-has-flag? '("--pruning") argv) (not (cli-has-flag? '("--soft-pruning") argv)))
     (*soft-pruning?* #false)])
  (when (*output-dir*)
    (current-output-dir (*output-dir*))))

(module+ test
  (require rackunit)
  (with-globals ([*pruning?* #true]
                 [*soft-pruning?* #false])
    (server-command-line #:argv #("--soft-pruning"))
    (check-true (*soft-pruning?*))
    (check-false (*pruning?*)))
  (with-globals ([*lts?* #false]
                 [*policy-η0* default-root-lts-policy-η0])
    (server-command-line #:argv #())
    (check-false (*lts?*))
    (check-equal? (*policy-η0*) 2.0))
  (with-globals ([*lts?* #false]
                 [*policy-η0* default-root-lts-policy-η0])
    (server-command-line #:argv #("--lts"))
    (check-true (*lts?*))
    (check-equal? (*policy-η0*) 8.0))
  (with-globals ([*lts?* #false]
                 [*policy-η0* default-root-lts-policy-η0])
    (server-command-line #:argv #("--lts-rerooter"))
    (check-true (*lts?*))
    (check-equal? (*policy-η0*) 8.0))
  (for ([flag (in-list '("--policy-η0" "--policy-eta0" "--πη"))])
    (with-globals ([*lts?* #false]
                   [*policy-η0* default-root-lts-policy-η0])
      (server-command-line #:argv (vector "--lts" flag "3.5"))
      (check-true (*lts?*))
      (check-equal? (*policy-η0*) 3.5)))
  (with-globals ([*pruning?* #true]
                 [*soft-pruning?* #false])
    (check-exn exn:fail?
               (λ () (server-command-line #:argv #("--soft-pruning" "--pruning")))))
  (check-exn exn:fail? (λ () (cli-flag-value '("--log") #("--log"))))
  (check-false (resolve-log-path #f))
  (check-exn exn:fail:contract? (λ () (resolve-log-path "")))
  (check-exn exn:fail:contract? (λ () (resolve-log-path 123)))
  ;; --log on a log with no CDB or nonexistent CDB must error unless --cdb is passed:
  (let ([tmp-log (make-temporary-file "server-cmd-test-~a.rktd")]
        [tmp-cdb (make-temporary-file "server-cmd-test-~a.cdb")])
    (dynamic-wind
      void
      (λ ()
        (with-output-to-file tmp-log #:exists 'replace
          (λ ()
            (writeln `((state . init)
                       (info . ((domain-file . "domains/stp/main.rkt")
                                (collect-contexts-id . collect-contexts)
                                (max-visits . 100)
                                (max-visits-test . 200)
                                (visits-slack-factor-test . 1.0)
                                (policy-ε-mix . 0.001)
                                (wt-robust? . #t)
                                (βw-depth . 0.5)
                                (lts? . #f)
                                (pruning? . #t)
                                (soft-pruning? . #f)
                                (test-only? . #f)
                                (cdb-in . #f)
                                (cdb-out . #f)
                                (test-file . #f)
                                (problems-file . #f)))))))
        (with-globals ([*cdb* #f] [*test-from* #f] [*test-only?* #f])
          (check-exn #rx"no recorded CDB file"
                     (λ () (server-command-line #:argv (vector "--log" (path->string tmp-log))))))
        (with-globals ([*cdb* #f] [*test-from* #f] [*test-only?* #f])
          (server-command-line #:argv (vector "--log" (path->string tmp-log)
                                              "--cdb" (path->string tmp-cdb)))
          (check-equal? (*cdb*) (path->string tmp-cdb))))
      (λ ()
        (when (file-exists? tmp-log) (delete-file tmp-log))
        (when (file-exists? tmp-cdb) (delete-file tmp-cdb))))))
