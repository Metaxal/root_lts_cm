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

(require jobsched
         jobsched/server
         racket/dict
         racket/format
         racket/list
         racket/flonum
         racket/runtime-path
         racket/string
         racket/port
         racket/system
         text-table
         text-table/utils
         text-block
         timev
         "from-lts-cm/misc.rkt"
         (only-in "from-lts-cm/date.rkt" seconds->time-string)
         (only-in "flonum.rkt" flvector-sum)
         (only-in "root-lts.rkt" result-solved?)
         "misc.rkt"
         "assoc-logger.rkt"
         progress-bar
         "cdb.rkt"
         "optimization.rkt"
         "optimizers/adam.rkt"
         "search-and-learn-worker.rkt"
         define2)

(provide print-results
         print-test-results
         log-results!
         format-hms
         print-train-summary-header
         print-train-summary-line
         make-search-and-learn-server
         half-frame
         git-current-commit-id
         make-result-progress
         solve-batch-and-extend-cdb!
         collect-gradients-and-optimize!
         run-test-problems)

(define-runtime-path worker-file "search-and-learn-worker.rkt")

(define (make-search-and-learn-server #:! n-workers
                                      #:! domain-file
                                      #:! collect-contexts-id)
  (make-server #:worker-file worker-file
               #:submod-name 'main
               #:n-workers n-workers
               #:worker-args (list "--domain-file" domain-file
                                   "--collect-contexts" (symbol->string collect-contexts-id))))

;; Text formatting for section headings
(define (half-frame str)
  (happend "│\n└" (underline (string-append " " str))))

(define (in-git-repo? dir)
  (let loop ([p (simplify-path (path->complete-path dir))])
    (define git-path (build-path p ".git"))
    (cond
      [(or (directory-exists? git-path) (file-exists? git-path)) #t]
      [else
       (define-values (parent _name _dir?) (split-path p))
       (and (path? parent) (loop parent))])))

;; Query current git commit ID for logging, returning #f when not inside a git repository.
(define (git-current-commit-id)
  (define git-exe (find-executable-path "git"))
  (and git-exe
       (in-git-repo? (current-directory))
       (let ([res #f])
         (define str
           (string-trim
            (with-output-to-string
              (λ () (set! res (system* git-exe "rev-parse" "--verify" "-q" "HEAD"))))))
         (and res str))))

;; Progress bar for batch/test search
(define (make-labeled-result-progress batch-size prefix)
  (define n-solved 0)
  (define n-failed 0)
  (define pg (make-progress-bar #:delay-ms 50 #:total batch-size #:bar-length 10))
  (define (update-progress* result)
    (cond
      [(not result)
       (clear-progress-bar pg)] ; last call to clear the line
      [else
       (if (result-solved? result)
           (++ n-solved)
           (++ n-failed))
       (define n-attempted (+ n-solved n-failed))
       (update-progress-bar! pg
                             #:n n-attempted
                             #:pre
                             (string-append
                              prefix
                              "solved: "
                              (format-ratio n-solved n-attempted #:max batch-size)
                              " attempted: "))]))
  update-progress*)

(define (make-result-progress batch-size)
  (make-labeled-result-progress batch-size ""))

;; Logs batch/test search statistics to `(current-assoc-logger)` and returns `(values n-solved-now n-pb-batch table)`.
(define (log-results! results #:! n-total #:! long?)
  (define n-pb-batch (length results))
  (define results* (filter result-solved? results))
  (define n-solved-now (length results*))
  (assoc-log-assoc! (ids->assoc n-solved-now n-total n-pb-batch))
  (define sum-v*s
    (filter-map (λ (r)
                  (define v (dict-ref r 'vt-seq #f))
                  (and v (flvector-sum v)))
                results*))
  (define table
    (apply
     list-stats-table
     (cons "visits"         (map (key-ref 'visited)          results*))
     (cons "expansions"     (map (key-ref 'expansions)       results*))
     (cons "length"         (map (key-ref 'depth)            results*))
     (cons "time-ms"        (map (key-ref 'time-ms)          results*))
     (if long?
         (list
          (cons "replay-time-ms" (map (key-ref 'replay-time-ms 0) results*))
          (cons "w1"             (filter-map (key-ref 'w1)        results*)) ; remove solved-at-root entries
          (cons "v1"             (filter-map (key-ref 'v1)        results*))
          (cons "∑v*"            sum-v*s) ; on-solution-path cumulative pre-robust weight
          (cons "w<T"            (map (key-ref 'w<T)              results*))
          (cons "v<T"            (map (key-ref 'v<T)              results*))
          (cons "log-u<T"        (map (key-ref 'log-u<T)          results*)))
         '())))
  (when (current-assoc-logger)
    (assoc-log! 'search-results table))
  (values n-solved-now n-pb-batch table))

;; results: list of dictionary of results, one per problem. |results| is the number of problems in
;;   the batch.
(define (print-results results #:! n-total #:! long?)
  (define-values (n-solved-now n-pb-batch table)
    (log-results! results #:n-total n-total #:long? long?))
  (displayln "Results:")
  (printf "Solved this round: ~a\n\n" (format-ratio n-solved-now n-pb-batch))
  (define num-fmt (~r* #:precision '(= 2)))
  (print-table
   #:col-sep? '(#t #f)
   #:row-sep? '(#t #f)
   #:framed? #f
   #:->string (list ~a num-fmt num-fmt num-fmt num-fmt ~a num-fmt num-fmt)
   #:align '(left right ...)
   table))

;; Formats elapsed seconds as right-aligned H:MM:SS (e.g. "   0:02:14", "  37:03:12").
(define (format-hms total-secs)
  (define-values (hrs rem) (quotient/remainder total-secs 3600))
  (define-values (mins secs) (quotient/remainder rem 60))
  (~a (format "~a:~a:~a"
              hrs
              (~r mins #:min-width 2 #:pad-string "0")
              (~r secs #:min-width 2 #:pad-string "0"))
      #:min-width 9
      #:align 'right))

;; Prints a clean, double-framed test summary card (or the full diagnostic table when `long?` is #true).
;; Always logs the standard `'search-results` table to `(current-assoc-logger)`.
(define (print-test-results results
                            #:! n-total
                            #:! long?
                            #:! bootstrap-iter
                            #:! test-ms
                            #:! total-seconds)
  (cond
    [long?
     (displayln (frame "Test" #:style 'double))
     (print-results results #:n-total n-total #:long? #true)
     (when total-seconds
       (printf "\nTime since start: ~a\n" (seconds->time-string total-seconds)))]
    [else
     (define-values (n-solved n-pb-batch table)
       (log-results! results #:n-total n-total #:long? #false))
     ;; Format numbers with decimal-point alignment: `Avg` (and half-integer `Med`) show `.d`,
     ;; while exact integers pad with `"  "` so ones digits align directly above/below `.d`.
     (define (fmt-dec1 x)
       (~r x #:precision '(= 1)))
     (define (fmt-int-or-half x)
       (if (integer? x)
           (string-append (~a (inexact->exact x)) "  ")
           (~r x #:precision '(= 1))))
     ;; Rows in `table` have order `(Total Avg Max Min Count Med Q90)`.
     (define (col-stats row-name)
       (cond
         [(zero? n-solved)
          (values "-  " "-  " "-  " "-  ")]
         [else
          (define row (dict-ref table row-name))
          (values (fmt-dec1        (second  row))
                  (fmt-int-or-half (sixth   row))
                  (fmt-int-or-half (seventh row))
                  (fmt-int-or-half (third   row)))]))
     (define-values (len-avg len-med len-q90 len-max) (col-stats "length"))
     (define-values (exp-avg exp-med exp-q90 exp-max) (col-stats "expansions"))
     (define-values (vis-avg vis-med vis-q90 vis-max) (col-stats "visits"))
     (define-values (tms-avg tms-med tms-q90 tms-max) (col-stats "time-ms"))
     (define (pad s) (string-append " " s " "))
     (define tbl-str
       (table->string
        #:framed? #false
        #:row-sep? '(#true #false)
        #:col-sep? #true
        #:align '(right right right right right)
        (map (λ (row) (map pad row))
             (list (list "" "Sol. Length" "Expansions" "Visits" "Time (ms)")
                   (list "Avg" len-avg exp-avg vis-avg tms-avg)
                   (list "Med" len-med exp-med vis-med tms-med)
                   (list "Q90" len-q90 exp-q90 vis-q90 tms-q90)
                   (list "Max" len-max exp-max vis-max tms-max)))))
     (define test-dur-str
       (if (< test-ms 60000)
           (format "~as" (~r (/ test-ms 1000.0) #:precision '(= 1)))
           (string-trim (format-hms (quotient (+ test-ms 500) 1000)))))
     (define boot-label
       (if (and bootstrap-iter (> bootstrap-iter 0))
           (format "Test (boot ~a)" bootstrap-iter)
           "Test"))
     (define hdr-str
       (if total-seconds
           (format " ~a  │  test: ~a  │  total: ~a "
                   boot-label test-dur-str (string-trim (format-hms total-seconds)))
           (format " ~a  │  test: ~a " boot-label test-dur-str)))
     (define solved-line
       (format " Solved: ~a " (format-ratio n-solved n-pb-batch)))
     (define tbl-lines (string-split tbl-str "\n"))
     (define tbl-w (apply max (map string-length tbl-lines)))
     (define inner-w
       (max (string-length hdr-str)
            (string-length solved-line)
            tbl-w))
     (define padded-tbl-str
       (string-join
        (for/list ([l (in-list tbl-lines)]
                   [i (in-naturals)])
          (if (= i 1)
              (string-append l (make-string (max 0 (- inner-w (string-length l))) #\─))
              l))
        "\n"))
     (displayln
      (frame #:style 'double
             (string-append hdr-str "\n"
                            solved-line "\n"
                            (make-string inner-w #\─) "\n"
                            padded-tbl-str)))]))

(define (solved-col-width max-batch-size)
  (define digits (+ 1 (inexact->exact (floor (log (max 1 max-batch-size) 10)))))
  (max 18 (+ (* 2 digits) 10)))

(define (print-train-summary-header #:! max-batch-size)
  (define sw (solved-col-width max-batch-size))
  (printf "~a ~a │ ~a │ ~a │ ~a │ ~a\n"
          (~a "Boot"        #:min-width 4  #:align 'right)
          (~a "Iter"        #:min-width 6  #:align 'right)
          (~a "Solved (%)"  #:min-width sw #:align 'right)
          (~a "Sol. Length" #:min-width 11 #:align 'right)
          (~a "Expansions"  #:min-width 10 #:align 'right)
          (~a "Time"        #:min-width 9  #:align 'right))
  (printf "────────────┼─~a─┼─────────────┼────────────┼──────────\n"
          (make-string sw #\─))
  (flush-output))

(define (print-train-summary-line #:! bootstrap-iter
                                  #:! optim-iter
                                  #:! solved-pb.results*
                                  #:! n-pb-batch
                                  #:! max-batch-size
                                  #:! seconds)
  (define sw (solved-col-width max-batch-size))
  (define n-solved (hash-count solved-pb.results*))
  (define solved-str
    (~a (format-ratio n-solved n-pb-batch #:max max-batch-size)
        #:min-width sw #:align 'right))
  (define len-str
    (if (zero? n-solved)
        (~a "-" #:min-width 11 #:align 'right)
        (~r (/ (for/sum ([r (in-hash-values solved-pb.results*)]) (dict-ref r 'depth))
               (exact->inexact n-solved))
            #:precision '(= 1) #:min-width 11)))
  (define exp-str
    (if (zero? n-solved)
        (~a "-" #:min-width 10 #:align 'right)
        (~r (/ (for/sum ([r (in-hash-values solved-pb.results*)]) (dict-ref r 'expansions))
               (exact->inexact n-solved))
            #:precision '(= 1) #:min-width 10)))
  (printf "~a ~a │ ~a │ ~a │ ~a │ ~a\n"
          (~a bootstrap-iter #:min-width 4 #:align 'right)
          (~a optim-iter     #:min-width 6 #:align 'right)
          solved-str
          len-str
          exp-str
          (format-hms seconds))
  (flush-output))

;; ==============================================================================
;; Stage 1 (Search) & Stage 2 (CDB Extension)
;; ==============================================================================
;; Stage 1: Attempt to solve all problems in the batch via parallel Root-LTS.
;; Stage 2: Filter solved trajectories, extract new feature contexts, and expand CDB + optimizers.
(define (solve-batch-and-extend-cdb! #:! sched
                                     #:! cdb
                                     #:! optims
                                     #:! problems
                                     #:! pb-idx-start
                                     #:! pb-idx-end
                                     #:! max-visits
                                     #:! visits-slack-factor
                                     #:! policy-ε-mix
                                     #:! learn-βw-depth?
                                     #:! wt-robust?
                                     #:! lts-rerooter?
                                     #:! pruning?
                                     #:! soft-pruning?
                                     #:! optim-iter
                                     #:! long-results?)
  (when long-results?
    (newline)
    (displayln (half-frame "Mini-pass: 0")))
  (define total-n-problems (vector-length problems))
  (define batch-size (- pb-idx-end pb-idx-start))
  (define data-list
    (for/list ([pb-idx (in-range pb-idx-start pb-idx-end)])
      (remote-call
       (worker-search+update-gradient! #:problem-serial (vector-ref problems pb-idx)
                                       #:problem-idx pb-idx
                                       #:max-visits max-visits
                                       #:visits-slack-factor visits-slack-factor
                                       #:prev-solution-iter #f
                                       #:prev-solution-log-u<T #f
                                       #:policy-ε-mix policy-ε-mix
                                       #:learn-βw-depth? learn-βw-depth?
                                       #:wt-robust? wt-robust?
                                       #:lts-rerooter? lts-rerooter?
                                       #:pruning? pruning?
                                       #:soft-pruning? soft-pruning?
                                       #:cdb-share (CDB->share cdb)
                                       #:optim-iter optim-iter
                                       #:prev-act-seq #f
                                       #:problem-weight #f
                                       #:collect-gradients? #f))))
  (define start-search-ms (current-milliseconds))
  (define update-progress (make-result-progress batch-size))
  (define pb.results* (make-hasheq))
  (define results '())
  (timev
   "search"
   (server-start
    sched
    #:on-OOM kill-server-on-OOM
    #:data-list data-list
    #:process-result (λ (data result)
                       (cons! results result)
                       (when (result-solved? result)
                         (define pb-idx (dict-ref (remote-call-kw-dict data) '#:problem-idx))
                         (hash-set! pb.results* pb-idx result))
                       (update-progress result)))
   (update-progress #f))
  (assoc-log! 'search-ms (- (current-milliseconds) start-search-ms))
  (cond
    [long-results?
     (newline)
     (timev "print-results"
            (print-results results #:n-total total-n-problems #:long? #true)
            (newline))]
    [else
     (let-values ([(_ns _nb _tab) (log-results! results #:n-total total-n-problems #:long? #false)])
       (void))])
  (define expansions (for/sum ([res (in-list results)]) (dict-ref res 'expansions)))
  (assoc-log! 'expansions expansions)

  ;; Extend CDB and optimizers with new contexts found on solution trajectories
  (define new-ctxs-vec (apply vector (filter-map (key-ref 'new-ctxs) results)))
  (log-assoc-time-ms!
   'extend-CDB+pair-ms
   (λ ()
     (timev "extend-CDB!" (extend-CDB! cdb new-ctxs-vec))
     (timev "extend-optim-pair!" (extend-optim-pair! optims cdb))))
  pb.results*)

;; ==============================================================================
;; Stage 3 (Gradients) & Stage 4 (Optimization)
;; ==============================================================================
;; Stage 3: Collect problem-weighted policy and rerooter gradients.
;; Stage 4: Sum gradient segments across workers and apply Adam optimization steps.
(define (collect-gradients-and-optimize! #:! sched
                                         #:! cdb
                                         #:! optims
                                         #:! problems
                                         #:! solved-pb.results*
                                         #:! expansions-power
                                         #:! max-visits
                                         #:! visits-slack-factor
                                         #:! policy-ε-mix
                                         #:! learn-βw-depth?
                                         #:! βw-depth-optim
                                         #:! wt-robust?
                                         #:! lts-rerooter?
                                         #:! pruning?
                                         #:! soft-pruning?
                                         #:! optim-iter
                                         #:! long-results?)
  (when long-results?
    (newline)
    (displayln (half-frame "Mini-pass: 1")))
  (define prev-n-solved (hash-count solved-pb.results*))
  (unless (zero? prev-n-solved)
    ;; Calculate normalized problem weights: (expansions^power) / avg
    (define (problem-weight pb-idx)
      (define res (dict-ref solved-pb.results* pb-idx))
      (expt (dict-ref res 'expansions) expansions-power))
    (define avg-problem-weight
      (/ (for/sum ([pb-idx (in-hash-keys solved-pb.results*)])
           (problem-weight pb-idx))
         (+ 0. prev-n-solved)))
    (define (scaled-problem-weight pb-idx)
      (/ (problem-weight pb-idx) avg-problem-weight))

    ;; Re-search solved problems to accumulate gradients
    (define data-list
      (for/list ([pb-idx (in-list (sort (hash-keys solved-pb.results*) <))])
        (define prev-result (hash-ref solved-pb.results* pb-idx))
        (define prev-act-seq (dict-ref prev-result 'act-seq))
        (remote-call
         (worker-search+update-gradient! #:problem-serial (vector-ref problems pb-idx)
                                         #:problem-idx pb-idx
                                         #:max-visits max-visits
                                         #:visits-slack-factor visits-slack-factor
                                         #:prev-solution-iter (dict-ref prev-result 'solution-iter)
                                         #:prev-solution-log-u<T (dict-ref prev-result 'solution-log-u<T)
                                         #:policy-ε-mix policy-ε-mix
                                         #:learn-βw-depth? learn-βw-depth?
                                         #:wt-robust? wt-robust?
                                         #:lts-rerooter? lts-rerooter?
                                         #:pruning? pruning?
                                         #:soft-pruning? soft-pruning?
                                         #:cdb-share (CDB->share cdb)
                                         #:optim-iter optim-iter
                                         #:prev-act-seq prev-act-seq
                                         #:problem-weight (scaled-problem-weight pb-idx)
                                         #:collect-gradients? #t))))
    (define start-search-ms (current-milliseconds))
    (define update-progress (make-result-progress prev-n-solved))
    (define results '())
    (timev
     "search"
     (server-start
      sched
      #:on-OOM kill-server-on-OOM
      #:data-list data-list
      #:process-result (λ (data result)
                         (define pb-idx (dict-ref (remote-call-kw-dict data) '#:problem-idx))
                         (cons! results (cons (cons 'problem-idx pb-idx) result))
                         (update-progress result)))
     (update-progress #f))
    (assoc-log! 'search2-ms (- (current-milliseconds) start-search-ms))
    (when long-results?
      (newline))

    ;; Sort results by problem-idx for deterministic gradient summation across workers
    (define sorted-results
      (sort results < #:key (λ (r) (dict-ref r 'problem-idx))))

    ;; Aggregate source gradients and update parameters with Adam
    (define rerooter-src-names
      (if lts-rerooter?
          '()
          (remove-duplicates (map (key-ref 'rerooter-gradient-name) sorted-results))))
    (define policy-src-names (remove-duplicates (map (key-ref 'policy-gradient-name) sorted-results)))
    (log-assoc-time-ms!
     'optimize-pair-ms
     (λ ()
       (optimize-pair-step!
        #:optim-pair optims
        #:cdb cdb
        #:rerooter-gradient-names rerooter-src-names
        #:policy-gradient-names policy-src-names
        #:sched sched
        #:optim-iter optim-iter)
       (when (and learn-βw-depth? (not lts-rerooter?))
         (unless βw-depth-optim
           (error 'collect-gradients-and-optimize!
                  "learn-βw-depth? is #true, but βw-depth-optim is #false"))
         (define grad-βw-depth
           (for/fold ([acc 0.0]) ([r (in-list sorted-results)])
             (define g (dict-ref r 'βw-depth-grad #f))
             (unless (and (flonum? g) (rational? g))
               (error 'collect-gradients-and-optimize!
                      "Missing or non-finite βw-depth-grad in worker result: ~v"
                      g))
             (fl+ acc g)))
         (define old-βw-depth (scalar-adam-val βw-depth-optim))
         (define new-βw-depth (scalar-adam-step! #:state βw-depth-optim #:grad grad-βw-depth))
         (set-CDB-βw-depth! cdb new-βw-depth)
         (assoc-log! 'grad-βw-depth grad-βw-depth)
         (assoc-log! 'Δβw-depth (fl- new-βw-depth old-βw-depth)))))))

;; Run evaluation on test problems
(define (run-test-problems #:! sched
                           #:! cdb
                           #:! test-problems
                           #:! max-visits-test
                           #:! visits-slack-factor-test
                           #:! policy-ε-mix
                           #:! wt-robust?
                           #:! lts-rerooter?
                           #:! pruning?
                           #:! soft-pruning?
                           #:? [save-results #f]
                           #:? [long-results? #f]
                           #:? [bootstrap-iter #f]
                           #:? [start-seconds #f])
  (when bootstrap-iter
    (flush-output)
    (assoc-log! 'state 'test)
    (assoc-log! 'bootstrap-iter bootstrap-iter)
    (assoc-log! 'βw-depth (CDB-βw-depth cdb)))
  (when start-seconds
    (assoc-log! 'seconds (- (current-seconds) start-seconds)))
  (newline)
  (define n-problems (vector-length test-problems))
  (define update-progress (make-labeled-result-progress n-problems "[Test] "))
  (define results '())
  (define data-list
    (for/list ([pb-idx (in-range n-problems)])
      (remote-call (solve-test #:problem-serial (vector-ref test-problems pb-idx)
                               #:problem-idx pb-idx
                               #:max-visits max-visits-test
                               #:visits-slack-factor visits-slack-factor-test
                               #:policy-ε-mix policy-ε-mix
                               #:wt-robust? wt-robust?
                               #:lts-rerooter? lts-rerooter?
                               #:pruning? pruning?
                               #:soft-pruning? soft-pruning?
                               #:result-collect
                               (if save-results '(act-seq) #false)
                               #:cdb-share (CDB->share cdb)))))
  (define start-ms (current-milliseconds))
  (timev
   "search"
   (server-start
    sched
    #:on-OOM kill-server-on-OOM
    #:data-list data-list
    #:process-result (λ (data result)
                       (define pb-idx (dict-ref (remote-call-kw-dict data) '#:problem-idx))
                       (set! results (cons (cons (cons 'problem-idx pb-idx) result)
                                           results))
                       (update-progress result)))
   (update-progress #f))
  (define test-ms (- (current-milliseconds) start-ms))
  (when bootstrap-iter
    (assoc-log! 'time-ms test-ms))
  (print-test-results results
                      #:n-total n-problems
                      #:long? long-results?
                      #:bootstrap-iter bootstrap-iter
                      #:test-ms test-ms
                      #:total-seconds (and start-seconds (- (current-seconds) start-seconds)))
  (newline)
  (flush-assoc-logger!)
  results)

(module+ test
  (require rackunit)
  (check-not-exn
   (λ ()
     (silent
      (print-results `(((vt-seq . ,(flvector))
                        (replay-time-ms . 0)
                        (status . SOLVED)
                        (step-seq . #f)
                        (wt-seq . #f)
                        (w<t-seq . #f)
                        (v<t-seq . #f)
                        (p-act-seq . #f)
                        (lg_cost-seq . #f)
                        (depth . 0)
                        (iter . 1)
                        (visited . 1)
                        (expansions . 1)
                        (n-skipped . 0)
                        (visited-hash-count . 0)
                        (w1 . #f)
                        (v1 . #f)
                        (w<T . 0.0)
                        (v<T . 0.0)
                        (log-u<T . -inf.0)
                        (avg-n-cfs . 1.0)
                        (time-ms . 0)))
                     #:n-total 1
                     #:long? #t))))

  ;; Verify exact column alignment of compact training summary header and lines
  (let ()
    (define s
      (with-output-to-string
        (λ ()
          (print-train-summary-header #:max-batch-size 1000)
          (print-train-summary-line #:bootstrap-iter 1 #:optim-iter 1
                                    #:solved-pb.results* (hasheq)
                                    #:n-pb-batch 1000 #:max-batch-size 1000 #:seconds 5)
          (print-train-summary-line #:bootstrap-iter 3 #:optim-iter 150
                                    #:solved-pb.results* (hasheq 0 '((depth . 42) (expansions . 1845)))
                                    #:n-pb-batch 1000 #:max-batch-size 1000 #:seconds 3725))))
    (define ls (string-split (string-trim s) "\n"))
    (check-equal? (length ls) 4)
    ;; All rows must have identical total character width and aligned `│` / `┼` separators
    (check-true (apply = (map string-length ls))))

  ;; Verify double-framed test summary card for 0-solved, odd-solved, and even-solved (.5 median) cases,
  ;; including strict ones-digit / decimal alignment across Avg, Med, Q90, and Max rows.
  (let ()
    (check-not-exn
     (λ ()
       (silent
        (print-test-results '(((status . STEP-LIMIT) (visited . 50) (expansions . 50) (depth . #f) (time-ms . 2)))
                            #:n-total 1 #:long? #f #:bootstrap-iter 1 #:test-ms 420 #:total-seconds 12))))
    (define card
      (with-output-to-string
        (λ ()
          (print-test-results
           '(((status . SOLVED) (visited . 40)  (expansions . 35)   (depth . 8) (time-ms . 3))
             ((status . SOLVED) (visited . 100) (expansions . 1200) (depth . 9) (time-ms . 10)))
           #:n-total 2 #:long? #f #:bootstrap-iter 1 #:test-ms 65000 #:total-seconds #f))))
    (define data-rows
      (filter (λ (l) (regexp-match? #rx"^║ (Avg|Med|Q90|Max) │" l))
              (string-split card "\n")))
    (check-equal? (length data-rows) 4)
    ;; In `depth` (8 and 9), Avg is "8.5", Med is "8.5", Q90 is "9  ", Max is "9  ":
    ;; the ones digit (`8`, `8`, `9`, `9`) must sit at the exact same column index across all 4 rows.
    (define ones-cols
      (for/list ([r (in-list data-rows)])
        (caar (regexp-match-positions #px"[0-9](?=(\\.[0-9] |   )│)" r))))
    (check-true (apply = ones-cols)))

  ;; Verify log-results! records Med and Q90 at positions 6 and 7 while keeping Total..Count at 1..5
  (let ()
    (define-values (ns nb tab)
      (log-results!
       '(((status . SOLVED)     (visited . 10)  (expansions . 10)  (depth . 4) (time-ms . 1))
         ((status . SOLVED)     (visited . 20)  (expansions . 20)  (depth . 5) (time-ms . 2))
         ((status . SOLVED)     (visited . 100) (expansions . 100) (depth . 9) (time-ms . 8))
         ((status . STEP-LIMIT) (visited . 500) (expansions . 500) (depth . #f) (time-ms . 50)))
       #:n-total 4
       #:long? #f))
    (check-equal? ns 3)
    (check-equal? nb 4)
    (check-equal? (first tab) '(Name Total Avg Max Min Count Med Q90))
    (define exp-row (dict-ref tab "expansions"))
    (check-equal? (first   exp-row) 130)
    (check-equal? (third   exp-row) 100)
    (check-equal? (fourth  exp-row) 10)
    (check-equal? (fifth   exp-row) 3)
    (check-equal? (sixth   exp-row) 20)
    (check-equal? (seventh exp-row) 100))

  ;; Verify git-current-commit-id returns #f silently outside a git repository
  (let ()
    (define root-dir (car (filesystem-root-list)))
    (unless (in-git-repo? root-dir)
      (define err-port (open-output-string))
      (define res
        (parameterize ([current-directory root-dir]
                       [current-error-port err-port])
          (git-current-commit-id)))
      (check-false res)
      (check-equal? (get-output-string err-port) ""))
    (when (and (find-executable-path "git") (in-git-repo? (current-directory)))
      (define cid (git-current-commit-id))
      (when cid
        (check-regexp-match #px"^[0-9a-f]{40}$" cid)))))
