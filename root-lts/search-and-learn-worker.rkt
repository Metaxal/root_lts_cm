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

(require (only-in "from-lts-cm/misc.rkt" silent)
         assert2
         shm/shm-flvector
         "cdb.rkt"
         "search-and-learn.rkt"
         "domain.rkt"
         "root-lts.rkt"
         "cache.rkt"
         define2)

(provide worker-search+update-gradient!
         solve-test
         sum-gradients-segment ; for dynamic-require by server job-fun call
         set-domain!)

;;; The worker is stateful (domain, CDB, and gradient buffers).
(define the-domain              #f)
(define domain-collect-contexts #f)

(define (set-domain! domain-mod #:? [collect-contexts-id 'collect-contexts])
  (set! the-domain              (dynamic-require-domain domain-mod))
  (define domain-file           (if (symbol? domain-mod) domain-mod (resolve-domain-file domain-mod)))
  (set! domain-collect-contexts (dynamic-require (if (path-string? domain-file) (path->complete-path domain-file) domain-file)
                                                 collect-contexts-id)))

(define cdb-ref! (make-cache-ref! #f))
(define (update-cdb! cdb-share)
  (define cdb
    (cdb-ref!
     #:key (list (CDB-share-mutex-dict-names cdb-share)
                 (CDB-share-w-share cdb-share)
                 (CDB-share-π-share cdb-share)
                 (CDB-share-lnBtrain cdb-share))
     (λ (old-cdb)
       (when old-cdb (close-CDB old-cdb))
       (share->CDB cdb-share))))
  (set-CDB-βw-depth! cdb (CDB-share-βw-depth cdb-share))
  cdb)

;; Each worker maintains a gradient that should match the current number of parameters
;; in the CDB.
(define rerooter-gradient-ref! (make-cache-ref! #f))
(define   policy-gradient-ref! (make-cache-ref! #f))
(define (update-worker-gradient! gradient-ref! mat optimization-iter)
  (gradient-ref!
   #:key (cons optimization-iter (matrix-n-params mat))
   (λ (old)
     (cond
       [(and old (= (matrix-n-params mat) (shm-flvector-length old)))
        ;; Gradient is out of date, but the size hasn't changed, so we just zero it out.
        (shm-flvector-zero! old)
        ;; We can keep the old one:
        old]
       [else
        ;; We need a new gradient vector.
        (when old (close-shm-flvector old)) ; munmap and unlink
        ;; Create a new gradient based on the cdb
        (make-gradient-vector mat)]))))

(define (worker-search+update-gradient! #:! problem-serial
                                        #:? [problem-idx #f] ; used by server + error messages
                                        #:! max-visits
                                        #:! visits-slack-factor
                                        #:! policy-ε-mix
                                        #:! learn-βw-depth?
                                        #:! wt-robust?
                                        #:! lts?
                                        #:! pruning?
                                        #:? [soft-pruning? #false]
                                        #:! cdb-share
                                        #:! optim-iter
                                        #:! collect-gradients?
                                        ;; The following arguments are for the 2nd minipass
                                        ;; (collect-gradients? = #true)
                                        #:! prev-act-seq ; fxvector of actions, or #f
                                        #:! prev-solution-iter
                                        #:! prev-solution-log-u<T
                                        #:! problem-weight) ; gradient multiplier
  ;; Extends the CDB only once per optimization iteration.
  (define cdb (update-cdb! cdb-share))

  ;; Erase/create a new gradient only once per optimization iteration.
  ;; NOTICE: It is important to update the gradients only on the second mini-pass, otherwise
  ;; optim-iter used as key will prevent updating after extend-CDB.
  (define rerooter-gradient
    (and collect-gradients?
         (not lts?)
         (update-worker-gradient! rerooter-gradient-ref! (CDB-rerooter-matrix cdb) optim-iter)))
  (define   policy-gradient
    (and collect-gradients?
         (update-worker-gradient!   policy-gradient-ref! (CDB-policy-matrix   cdb) optim-iter)))

  (define deserialize (domain-deserialize the-domain))

  (define result
    (silent (search+update-gradient!
             the-domain
             (deserialize problem-serial)
             #:problem-idx problem-idx
             #:problem-weight problem-weight
             #:prev-act-seq prev-act-seq
             #:prev-solution-iter prev-solution-iter
             #:prev-solution-log-u<T prev-solution-log-u<T
             #:rerooter-gradient rerooter-gradient
             #:policy-gradient policy-gradient
             #:max-visits max-visits
             #:visits-slack-factor visits-slack-factor
             #:collect-contexts domain-collect-contexts
             #:cdb cdb
             #:policy-ε-mix policy-ε-mix
             #:learn-βw-depth? learn-βw-depth?
             #:lts? lts?
             #:pruning? pruning?
             #:soft-pruning? soft-pruning?
             #:wt-robust? wt-robust?)))

  (if collect-gradients?
      (list* (cons 'rerooter-gradient-name (and rerooter-gradient (shm-flvector-name rerooter-gradient)))
             (cons   'policy-gradient-name (shm-flvector-name   policy-gradient))
             result)
      result))


;; Solve a test problem, like `worker-search+update-gradient!`, but without gathering gradient
(define (solve-test #:! problem-serial
                    #:? [problem-idx #f] ; unused, for remote-call
                    #:! max-visits
                    #:! visits-slack-factor
                    #:! policy-ε-mix
                    #:! wt-robust?
                    #:! lts?
                    #:! pruning?
                    #:? [soft-pruning? #false]
                    #:! cdb-share
                    #:? result-collect)
  (define cdb (update-cdb! cdb-share))
  (define wrap (if lts? lts-rerooter-wrapper values))
  (define cdb-predictor
    (CDB-predictor
     #:collect-contexts domain-collect-contexts
     #:cdb cdb
     #:policy-ε-mix policy-ε-mix))
  (define deserialize (domain-deserialize the-domain))

  (root-lts the-domain
            (deserialize problem-serial)
            #:max-visits max-visits
            #:visits-slack-factor visits-slack-factor
            #:pruning? pruning?
            #:soft-pruning? soft-pruning?
            #:wt-robust? wt-robust?
            #:result-collect result-collect
            #:get-p-acts+log-ut (wrap cdb-predictor)))

;============;
;=== Main ===;
;============;

(module+ main
  (require global jobsched)
  (define-global:string *domain-file* #f ".rkt file of the domain definition")
  (define-global *collect-contexts*
    #f
    "Identifier of `collect-contexts` as exported from the domain's module"
    symbol?
    string->symbol)
  (void (globals->command-line))

  (assert (and (*domain-file*) (file-exists? (*domain-file*))) (*domain-file*))
  (assert (symbol? (*collect-contexts*)) (*collect-contexts*))
  (set-domain! (*domain-file*) #:collect-contexts-id (*collect-contexts*))

  (start-remote-call-worker))


(module+ test
  (require racket/dict
           "domains/stp/main.rkt"
           rackunit
           "xp-base.rkt")
  (set-domain! (build-path domains-dir "stp" "stp.rkt"))
  ;; Simple enough to solve it with uniform search
  (define cdb (make-empty-CDB 4 #:lnBtrain (log 2000.) #:βw-depth 0.5))
  (random-seed 123)
  (define pb-serial ((domain-serialize the-domain) (make-stp 5 #:n-scrambles 4)))
  (define result
    (worker-search+update-gradient! #:problem-serial pb-serial
                                    #:problem-idx 0
                                    #:max-visits 2000
                                    #:visits-slack-factor 1.
                                    #:policy-ε-mix 0.0
                                    #:learn-βw-depth? #false
                                    #:wt-robust? #true
                                    #:lts? #false
                                    #:pruning? #true
                                    #:cdb-share (CDB->share cdb)
                                    #:optim-iter 1
                                    #:prev-act-seq #f
                                    #:prev-solution-iter #f
                                    #:prev-solution-log-u<T #f
                                    #:problem-weight 1.
                                    #:collect-gradients? #false))
  (check-true (result-solved? result))
  (check-false (dict-ref result 'rerooter-gradient-name #f))
  (check-false (dict-ref result 'policy-gradient-name #f))
  (extend-CDB! cdb (vector (dict-ref result 'new-ctxs)))
  (define result2
    (worker-search+update-gradient! #:problem-serial pb-serial
                                    #:problem-idx 0
                                    #:max-visits 2000
                                    #:visits-slack-factor 1.
                                    #:policy-ε-mix 0.0
                                    #:learn-βw-depth? #false
                                    #:wt-robust? #true
                                    #:lts? #false
                                    #:pruning? #true
                                    #:cdb-share (CDB->share cdb)
                                    #:optim-iter 1
                                    #:prev-act-seq (dict-ref result 'act-seq)
                                    #:prev-solution-iter (dict-ref result 'solution-iter)
                                    #:prev-solution-log-u<T (dict-ref result 'solution-log-u<T)
                                    #:problem-weight 1.
                                    #:collect-gradients? #true))
  (check-true (result-solved? result2))
  (check-equal? (dict-ref result2 'rerooter-gradient-name)
                (shm-flvector-name (rerooter-gradient-ref!)))
  (check-equal? (dict-ref result2 'policy-gradient-name)
                (shm-flvector-name (policy-gradient-ref!)))
  ;; Close cached worker-side CDB and gradients to prevent leaks in persistent sessions (e.g., DrRacket)
  (define w-cdb (cdb-ref!))
  (when w-cdb (close-CDB w-cdb))
  (define w-rgrad (rerooter-gradient-ref!))
  (when w-rgrad (close-shm-flvector w-rgrad))
  (define w-pgrad (policy-gradient-ref!))
  (when w-pgrad (close-shm-flvector w-pgrad))
  (close-CDB cdb))
