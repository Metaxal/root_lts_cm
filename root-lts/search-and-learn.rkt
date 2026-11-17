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

(require ffi/unsafe
         racket/dict
         racket/flonum
         racket/fixnum
         racket/sequence
         (only-in "from-lts-cm/misc.rkt" define-assoc)
         assert2
         shm/shared-memory
         shm/shm-flvector
         shm/shm-fxhash
         jobsched
         "domain.rkt"
         "root-lts.rkt"
         "cdb.rkt"
         (only-in "softmax-ffi.rkt" add_to_rows)
         "flonum.rkt"
         "misc.rkt"
         define2)

(provide (all-defined-out))


;========================================;
;=== Gradient shm-flvector operations ===;
;========================================;

;; A macro to reduce the number of operations per context.
(define-syntax-rule (define-fast-shm-flvector+= sflv+= sflv)
  (begin
    (define ptr (and sflv (shm-ptr sflv)))
    (define len (if sflv (shm-flvector-length sflv) 0))
    (define-syntax-rule (sflv+= idx delta)
      (begin
        (assert (and ptr (fx< -1 idx len)))
        (define old (fl+ (ptr-ref ptr _double idx)))
        (ptr-set! ptr _double idx (fl+ delta old))))))

;; Used by worker.
(define (make-gradient-vector mat)
  (make-shm-flvector (matrix-n-params mat)))

;; Similar to (in-segments n-params n-segments) but ensures that
;; segments are split at n-cols boundaries.
(define (in-matrix-segments mat n-segments)
  (define n-rows (matrix-n-rows mat))
  (define n-cols (matrix-n-cols mat))
  (sequence-map (λ (row-start row-end)
                  (values (* n-cols row-start)
                          (* n-cols row-end)))
                (in-segments n-rows n-segments)))

;; Returns the destination gradient partitioned into a vector of n-segments,
;; each segment containing a single shm-flvector.
;;   This partitioning is necessary to avoid having to synchronize the `set!` operations,
;;   otherwise one `set!` could make a memory page invalidated, leading to "invalid memory reference"
;;   on a subsequent `set!` on the same page by a different worker.
;; This is supposed to be called on the server, because it is registered for freeing memory
;; when the corresponding process ends.
(define (make-dst-gradient mat n-segments)
  (for/vector #:length n-segments ([(start end) (in-matrix-segments mat n-segments)])
    (make-shm-flvector (- end start))))

;; Sum the shm-flvectors with names `src-names` from `start` (included) to `end` (excluded)
;; into the shm-flvector with name `dst-name`.
;; The src shm-flvectors must have n-params elements, while the dst shm-flvector
;; must have at least (- end start) elements.
;; Called on a worker.
(define (sum-gradients-segment #:! start #:! end #:! src-names #:! dst-name)
  (unless (pair? src-names)
    (error 'sum-gradients-segment "Expected non-empty src-names list, got: ~v" src-names))
  (assert (and (exact-nonnegative-integer? start)
               (exact-nonnegative-integer? end)
               (<= start end))
          start end)
  (define srcs #f)
  (define dst #f)
  (dynamic-wind
   (λ ()
     (set! srcs
           (for/vector #:length (length src-names) ([src-name (in-list src-names)])
             (get-shm-flvector src-name #:read-only? #true)))
     (set! dst (get-shm-flvector dst-name)))
   (λ ()
     (assert (>= (shm-flvector-length dst) (- end start))
             (shm-flvector-length dst) start end)
     (define ptrs
       (for/vector ([src (in-vector srcs)])
         (assert (>= (shm-flvector-length src) end)
                 (shm-flvector-length src) end)
         (define p (shm-ptr src))
         (assert (or (= end 0) p))
         p))
     (for ([idx (in-range start end)]
           [idx-dst (in-naturals)])
       (define g
         (for/flsum ([ptr (in-vector ptrs)])
           (ptr-ref ptr _double idx)))
       (shm-flvector-set! dst idx-dst g)))
   (λ ()
     (when srcs
       (for ([src (in-vector srcs)])
         (when src (close-shm-flvector src))))
     (when dst
       (close-shm-flvector dst)))))

;; Ask the workers to sum the gradients on all segments.
;; src-names : (listof string?)  ; the order does not matter
;; dst-names : (vectorof string?) ; the order matters
(define (sum-gradients sched #:! src-names #:! dst-names #:matrix mat)
  (define n-segments (vector-length dst-names))
  (define data-list
    (for/list ([(start end) (in-matrix-segments mat n-segments)]
               [dst-name (in-vector dst-names)])
      (remote-call (sum-gradients-segment #:start start
                                          #:end end
                                          #:src-names src-names
                                          #:dst-name dst-name))))
  ;; No `#:after-stop` since the workers update the shared memory.
  (server-start sched #:data-list data-list #:process-result void))

;==================================;
;=== Replay sequence of actions ===;
;==================================;

;; Replay a sequence of action by running the search algorithms, but skipping all nodes that are not
;; on the solution path.
;; NOTICE: FAILS if an additional wrapper modifies the probabilities!
;; This wrapper needs to be at the top level
(define (wrap-get-p-acts+log-ut/replay #:! act-seq #:! get-p-acts+log-ut)
  ;; Wraps `get-p-acts+log-ut` to set all probabilities outside the solution path to 0.
  ;; The search will skip these nodes.
  (define (get-p-acts+log-ut2 state nd)
    (define-values (p-acts log-ut) (get-p-acts+log-ut state nd))
    (define depth (node-depth nd))
    (define act (fxvector-ref act-seq depth))
    (define new-p-acts
      (for/flvector #:length (flvector-length p-acts)
        ([a (in-naturals)]
         [p (in-flvector p-acts)])
        ;; Setting actions to 0 means they are skipped during the search
        (if (= a act) p 0.)))
    (values new-p-acts log-ut))

  get-p-acts+log-ut2)

(define (root-lts-replay dom state #:! get-p-acts+log-ut #:! act-seq #:! collect)
  (root-lts dom state
            #:max-visits (+ 1 (fxvector-length act-seq))
            #:pruning? #false ; no need
            #:wt-robust? #false ; no need, and would be inaccurate anyway
            #:result-collect collect
            #:get-p-acts+log-ut
            ;; Only actions of act-seq are played
            (wrap-get-p-acts+log-ut/replay
             #:act-seq act-seq
             #:get-p-acts+log-ut get-p-acts+log-ut)))

;============================================================;
;=== Search and collect new contexts or collect gradients ===;
;============================================================;

(define (box+! &b delta)
  (set-box! &b (+ (unbox &b) delta)))

;; √LTS: Gradient collection in the whole search tree: LSE_{t<T} ln u_t
;; The callback receives log-ut (the unclipped rerooter log-potential directly from the CDB predictor).
;; The p-acts are also prior to a potential wrapper.
;;
;; NOTICE[Slack Factor]: In case we use a slack factor > 1, we need to make sure that we collect the
;; negative-example gradients *only* up to finding the corresponding solution!
;; This is enforced in search-and-learn-server.rkt which sends max-visits only up to the corresponding
;; solution step.
(define (ctx-callback/negative-examples cdb
                                        #:! dom
                                        #:! soft-pruning?
                                        #:! rerooter-gradient
                                        #:! βw-depth-grad-box
                                        #:! problem-weight
                                        #:! solution-log-u<T)
  (define grad-ptr (and rerooter-gradient (shm-ptr rerooter-gradient)))
  (define grad-len (if rerooter-gradient (shm-flvector-length rerooter-gradient) 0))
  (define dom-key-proc (and soft-pruning? (domain-get-visited-key dom)))
  (assert (if soft-pruning? dom-key-proc #t))
  (define obs-counts (and soft-pruning? (make-hash)))
  (define-ctx-callback (ctx-callback #:ctxs _ctxs
                                     #:rows rows
                                     #:n-selected-rows n-selected-rows
                                     #:domain-state domain-state
                                     #:nd nd
                                     #:p-acts _p-acts
                                     #:log-ut log-ut)
    ;; For L_- = ln ∑_{j < T} u_j^eff where log-u1 = 0 at root (d = 0) and
    ;; eff-log-uj = sum-βj - lnBtrain - βw-depth ln(d_j) (- ln(q_j) under soft-pruning?) for d_j >= 1:
    ;; ∂L_-/∂(log-uj) = u_j^eff / U_<T^eff = exp(eff-log-uj - solution-log-u<T) for d_j >= 1, and 0 at d = 0.
    (define log-qt
      (cond [soft-pruning?
             (define okey (dom-key-proc domain-state))
             (assert okey)
             (hash-update! obs-counts okey add1 0)
             (fllog (fx->fl (hash-ref obs-counts okey)))]
            [else 0.]))
    (define depth (node-depth nd))
    (define eff-log-ut (fl- log-ut log-qt))
    (define δ1
      (if (fx= depth 0)
          0.0
          (fl* problem-weight (flexp (fl- eff-log-ut solution-log-u<T)))))
    (when (and βw-depth-grad-box (> depth 0))
      (box+! βw-depth-grad-box (fl- (fl* δ1 (fllog (fx->fl depth))))))
    (when (> n-selected-rows 0)
      (assert grad-ptr)
      (define rc (add_to_rows grad-ptr grad-len (flvector->cpointer rows) n-selected-rows δ1))
      (assert (= rc 0) rc grad-len n-selected-rows)))

  ctx-callback)

;; √LTS: Positive-example policy + rerooter gradient along the solution path:
;;   LSEα_{nt ≺ nT} -ln(vt πt)
;; To be used with root-lts-replay so that only the solution path is visited.
(define (ctx-callback/positive-examples #:! cdb
                                        #:! problem-idx
                                        #:! rerooter-gradient
                                        #:! policy-gradient
                                        #:! βw-depth-grad-box
                                        #:! act-seq
                                        #:! grad-factor
                                        #:! p-act-seq
                                        #:! vt-seq
                                        #:! raw-vt-seq)
  (define d* (fxvector-length act-seq))
  (assert (and p-act-seq  (= d* (flvector-length p-act-seq))))
  (assert (and vt-seq     (= d* (flvector-length vt-seq))))
  (assert (and raw-vt-seq (= d* (flvector-length raw-vt-seq))))
  (define policy-n-cols (CDB-policy-n-cols cdb))
  (define-fast-shm-flvector+= rerooter-grad+= rerooter-gradient)
  (define-fast-shm-flvector+=   policy-grad+=   policy-gradient)

  ;; Step weights α_d along the solution trajectory via all-ancestors LSE softmax
  ;; with τ = 1 / ln(A): z_d = -τ * ln(vt_d * p-act_d), α_d = softmax(z)_d.
  (define α-seq
    (and (> d* 0)
         (let ([τ (fl/ 1.0 (fllog (fx->fl policy-n-cols)))])
           (flvector-softmax!
            (for/flvector #:length d* ([p-act (in-flvector p-act-seq)]
                                       [vt    (in-flvector vt-seq)]
                                       [d     (in-naturals)])
              (define z (fl- (fl* τ (fl+ (fllog vt) (fllog p-act)))))
              (assert (rational? z) z problem-idx d d* (fxvector-ref act-seq d) vt p-act τ)
              z)))))

  (define-ctx-callback (ctx-callback #:ctxs _ctxs ; all contexts for the node nd
                                     #:rows rows ; only known context rows
                                     #:n-selected-rows n-selected-rows ; number of known rows
                                     #:domain-state _domain-state
                                     #:nd nd
                                     #:p-acts p-acts
                                     #:log-ut _log-ut-replay)
    (define depth (node-depth nd))
    (define step-weight (flvector-ref α-seq depth))

    ;; Under soft-pruning?, vt = raw-vt / qt, so ∂(-ln vt)/∂(log-ut) = ∂(-ln raw-vt)/∂(log-ut) = -(1 - raw-vt)
    ;; (and 0 at root d = 0), weighted by α_d:
    (define δ1
      (cond [(fx= depth 0) 0.0]
            [else
             (define raw-vt (flvector-ref raw-vt-seq depth))
             (fl* (fl- step-weight)
                  grad-factor
                  (fl- 1.0 raw-vt))]))

    (define πfactor (fl* step-weight grad-factor))
    (define -πfactor (fl- πfactor))
    (when (and βw-depth-grad-box (> depth 0))
      (box+! βw-depth-grad-box (fl- (fl* δ1 (fllog (fx->fl depth))))))
    ;; Update the gradients along the solution path
    (unless (CDB-empty? cdb) ; same for policy
      (for ([row (in-flvector rows 0 n-selected-rows)]) ; only for the contexts known during the search
        (define r (fl->fx row))
        ;; Rerooter
        (rerooter-grad+= r δ1)
        ;; Policy, log-loss (aka cross-entropy)
        (define act* (fxvector-ref act-seq depth))
        (define π-idx (* r policy-n-cols))
        (for ([p-act (in-flvector p-acts)]
              [idx (in-naturals π-idx)])
          ;; The gradient for context models is very simple:
          (policy-grad+= idx (fl* πfactor p-act)))
        ;; Correction for the gradient of selected action (sum of gradients over actions is 0):
        (policy-grad+= (fx+ π-idx act*) -πfactor))))

  ctx-callback)

;; LTS gradient collection.
;; Policy cross-entropy gradient for LTS along the solution path (unnormalized by length):
;; L_LTS = grad-factor * ∑_{d=0}^{d*-1} (-ln π(act*_d | s_d)).
;; To be used with root-lts-replay so that only the solution path is visited.
(define (ctx-callback/LTS #:! cdb
                          #:! policy-gradient
                          #:! act-seq
                          #:! grad-factor)
  (define policy-n-cols (CDB-policy-n-cols cdb))
  (define-fast-shm-flvector+= policy-grad+= policy-gradient)
  (define -grad-factor (fl- grad-factor))

  (define-ctx-callback (ctx-callback #:ctxs _ctxs ; all contexts for the node nd
                                     #:rows rows ; only known context rows
                                     #:n-selected-rows n-selected-rows ; number of known rows
                                     #:domain-state _domain-state
                                     #:nd nd
                                     #:p-acts p-acts
                                     #:log-ut _log-ut-replay)
    (unless (CDB-empty? cdb)
      (define depth (node-depth nd))
      (define act* (fxvector-ref act-seq depth))
      (for ([row (in-flvector rows 0 n-selected-rows)]) ; only for the contexts known during the search
        (define r (fl->fx row))
        (define π-idx (* r policy-n-cols))
        (for ([p-act (in-flvector p-acts)]
              [idx (in-naturals π-idx)])
          (policy-grad+= idx (fl* grad-factor p-act)))
        ;; Correction for the gradient of selected action (sum of gradients over actions is 0):
        (policy-grad+= (fx+ π-idx act*) -grad-factor))))

  ctx-callback)

;; To be used with root-lts-replay so that only the solution path is visited.
(define (ctx-callback/collect-new-contexts #:! cdb
                                           #:collect-ctxs-seq-in &ctxs-hashes)
  (define-ctx-callback (ctx-callback #:ctxs ctxs ; all contexts
                                     #:rows _rows ; only known context rows
                                     #:n-selected-rows n-selected-rows ; number of known rows
                                     #:domain-state _domain-state
                                     #:nd _nd
                                     #:p-acts _p-acts
                                     #:log-ut _log-ut)

    ;; Collect the *new* contexts
    (define n-ctxs (fxvector-length ctxs)) ;  = number of mutex sets
    (when (< n-selected-rows n-ctxs) ; at least some contexts are unknown
      (unless (unbox &ctxs-hashes)
        ;; First time we encounter new contexts on this solution path,
        ;; so we create the hashes for them.
        (set-box! &ctxs-hashes (build-vector n-ctxs (λ _ (make-hasheq)))))
      (define mutex-dicts (CDB-mutex-dicts cdb)) ; may be #f if first time we find a solution
      (for ([ctx          (in-fxvector ctxs)]
            [unknown-ctxs (in-vector (unbox &ctxs-hashes))]
            [i            (in-naturals)])
        (define known-ctxs (and mutex-dicts (vector-ref mutex-dicts i)))
        (unless (and mutex-dicts
                     (shm-fxhash-ref known-ctxs ctx))
          (hash-set! unknown-ctxs ctx #t)))))

  ctx-callback)

;; ==============================================================================
;; Gradient Collection (collect_gradients)
;; ==============================================================================
;;
;; Collects policy cross-entropy and rerooter loss gradients on solved problems.
;;
;; dom : domain?
;; state : state? according to (domain-state? dom)
;; problem-weight : Scaled difficulty weight = expansions(s0)^α / avg(expansions^α),
;;                  where α = expansions-power (*expansions-power*).
;; prev-act-seq : fxvector of solution actions found during mini-pass 0 (search).
;; prev-solution-iter : Search iterations taken to solve the problem.
;; prev-solution-log-u<T : Log-sum-exp of unclipped potentials ln U_<T at the solution node (or #f).
;; rerooter-gradient : Shared memory flvector for accumulated rerooter gradients.
;; policy-gradient : Shared memory flvector for accumulated policy gradients.
;;
;; Two-Pass Procedure:
;;   1. Tree Re-Search (Negative Examples):
;;      Re-runs root-lts up to prev-solution-iter with existing CDB contexts.
;;      Accumulates negative gradients on all visited states in the search tree:
;;      pushes down weights of unpromising / unselected branches.
;;   2. Solution Path Replay (Positive Examples):
;;      Traverses the solution trajectory (prev-act-seq):
;;      - Policy: Computes cross-entropy gradient pushing up probability of taken actions.
;;      - Rerooter: Computes gradient increasing rerooting weight vt on the solution path.
;;      Both gradients are multiplied by problem-weight to balance easy and hard instances.
(define (search+update-gradient! dom state
                                 #:! problem-idx
                                 #:! problem-weight ; gradient multiplier
                                 #:! prev-act-seq
                                 #:! prev-solution-iter
                                 #:! prev-solution-log-u<T
                                 #:! rerooter-gradient ; shm-flvector (or #f when lts? or mini-pass 0)
                                 #:! policy-gradient ; shm-flvector (or #f on mini-pass 0)
                                 #:! max-visits
                                 #:! visits-slack-factor
                                 #:! collect-contexts
                                 #:! cdb
                                 #:! policy-ε-mix
                                 #:! learn-βw-depth?
                                 #:! lts?
                                 #:! wt-robust?
                                 #:? [soft-pruning? #false]
                                 #:? [pruning? (not soft-pruning?)])

  ;; Update gradient only if we know we have a solution (so only on the second minipass),
  ;; otherwise we may just get the negative gradients, and if too many problems are unsolved this
  ;; only pushes all the weights down for no good reason.
  ;; We could instead collect the negative gradients in a secondary gradient matrix, but this would
  ;; double the memory and we would still need to sum the two gradient matrices after each example
  ;; which could be too costly in time.

  (define collect-gradients? (or rerooter-gradient policy-gradient))
  (define βw-depth-grad-box (and collect-gradients? (not lts?) learn-βw-depth? (box 0.0)))

  (when collect-gradients?
    (assert prev-act-seq)
    (assert problem-weight)
    (assert (= (CDB-policy-n-params cdb) (shm-flvector-length policy-gradient)))
    (unless lts?
      (assert (= (CDB-rerooter-n-params cdb) (shm-flvector-length rerooter-gradient)))
      (when (> (fxvector-length prev-act-seq) 0)
        (assert (and prev-solution-log-u<T (rational? prev-solution-log-u<T))))))

  ;;; Search with the current known contexts, and accumulate negative-example-gradients at all steps.
  ;;; New contexts found during the search are not used.
  ;;; New contexts on the solution path found during the search are also not used to calculate
  ;;; the gradient, but will be used to augment the cdb so as to be used on subsequent iterations.

  ;; Use the callback to update the gradient for negative examples during the search.
  (define (make-get-p-acts+log-ut #:! ctx-callback)
    (define cdb-get-p-acts+log-ut
      (CDB-predictor
       #:collect-contexts collect-contexts
       #:cdb cdb
       #:policy-ε-mix policy-ε-mix
       #:ctx-callback ctx-callback))
    (if lts?
        (lts-rerooter-wrapper cdb-get-p-acts+log-ut)
        cdb-get-p-acts+log-ut))

  ;; Under --lts (lts? = #t), Mini-pass 1 has no negative-example rerooter loss and only needs
  ;; the trajectory actions, so we skip the tree re-search and directly replay prev-act-seq.
  (define result
    (if (and collect-gradients? lts?)
        (list (cons 'status 'SOLVED)
              (cons 'act-seq prev-act-seq)
              (cons 'solution-iter prev-solution-iter))
        (root-lts dom state
                  #:max-visits (or prev-solution-iter max-visits) ; prev-solution-iter important for slack factor
                  #:visits-slack-factor (and (not prev-solution-iter) visits-slack-factor)
                  #:pruning? pruning?
                  #:soft-pruning? soft-pruning?
                  #:wt-robust? wt-robust?
                  #:result-collect '(act-seq p-act-seq vt-seq raw-vt-seq)
                  #:get-p-acts+log-ut
                  (make-get-p-acts+log-ut
                   #:ctx-callback
                   (and collect-gradients?
                        (not (CDB-empty? cdb))
                        (> (fxvector-length prev-act-seq) 0)
                        (ctx-callback/negative-examples cdb
                                                        #:dom dom
                                                        #:soft-pruning? soft-pruning?
                                                        #:rerooter-gradient rerooter-gradient
                                                        #:βw-depth-grad-box βw-depth-grad-box
                                                        #:problem-weight problem-weight
                                                        #:solution-log-u<T prev-solution-log-u<T))))))

  ;;; Now, replay to collect either new contexts or on-solution-path gradients

  (define-assoc ([act-seq #f] [p-act-seq #f] [vt-seq #f] [raw-vt-seq #f] [solution-iter #f]) result)

  ;; To make sure that the gradients are accurate, it is crucial to ensure that the search
  ;; during the second mini-pass visits the exact same nodes in the same order as during
  ;; the first mini-pass, up to the chosen solution. This also applies to pruning after a
  ;; first solution has been found if slack > 1.
  (when prev-act-seq
    (assert (= prev-solution-iter solution-iter) problem-idx prev-solution-iter solution-iter result)
    (assert (equal? prev-act-seq act-seq) problem-idx prev-act-seq result))

  ;; Replay solution path to collect contexts
  (define more-result
    (cond
      [collect-gradients? ; second mini-pass, collect trajectory gradients by replay.
       (assert act-seq)
       (define pos-callback
         (if lts?
             (ctx-callback/LTS
              #:cdb cdb
              #:policy-gradient policy-gradient
              #:act-seq act-seq
              #:grad-factor problem-weight)
             (ctx-callback/positive-examples
              #:cdb cdb
              #:problem-idx problem-idx
              #:rerooter-gradient rerooter-gradient
              #:policy-gradient policy-gradient
              #:βw-depth-grad-box βw-depth-grad-box
              #:act-seq act-seq
              #:p-act-seq p-act-seq
              #:vt-seq vt-seq
              #:raw-vt-seq raw-vt-seq
              #:grad-factor problem-weight)))

       (define replay-result
         (root-lts-replay
          dom state
          #:act-seq act-seq
          #:collect '(act-seq)
          #:get-p-acts+log-ut
          (make-get-p-acts+log-ut #:ctx-callback pos-callback)))

       (assert (result-solved? replay-result))
       (assert (equal? (dict-ref replay-result 'act-seq) act-seq))
       (list (cons 'new-ctxs #f)
             (cons 'βw-depth-grad (and βw-depth-grad-box (unbox βw-depth-grad-box)))
             (cons 'replay-time-ms  (dict-ref replay-result 'time-ms)))]

      [act-seq ; first mini-pass, pb solved, collect new contexts
       ;; Collect the new contexts in a box, containing a vector of n-mutex-sets hasheqs.
       (define &ctxs-hashes (box #f))
       (define replay-result
         (root-lts-replay
          dom state
          #:collect '(act-seq)
          #:act-seq act-seq
          #:get-p-acts+log-ut
          ;; Note: ctx-callback runs inside CDB-predictor before any outer wrapper,
          ;; so it observes the raw CDB policy and rerooter outputs.
          (make-get-p-acts+log-ut #:ctx-callback (ctx-callback/collect-new-contexts
                                                  #:cdb cdb
                                                  #:collect-ctxs-seq-in &ctxs-hashes))))

       (assert (result-solved? replay-result))
       (assert (equal? (dict-ref replay-result 'act-seq) act-seq))


       (define new-ctxs
         ;; Turn the vector of hashes into a vector of fxvectors for communication efficiency
         (let ([new-ctxs (unbox &ctxs-hashes)])
           (and new-ctxs
                (for/vector ([h (in-vector new-ctxs)])
                  (apply fxvector (hash-keys h))))))

       (list (cons 'new-ctxs       new-ctxs)
             (cons 'replay-time-ms (dict-ref replay-result 'time-ms)))]

      [else
       (list (cons 'new-ctxs       #f)
             (cons 'replay-time-ms #f))]))

  (append more-result result))
