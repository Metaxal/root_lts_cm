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

(require data/heap/unsafe ;; no contracts
         racket/dict
         racket/fixnum
         racket/flonum
         "from-lts-cm/misc.rkt"
         "domain.rkt"
         "collector.rkt"
         "root-lts-cost-function.rkt"
         define2/struct2
         (only-in "flonum.rkt" flvector-sum lg+ flsigmoid nan?)
         define2)

(provide (struct-out node)
         (struct-out node-ext)
         node/kw
         make-root-node
         make-mock-node
         node-root?
         make-get-p-acts+log-ut
         root-lts
         result-solved?)

;; Same as in lts-cm/bfs
(define (result-solved? result)
  (unless (dict? result)
    (raise-argument-error 'result-solved? "dict?" result))
  (eq? 'SOLVED (dict-ref result 'status)))

(define valid-result-collect-keys
  '(act-seq step-seq wt-seq vt-seq raw-vt-seq w<t-seq v<t-seq p-act-seq lg_cost-seq))

;; Collects values up the ancestor path, from the leaf to the root.
;; leaf: node?
;; f: node? -> any/c
;; make-collector: collector?
;; fx? : whether collecting fixnums (default: flonums)
(define (path-collect leaf f #:? [skip-root? #f] #:? [skip-leaf? #f] #:? [fx? #f])
  (define len (max 0 (+ (node-depth leaf) 1 (if skip-root? -1 0) (if skip-leaf? -1 0))))
  (define collect (if fx?
                      (make-reverse-fxvector-collector len)
                      (make-reverse-flvector-collector len)))
  (let loop ([nd leaf]) ; start at the leaf, walk toward the root
    (define parent (node-ext-parent nd))
    (unless (or (and skip-leaf? (eq? nd leaf))
                (and skip-root? (not parent)))
      (collect (f nd)))
    (if parent
        (loop parent)
        (collect))))


;***************************************************************************************;
;****                              √LTS Algorithm                                   ****;
;***************************************************************************************;

;; parent-state: domain state before taking `act` (set to #f after expansion to save memory).
;; depth: depth of the node.
;; act: action applied to parent-state to give the current domain state (#f at the root).
;; lg_cost: log of cost of the node. Minimum cost among the candidate cost functions,
;;   and is NOT usually monotone increasing.
;; cfs: Filtered flvector of candidate cost functions rooted in the ancestors of the node.
;; step: search step at which the node is visited.
(struct2 node ([parent-state #:mutable]
               depth
               act
               lg_cost
               cfs
               [step #:mutable])
         #:transparent)

;; Extended node fields retained when `result-collect` is non-#f:
;; parent: parent node, or #f for the root.
;; p-act: probability of the action conditional on the parent.
;; w<t: cumulative rerooting weight over the search tree before visiting n_t.
;; wt: rerooting weight of the node (known only upon visit).
;; vt: pre-robust rerooting weight of the node (after soft-pruning, if any).
;; raw-vt: pre-soft-pruning pre-robust rerooting weight σ(log-ut) (1.0 at root).
;; v<t: cumulative pre-robust weight over the search tree before visiting n_t.
(struct2 node-ext node (parent
                        p-act
                        [w<t #:mutable]
                        [wt #:mutable]
                        [vt #:mutable]
                        [raw-vt #:mutable]
                        [v<t #:mutable])
         #:transparent)

(define (node-root? nd)
  (= 0 (node-depth nd)))

;================;
;=== Root-LTS ===;
;================;

(define (node<? n1 n2)
  (fl<= (node-lg_cost n1)
        (node-lg_cost n2)))

;; User helper.
;; Returns a get-p-acts+log-ut function for root-lts from two separate functions.
(define ((make-get-p-acts+log-ut get-p-acts get-log-ut) domain-state nd)
  (define p-acts (get-p-acts domain-state nd))
  (define log-ut (get-log-ut domain-state nd))
  (values p-acts log-ut))

(define (make-root-node root-state)
  (node-ext/kw
   (node/kw #:parent-state root-state
              #:depth 0
              #:act #f
              #:lg_cost (fllog 0.)
              #:cfs empty-cfs
              #:step 1)
   #:parent #f
   #:p-act #f ; mockup, not used
   #:wt #f
   #:w<t #f
   #:vt #f
   #:raw-vt #f
   #:v<t #f))

;; Not used by the search, but useful for replaying for example.
;; Note: `node` stores `parent-state` (the state before `last-action`, equal to `state` at depth 0).
(define (make-mock-node #:state state
                        #:? [parent-state state]
                        #:? [last-action #f]
                        #:? [depth 0]
                        #:? [step 1])
  (node/kw #:parent-state parent-state
           #:depth depth
           #:act last-action
           #:cfs empty-cfs
           #:lg_cost (fllog 0.)
           #:step step))

;; ==============================================================================
;; Best-First Search with Visit Slack (Root-LTS)
;; ==============================================================================
;;
;; dom: domain?
;; root-state: (domain-state? dom)
;; get-p-acts+log-ut : state × search_node -> flvector? flonum?
;;   Predictor function returning action probabilities π(·|s)
;;   and unclipped rerooter log-potential log-ut = ln u_t.
;;   See also `make-get-p-acts+log-ut`.
;; max-visits: Maximum search steps (node visits) budget V_max.
;; wt-robust?: If true, normalizes rerooting weight wt = vt / v≤t (robust weighting).
;; pruning?: If true (default when soft-pruning? is #f), prunes duplicate states via domain visited keys.
;; soft-pruning?: If true (implies pruning?=#f by default), dampens pre-robust rerooting weights by
;;   multiplicity vt' = vt / qt(s_hat) on duplicate domain-get-visited-key visits.
;; result-collect: (or/c #f #t (listof symbol?))
;;   If #f, long results are not collected.
;;   If #t, all long results are collected.
;;   Otherwise, only the specified keys are collected.
;; visits-slack-factor: α_slack (≥ 1.0). Once a solution is found at iteration
;;   V_first, search continues until visits ≥ V_first * α_slack to search for
;;   shorter solutions, pruning any nodes with depth ≥ current best solution depth.
;;
;; Search Procedure (Algorithm 1):
;;   1. Initialize priority queue Q with root node (cost = 0).
;;   2. While Q is not empty and visits < max-visits:
;;      a. Pop node n_t with minimum cost c_√LTS(n_t) (stored in lg_cost).
;;      b. If n_t is solved, record V_first and continue search under visit slack
;;         until visits ≥ V_first * α_slack to find shorter paths.
;;      c. Predict policy π(·|s) and log-potential log-ut.
;;      d. Compute pre-robust vt = σ(log-ut) (1.0 at root) and robust wt = vt / v≤t (or vt).
;;      e. Expand children c_i: filter/update candidate cost functions via
;;         Algorithm 2 (lg_cost/update-cfs) and insert c_i into Q.
(define (root-lts dom root-state
                  #:! get-p-acts+log-ut
                  #:! max-visits
                  #:! wt-robust?
                  #:? [soft-pruning? #false]
                  #:? [pruning? (not soft-pruning?)]
                  #:? [result-collect #true]
                  #:? [visits-slack-factor 1.])
  (assert (domain? dom))
  (assert (exact-positive-integer? max-visits) max-visits)
  (assert (or (not visits-slack-factor)
              (and (real? visits-slack-factor) (>= visits-slack-factor 1.0)))
          visits-slack-factor)
  (unless (or (boolean? result-collect)
              (and (list? result-collect)
                   (for/and ([k (in-list result-collect)])
                     (and (memq k valid-result-collect-keys) #t))))
    (error 'root-lts
           "Invalid result-collect ~v; expected #f, #t, or a list of symbols from ~v"
           result-collect valid-result-collect-keys))
  (unless (boolean? soft-pruning?)
    (error 'root-lts "Expected boolean for soft-pruning?, got: ~v" soft-pruning?))
  (when (and pruning? soft-pruning?)
    (error 'root-lts "Cannot enable both pruning? and soft-pruning?"))

  (define state?        (domain-state? dom))
  (define dom-n-actions (domain-n-actions dom))
  (define transition    (domain-transition dom))
  (define solved?       (domain-solved? dom))
  (define dom-key-proc (domain-get-visited-key dom))
  (when (and soft-pruning? (not dom-key-proc))
    (error 'root-lts "soft-pruning?=#t requires domain-get-visited-key to be defined on domain ~v" dom))
  (define get-visited-key (and pruning? dom-key-proc))
  (define visited-hash (and get-visited-key (make-hash)))
  (define obs-counts (and soft-pruning? (make-hash)))

  (assert (state? root-state) dom)

  (define root (make-root-node root-state))
  (define iter 0)
  (define heap (make-heap node<?))
  (heap-add! heap root)
  (define v1 #f)
  (define w1 #f)
  (define v<t 0.)
  (define w<t 0.)
  (define log-u<t -inf.0)
  (define n-skipped 0)
  (define start (current-milliseconds))

  (define n-cfs 0)

  (define (make-result status #:solution-node [nd #f])
    ;; Override the status if there is a solution
    (when nd (set! status 'SOLVED))
    (define (collect? key)
      (and (node? nd) ; = result-solved?
           result-collect
           (or (eq? result-collect #true)
               (memq key result-collect))))
    (define (collect key-sym key-proc #:? skip-root? #:? skip-leaf? #:? fx?)
      (cons key-sym
            (and (collect? key-sym)
                 (path-collect nd key-proc
                               #:skip-root? skip-root? #:skip-leaf? skip-leaf? #:fx? fx?))))

    (let* ([nd (and (node? nd) nd)])
      (list (cons 'status status)
            ;; Note about the various `…-seq`:
            ;;   * Each `seq` is collected on-demand, see `result-collect`.
            ;;   * All seq are about the solution path
            ;;   * All seq are of the same length = (depth nd)   (and depth root = 0)
            ;;   * For element of index i in each seq, the node nt is visited:
            ;;     * wt: rerooting weight of nt
            ;;     * vt: pre-robust weight of nt
            ;;     * w<t: cumulative rerooting weight before visiting Child(nt)
            ;;     * v<t: cumulative pre-robust weight before visiting Child(nt)
            ;;     * act: action taken in node nt, to reach the child of nt
            ;;     * p-act: probability of the action
            ;;     * step: visit step of the CHILD of nt (on the solution path)
            ;;   * step-seq excludes the root, but the step of the root is always 1.
            ;;   * (last step-seq) = iter
            ;;   * (first wt-seq) = w1 (rerooting weight of the root)
            ;;   * (last wt-seq) = rerooting weight of the parent of the leaf
            (collect 'act-seq           node-act       #:skip-root? #t #:fx? #t) ; act is from the parent to the node (not the action taken at the node)
            (collect 'step-seq          node-step      #:skip-root? #t #:fx? #t)
            (collect 'wt-seq            node-ext-wt     #:skip-leaf? #t) ; starts at the root, ends before leaf
            (collect 'vt-seq            node-ext-vt     #:skip-leaf? #t) ; starts at the root, ends before leaf
            (collect 'raw-vt-seq        node-ext-raw-vt #:skip-leaf? #t) ; pre-soft-pruning vt, starts at the root, ends before leaf
            (collect 'w<t-seq           node-ext-w<t    #:skip-root? #t) ; starts at the first child, ends on leaf
            (collect 'v<t-seq           node-ext-v<t   #:skip-root? #t) ; starts at the first child, ends on leaf

            (collect 'p-act-seq   node-ext-p-act   #:skip-root? #t)
            (collect 'lg_cost-seq node-lg_cost #:skip-root? #t)
            (cons 'first-solution-depth first-solution-depth)
            (cons 'first-solution-iter  first-solution-iter) ; may be < iter if slack > 1
            ;; NOTICE: The following stats are on the whole search until the end, NOT at the point
            ;; where the returned solution node is visited.
            ;; This is when slack > 1.
            (cons 'depth (and nd (node-depth nd))) ; solution-depth
            (cons 'solution-iter solution-iter) ; step where the returned solution node was visited
            (cons 'iter iter) ; Includes skipped/pruned nodes, ≥ expanded nodes. REDUNDANT.
            (cons 'visited iter)
            (cons 'expansions (- iter n-skipped))
            (cons 'n-skipped n-skipped) ; = pruned but visited (pulled from the queue)
            (cons 'visited-hash-count (and visited-hash (hash-count visited-hash)))
            (cons 'w1 w1)
            (cons 'w<T w<t)
            (cons 'v1 v1)
            (cons 'v<T v<t)
            (cons 'log-u<T log-u<t)
            (cons 'solution-log-u<T solution-log-u<T)
            (cons 'avg-n-cfs (/ (+ 1. n-cfs) 1. iter)) ; +1 as pseudo-count for the root. Average number of cost functions per node.
            (cons 'time-ms (- (current-milliseconds) start)))))

  (define solution #f)
  (define solution-depth #f)
  (define first-solution-iter #f)
  (define first-solution-depth #f)
  (define solution-iter #f)
  (define solution-log-u<T #f)

  (let loop ()
    (cond
      [(= 0 (heap-count heap))
       (if solution
           (make-result 'SOLVED #:solution-node solution)
           (make-result 'EMPTY-QUEUE))]
      [(and (not visits-slack-factor) (>= iter max-visits))
       (if solution
           (make-result 'SOLVED #:solution-node solution)
           (make-result 'STEP-LIMIT))]
      [(and (not solution) (>= iter max-visits)) ; make sure max_visits doesn't constraint the slack
       (make-result 'STEP-LIMIT)]
      [(and solution visits-slack-factor (>= iter (* first-solution-iter visits-slack-factor)))
       (make-result 'SOLVED #:solution-node solution)]
      [else
       (++ iter) ; = number of visited nodes = number of 'edges'
       (define nd (heap-min heap))
       (heap-remove-min! heap)

       (define depth (node-depth nd))

       (cond
         [(and solution (>= depth solution-depth)) ; with slack-factor > 1
          (++ n-skipped)
          (loop)] ; skip
         [else
          (define parent-state (node-parent-state nd))
          (define cfs          (node-cfs nd))
          (define act          (node-act nd))

          ;; Keep track of the average number of candidate cost functions maintained per node
          ;; (stored in element 0 of the `cfs` flvector).
          (+= n-cfs (cfs-count cfs))

          ;; Update the node info *before* checking for solution
          (set-node-step! nd iter)
          (when result-collect
            (set-node-ext-w<t! nd w<t)
            (set-node-ext-v<t! nd v<t))

          (define at-root? (= depth 0))

          (define state (if at-root?
                            parent-state
                            (transition parent-state act)))
          (define key (and get-visited-key (get-visited-key state)))
          (define visited? (and key (hash-ref visited-hash key #f)))

          (cond
            [visited?
             (++ n-skipped)
             (set-node-parent-state! nd #f) ; free up some memory
             (loop)] ; skip this node
            [(solved? state) ; implies depth < solution-depth due to depth pruning
             (unless solution
               (set! first-solution-iter iter)
               (set! first-solution-depth depth))
             (when (or (not solution) (< depth solution-depth))
               (set! solution nd)
               (set! solution-depth depth)
               (set! solution-iter iter)
               (set! solution-log-u<T log-u<t))
             (set-node-parent-state! nd #f) ; free up some memory
             (loop)] ; prune the children
            [else

             (when key (hash-set! visited-hash key nd))
             (define qt
               (and soft-pruning?
                    (let ([okey (dom-key-proc state)])
                      (unless okey
                        (error 'root-lts "domain get-visited-key returned #f with soft-pruning?=#t"))
                      (define q (+ 1 (hash-ref obs-counts okey 0)))
                      (hash-set! obs-counts okey q)
                      q)))

             (define-values (p-acts log-ut) (get-p-acts+log-ut state nd))
             (when dom-n-actions
               (assert (fx= (flvector-length p-acts) dom-n-actions) p-acts dom-n-actions))
             (assert (not (nan? log-ut)) log-ut p-acts)
             (define raw-vt
               (if at-root?
                   1.0
                   (flsigmoid log-ut)))
             (assert (<= 0. raw-vt) raw-vt log-ut p-acts) ; also catches nans
             (define-values (vt eff-log-ut)
               (if (or at-root? (not qt) (= qt 1))
                   (values raw-vt (if at-root? 0.0 log-ut))
                   (let ([fl-qt (fx->fl qt)])
                     (values (fl/ raw-vt fl-qt)
                             (fl- log-ut (fllog fl-qt))))))
             (define v≤t (fl+ v<t vt))
             (define wt (if wt-robust? (fl/ vt v≤t) vt))
             (set! v<t v≤t)
             (set! log-u<t (if at-root? 0.0 (lg+ log-u<t eff-log-ut)))
             (+= w<t wt)
             (when at-root? ; at the root
               (set! w1 wt)
               (set! v1 vt)
               (assert (> wt 0.) nd))

             ;; Notice: wt should be 0 if node is pruned, but *not* w<t (see above).
             (when result-collect
               (set-node-ext-wt! nd wt)
               (set-node-ext-vt! nd vt)
               (set-node-ext-raw-vt! nd raw-vt))

             ;; Check actions' probabilities sum to at most 1
             (assert (<= (flvector-sum p-acts) 1.00001) state p-acts iter)
             (set-node-parent-state! nd #f) ; free up some memory, after get-p-acts+log-ut

             ;; Node expansion
             (define next-depth (+ depth 1))
             (for ([act (in-naturals)]
                   [p-act (in-flvector p-acts)]
                   #:when (not (zero? p-act)))
               (assert (<= 0. p-act) p-act p-acts)

               ;; Calculate the cost of the child node, and update/filter the cost functions.
               (define-values (lg_costi child-cfs)
                 (lg_cost/update-cfs wt p-act cfs))

               (define child
                 (if result-collect
                     (node-ext #;parent-state state
                               #;depth        next-depth
                               #;act          act
                               #;lg_cost      lg_costi
                               #;cfs          child-cfs
                               #;step         0
                               #;parent       nd
                               #;p-act        p-act
                               #;w<t          #f
                               #;wt           #f
                               #;vt           #f
                               #;raw-vt       #f
                               #;v<t          #f)
                     (node #;parent-state state
                           #;depth        next-depth
                           #;act          act
                           #;lg_cost      lg_costi
                           #;cfs          child-cfs
                           #;step         0)))
               (heap-add! heap child))
             (loop)])])])))
