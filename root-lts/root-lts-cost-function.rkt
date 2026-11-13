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

(require racket/flonum
         racket/fixnum
         racket/unsafe/ops
         racket/performance-hint
         define2)

(provide cfs-count
         lg_cost/update-cfs
         πs+ws->lg_costs
         empty-cfs)

;; ==============================================================================
;; root-lts-cost-function: Compact cost-function representation using flvectors
;; ==============================================================================
;;
;; Data structure for cost functions, with efficient provably-safe pruning, so that
;; the number of cost functions is O(1) in most cases (observed empirically; worst-case O(d)).
;;
;; Each cost function tracks three values for a subroot n_i and a descendant n_t:
;;   lg_w  : ln(w_i), log of the unnormalized rerooting weight
;;   d     : d(n_t) - d(n_i), relative depth
;;   lg_π  : log of cumulative path probability π(nt|ni)
;;
;; Cost d/π(ni ≺ nt) of a node n_t descending from a node n_i:
;;
;;   log d/π(ni ≺ nt) = log(d(nt) - d(ni)) - lg_π(nt|ni) - lg_wi
;;                    = log(d / (w × π))
;;
;; where d, w, π are as stored in the flvector of triples:
;;   [lg_w₁ d₁ lg_π₁  lg_w₂ d₂ lg_π₂ ...]

;; ============================================================================
;; --- Data Structure----------------------------------------------------------
;; ============================================================================

;; Let n_t be a node at depth t, and ni ≺ nt be an ancestor at depth di.
;;
;; The cost functions are maintained in a flvector of triplets:
;;
;; (flvector  n-cfs  wi  dt-di  π(nt|ni)  ... ... ...)
;;
;; where n-cfs ≤ length of the flvector.
;; Having a flvector that is slightly larger than needed allows for efficient
;; update without lists (GC). The length is the ideal length for the parent + 1, so it's never
;; much longer than needed.

(define STRIDE 3) ; fields per cost-fun: lg_wk, dt-dk, lg_π<nt¦nk>

;; Returns a new cfs flvector initialized with no cost function.
(define-inline (make-cfs n)
  (make-flvector (+ 1 (* n STRIDE)) 0.))

;; Shared empty flvector — used as the initial cfs value (replaces '()).
(define empty-cfs (make-cfs 0))

;; Number of cost functions in a cfs flvector.
(define-inline (cfs-count cfs)
  (fl->fx (unsafe-flvector-ref cfs 0)))

;; ============================================================================
;; --- Per-element inline operations ------------------------------------------
;; ============================================================================

;; Cost of a node: log(d / (w × π)) = log(d) - lg_π - lg_w
(define-inline (cf-lg_cost lg_w d lg_π)
  (fl- (fllog d) lg_π lg_w))

;; ============================================================================
;; Candidate Filtration & Fast c_√LTS Calculation
;; ============================================================================
;;
;; Single-pass update when given w_k and π(nt|nk) where nk is the parent of nt.
;; Computes the minimum cost among all active ancestor subroots:
;;   c_√LTS(n_t) = min_{n_i ≺ n_t} [ (d(n_t) - d(n_i)) / (w(n_i) * π(n_t | n_i)) ]
;;
;; Algorithmic guarantees:
;; - cfk = make-cost-fun(wk) is the new candidate cost function for the parent node nk.
;; - Walks existing candidates (sorted by ascending 1/wπ).
;; - Updates each surviving candidate with π<nt¦nk> and increments relative depth d += 1.
;; - Inserts cfk at the point where lg_1/wπk <= lg_1/wπi, pruning the tail (dominated candidates).
;; - Discards candidate cost functions that cannot improve the running minimum.
;; - Yields an empirical O(1) active candidates per node, keeping node expansion O(1).
;;
;; Note: Ordering by 1/(w_k π(n_t|n_k)) is equivalent to ordering by π(n_k)/w_k,
;; since 1/(w_k π(n_t|n_k)) = π(n_k) / (w_k * π(n_t)), and π(n_t) is identical for
;; all candidate ancestors of n_t.
;;
;; Returns: (values lg_min_cost new-cfs-flvector)
(define (lg_cost/update-cfs wk π<nt¦nk> cfs)

  (define n-cfs (cfs-count cfs))
  (define lg_wk (fllog wk))
  (define lg_π<nt¦nk> (fllog π<nt¦nk>))
  (define lg_1/wπk (fl- 0. lg_wk lg_π<nt¦nk>))

  ;; + 1 to ensure room for the new cost function.
  ;; It's likely that we will need fewer cost functions.
  (define new-cfs (make-cfs (+ 1 n-cfs)))

  ;; Go through the cost functions, discard those that will provably never give the minimum cost,
  ;; update the rest and maybe insert the new cost function.
  (let loop ([idx 0] [out-base 1] [out-count 0] [lg_cost-min +inf.0])
    (cond

      [(= idx n-cfs) ; At the end
       ;; Insert cfk in place and skip the tail
       ;; lg_1/wk is also the cost d/wπ from parent to child
       (define lg_ci lg_1/wπk)
       (cond
         [(fl<= lg_ci lg_cost-min) ; must be <=
          ;; Better cost: keep this element, and skip the tail
          (unsafe-flvector-set! new-cfs out-base lg_wk)
          (unsafe-flvector-set! new-cfs (+ out-base 1) 1.)
          (unsafe-flvector-set! new-cfs (+ out-base 2) lg_π<nt¦nk>)
          (unsafe-flvector-set! new-cfs 0 (fx->fl (+ out-count 1)))
          (values lg_ci new-cfs)]

         [else
          ;; Worse cost: discard cfk and also skip the tail, as their 1/wπ is worse, and their
          ;; costs are also necessarily worse than cfk.
          (unsafe-flvector-set! new-cfs 0 (fx->fl out-count))
          (values lg_cost-min new-cfs)])]

      [else
       ;; Get the current element and update it
       ;; Update: d += 1, lg_π += log(π)
       (define base (+ 1 (* idx STRIDE)))
       (define upd-lg_w (unsafe-flvector-ref cfs base))
       (define upd-d    (fl+ (unsafe-flvector-ref cfs (+ base 1)) 1.))
       (define upd-lg_π (fl+ (unsafe-flvector-ref cfs (+ base 2)) lg_π<nt¦nk>))

       (define lg_1/wπi (fl- 0. upd-lg_w upd-lg_π))
       (define lg_ci (fl+ (cf-lg_cost upd-lg_w upd-d upd-lg_π)))

       (cond
         ;; Should we insert cfk before this element?
         [(fl<= lg_1/wπk lg_1/wπi)
          ;; Skip the tail and insert cfk.
          ;; In the tail, their 1/wπ and their costs are necessarily worse than cfk.
          (loop n-cfs out-base out-count lg_cost-min)]

         ;; Does this element improve the running minimum?
         [(fl<= lg_ci lg_cost-min)
          ;; Better cost: keep this element.
          (unsafe-flvector-set! new-cfs out-base upd-lg_w)
          (unsafe-flvector-set! new-cfs (+ out-base 1) upd-d)
          (unsafe-flvector-set! new-cfs (+ out-base 2) upd-lg_π)
          (loop (+ idx 1) (+ out-base STRIDE) (+ out-count 1) lg_ci)]

         [else
          ;; Worse cost: discard.
          (loop (+ idx 1) out-base out-count lg_cost-min)])])))

;; ============================================================================
;; --- Utilities ---------------------------------------------------------------
;; ============================================================================

;; Returns the sequence of log-costs for √LTS for a given trajectory, *excluding* the root.
(define (πs+ws->lg_costs πs ws)
  (for/fold ([cfs empty-cfs]
             [lg_costs '()] #:result (reverse lg_costs))
            ([π<nt¦nk> (in-list πs)]
             [wk       (in-list ws)])
    (define-values (lg_ct new-cfs) (lg_cost/update-cfs wk π<nt¦nk> cfs))
    (values new-cfs (cons lg_ct lg_costs))))
