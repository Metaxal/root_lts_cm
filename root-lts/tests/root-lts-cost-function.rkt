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

(require rackunit
         racket/flonum
         racket/list
         "../root-lts-cost-function.rkt"
         "../flonum.rkt")

;; ============================================================================
;; Test suite: root-lts-cost-function.rkt
;; ============================================================================
;;
;; Verifies that the pruning in lg_cost/update-cfs produces the same lg_cost
;; as the ground-truth formula computed naively from the definition:
;;
;;   cost(n_t) = min_{n_k ≺ n_t} [d(n_t) - d(n_k)] × π(n_k) / [w_k × π(n_t)]
;;
;; where:
;;   d(n_t) - d(n_k) : depth from ancestor n_k to current n_t
;;   w_k             : rerooting weight at step k
;;   π(n_t) / π(n_k) : path probability from n_k to n_t
;;
;; The pruning removes cost functions that are provably dominated for ALL
;; descendants, not just the current node. The key invariant:
;;   If 1/(w_i × π(n_t|n_i)) ≥ 1/(w_j × π(n_t|n_j))
;;   and cost_i(n_t) ≥ cost_j(n_t)
;;   then cost_i(n) ≥ cost_j(n) for all descendants n of n_t.
;; So cost function i can be safely discarded.

(define epsilon 1e-6)

;; ============================================================================
;; Ground-truth naive computation (no pruning, no incrementality)
;; ============================================================================
;;
;; Given the full trajectory (πs, ws), compute the lg_cost at each step
;; by brute-force minimization over all ancestors.
;; The root is excluded.
;;
;; This directly implements the mathematical definition.
(define (naive-lg_costs πs ws)
  (define w-vec (apply flvector ws))
  (define (@w t) (flvector-ref w-vec t))

  ;; lg_πpath[t] is the path log probability at depth t, and t=0 is the root (lg_πpath[0] = 0)
  (define lg_πpath (flvector-cumulative! (apply flvector (map log (cons 1. πs)))))
  (define (@lg_πpath t) (flvector-ref lg_πpath t))

  (define D (flvector-length lg_πpath))

  (define (lg_cost_nk<nt k t)
    (- (+ (log (- t k)) (@lg_πpath k))
       (+ (log (@w k))  (@lg_πpath t))))

  (define (lg_cost_nt t)
    (for/fold ([c +inf.0])
              ([k (in-range t)]) ; t excluded
      (min c (lg_cost_nk<nt k t))))

  (for/list ([t (in-range 1 D)])
    (lg_cost_nt t)))

;; ============================================================================
;; Cross-validation: pruned vs naive
;; ============================================================================

;; Step-by-step comparison of pruned lg_cost/update-cfs against naive.
(define-check (test-pruned-vs-naive πs ws label)
  (define expected (naive-lg_costs πs ws))
  (for/fold ([cfs empty-cfs])
            ([π<nt¦nk> (in-list πs)]
             [wk       (in-list ws)]
             [expected-cost (in-list expected)]
             [i (in-naturals)])
    (define-values (lg_ct new-cfs) (lg_cost/update-cfs wk π<nt¦nk> cfs))
    (unless (or (= lg_ct expected-cost) ; +inf.0
                (<= (abs (- lg_ct expected-cost)) epsilon)) ; doesn't check +inf.0
      (fail-check
       (format "~apruned vs naive mismatch at step ~a: pruned=~a naive=~a\n  πs=~a\n  ws=~a"
               label i lg_ct expected-cost πs ws)))
    new-cfs))

;; ============================================================================
;; 1. Hand-computed examples
;; ============================================================================

;; Single step: cost = log(1) - log(π) - log(w) = -log(wπ)
(test-pruned-vs-naive '(0.5) '(1.) "single-step: ")
(test-pruned-vs-naive '(0.5) '(2.) "single-step w=2: ")

;; Two steps, uniform weights → second step has two ancestors
(test-pruned-vs-naive '(0.5 0.5) '(1. 1.) "two-steps uniform: ")

;; Three steps, only root has weight → all costs use root's cost function
(test-pruned-vs-naive '(1. 1. 1.) '(1. 0. 0.) "root-weight-only π=1: ")
(test-pruned-vs-naive '(0.5 0.5 0.5) '(1. 0. 0.) "root-weight-only π=0.5: ")

;; Six steps with mid-sequence rerooting weight
(test-pruned-vs-naive '(1. 1. 1. 1. 1. 1.) '(1. 0. 0. 1. 0. 0.)
                      "two-reroots π=1: ")
(test-pruned-vs-naive '(0.5 0.5 0.5 0.5 0.5 0.5) '(1. 0. 0. 2. 0. 0.)
                      "two-reroots π=0.5 w2=2: ")

;; ============================================================================
;; 2. πs+ws->lg_costs consistency
;; ============================================================================

(let ()
  (define (check-lg_costs-match πs ws)
    (define via-utility (πs+ws->lg_costs πs ws))
    (define via-naive   (naive-lg_costs πs ws))
    (check-equal? (length via-utility) (length via-naive))
    (for ([u (in-list via-utility)]
          [n (in-list via-naive)]
          [i (in-naturals)])
      (check-within u n epsilon
                    (format "πs+ws->lg_costs vs naive mismatch at ~a" i))))

  (check-lg_costs-match '(1. 1. 1.) '(1. 0. 0.))
  (check-lg_costs-match '(0.5 0.5 0.5) '(1. 0. 0.))
  (check-lg_costs-match '(0.5 0.5) '(1. 1.))
  (check-lg_costs-match '(1. 1. 1. 1. 1. 1.) '(1. 0. 0. 1. 0. 0.))
  (check-lg_costs-match '(0.5 0.5 0.5 0.5 0.5 0.5) '(1. 0. 0. 2. 0. 0.)))

;; ============================================================================
;; 3. Crafted edge cases for pruning correctness
;; ============================================================================

;; 3a. Decaying weights: w_k ~ 1/(k+1)
;; Each ancestor has a different weight, so many cost functions survive pruning.
;; This is the hardest case for the pruner.
(test-pruned-vs-naive
 (build-list 50 (λ (_) 0.5))
 (build-list 50 (λ (i) (/ 1. (+ 1. i))))
 "decaying-1/d: ")

;; 3b. Exponentially decaying weights
(test-pruned-vs-naive
 (build-list 50 (λ (_) 0.5))
 (build-list 50 (λ (i) (+ 0. (expt 0.9 i))))
 "exp-decay: ")

;; 3c. Increasing weights (later ancestors dominate)
(test-pruned-vs-naive
 (build-list 30 (λ (_) 0.5))
 (build-list 30 (λ (i) (+ 0.01 (* 0.1 i))))
 "increasing-w: ")

;; 3d. Alternating high/low weights — stress-tests insertion/pruning logic
(test-pruned-vs-naive
 (build-list 30 (λ (_) (+ 0.1 (* 0.8 (random)))))
 (build-list 30 (λ (i) (if (even? i) 1. 0.001)))
 "alternating-w: ")

;; 3e. Very small probabilities (large 1/π)
(test-pruned-vs-naive
 '(0.001 0.001 0.001) '(1. 1. 1.)
 "tiny-π: ")

;; 3f. Very large weights
(test-pruned-vs-naive
 '(0.5 0.5 0.5) '(1000. 1000. 1000.)
 "large-w: ")

;; 3g. All probabilities = 1 (no path probability penalty)
(test-pruned-vs-naive
 '(1. 1. 1. 1. 1.) '(1. 0.5 0.2 0.1 0.05)
 "π=1: ")

;; 3h. Single rerooting at the end of a long chain
(test-pruned-vs-naive
 (build-list 20 (λ (_) 0.3))
 (append (make-list 19 0.) '(1.))
 "late-reroot: ")

;; 3i. Periodic rerooting every K steps
(test-pruned-vs-naive
 (build-list 40 (λ (_) 0.5))
 (build-list 40 (λ (i) (if (= 0 (modulo i 5)) 1. 0.)))
 "periodic-reroot: ")

;; 3j. Weights following harmonic series (many distinct cost functions)
(test-pruned-vs-naive
 (build-list 80 (λ (_) 0.7))
 (build-list 80 (λ (i) (/ 1. (+ 1. i))))
 "harmonic-w-long: ")

;; 3k. Weights that create false pruning opportunities
;; High weight early, then low, then high again — second high weight
;; should NOT have been pruned by the first.
(test-pruned-vs-naive
 '(0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5)
 '(10. 0. 0. 0. 0. 0. 0. 0. 0. 10.)
 "bookend-weights: ")

;; ============================================================================
;; 4. Random testing (100 × up to 100 steps)
;; ============================================================================

(for ([trial 100])
  (define D (+ 2 (random 99)))
  (define πs (build-list D (λ (_) (+ 0.001 (* 0.998 (random))))))
  (define ws (build-list D (λ (_) (random))))
  (test-pruned-vs-naive πs ws (format "random-~a: " trial)))

;; Random with decaying weights specifically
(for ([trial 50])
  (define D (+ 2 (random 99)))
  (define πs (build-list D (λ (_) (+ 0.01 (* 0.98 (random))))))
  (define ws (build-list D (λ (i) (/ (+ 0.001 (random)) (+ 1. i)))))
  (test-pruned-vs-naive πs ws (format "random-decay-~a: " trial)))

;; Random with sparse weights (many zeros)
(for ([trial 50])
  (define D (+ 5 (random 95)))
  (define πs (build-list D (λ (_) (+ 0.01 (* 0.98 (random))))))
  (define ws (build-list D (λ (_) (if (< (random) 0.8) 0. (+ 0.001 (random))))))
  ;; Ensure at least the first weight is positive
  (define ws* (cons (+ 0.001 (random)) (rest ws)))
  (test-pruned-vs-naive πs ws* (format "random-sparse-~a: " trial)))

;; ============================================================================
;; 5. Stress test: long trajectory
;; ============================================================================

(test-pruned-vs-naive
 (build-list 500 (λ (_) (+ 0.01 (* 0.98 (random)))))
 (build-list 500 (λ (_) (+ 0.001 (random))))
 "stress-500: ")

;; ============================================================================
;; 6. cfs-count consistency
;; ============================================================================

(check-equal? (cfs-count empty-cfs) 0)

(let ()
  (define-values (_ cfs1) (lg_cost/update-cfs 1. 0.5 empty-cfs))
  (check-equal? (cfs-count cfs1) 1)

  (define-values (_2 cfs2) (lg_cost/update-cfs 0.5 0.5 cfs1))
  (check-true (>= (cfs-count cfs2) 1)))

;; ============================================================================
;; 7. Pruning actually prunes (sanity: fewer cfs than the naive count)
;; ============================================================================

(let ()
  ;; With all non-zero weights and 50 steps, the naive version keeps all 50.
  ;; The pruned version should keep far fewer.
  (define D 50)
  (define πs (make-list D 0.5))
  (define ws (make-list D 1.))
  (define-values (_cost final-cfs)
    (for/fold ([last-cost 0.]
               [cfs empty-cfs])
              ([π (in-list πs)]
               [w (in-list ws)])
      (lg_cost/update-cfs w π cfs)))
  ;; With uniform weights and probabilities, the newest cost function
  ;; always dominates (smallest d and largest w×π), so only 1 should survive.
  (check-true (<= (cfs-count final-cfs) 3)
              (format "Expected aggressive pruning, got ~a cfs" (cfs-count final-cfs))))

