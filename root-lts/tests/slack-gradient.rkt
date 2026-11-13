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
         racket/dict
         racket/fixnum
         racket/flonum
         racket/sequence
         racket/list
         shm/shm-flvector
         "../domain.rkt"
         "../flonum.rkt"
         "../root-lts.rkt"
         "../cdb.rkt"
         "../search-and-learn.rkt"
         define2)

;; Every state maps to a single context (0) in 1 mutex set.
(define (collect-contexts state _nd collect!)
  (collect! 0))

;; Helper to run Pass 1 and Pass 2 on `dom` and check the iteration & gradient counts.
(define (run-slack-test label dom slack expected-neg-callbacks)
  (define max-visits 1000)
  (define lnBtrain (log (exact->inexact max-visits)))
  (define βw-depth 0.5)

  ;; Initialize a CDB with 1 context row and bias towards action 1 (p(0)=0.2, p(1)=0.8).
  (define cdb (make-empty-CDB 2 #:lnBtrain lnBtrain #:βw-depth βw-depth))
  (extend-CDB! cdb (vector (vector (fxvector 0))))
  (define πmat (CDB-policy-matrix cdb))
  (matrix-set! πmat 0 0 (log 0.2))
  (matrix-set! πmat 0 1 (log 0.8))

  ;; 1. Direct root-lts call collecting full step-seq and expanded nodes:
  (define expanded-step+d+log-ut '())
  (define-ctx-callback (cb #:ctxs _ctxs
                           #:rows _rows
                           #:n-selected-rows _n-selected-rows
                           #:domain-state _domain-state
                           #:nd nd
                           #:p-acts _p-acts
                           #:log-ut log-ut)
    (set! expanded-step+d+log-ut
          (cons (list (node-step nd) (node-depth nd) log-ut) expanded-step+d+log-ut)))
  (define direct-res
    (root-lts dom '()
              #:max-visits max-visits
              #:visits-slack-factor slack
              #:pruning? #f
              #:wt-robust? #t
              #:result-collect #t
              #:get-p-acts+log-ut
              (CDB-predictor #:collect-contexts collect-contexts
                             #:cdb cdb
                             #:policy-ε-mix 0.0
                             #:ctx-callback cb)))

  (define total-iter     (dict-ref direct-res 'iter))
  (define step-seq       (sequence->list (dict-ref direct-res 'step-seq)))
  (define true-sol-iter  (last step-seq)) ; The step at which the returned solution was visited

  ;; 2. Run Pass 1 and Pass 2 of search+update-gradient! (as done by server-utils.rkt):
  (define pass1-res
    (search+update-gradient! dom '()
                             #:problem-idx 0
                             #:problem-weight #f
                             #:prev-act-seq #f
                             #:prev-solution-iter #f
                             #:prev-solution-log-u<T #f
                             #:rerooter-gradient #f
                             #:policy-gradient #f
                             #:max-visits max-visits
                             #:visits-slack-factor slack
                             #:collect-contexts collect-contexts
                             #:cdb cdb
                             #:policy-ε-mix 0.0
                             #:learn-βw-depth? #t
                             #:lts-rerooter? #f
                             #:wt-robust? #t
                             #:pruning? #f))

  (define prev-sol-iter-passed (dict-ref pass1-res 'solution-iter))
  (define prev-sol-log-u<T     (dict-ref pass1-res 'solution-log-u<T))

  (define w-grad (make-gradient-vector (CDB-rerooter-matrix cdb)))
  (define π-grad (make-gradient-vector (CDB-policy-matrix cdb)))

  (define pass2-res
    (search+update-gradient! dom '()
                             #:problem-idx 0
                             #:problem-weight 1.0
                             #:prev-act-seq (dict-ref pass1-res 'act-seq)
                             #:prev-solution-iter prev-sol-iter-passed
                             #:prev-solution-log-u<T prev-sol-log-u<T
                             #:rerooter-gradient w-grad
                             #:policy-gradient π-grad
                             #:max-visits max-visits
                             #:visits-slack-factor slack
                             #:collect-contexts collect-contexts
                             #:cdb cdb
                             #:policy-ε-mix 0.0
                             #:learn-βw-depth? #t
                             #:lts-rerooter? #f
                             #:wt-robust? #t
                             #:pruning? #f))

  (define pass2-iter (dict-ref pass2-res 'iter))
  (define n-neg-callbacks
    (count (λ (step+d+log-ut) (<= (first step+d+log-ut) pass2-iter)) expanded-step+d+log-ut))

  ;; In Pass 2, every non-root expanded node adds negative gradient,
  ;; and non-root replay nodes add positive gradient.
  (define vt-seq (dict-ref pass2-res 'vt-seq))
  (define p-act-seq (dict-ref pass2-res 'p-act-seq))
  (define τ (/ 1.0 (log (domain-n-actions dom))))
  (define α-seq
    (flvector-normalize!
     (for/flvector #:length (flvector-length vt-seq)
       ([p-act (in-flvector p-act-seq)]
        [vt    (in-flvector vt-seq)])
       (expt (* vt p-act) (- τ)))))
  (define expected-pos-grad
    (for/sum ([vt (in-flvector vt-seq)]
              [α  (in-flvector α-seq)]
              [d  (in-naturals)]
              #:when (> d 0))
      (* (- α) (- 1.0 vt))))
  (define expected-neg-grad
    (for/sum ([step+d+log-ut (in-list expanded-step+d+log-ut)]
              #:when (and (<= (first step+d+log-ut) true-sol-iter)
                          (> (second step+d+log-ut) 0)))
      (define log-ut (third step+d+log-ut))
      (exp (- log-ut prev-sol-log-u<T))))
  (define neg-grad-accumulated (- (shm-flvector-ref w-grad 0) expected-pos-grad))

  (check-equal? prev-sol-iter-passed true-sol-iter
                (format "~a: prev-solution-iter should be the step where the solution was found" label))
  (check-equal? pass2-iter true-sol-iter
                (format "~a: Pass 2 should stop at true-sol-iter (~a), not at end of slack (~a)"
                        label true-sol-iter total-iter))
  (check-equal? n-neg-callbacks expected-neg-callbacks
                (format "~a: Negative gradients should only be accumulated up to true-sol-iter (~a)"
                        label true-sol-iter))
  (check-= neg-grad-accumulated expected-neg-grad 1e-12
           (format "~a: Accumulated negative gradient should match exact LSE gradient up to true-sol-iter"
                   label))

  (close-shm-flvector w-grad)
  (close-shm-flvector π-grad)
  (close-CDB cdb))

;; Case 1: Only one solution '(1 1 1) (depth 3, action sequence #fx(1 1 1)), found at step 5.
;; Prior to step 5, 4 nodes (steps 1..4) are expanded.
;; With slack = 3.0, no shorter solution is found, but during steps 6..15,
;; additional nodes are expanded during slack after the solution was already found at step 5!
(run-slack-test
 "Case 1: No shorter solution found during slack"
 (domain/kw #:state? list?
            #:n-actions 2
            #:transition (λ (state act) (cons act state))
            #:solved? (λ (state) (equal? state '(1 1 1))))
 3.0
 4)

;; Case 2: First solution '(1 1 1 1) (depth 4) found at step 6;
;; shorter solution '(0 1 1) (depth 3, action sequence #fx(1 1 0)) found at step 13;
;; slack ends at step 18 (6 * 3.0).
;; Prior to step 13, 9 nodes are expanded (steps 1..5 and 4 shallower nodes during steps 7..12).
;; After step 13 (steps 14..18), an additional node is expanded after the solution was already found!
(run-slack-test
 "Case 2: Shorter solution found during slack"
 (domain/kw #:state? list?
            #:n-actions 2
            #:transition (λ (state act) (cons act state))
            #:solved? (λ (state)
                        (or (equal? state '(1 1 1 1)) ; depth 4, found first at step 6
                            (equal? state '(0 1 1))))) ; depth 3, found during slack at step 9
 3.0
 7)
