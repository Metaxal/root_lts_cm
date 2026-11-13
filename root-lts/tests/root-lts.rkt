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
         racket/fixnum
         racket/flonum
         racket/sequence
         racket/list
         (only-in "../from-lts-cm/misc.rkt" define-assoc ++)
         "../domain.rkt"
         "../root-lts.rkt"
         "../root-lts-cost-function.rkt")

(let ()
  (define dom
    (domain/kw #:state? list?
               #:n-actions 2
               #:transition (λ (state act) (cons act state))
               #:solved? (λ (state) (equal? state '(1 1 1 0 0 0)))))
  (define result
    (root-lts
     dom
     '() ; root state
     #:wt-robust? #f
     #:get-p-acts+log-ut
     (λ (state nd)
       (values (flvector .2 .8)
               (cond [(not (node-ext-parent nd)) 0.0]
                     [(equal? state '(0 0 0)) 0.0] ; σ(0.0) = 0.5
                     [else -inf.0])))
     #:max-visits 100000))
  (define-assoc (step-seq iter act-seq wt-seq vt-seq w<t-seq v<t-seq p-act-seq lg_cost-seq) result)
  (let ([step-seq    (sequence->list step-seq)]
        [w<t-seq     (sequence->list w<t-seq)] ; starts at first child
        [v<t-seq     (sequence->list v<t-seq)] ; starts at first child
        [p-act-seq   (sequence->list p-act-seq)]
        [wt-seq      (sequence->list wt-seq)] ; starts at root
        [vt-seq      (sequence->list vt-seq)] ; starts at root
        [lg_cost-seq (sequence->list lg_cost-seq)])
    (check-equal? (last step-seq)
                  iter)
    (check-equal? act-seq
                  (apply fxvector (reverse '(1 1 1 0 0 0))))
    (check-equal? wt-seq  (list 1.0 0.0 0.0 0.5 0.0 0.0))
    (check-equal? vt-seq  (list 1.0 0.0 0.0 0.5 0.0 0.0))
    (check-equal? w<t-seq (list 1.0 1.0 1.0 1.5 1.5 1.5))
    (check-equal? v<t-seq (list 1.0 1.0 1.0 1.5 1.5 1.5))
    (check-equal? p-act-seq (list 0.2 0.2 0.2 0.8 0.8 0.8))
    (check-true (apply <  step-seq))
    (check-true (apply <= w<t-seq))
    (check-equal? lg_cost-seq
                  (πs+ws->lg_costs p-act-seq wt-seq))))


(let ()
  (struct state (sum len rev-acts) #:transparent)
  (define n-clues 1) ; for the root
  (define subtask-len 8)
  (define n-subtasks 4)
  (define rev-subtask (cons 1 (make-list (- subtask-len 1) 0)))
  (define acts*
    (reverse (append* (make-list n-subtasks rev-subtask)))) ; Should take no more than 2^8 × n-clues steps
  (define state* (state (apply + acts*) (length acts*) (reverse acts*)))
  (define dom
    (domain/kw #:state? state?
               #:n-actions 2
               #:transition
               (λ (st act) (state (+ act (state-sum st))
                                  (+ 1 (state-len st))
                                  (cons act (state-rev-acts st))))
               #:solved? (λ (st) (equal? state* st))))
  (define result
    (root-lts
     dom
     (state 0 0 '())
     #:wt-robust? #f
     #:get-p-acts+log-ut
     (λ (st nd)
       (values (flvector .5 .5)
               (cond [(not (node-ext-parent nd)) 0.0]
                     [(and (= (first (state-rev-acts st)) 1)
                           (= (modulo (state-len st) subtask-len) 0)
                           (<= (state-sum st) n-subtasks)
                           (equal? (take (state-rev-acts st) subtask-len)
                                   rev-subtask))
                      (++ n-clues)
                      +inf.0] ; σ(+inf.0) = 1.0
                     [else -inf.0])))
     #:max-visits 200000))
  (define-assoc (act-seq iter step-seq) result)
  (define iter-upper-bound (* n-clues (expt 2 (+ 1 subtask-len)))) ; upper bound for root-lts
  (check-equal? act-seq
                (apply fxvector acts*))
  (check <= iter iter-upper-bound)
  (check-true (apply < (sequence->list step-seq))))

;; Check that no exception is raised when a problem is immediately solved.
(let ()
  (define res
    (root-lts (domain/kw #:state? values
                           #:n-actions 2
                           #:transition (λ (st act) st)
                           #:solved? (λ (st) #true)
                           #:serialize values
                           #:deserialize values)
              '()
              #:wt-robust? #f
              #:get-p-acts+log-ut (λ (st nd) (values (flvector .5 .5) 0.0))
              #:max-visits 10))
  (define-assoc (iter depth visited expansions act-seq step-seq wt-seq vt-seq w<t-seq v<t-seq p-act-seq lg_cost-seq) res)
  (check-equal? iter 1)
  (check-equal? visited 1)
  (check-equal? expansions 1)
  (check-equal? depth 0)
  (check-equal? act-seq (fxvector))
  (check-equal? step-seq (fxvector))
  (check-equal? wt-seq (flvector))
  (check-equal? vt-seq (flvector))
  (check-equal? w<t-seq (flvector))
  (check-equal? v<t-seq (flvector))
  (check-equal? p-act-seq (flvector))
  (check-equal? lg_cost-seq (flvector))
  ;; WARNING: w1 = #f, w<T = 0
  )

;; Check that #:soft-pruning? #t implies #:pruning? #f by default, while explicit both=#t errors.
(let ()
  (define dom
    (domain/kw #:state? integer?
               #:n-actions 2
               #:transition (λ (s a) (+ s 1))
               #:solved? (λ (s) (>= s 2))
               #:get-visited-key values))
  (define res
    (root-lts dom 0
              #:wt-robust? #t
              #:soft-pruning? #t
              #:get-p-acts+log-ut (λ (_s _nd) (values (flvector 0.5 0.5) 0.0))
              #:max-visits 20))
  (check-true (result-solved? res))
  (check-exn exn:fail?
             (λ ()
               (root-lts dom 0
                         #:wt-robust? #t
                         #:pruning? #t
                         #:soft-pruning? #t
                         #:get-p-acts+log-ut (λ (_s _nd) (values (flvector 0.5 0.5) 0.0))
                         #:max-visits 20))))



