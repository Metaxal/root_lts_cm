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

(require racket/match
         racket/flonum
         racket/fixnum
         racket/unsafe/ops
         "../cdb.rkt"
         "../optimization.rkt"
         "../flonum.rkt"
         assert2
         shm/shm-flvector
         define2
         define2/struct2)

(provide make-adam-optimizer
         (struct-out scalar-adam)
         make-scalar-adam
         scalar-adam-step!)

;; Scalar Adam state for global scalar parameters (e.g., βw-depth).
(struct scalar-adam ([val #:mutable]
                     [momentum #:mutable]
                     [√ema-g² #:mutable]
                     [step #:mutable]
                     η0 γ1 γ2 ε)
  #:transparent)

(define (make-scalar-adam #:! init-val #:! η0 #:! γ1 #:! γ2 #:! ε)
  (unless (and (real? init-val) (rational? init-val))
    (error 'make-scalar-adam "Expected finite real init-val, got: ~v" init-val))
  (unless (and (real? η0) (rational? η0) (> η0 0.0))
    (error 'make-scalar-adam "Expected finite positive η0, got: ~v" η0))
  (scalar-adam (real->double-flonum init-val)
               0.0
               0.0
               0
               (real->double-flonum η0)
               (real->double-flonum γ1)
               (real->double-flonum γ2)
               (real->double-flonum ε)))

(define (scalar-adam-step! #:! state #:! grad)
  (unless (and (flonum? grad) (rational? grad))
    (error 'scalar-adam-step! "Expected finite flonum grad, got: ~v" grad))
  (match-define (scalar-adam old-val old-mt old-vt old-step η0 γ1 γ2 ε) state)
  (define new-step (+ old-step 1))
  (define nt (fx->fl new-step))
  (define new-mt (fl+ (fl* γ1 old-mt) (fl* (fl- 1.0 γ1) grad)))
  (define new-vt (fl√x²+y² (fl* (flsqrt γ2) old-vt)
                           (fl* (flsqrt (fl- 1.0 γ2)) grad)))
  (define corrected-mt (fl/ new-mt (fl- 1.0 (flexpt γ1 nt))))
  (define corrected-vt (fl/ new-vt (flsqrt (fl- 1.0 (flexpt γ2 nt)))))
  (define step-delta (fl* η0 (fl/ corrected-mt (fl+ ε corrected-vt))))
  (define new-val (fl- old-val step-delta))
  (unless (rational? new-val)
    (error 'scalar-adam-step! "Non-rational updated value ~v (old-val=~v, grad=~v)" new-val old-val grad))
  (set-scalar-adam-val! state new-val)
  (set-scalar-adam-momentum! state new-mt)
  (set-scalar-adam-√ema-g²! state new-vt)
  (set-scalar-adam-step! state new-step)
  new-val)

;; Adam optimizer: https://arxiv.org/pdf/1412.6980
;; γ1: =β1 in paper, momentum rate
;; γ2: =β2 in paper, forgetting rate
;; ε: as in paper
;; decay: weight decay (AdamW variant)
;;   Notice: Weight decay for sparse updates is not as straightforward!
;; #:prefab so it can be serialized (via fasl).
(struct2 adam-state (momentum √ema-g² η0 γ1 γ2 ε ε-low decay) #:prefab)

(define (make-adam-optimizer #:matrix mat #:! η0 #:! γ1 #:! γ2 #:! ε-low #:? [ε 1.e-8] #:? [decay 0.])
  (define n-params (matrix-n-params mat))
  (make-optimizer
   #:extend-state extend-adam-state
   #:update! adam-update!
   #:state
   (adam-state/kw
    #:momentum (make-flvector n-params)
    #:√ema-g²  (make-flvector n-params)
    #:η0 η0 #:γ1 γ1 #:γ2 γ2 #:ε ε #:ε-low ε-low #:decay decay)))

;; When the cdb has been extended (new parameters appended at the end), the state must be updated
;; accordingly.
(define (extend-adam-state state new-mat)
  (match-define (adam-state momentum √ema-g² η0 γ1 γ2 ε ε-low decay) state)
  (define n-params (matrix-n-params new-mat))
  (if (= n-params (flvector-length momentum))
      state ; no need to extend
      (adam-state/kw
       #:√ema-g² (flvector-extend √ema-g² n-params)
       #:momentum (flvector-extend momentum n-params)
       #:η0 η0 #:γ1 γ1 #:γ2 γ2 #:ε ε #:ε-low ε-low #:decay decay)))

(define-optimizer-update! (adam-update! #:cdb cdb
                                        #:optimizer optzer
                                        #:matrix mat
                                        #:gradient-blocks gradient-blocks
                                        #:optim-iter optim-iter)

  (match-define (adam-state momentum √ema-g² η0 γ1 γ2 ε ε-low decay)
    (optimizer-state optzer))
  (define n-params (matrix-n-params mat))
  (define βmatrix (matrix-vec mat))

  ;; The learning rate must scale inversely with the number of mutex sets:
  ;; In product mixing, if for one action all βs are shifted by +ηα for a constant α,
  ;; then the logit is shifted by + Mηα for M mutex sets. Hence, dividing η by M
  ;; ensures this shift is invariant to the number of mutex sets.
  ;; By contrast, the update is (mostly) independent of the number of actions (because simplex).
  ;;   In particular, from a uniform policy, with a gradient descent update, the amount
  ;;   of change in the prediction for the solution action is fully independent
  ;;   of the number of actions for the solution action, and tends to be independent for the
  ;;   other actions, as the number of actions grows.
  (define η0/n-mutex (fl/ η0 (fx->fl (CDB-n-mutex-sets cdb))))

  (define 1-γ1 (fl- 1. γ1))
  (define 1-γ2 (fl- 1. γ2))
  (define √γ2   (flsqrt γ2))
  (define √1-γ2 (flsqrt 1-γ2))

  (assert (>= optim-iter 1))
  (define nt (fx->fl optim-iter))
  (define γ1-correction (fl/ (fl- 1. (flexpt γ1 nt))))
  (define γ2-√correction (fl/ (flsqrt (fl- 1. (flexpt γ2 nt)))))

  (define-values (update-β! finalize)
    (make-update-β #:βmatrix βmatrix
                   #:β-low (fllog ε-low)
                   #:β-high (fl- (fllog ε-low))
                   #:η η0/n-mutex))

  (assert (= n-params (flvector-length √ema-g²) (shm-flvector-length βmatrix)))
  ;; Apply the gradient.
  (for ([(start end) (in-matrix-segments mat (vector-length gradient-blocks))]
        [gradient-block (in-vector gradient-blocks)]
        #:when #t
        [g      (in-shm-flvector gradient-block)]
        [idx    (in-range                start end)]
        [old-β  (in-shm-flvector βmatrix start end)]
        [old-mt (in-flvector momentum    start end)]
        [old-vt (in-flvector √ema-g²     start end)])
    (unless (rational? g)
      (error 'adam-update! "Non-finite gradient ~v at index ~a" g idx))
    (unless (zero? g)
      ;; Update the first moment
      (define new-mt (fl+ (fl*   γ1 old-mt)
                          (fl* 1-γ1 g)))
      (define corrected-mt (fl* new-mt γ1-correction))

      ;; Update the second moment
      (define new-vt
        ;; This is a little slower than the straightforward version, but more numerically stable.
        (fl√x²+y² (fl* √γ2   old-vt)
                  (fl* √1-γ2 g)))
      (define corrected-vt (fl* new-vt γ2-√correction))

      ;; Positive update, in the direction of the gradient (≡ loss)
      (define update
        (fl+ (fl/ corrected-mt
                  (fl+ ε corrected-vt))
             ;; Decay toward 0
             (fl* decay old-β)))

      (unsafe-flvector-set! momentum idx new-mt)
      (unsafe-flvector-set! √ema-g²  idx new-vt)
      (update-β! #:idx idx #:old-β old-β #:update update)))
  (finalize))

(module+ test
  (require rackunit)
  ;; Zero gradient on step 1 (old-vt = 0.0, grad = 0.0) must leave val unchanged without NaN
  (define s (make-scalar-adam #:init-val 0.5 #:η0 0.01 #:γ1 0.7 #:γ2 0.9 #:ε 1.e-8))
  (check-= (scalar-adam-step! #:state s #:grad 0.0) 0.5 0.0)
  (check-true (< (scalar-adam-step! #:state s #:grad 1.0) 0.5)))

