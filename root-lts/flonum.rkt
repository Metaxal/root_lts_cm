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
         racket/performance-hint
         syntax/parse/define
         ffi/unsafe ; for flvector->cpointer
         assert2
         define2)

(provide (all-defined-out))

(define-inline (flsqr x)
  (fl* x x))

;; `expr` must produce a flonum
(define-syntax-parse-rule (for/flsum clauses body ... expr:expr)
  (for/fold ([s 0.])
            clauses
    body ...
    (fl+ s expr)))

(define (flvector-sum v)
  (for/flsum ([x (in-flvector v)]) x))

(define (nan? x)
  (eqv? x +nan.0))

;; Returns (log (+ (exp a) (exp b))) but numerically more stable.
;; See also lg+ in math/flonum (but typed)
(define (lg+ a b)
  (cond
    [(fl= a -inf.0) b]
    [(fl= b -inf.0) a]
    [(fl> a b) (fl+ a (fllog (fl+ 1. (flexp (fl- b a)))))]
    [else      (fl+ b (fllog (fl+ 1. (flexp (fl- a b)))))]))

;; Numerically stable logistic sigmoid σ(x) = 1 / (1 + exp(-x)).
(define (flsigmoid x)
  (if (fl>= x 0.0)
      (fl/ 1.0 (fl+ 1.0 (flexp (fl- 0.0 x))))
      (let ([u (flexp x)])
        (fl/ u (fl+ 1.0 u)))))

(define (non-nan-real? x) ; any/c -> boolean?
  (and (real? x) (not (nan? x))))

;; Numerically (more) stable in case of large gradients
(define (flsqrt-sum-sqr x y)
  (let ([x (flabs x)]
        [y (flabs y)])
    (cond
      [(fl> x y)   (fl* x (flsqrt (fl+ 1. (flsqr (fl/ y x)))))]
      [(fl= y 0.)  0.]
      [else        (fl* y (flsqrt (fl+ 1. (flsqr (fl/ x y)))))])))

(define fl√x²+y² flsqrt-sum-sqr)

;================;
;=== Flvector ===;
;================;

(define (flvector-zero! flv)
  (define ptr (flvector->cpointer flv))
  (define len (flvector-length flv))
  (memset ptr #;offset: 0 #;byte: 0 #;count: len #;ctype: _double))

;; Copies an flvector to another (partially or entirely)
(define (flvector-copy! dest dest-start src [src-start 0] [src-end (flvector-length src)])
  (define src-ptr (flvector->cpointer src))
  (define src-len (flvector-length src))
  (define dest-ptr (flvector->cpointer dest))
  (define dest-len (flvector-length dest))
  (define cnt (- src-end src-start))
  (assert (<= 0 src-start src-end src-len))
  (assert (<= 0 (+ dest-start cnt) dest-len) cnt dest-start)
  (memcpy dest-ptr dest-start src-ptr src-start cnt _double))

(module+ test
  (require rackunit)
  (let ()
    (define flv1 (flvector 1. 2. 3.))
    (define flv2 (make-flvector 5 5.))
    (check-exn exn:fail? (λ _ (flvector-copy! flv2 3 flv1)))
    (flvector-copy! flv2 2 flv1)
    (check-within flv2
                  (flvector 5. 5. 1. 2. 3.)
                  1e-5)))

;; Modifies the flvector flv in place by performing a cumulative fold (like a scan or prefix sum).
;; At each step, the element at the current index is replaced by the result of applying `op`
;; to the accumulator and the element. This result becomes the new accumulator.
;;
;; flv: flvector?
;; init: flonum? ; The initial value of the accumulator.
;; op: (flonum? flonum? -> flonum?) ; First arg is the accumulator, second arg is the current element.
;; step: integer? ; The step to take between indices. Can be negative.
;;
;; If `step` is positive, the fold proceeds forwards.
;;   start-idx defaults to 0.
;;   end-idx defaults to (flvector-length flv).
;; If `step` is negative, the fold proceeds backwards.
;;   start-idx defaults to (- (flvector-length flv) 1).
;;   end-idx defaults to -1.
(define (flvector-foldmap! flv
                           #:start [start-idx #f] #:end [end-idx #f] #:? [step 1]
                           #:! init #:! op)
  (define len (flvector-length flv))
  (let ([start (or start-idx (if (> step 0) 0 (- len 1)))]
        [end   (or end-idx   (if (> step 0) len -1))])
    (for/fold ([cumu init])
              ([i (in-range start end step)]
               [x (in-flvector flv start end step)])
      (let ([cumu (op cumu x)])
        (flvector-set! flv i cumu)
        cumu)))
  flv)

(define (flvector-cumulative! flv
                              #:start [start-idx #f] #:end [end-idx #f] #:? [step 1])
  (flvector-foldmap! flv #:start start-idx #:end end-idx #:step step #:init 0. #:op fl+))

(define (flvector-max v)
  (for/fold ([m -inf.0])
            ([x (in-flvector v)])
    (flmax m x)))

(define (flvector-normalize! flv)
  (define s (fl+ (flvector-sum flv)))
  (assert (and (rational? s) (fl> s 0.0)) flv s)
  (flvector-foldmap! flv #:init 0.0 #:op (λ (acc x) (fl/ x s))))

;; Numerically stable in-place softmax over a non-empty flvector.
(define (flvector-softmax! flv)
  (define m (flvector-max flv))
  (assert (rational? m) flv m)
  (flvector-foldmap! flv #:init 0.0 #:op (λ (_acc x) (flexp (fl- x m))))
  (flvector-normalize! flv))

;; Numerically stable softmax returning a newly allocated flvector.
(define (softmax flv)
  (define len (flvector-length flv))
  (define out (make-flvector len))
  (flvector-copy! out 0 flv)
  (flvector-softmax! out))

