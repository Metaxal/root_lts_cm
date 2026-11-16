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

(require "../flonum.rkt"
         racket/flonum)

(module+ test
  (require rackunit)
  (define ε 1e-5)

  (check eqv? (/ 0. 0.) +nan.0)
  (check eqv? (+ +inf.0 -inf.0) +nan.0)

  (check-= (lg+ -inf.0 3.) 3.0 ε)
  (check-= (lg+ 3. -inf.0) 3.0 ε)
  (check-= (lg+ (log 0.5) (log 0.2)) -0.35667494393873234 ε)
  (check-= (lg+ (log 0.2) (log 0.5)) -0.35667494393873234 ε)


  (check-= (flsqrt-sum-sqr 0. 0.) 0. 0.)
  (check-= (flsqrt-sum-sqr 0. 5.) 5. ε)
  (check-= (flsqrt-sum-sqr 5. 0.) 5. ε)
  (check-=
   (flsqrt-sum-sqr -13. 8.)
   (sqrt (+ (* 13 13) (* 8. 8.)))
   ε)
  (check-=
   (flsqrt-sum-sqr 8. -13.)
   (sqrt (+ (* 13 13) (* 8. 8.)))
   ε)
  (check-= (flsqrt-sum-sqr (expt 10. 18) (expt 10. 18))
           (* (sqrt 2) (expt 10. 18))
           ε)

  ;; Test 1: Cumulative sum, forwards (default step)
  (let ([v (flvector 1.0 2.0 3.0 4.0 5.0)])
    (flvector-foldmap! v #:init 0.0 #:op +)
    (check-within v (flvector 1.0 3.0 6.0 10.0 15.0) ε
                  "Cumulative sum forwards"))

  ;; Test 2: Cumulative sum, backwards
  (let ([v (flvector 1.0 2.0 3.0 4.0 5.0)])
    (flvector-foldmap! v #:init 0.0 #:op + #:step -1)
    (check-within v (flvector 15.0 14.0 12.0 9.0 5.0) ε
                  "Cumulative sum backwards"))

  ;; Test 3: Cumulative sum on a sub-vector
  (let ([v (flvector 1.0 2.0 3.0 4.0 5.0)])
    (flvector-foldmap! v #:init 100.0 #:op + #:start 1 #:end 4)
    (check-within v (flvector 1.0 102.0 105.0 109.0 5.0) ε
                  "Cumulative sum on a sub-vector from index 1 up to 4"))

  ;; Test 4: Cumulative sum with step of 2
  (let ([v (flvector 1.0 2.0 3.0 4.0 5.0)])
    (flvector-foldmap! v #:init 0.0 #:op + #:step 2)
    (check-within v (flvector 1.0 2.0 4.0 4.0 9.0) ε
                  "Cumulative sum with step 2"))

  ;; Test 5: Cumulative sum with backwards step of -2
  (let ([v (flvector 1.0 2.0 3.0 4.0 5.0)])
    (flvector-foldmap! v #:init 0.0 #:op + #:step -2)
    (check-within v (flvector 9.0 2.0 8.0 4.0 5.0) ε
                  "Cumulative sum with backwards step -2"))

  ;; Test 6: Vector with one element
  (let ([v (flvector 10.0)])
    (flvector-foldmap! v #:init 5.0 #:op +)
    (check-within v (flvector 15.0) ε
                  "Vector with one element"))

  ;; Test 7: Empty vector doesn't fail
  (let ([v (flvector)])
    (check-not-exn (λ () (flvector-foldmap! v #:init 10.0 #:op *)) "empty vector"))

  ;; Test 8: No operation when start equals end
  (let ([v (flvector 1.0 2.0 3.0)])
    (flvector-foldmap! v #:init 100.0 #:op + #:start 1 #:end 1)
    (check-within v (flvector 1.0 2.0 3.0) ε
                  "No operation when start equals end"))

  (let ([v (flvector 1. 1. 2. 4. 8.)])
    (check-within (flvector-normalize! v)
                  (flvector (/ 1. 16.) (/ 1. 16.) (/ 2. 16.) (/ 4. 16.) (/ 8. 16.))
                  ε
                  "not normalized"))

  ;; Numerically stable softmax & flvector-softmax!
  (let ([orig (flvector 1000.0 (+ 1000.0 (log 3.0)) -inf.0)])
    (define p (softmax orig))
    ;; `softmax` must not mutate `orig`
    (check-equal? (flvector-ref orig 0) 1000.0)
    (check-within p (flvector 0.25 0.75 0.0) 1e-12))
  (let ([v (flvector -1000.0 (- -1000.0 (log 3.0)))])
    (check-within (flvector-softmax! v) (flvector 0.75 0.25) 1e-12))
  (check-exn exn:fail? (λ () (softmax (flvector))))
  (check-exn exn:fail? (λ () (softmax (flvector -inf.0 -inf.0))))
  (check-exn exn:fail? (λ () (softmax (flvector 1.0 +nan.0))))
  (check-exn exn:fail? (λ () (softmax (flvector 1.0 +inf.0)))))
