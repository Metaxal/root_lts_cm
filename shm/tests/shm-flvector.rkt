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
         "../shm-flvector.rkt")

(module+ test
  (define (make-random-flvector len)
    (apply flvector
           (for/list ([i (in-range len)])
             (case i
               [(0) +inf.0]
               [(1) -inf.0]
               [(2) +nan.0]
               [else
                (* (/ (- (random) (random)))
                   (exp (* 0.5 (- (random) (random)))))]))))

  (define (flrandom) (random))

  (test-case "basic flvector operations and sharing"
    (let ()
      (define len 10)
      (define v1 (make-shm-flvector len))
      (define v2 (make-random-flvector len))
      (for ([i (in-range len)]
            [x (in-flvector v2)])
        (shm-flvector-set! v1 i x))

      (check-equal? v2 (shm-flvector->flvector v1))

      (check-exn exn:fail? (λ () (shm-flvector-ref v1 len)))
      (check-exn exn:fail? (λ () (shm-flvector-set! v1 -1 0.)))
      (close-shm-flvector v1)
      (check-not-exn (λ () (close-shm-flvector v1)))
      (check-exn exn:fail:contract? (λ () (close-shm-flvector #f)))
      (check-exn exn:fail:contract? (λ () (close-shm-flvector #"/racket-shm-fake")))
      (check-exn exn:fail:contract? (λ () (close-shm-flvector v2)))
      (check-exn exn:fail? (λ () (shm-flvector-ref v1 2)))))

  (test-case "flvector <-> shm-flvector"
    (let ()
      (define flv (make-random-flvector 10))
      (define sham (flvector->shm-flvector flv))
      (define flv2 (shm-flvector->flvector sham))
      (check-equal? flv flv2)
      (close-shm-flvector sham)))

  (test-case "flvector-as-shm-flvector"
    (let ()
      (define vec (make-random-flvector 10))
      (define sham (flvector-as-shm-flvector vec))
      (define x (flrandom))
      (shm-flvector-set! sham 2 x)
      (check-equal? (flvector-ref vec 2) x)
      (define y (flrandom))
      (flvector-set! vec 3 y)
      (check-equal? (shm-flvector-ref sham 3) y)))
  )
