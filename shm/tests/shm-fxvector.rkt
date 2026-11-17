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
         "../shm-fxvector.rkt")

(module+ test
  (define (make-random-fxvector len)
    (apply fxvector
           (for/list ([i (in-range len)])
             (fxrandom))))

  (define (fxrandom)
    (random (expt 2 31)))

  (test-case "basic fxvector operations and sharing"
    (let ()
      (define len 10)
      (define v1 (make-shm-fxvector len))
      (define v2 (make-random-fxvector len))
      (for ([i (in-range len)]
            [x (in-fxvector v2)])
        (shm-fxvector-set! v1 i x))
      (check-equal? v2 (shm-fxvector->fxvector v1))
      (check-exn exn:fail? (λ () (shm-fxvector-ref v1 len)))
      (check-exn exn:fail? (λ () (shm-fxvector-set! v1 -1 0)))
      (close-shm-fxvector v1)
      (check-not-exn (λ () (close-shm-fxvector v1)))
      (check-exn exn:fail:contract? (λ () (close-shm-fxvector #f)))
      (check-exn exn:fail:contract? (λ () (close-shm-fxvector #"/racket-shm-fake")))
      (check-exn exn:fail:contract? (λ () (close-shm-fxvector v2)))
      (check-exn exn:fail? (λ () (shm-fxvector-ref v1 2)))))

  (test-case "conversion and fill"
    (let ()
      (define fxv (make-random-fxvector 10))
      (define sham (fxvector->shm-fxvector fxv))
      (define fxv2 (shm-fxvector->fxvector sham))
      (check-equal? fxv fxv2)
      (shm-fxvector-fill! sham -1)
      (check-equal? (shm-fxvector->fxvector sham) (make-fxvector 10 -1))
      (close-shm-fxvector sham)))
  )
