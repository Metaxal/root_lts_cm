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

(require racket/fixnum
         racket/flonum
         racket/unsafe/ops
         define2)

(provide make-list-collector
         make-vector-collector
         make-fxvector-collector
         make-reverse-fxvector-collector
         make-reverse-flvector-collector
         make-fx->flvector-collector)

;;; A collector `collect` is a container and a function at the same time.
;;; (collect x) inserts the element x in the container (somewhere), and
;;; (collect) returns the container with the collected elements.

;; A simple collector that returns the list of contexts.
;; length is ignored, but is for consistency with `make-xxvector-collector`.
(define (make-list-collector [length #f])
  (define l '())
  (case-lambda
    [() (reverse l)]
    [(x) (set! l (cons x l))]))

(define (make-make-array-collector xxvector make-xxvector xxvector? xxvector-set! xxvector-length reverse?)
  (define (make-xxvector-collector [vec #f]) ; vec = vec-or-length
    (cond
      [(exact-nonnegative-integer? vec)
       (define len vec)
       (make-xxvector-collector (make-xxvector len))]
      [(xxvector? vec)
       ;; A vector is given, we can fill it
       (define i (if reverse? (- (xxvector-length vec) 1) 0))
       (define inc (if reverse? -1 1))
       (case-lambda
         [(v)
          (xxvector-set! vec i v)
          (set! i (+ i inc))]
         [() vec])] ; return the result
      [(not vec)
       ;; Unknown length, but still return the requested type.
       (define l '())
       (case-lambda
         [(v) (set! l (cons v l))]
         [() (apply xxvector (if reverse? l (reverse l)))])]
      [else
       (error 'make-xxvector-collector "unknown type: ~v for xxvector: ~v" vec xxvector)]))
  make-xxvector-collector)

(define make-vector-collector           (make-make-array-collector   vector   make-vector   vector?   vector-set!   vector-length #false))
(define make-fxvector-collector         (make-make-array-collector fxvector make-fxvector fxvector? fxvector-set! fxvector-length #false))
(define make-reverse-fxvector-collector (make-make-array-collector fxvector make-fxvector fxvector? fxvector-set! fxvector-length #true))
(define make-reverse-flvector-collector (make-make-array-collector flvector make-flvector flvector? flvector-set! flvector-length #true))

;; Collects fixnums in [0, 2^53 - 1] directly into an flvector (converting each fixnum via fx->fl)
;; so that integer contexts can be passed to C via flvector->cpointer without FFI marshalling.
(define max-exact-fl-fixnum 9007199254740991)

(define (make-fx->flvector-collector [vec #f])
  (cond
    [(exact-nonnegative-integer? vec)
     (make-fx->flvector-collector (make-flvector vec))]
    [(flvector? vec)
     (define len (flvector-length vec))
     (define i 0)
     (case-lambda
       [(v)
        (unless (and (fixnum? v) (fx<= 0 v max-exact-fl-fixnum) (fx< i len))
          (error 'make-fx->flvector-collector
                 "Invalid context ~v at index ~a (expected fixnum in [0, 2^53 - 1] and index < ~a)"
                 v i len))
        (unsafe-flvector-set! vec i (fx->fl v))
        (set! i (fx+ i 1))]
       [() vec])]
    [(not vec)
     (define l '())
     (case-lambda
       [(v)
        (unless (and (fixnum? v) (fx<= 0 v max-exact-fl-fixnum))
          (error 'make-fx->flvector-collector
                 "Invalid context ~v (expected fixnum in [0, 2^53 - 1])"
                 v))
        (set! l (cons (fx->fl v) l))]
       [() (apply flvector (reverse l))])]
    [else
     (error 'make-fx->flvector-collector "unknown type: ~v" vec)]))

;=============;
;=== Tests ===;
;=============;

(module+ test
  (require rackunit)

  (let ()
    (define collect (make-vector-collector))
    (check-equal? (collect) (vector))
    (collect 'a)
    (collect 'b)
    (collect 3)
    (check-equal? (collect) (vector 'a 'b 3)))

  (let ()
    (define collect (make-fxvector-collector 3))
    (check-equal? (collect) (fxvector 0 0 0))
    (collect 1)
    (collect 2)
    (collect 3)
    (check-equal? (collect) (fxvector 1 2 3)))

  (let ()
    (define collect (make-reverse-flvector-collector (make-flvector 4)))
    (check-equal? (collect) (flvector 0. 0. 0. 0.))
    (collect 1.)
    (collect 2.)
    (collect 3.)
    (check-equal? (collect) (flvector 0. 3. 2. 1.)))

  (let ()
    (define collect (make-fx->flvector-collector))
    (check-equal? (collect) (flvector))
    (collect 10)
    (collect 20)
    (collect 30)
    (check-equal? (collect) (flvector 10. 20. 30.))
    (define vec (make-flvector 3 0.))
    (define collect2 (make-fx->flvector-collector vec))
    (collect2 4)
    (collect2 5)
    (collect2 6)
    (check-equal? (collect2) (flvector 4. 5. 6.)))

  )
