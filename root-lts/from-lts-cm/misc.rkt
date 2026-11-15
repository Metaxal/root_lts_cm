#lang racket/base
#| Copyright 2023 DeepMind Technologies Limited.

Licensed under the Apache License, Version 2.0 (the "License");
you may not use this file except in compliance with the License.
You may obtain a copy of the License at

https://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.|#

;; Adapted from https://github.com/google-deepmind/levintreesearch_cm (commit 53354f0).

(require syntax/parse/define
         (for-syntax racket/base syntax/parse)
         racket/port
         assert2
         define2)

(provide (all-from-out assert2)
         (all-defined-out))

(module+ test (require rackunit racket/math))

;; Suppresses any output on the output port (but not on the error port).
(define-syntax-rule (silent body ...)
  (parameterize ([current-output-port (open-output-nowhere)]) body ...))

; ----------

;; Pack bindings into an association list.
(define-syntax-rule (ids->assoc id ...)
  (list (cons 'id id) ...))

(define (assoc-ref assoc sym [default (λ () (error "Symbol not found in assoc:" sym assoc))])
  (cond [(assq sym assoc) => cdr]
        [(procedure? default) (default)]
        [else default]))

;; Unpack bindings from an association list (with optional defaults).
(define-syntax-parse-rule (define-assoc ({~or* id:id [id:id expr:expr]} ...) assoc)
  (begin
    (define id (assoc-ref assoc 'id {~? expr}))
    ...))

(module+ test
  (let ([x 3] [y 2])
    (define dico (ids->assoc x y))
    (let ()
      (define-assoc (y [z 4]) dico)
      (check-equal? y 2)
      (check-equal? z 4)))
  (let ([x 3] [y 2] [z 1])
    (define dico (ids->assoc x y z))
    (let ()
      (define-assoc (y [z 4]) dico)
      (check-equal? y 2)
      (check-equal? z 1)))
  (let ()
    (define-assoc ([a #f]) '())
    (check-equal? a #false)))

; ----------

(define-syntax-rule (++ x)
  (set! x (+ x 1)))

(define-syntax-rule (+= x n)
  (set! x (+ x n)))

(define-syntax-rule (cons! l v)
  (set! l (cons v l)))

; ----------

(define (path-string->string pth)
  (cond [(string? pth) pth]
        [(path? pth) (path->string pth)]
        [else (error "not a path-string" pth)]))

;==================;
;=== Text table ===;
;==================;

;; Computes summary statistics per named list.
;; Columns (after `Name`): `(Total Avg Max Min Count Med Q90)`.
;; `Med` and `Q90` are appended after `Count` (positions 6 and 7) for backward compatibility
;; with existing `.rktd` log readers that index `Total..Count` at positions 1..5.
(define (list-stats-table #:? [header? #t] . name.l-s)
  (define (list->stats l)
    (define n (length l))
    (define ∑ (apply + l))
    (cond
      [(= n 0)
       (list ∑ +nan.0 +nan.0 +nan.0 n +nan.0 +nan.0)]
      [else
       (define vec (list->vector (sort l <)))
       (define avg (/ ∑ n 1.))
       (define mn  (vector-ref vec 0))
       (define mx  (vector-ref vec (- n 1)))
       (define mid (quotient n 2))
       (define med
         (if (odd? n)
             (vector-ref vec mid)
             (let ([s (+ (vector-ref vec (- mid 1)) (vector-ref vec mid))])
               (if (and (exact-integer? s) (even? s))
                   (quotient s 2)
                   (/ s 2.0)))))
       (define q90-idx (min (- n 1) (max 0 (- (inexact->exact (ceiling (* 0.9 n))) 1))))
       (define q90 (vector-ref vec q90-idx))
       (list ∑ avg mx mn n med q90)]))
  (define tab (map (λ (name+l) (cons (car name+l) (list->stats (cdr name+l))))
                   name.l-s))
  (if header?
      (cons '(Name Total Avg Max Min Count Med Q90)
            tab)
      tab))

(module+ test
  (let ([tab (list-stats-table (cons "empty" '())
                               (cons "even-odd-sum" '(9 8))
                               (cons "even-even-sum" '(10 8))
                               (cons "ten" '(10 1 2 3 4 5 6 7 8 9)))])
    (check-equal? (car tab) '(Name Total Avg Max Min Count Med Q90))
    (define empty-row (cdr (assoc "empty" (cdr tab))))
    (check-equal? (car empty-row) 0)
    (check-equal? (list-ref empty-row 4) 0)
    (check-true (nan? (list-ref empty-row 5)))
    (check-true (nan? (list-ref empty-row 6)))
    (check-equal? (cdr (assoc "even-odd-sum" (cdr tab)))
                  '(17 8.5 9 8 2 8.5 9))
    (check-equal? (cdr (assoc "even-even-sum" (cdr tab)))
                  '(18 9.0 10 8 2 9 10))
    (check-equal? (cdr (assoc "ten" (cdr tab)))
                  '(55 5.5 10 1 10 5.5 9))))
