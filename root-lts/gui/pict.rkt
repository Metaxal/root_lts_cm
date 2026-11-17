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

(require pict
         racket/format
         text-table/utils
         define2)

(provide (all-defined-out))

(define (->pict x)
  (cond [(pict? x) x]
        [(string? x) (text x)]
        [else (->pict (~a x))]))

;; Tab: (listof (listof (or/c pict? string? any/c)))
;; ->pict
;; Pretty much like table->string from text-table, but produces a pict.
(define (table->pict tab [->pict ->pict]
                    #:? [col-sep 0]
                    #:? [row-sep 0]
                    #:? [align cc-superimpose]) ; pattern list
  (define ttab (transpose tab))
  (define aligns (pattern-list->list align (length ttab)))
  ;; First, harmonize the width per column
  ;; Second, horizontal append per row
  ;; Then, vertical append the rows
  (apply
   vl-append
   row-sep
   (map
    (λ (row) (apply hb-append col-sep row))
    (transpose
     (for/list ([col (in-list ttab)]
                [align (in-list aligns)])
       (define pics (map ->pict col))
       (define max-width (apply max (map pict-width pics)))
       (map (λ (p) (align (blank max-width 0) p))
            pics))))))

;; Displays each probability as a vertical bar proportional to p.
;; If chosen-idx is provided, the chosen action is highlighted in "green" and others in "red".
;; Otherwise (chosen-idx is #f):
;;   GREEN means above 1/n-cols.
;;   RED means below 1/n-cols.
(define (probs->picts probs
                      #:cell-width [pwidth 15]
                      #:cell-height [pheight 20]
                      #:? [chosen-idx #f])
  (define n-cols (length probs))
  (when chosen-idx
    (unless (and (exact-integer? chosen-idx) (<= 0 chosen-idx (- n-cols 1)))
      (raise-argument-error 'probs->picts
                            (format "(or/c #f (integer-in 0 ~a))" (- n-cols 1))
                            chosen-idx)))
  (for/list ([p (in-list probs)]
             [i (in-naturals)])
    (define color
      (if chosen-idx
          (if (= i chosen-idx) "green" "red")
          (if (>= p (/ n-cols)) "green" "red")))
    (cb-superimpose
     (blank pwidth pheight)
     (colorize (filled-rectangle pwidth (* (max 0. (min 1. (exact->inexact p))) pheight))
               color))))

(module+ test
  (require rackunit)
  (let ([ps '(0.25 0.25 0.25 0.25)])
    (check-equal? (length (probs->picts ps)) 4)
    (check-equal? (length (probs->picts ps #:chosen-idx 1)) 4)
    (check-exn exn:fail:contract? (λ () (probs->picts ps #:chosen-idx 4)))
    (check-exn exn:fail:contract? (λ () (probs->picts ps #:chosen-idx -1)))
    (for ([p (probs->picts ps #:chosen-idx 2)])
      (check-pred pict? p)))
  (let ([picts (probs->picts '(0.073 0.925) #:cell-height 20)])
    (check-equal? (length picts) 2)
    (for ([p picts])
      (check-equal? (pict-width p) 15)
      (check-equal? (pict-height p) 20.0))))
