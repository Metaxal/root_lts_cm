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

(require "../../from-lts-cm/byte-board.rkt"
         pict
         racket/draw
         "po-lights-out.rkt"
         define2)

(provide lights->pict
         cell-size)

(define cell-size 17)
(define bulb-size 15)
(define darkyellow (make-color 150 150 0))

(define empty-cell-pict
  (filled-rectangle cell-size cell-size #:color "white" #:border-color "black" #:border-width 1))

(define cells (make-hash))
(define (make-cell on? near?)
  (hash-ref! cells
             (list on? near?)
             (λ ()
               (freeze
                (cc-superimpose empty-cell-pict
                                (disk bulb-size #:color (if near?
                                                            (if on? "yellow" "darkgray")
                                                            (if on? darkyellow "black"))))))))

(define (lights->pict lo)
  (define row0 (lights-row0 lo))
  (define col0 (lights-col0 lo))
  (freeze
   (apply
    vl-append
    (for/list ([row (in-range (board-n-rows lo))])
      (apply
       ht-append
       (for/list ([col (in-range (board-n-cols lo))])
         (define on? (= 1 (board-ref lo row col)))
         (define near? (and (<= (- row0 row-dist) row (+ row0 row-dist))
                            (<= (- col0 col-dist) col (+ col0 col-dist))))
         (make-cell on? near?)))))))

(module+ drracket
  (lights->pict (make-random-lights #:width 10 #:height 5 #:scrambles 12)))
