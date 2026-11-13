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
         "lights-out.rkt"
         define2)

(provide lights->pict)

(define cell-size 17)
(define bulb-size 15)

(define empty-cell-pict
  (filled-rectangle cell-size cell-size #:color "white" #:border-color "black" #:border-width 1))

(define (make-cell on?)
  (cc-superimpose empty-cell-pict
                  (disk bulb-size #:color (if on? "yellow" "darkgray"))))

(define (lights->pict lo)
  (apply
   vl-append
   (for/list ([row (in-range (board-n-rows lo))])
     (apply
      ht-append
      (for/list ([col (in-range (board-n-cols lo))])
        (define on? (= 1 (board-ref lo row col)))
        (make-cell on?))))))

(module+ drracket
  (lights->pict (make-random-lights 10)))
