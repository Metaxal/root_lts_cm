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

(require "rubiks-revenge.rkt"
         "../../gui/plot-palette.rkt" ; registers 'white-palette
         text-table/utils
         (except-in racket/list permutations)
         racket/dict
         racket/sequence
         plot
         define2)

(provide (all-defined-out))

;===================;
;=== Differences ===;
;===================;

(define (cubes-differences cub0 cub1)
  (define corners
    (for/sum ([b0 (in-bytes (cube-bytes cub0) 0 8)]
              [b1 (in-bytes (cube-bytes cub1) 0 8)])
      (if (= b0 b1) 0 1)))
  (define edges
    (for/sum ([b0 (in-bytes (cube-bytes cub0) 8 32)]
              [b1 (in-bytes (cube-bytes cub1) 8 32)])
      (if (= b0 b1) 0 1)))
  (define centers
    (for/sum ([b0 (in-bytes (cube-bytes cub0) 32)]
              [b1 (in-bytes (cube-bytes cub1) 32)])
      (if (= b0 b1) 0 1)))
  (values corners edges centers (+ corners edges centers)))

(define differences-header
  '("Depth" "Prev act" "Corners" "Edges" "Centers" "Total"))

(define (act-seq-differences act-seq #:? [header? #t])
  (let ([act-seq (sequence->list act-seq)])
    (define cub* (make-solved-cube))
    (define cub0 (move* cub* (reverse-act-seq act-seq)))
    (for/fold ([cub1 cub0]
               [table (if header? (list differences-header) '())]
               #:result (reverse table))
              ([act (in-list act-seq)]
               [i (in-naturals 1)])
      (define cub2 (do-action cub1 act))
      (values cub2
              (cons (list* i act (call-with-values (λ () (cubes-differences cub* cub2)) list))
                    table)))))

(define (print-act-seq-differences act-seq)
  (println (act-seq-differences act-seq #:header? #t)))

(module+ drracket
  (require (only-in "pict.rkt" cube->pict)
           text-block)
  (let ()
    (define acts (map action-name->action (convert-action-string "r' U2 l F2 l' F2 r2 U2 r U2 r' U2 F2 r2 F2")))
    (for ([rotation (list x-rotation y-rotation z-rotation)] [s '("x" "y" "z")])
      (displayln (frame (format "~a-rotation:" s)))
      (for/fold ([acts acts])
                ([i 4])
        (println (cube->pict (move* (make-solved-cube) acts)))
        (rotation acts)))))


;============;
;=== Plot ===;
;============;

(define (plot-act-seq-differences act-seq
                                  #:? [corners? #t]
                                  #:? [edges? #t]
                                  #:? [centers? #t]
                                  #:? [total? #t]
                                  #:? [separate? #f]
                                  #:? [pdf-out-prefix #f]
                                  #:? [pdf-out-dir 'same])
  (define table (act-seq-differences act-seq #:header? #f))
  (define TT (transpose table))
  (define depths (first TT))
  (parameterize ([plot-pen-color-map   'white-palette]
                 [plot-brush-color-map 'white-palette]
                 [line-width           1.5])
    (cond
      [separate?
       (for/list ([col (in-list (drop TT 2))]
                  [i (in-naturals 1)]
                  [label (in-list (drop differences-header 2))]
                  [line? (in-list (list corners? edges? centers? total?))]
                  #:when line?)
         (plot
          #:out-file (and pdf-out-prefix
                          pdf-out-dir
                          (build-path pdf-out-dir (string-append pdf-out-prefix "-" label ".pdf")))
          #:legend-anchor 'bottom-left
          #:x-label "Action steps" #:y-label "Differences to solved cube"
          #:width 800 #:height 400
          (lines (map list depths col) #:color i #:label label)))]
      [else
       (plot
        #:out-file (and pdf-out-prefix
                        pdf-out-dir
                        (build-path pdf-out-dir (string-append pdf-out-prefix ".pdf")))
        #:legend-anchor 'bottom-left
        #:width 800 #:height 600
        #:x-label "Action steps" #:y-label "Differences to solved cube"
        (for/list ([col (in-list (drop TT 2))]
                   [i (in-naturals 1)]
                   [label (in-list (drop differences-header 2))]
                   [line? (in-list (list corners? edges? centers? total?))]
                   #:when line?)
          (lines (map list depths col) #:color i #:label label)))])))

(define (result-viz-plots result #:? [state #f])
  (define act-seq (dict-ref result 'act-seq #f))
  (if act-seq
      (plot-act-seq-differences act-seq #:separate? #t)
      '()))
