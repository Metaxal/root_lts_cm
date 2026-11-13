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
         (except-in "../../from-lts-cm/byte-board.rkt" drows dcols)
         "tsp.rkt")

(provide tsp->pict)

(define width 32)
(define height 32)

(define empty-pict (filled-rectangle width height #:color "white" #:border-color "black"))
(define wall-pict (filled-rectangle width height #:color "gray"))
(define agent-pict (jack-o-lantern (* width 3/4)))
(define city-unvisited-pict
  (freeze
   (hb-append
    (filled-rectangle (/ width 3) (/ height 3) #:color "gray" #:border-color "black")
    (filled-rectangle (/ width 3) (* height 3/4) #:color "darkgray" #:border-color "black")
    (filled-rectangle (/ width 3) (* height 1/2) #:color "gray" #:border-color "black"))))

(define city-visited-pict
  (freeze
   (hb-append
    (filled-rectangle (/ width 3) (/ height 3) #:color "yellow" #:border-color "black")
    (filled-rectangle (/ width 3) (* height 3/4) #:color "orange" #:border-color "black")
    (filled-rectangle (/ width 3) (* height 1/2) #:color "yellow" #:border-color "black"))))

(define start-city-pict
  (freeze
   (hb-append
    (filled-rectangle (/ width 3) (/ height 3) #:color "green" #:border-color "black")
    (filled-rectangle (/ width 3) (* height 3/4) #:color "darkgreen" #:border-color "black")
    (filled-rectangle (/ width 3) (* height 1/2) #:color "green" #:border-color "black"))))

(define picts
  (vector
   empty-pict
   (cc-superimpose empty-pict agent-pict)
   (cc-superimpose empty-pict wall-pict)
   (cc-superimpose empty-pict city-unvisited-pict)
   (cc-superimpose empty-pict city-visited-pict)
   (cc-superimpose empty-pict start-city-pict)
   (cc-superimpose empty-pict city-visited-pict agent-pict)
   (cc-superimpose empty-pict start-city-pict agent-pict)

   ))

(define (tsp->pict a-tsp)
  (with-tsp-state a-tsp
    (define brd (tsp-shared-board (tsp-base a-tsp)))
    (apply
     vl-append
     (for/list ([r (in-range (board-n-rows brd))])
       (apply
        ht-append
        (for/list ([c (in-range (board-n-cols brd))])
          (vector-ref picts (board-ref brd r c))))))))

(module+ drracket
  (define problem-str
    "10|10|02|00|03|00|00|00|00|00|00|02|00|02|00|00|00|00|03|00|02|00|00|00|00|00|00|00|00|00|00|00|00|00|00|02|00|00|02|00|01|00|00|00|00|00|00|00|00|03|00|00|00|00|00|00|00|00|00|03|00|00|00|00|00|02|03|03|02|03|00|00|00|03|00|00|03|00|00|00|00|03|03|02|00|00|00|00|00|00|02|00|02|00|00|00|00|00|03|00|00|02")
  (define-values (up left down right) (values 0 1 2 3))

  (define tsp0 (problem-string->tsp problem-str))
  (println (tsp->pict tsp0))
  (newline)
  (for/fold ([tsp0 tsp0])
            ([act (in-list (list down left down down right right #;should_be_no-op: right down left left left down down left up up up left down left left left left down
                                 up up up up up up right right up up right right right right down down right right down))])
    (define tsp2 (do-action tsp0 act))
    (println (tsp->pict tsp2))
    #;(newline)
    tsp2))
