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

(require "../../gui-domain.rkt"
         (only-in "stp.rkt" the-domain stp-state-n-solved do-action)
         "pict.rkt"
         "../../from-lts-cm/misc.rkt"
         plot
         define2)

(provide the-gui-domain)

(define (sequence->points seq #:? [x0 0])
  (for/list ([y seq]
             [x (in-naturals x0)])
    (list x y)))

;; Sequence of number of tiles at the correct position
(define (correct-tiles-seq state act-seq)
  (for/fold ([n-seq '()]
             [state state]
             #:result (reverse n-seq))
            ([act act-seq])
    (define n (stp-state-n-solved state))
    (values (cons n n-seq)
            (do-action state act))))

(define (viz result #:? [state #f])
  (define-assoc ([act-seq #f]) result)
  (cond
    [(and state act-seq)
     (list
      (plot
       #:width 800 #:height 600
       #:x-label "depth on solution path"
       #:y-label "# correct tiles"
       (lines (sequence->points (correct-tiles-seq state act-seq)))))]
    ['()]))

(define the-gui-domain
  (gui-domain/kw the-domain
                   #:label "STP"
                   #:state->pict stp->pict
                   #:action-codes '(up left down right)
                   #:result-viz-plots viz))
