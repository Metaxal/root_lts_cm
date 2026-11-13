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
         "../../from-lts-cm/byte-board.rkt"
         "po-lights-out.rkt"
         "pict.rkt"
         racket/dict
         racket/fixnum
         racket/snip
         racket/class
         define2)

(provide the-gui-domain)

(define (exact-floor x) (inexact->exact (floor x)))

(define (x+y->action lo x y)
  (define rrow (- (exact-floor (/ y cell-size)) (lights-row0 lo)))
  (define rcol (- (exact-floor (/ x cell-size)) (lights-col0 lo)))
  (and (<= (- row-dist) rrow row-dist)
       (<= (- col-dist) rcol col-dist)
       (+ (* window-width (+ rrow row-dist))
          (+ rcol col-dist))))

(define (result-viz-plots result #:? [state #f])
  (define act-seq (dict-ref result 'act-seq #f))
  (cond
    [(and act-seq state)
     (define width (lights-width state))
     (define height (lights-height state))
     (define h (make-hash))
     (for/fold ([lo (make-solved-lights #:width width #:height height)])
               ([act act-seq])
       (define-values (row col) (action->row+col lo act))
       (when (board-in-bounds? lo row col)
         (hash-update! h (list row col) add1 0))
       (do-action lo act))
     (define n-unique
       (for/sum ([(_pos n) (in-hash h)] #:when (odd? n)) 1))
     (list
      (make-object string-snip% (format "#actions: ~a" (fxvector-length act-seq)))
      (make-object string-snip% (format "#unique actions: ~a" n-unique)))]
    [else
     '()]))

(define the-gui-domain
  (gui-domain/kw the-domain
                 #:label "💡 PO Lights Out (19×19, vision 5×5) 💡"
                 #:state->pict lights->pict
                 #:action-codes #f
                 #:mouse-event->action
                 (λ (lo ev x y)
                   (case (send ev get-event-type)
                     [(left-up) (x+y->action lo x y)]
                     [else #f]))
                 #:result-viz-plots result-viz-plots))

(module+ drracket
  (require "../../replay-gui.rkt"
           racket/gui)
  (parameterize ([current-eventspace (make-eventspace)])
    (send
     (gui-domain-frame the-gui-domain
                       (make-random-lights #:width 10 #:height 7 #:scrambles 100))
     show #t)))

(module+ main
  (require "../../replay-gui.rkt"
           racket/gui
           global)
  (define-global:natural1 *width* 19 "width of the board")
  (define-global:natural1 *height* 19 "height of the board")
  (define-global:natural0 *scrambles* 100 "length of the random walk to generate the board")

  (void (globals->command-line #:globals (list *width* *height* *scrambles*)))

  (parameterize ([current-eventspace (make-eventspace)])
    (send
     (gui-domain-frame the-gui-domain
                       (make-random-lights #:width (*width*) #:height (*height*) #:scrambles (*scrambles*)))
     show #t))
  (displayln "Press Enter to finish.")
  (read-line))
