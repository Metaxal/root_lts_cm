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

(require racket/gui/base
         racket/class
         racket/match
         pict
         pict/snip
         define2)

(provide (all-defined-out))

;; See usage in "log-analysis.rkt"
(define fixed-pasteboard%
  (class pasteboard%
    (define/augment (can-interactive-move? ev) #f)
    (define/augment (can-interactive-resize? ev) #f)
    (super-new)
    (send this set-area-selectable #f)
    (send this set-dragable #f)))

(define (button-pict txt)
  (define p (colorize (text txt) "white"))
  (cc-superimpose
   (colorize (filled-rounded-rectangle (+ 8 (pict-width p))
                                       (+ 8 (pict-height p))
                                       #:border-color "gray" #:border-width 2)
             "dimgray")
   p))

;; A simple snip% button
(define my-button-snip%
  (class pict-snip%
    (init-field label callback)
    (define/override (on-event dc x y edx edy ev)
      (when (eq? (send ev get-event-type) 'left-up)
        (callback this ev)))
    (super-new [pict (freeze (button-pict label))])
    ;; Make sure the snip can receive mouse events
    (send this set-flags (cons 'handles-events (send this get-flags)))))

;; Returns (x0 y0 x1 y1) of the snip within the pasteboard
(define (get-snip-coordinates pasteboard snip)
  (define-values (x0 y0 x1 y1) (values (box 0) (box 0) (box 0) (box 0)))
  (send pasteboard get-snip-location snip x0 y0 #f) ; top-left
  (send pasteboard get-snip-location snip x1 y1 #t) ; bottom-right
  (list (unbox x0) (unbox y0) (unbox x1) (unbox y1)))

;;; Place snips relative to each other in a pasteboard
;;; Usage: (define placer (make-snip-placer my-pasteboard))
;;;        (insert-snip placer snip 'below ...)

(struct snip-placer (pasteboard [last-snip #:mutable]))
(define (make-snip-placer pasteboard)
  (snip-placer pasteboard #f))
;; snip: snip?
;; placer: snip-placer?
;; where: (or (list x y) 'below-flushed 'below 'right 'right-of)
(define (insert-snip placer snip [where 'below-flushed] [from-snip (snip-placer-last-snip placer)] #:? [dx 0] #:? [dy 0])
  (define pb (snip-placer-pasteboard placer))
  (match-define (list x0 y0 x1 y1)
    (if from-snip
        (get-snip-coordinates pb from-snip)
        (list 0 0 0 0)))
  (define-values (x y)
    (match where
      [(list x y)      (values x y)]
      ['below-flushed  (values 0 y1)]
      ['below          (values x0 y1)]
      [(or 'right-of
           'right)     (values x1 y0)]
      [else (error 'insert-snip "unknown placement: ~v" where)]))

  (send pb insert snip (+ x dx) (+ y dy))
  (set-snip-placer-last-snip! placer snip))
