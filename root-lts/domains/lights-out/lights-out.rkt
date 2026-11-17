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

(require racket/list
         "../../from-lts-cm/encode.rkt"
         "../../from-lts-cm/byte-board.rkt"
         assert2
         "../../domain.rkt"
         "../../misc.rkt"
         define2/struct2
         define2)

(provide domain:lights-out
         (rename-out [domain:lights-out the-domain])
         collect-contexts
         (all-defined-out))

;**************************************************************************************;
;****                                  Lights Out                                  ****;
;**************************************************************************************;

;;; Lights Out: https://en.wikipedia.org/wiki/Lights_Out_(game)
;;; No domain-specific group-theoretic or linear-algebraic knowledge is used.

;; NOTICE: Boards larger than 8x7 require changing `lights->fixnum` / `fixnum->lights`.
(define game-width 7) ; must be an odd number

(define n-actions (* game-width game-width))

(struct2 lights board () #:transparent)

(define (board->lights brd)
  (lights/kw brd))

(define (make-solved-lights)
  (make-board game-width game-width 0))

(define (make-random-lights n)
  (define lo (make-solved-lights))
  (for ([i n]) (do-action! lo (random n-actions)))
  (board->lights lo))

(define lights->string board->string)

(define (collect-contexts lo _nd collect-context!)
  (define row0 (quotient game-width 2))
  (define col0 (quotient game-width 2))
  ;; 3x3 tiling of the whole board, no overlap.
  ;; Just this tiling is sufficient to find a fast policy.
  ;; Although we use a 'relative' tiling, it's relative to the fixed center,
  ;; so this amounts to an 'absolute' tiling.
  ;; That said, the solutions for the 7x7 are very suboptimal, which is likely
  ;; because the contexts bear too little information
  (board-relative-tiling/collect* lo
                                  #:collect! collect-context!
                                  #:row-dist 3 #:col-dist 3
                                  #:row-span 3 #:col-span 3
                                  #:row row0 #:col col0
                                  ; the pad value should not occur anyway
                                  #:max-value 1 #:pad-value 0))

(define (do-action! lo act)
  (define n-cols (board-n-cols lo))
  (define max-act (* (board-n-rows lo) n-cols))
  (unless (and (exact-integer? act) (<= 0 act (- max-act 1)))
    (raise-argument-error 'do-action! (format "integer in [0, ~a]" (- max-act 1)) act))
  (define-values (row col) (quotient/remainder act n-cols))
  (for ([dr (in-list '(-1 0 0 0 1))]
        [dc (in-list '(0 -1 0 1 0))])
    (define r (+ row dr))
    (define c (+ col dc))
    (when (board-in-bounds? lo r c)
      (board-set! lo r c (- 1 (board-ref lo r c))))))

(define (do-action lo act)
  (define lo2 (board-copy lo))
  (do-action! lo2 act)
  lo2)

(define (lights->fixnum lo)
  ;; A single fixnum is enough for boards up to 8x7 (≤ 60 bits)
  (for/fold ([enc 0])
            ([i (in-bytes (board->bytes lo))])
    (naturals->fixnum* enc [i 2])))

;; Assumes square board
(define (fixnum->lights n n-cols)
  (board->lights
   (list->board (fixnum->naturals n (make-list (* n-cols n-cols) 2))
                n-cols)))

(define (spec->lights spec)
  (unless (and (pair? spec)
               (exact-positive-integer? (car spec))
               (exact-nonnegative-integer? (cdr spec)))
    (error 'spec->lights "Invalid Lights Out spec: ~v" spec))
  (define n-cols (car spec))
  (fixnum->lights (cdr spec) n-cols))

(define (lights->spec lo)
  (cons (board-n-cols lo) (lights->fixnum lo)))

(define (get-visited-key lo _nd)
  (lights->fixnum lo))

(define (lights-solution? lo)
  (= (lights->fixnum lo) 0))

;; proba-switch: [0, 1]
;; The expected minimum number of actions to solve the board is width×height×proba-switch
(define (make-uniform-random-lights #:! proba-switch)
  (define lo (make-solved-lights))
  (for* ([act (in-range n-actions)]) ; = board-size
    (when (< (random) proba-switch)
      (do-action! lo act)))
  lo)

;=============;
;=== Tests ===;
;=============;

(module+ test
  (require rackunit)

  (define lo (make-random-lights 10))
  (check-equal? lo
                (spec->lights (lights->spec lo))))

;==============;
;=== Domain ===;
;==============;

(define domain:lights-out
  (domain/kw #:state? lights?
             #:n-actions n-actions
             #:transition do-action
             #:solved? lights-solution?
             #:make-solved-state make-solved-lights
             #:state->string lights->string
             #:serialize lights->spec
             #:deserialize spec->lights
             #:get-visited-key (λ (state) (get-visited-key state #f))
             #:file-prefix "lights-out"))

;================;
;=== Datasets ===;
;================;

(define (generate-hard-file #:! n-problems #:! proba-switch #:? [dir "data"] #:? [exists 'skip])
  (assert (<= 0. proba-switch 1.))
  (define (get-problems)
    (for/list ([i (in-range n-problems)])
      (make-uniform-random-lights #:proba-switch proba-switch)))
  (define fname (format "lights-out-~a-size~a-~a-random~a.rktd"
                        n-problems game-width game-width proba-switch))
  (define fpath (build-path dir fname))
  (domain-write-problems-to-file domain:lights-out
                                 #:get-problems get-problems
                                 #:file fpath
                                 #:exists exists))

