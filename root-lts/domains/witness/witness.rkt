#lang racket/base
#| Copyright 2023-2026 DeepMind Technologies Limited.

Licensed under the Apache License, Version 2.0 (the "License");
you may not use this file except in compliance with the License.
You may obtain a copy of the License at

https://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.|#

;; State representation and transitions adapted from
;; https://github.com/google-deepmind/levintreesearch_cm (commit 53354f0).

(require "../../from-lts-cm/encode.rkt"
         "../../from-lts-cm/byte-board.rkt"
         racket/string
         racket/match
         racket/list
         "../../domain.rkt"
         "../../misc.rkt"
         define2)

(provide domain:witness
         (rename-out [domain:witness the-domain])
         collect-contexts
         (all-defined-out))

;***************************************************************************************;
;****                                  The Witness                                  ****;
;***************************************************************************************;

(define n-actions 4)
(define max-color 4)

(define NO_SEG #b00)
(define V_SEG  #b01)
(define H_SEG  #b10)
(define HV_SEG #b11)
(define dots-max-value HV_SEG)

;; row0, col0: tip of the snake
;; rowg, colg: goal position in dots
(struct witness (colors dots [row0 #:mutable] [col0 #:mutable] rowg colg)
  #:transparent)

;; Convert a problem read from the .rktd files to a witness struct
(define (spec->witness spec)
  (match spec
    [(list (list n-rows n-cols) (list row0 col0) (list rowg colg) colors)
     (unless (and (exact-positive-integer? n-rows) (exact-positive-integer? n-cols))
       (error 'spec->witness "Invalid board dimensions (~v x ~v) in ~v" n-rows n-cols spec))
     (unless (and (list? colors) (= (length colors) (* n-rows n-cols)))
       (error 'spec->witness
              "Expected ~a color cells for ~ax~a board, got ~v"
              (* n-rows n-cols) n-rows n-cols (and (list? colors) (length colors))))
     (unless (and (exact-integer? row0) (<= 0 row0 n-rows)
                  (exact-integer? col0) (<= 0 col0 n-cols)
                  (exact-integer? rowg) (<= 0 rowg n-rows)
                  (exact-integer? colg) (<= 0 colg n-cols))
       (error 'spec->witness
              "Out-of-bounds start (~v, ~v) or goal (~v, ~v) for ~ax~a board"
              row0 col0 rowg colg n-rows n-cols))
     (for ([c (in-list colors)])
       (unless (and (exact-integer? c) (<= 0 c max-color))
         (error 'spec->witness "Invalid cell color ~v (expected integer in [0, ~a])" c max-color)))
     (define dots (make-board (+ n-rows 1) (+ n-cols 1) 0))
     (witness (board (list->bytes colors) n-rows n-cols) dots row0 col0 rowg colg)]
    [else
     (error 'spec->witness "Invalid witness problem spec: ~v" spec)]))

;; Also used by pict.rkt to generate a picture.
(define (witness->string wit)
  (define dots (witness-dots wit))
  (define colors (witness-colors wit))
  (define n-rows (board-n-rows dots))
  (define n-cols (board-n-cols dots))
  (string-append*
   (for/list ([r (in-range n-rows)])
     (define inter-strs
       (for/list ([c (in-range n-cols)])
         (define bits 0)
         (define n-set 0)
         (for ([dr (in-list '(-1 0 0 0))]
               [dc (in-list '(0 -1 0 0))]
               [seg_check (list V_SEG H_SEG V_SEG H_SEG)] ; up left down right
               [i (in-range 3 -1 -1)])
           (define r2 (+ r dr))
           (define c2 (+ c dc))
           (when (and (board-in-bounds? dots r2 c2)
                      (> (bitwise-and seg_check (board-ref dots r2 c2)) 0))
             (set! bits (bitwise-ior bits (arithmetic-shift 1 i)))
             (set! n-set (+ n-set 1))))
         (define ch
           (case bits
             [(#b1010) "│"]
             [(#b0101) "─"]
             [(#b1100) "┘"]
             [(#b0110) "┐"]
             [(#b0011) "┌"]
             [(#b1001) "└"]
             [else (cond [(> n-set 2)
                          (error "More than 2 bits set at " r c dots)]
                         [(and (= r (witness-rowg wit)) (= c (witness-colg wit)))
                          "*"]
                         [else " "])]))
         (string-append ch (if (> (bitwise-and H_SEG (board-ref dots r c)) 0) "─" " "))))
     (define row-strs
       (for/list ([c (in-range n-cols)])
         (define inter
           (if (> (bitwise-and V_SEG (board-ref dots r c)) 0)
               "│"
               " "))
         (define color
           (if (board-in-bounds? colors r c)
               (number->string (board-ref colors r c))
               " "))
         (string-append inter color)))
     (string-append (string-append* inter-strs)
                    "\n"
                    (string-append* row-strs)
                    "\n"))))

(define (move! wit act)
  (define row (witness-row0 wit))
  (define col (witness-col0 wit))
  (define drow (list-ref drows act))
  (define dcol (list-ref dcols act))
  (define row2 (+ drow row))
  (define col2 (+ dcol col))
  (define dots (witness-dots wit))
  (cond [(and (board-in-bounds? dots row2 col2)
              (= (board-ref dots row2 col2) NO_SEG)
              (let ([up   (if (> row2 0) (board-ref dots (- row2 1) col2) NO_SEG)]
                    [left (if (> col2 0) (board-ref dots row2 (- col2 1)) NO_SEG)])
                (= 0 (bitwise-ior (bitwise-and up V_SEG)
                                  (bitwise-and left H_SEG)))))
         (case act
           [(0) (board-set! dots row2 col2 (bitwise-ior V_SEG (board-ref dots row2 col2)))]
           [(1) (board-set! dots row2 col2 (bitwise-ior H_SEG (board-ref dots row2 col2)))]
           [(2) (board-set! dots row col (bitwise-ior V_SEG (board-ref dots row col)))]
           [(3) (board-set! dots row col (bitwise-ior H_SEG (board-ref dots row col)))])
         (set-witness-row0! wit row2)
         (set-witness-col0! wit col2)]
        [else
         #false]))

(define (witness-solution? wit)
  (let/ec return
    (unless (and (= (witness-rowg wit) (witness-row0 wit))
                 (= (witness-colg wit) (witness-col0 wit)))
      (return #false))
    (define colors (witness-colors wit))
    (define n-rows (board-n-rows colors))
    (define n-cols (board-n-cols colors))
    (define dots (witness-dots wit))
    (define visited-colors (board-copy colors))

    (define to-visit (for*/list ([r (in-range n-rows)]
                                 [c (in-range n-cols)]
                                 #:do [(define color (board-ref colors r c))]
                                 #:unless (= color 0))
                       (list r c color)))
    (let loop ([to-visit to-visit])
      (when (empty? to-visit) (return #true))
      (define-values (row col color) (apply values (first to-visit)))
      (set! to-visit (rest to-visit))
      (for ([drow (in-list drows)]
            [dcol (in-list dcols)]
            [test-seg (in-list (list H_SEG V_SEG H_SEG V_SEG))])
        (define row2 (+ row drow))
        (define col2 (+ col dcol))
        (when (board-in-bounds? colors row2 col2)
          (define seg (board-ref dots (max row row2) (max col col2)))
          (unless (or (= seg test-seg)
                      (= seg HV_SEG))
            (define neighbour-color (board-ref visited-colors row2 col2))
            (cond [(= neighbour-color 0)
                   (board-set! visited-colors row2 col2 color)
                   (set! to-visit (cons (list row2 col2 color) to-visit))]
                  [(not (= neighbour-color color))
                   (return #false)]))))
      (loop to-visit))))

(define (witness-copy wit)
  (match-define (witness colors dots row0 col0 rowg colg) wit)
  (witness colors (board-copy dots) row0 col0 rowg colg))

(define (do-action wit act)
  (define wit2 (witness-copy wit))
  (move! wit2 act)
  wit2)

(define (get-visited-key wit _nd)
  (board->bytes (witness-dots wit)))

;================;
;=== Contexts ===;
;================;

(define pad-color (+ max-color 1))
(define pad-dot HV_SEG)
(define max-dot (max dots-max-value pad-dot))

(define cbase (+ pad-color 1))
(define csize9 (expt cbase 9))
(define csize4 (expt cbase 4))
(define csize2 (expt cbase 2))

;; Unrolled equivalent of `lts-cm`'s coupled (dots, colors) relative tilings (~4.3x faster).
(define (collect-contexts wit _nd collect-context!)
  (match-define (witness colors dots row0 col0 rowg colg) wit)
  (collect-context! (+ (* rowg (board-n-cols dots)) colg))
  (define dots-buf (make-vector 125 0))
  (define i 0)
  (board-relative-tiling/collect* dots
                                  #:collect! (λ (d)
                                               (vector-set! dots-buf i d)
                                               (set! i (+ i 1)))
                                  #:row row0 #:col col0
                                  #:max-value max-dot #:pad-value pad-dot
                                  #:tilings ([4 4 3 3]
                                             [4 4 2 2]
                                             [1 1 2 1]
                                             [1 1 1 2]))
  (set! i 0)
  (board-relative-tiling/collect* colors
                                  #:collect! (λ (c)
                                               (define csize
                                                 (cond [(< i 49) csize9]
                                                       [(< i 113) csize4]
                                                       [else csize2]))
                                               (collect-context! (+ (* (vector-ref dots-buf i) csize) c))
                                               (set! i (+ i 1)))
                                  #:row row0 #:col col0
                                  #:max-value pad-color #:pad-value pad-color
                                  #:tilings ([4 4 3 3]
                                             [4 4 2 2]
                                             [1 1 2 1]
                                             [1 1 1 2])))

(define domain:witness
  (domain/kw #:state? witness?
             #:n-actions n-actions
             #:transition do-action
             #:solved? witness-solution?
             #:state->string witness->string
             #:serialize (λ (wit) (error "not implemented"))
             #:deserialize spec->witness
             #:get-visited-key (λ (state) (get-visited-key state #f))))

;=============;
;=== Tests ===;
;=============;

(module+ test
  (require racket/dict
           rackunit)

  (define (ref-collect-contexts wit collect-context!)
    (match-define (witness colors dots row0 col0 rowg colg) wit)
    (define (tiling! row-dist col-dist row-span col-span)
      (define ds '())
      (board-relative-tiling/collect dots
                                     #:collect! (λ (x) (set! ds (cons x ds)))
                                     #:row-dist row-dist #:col-dist col-dist
                                     #:row-span row-span #:col-span col-span
                                     #:row row0 #:col col0 #:max-value max-dot #:pad-value pad-dot)
      (define cs '())
      (board-relative-tiling/collect colors
                                     #:collect! (λ (x) (set! cs (cons x cs)))
                                     #:row-dist row-dist #:col-dist col-dist
                                     #:row-span row-span #:col-span col-span
                                     #:row row0 #:col col0 #:max-value pad-color #:pad-value pad-color)
      (define color-code-size (expt (+ pad-color 1) (* col-span row-span)))
      (for ([d (in-list (reverse ds))]
            [c (in-list (reverse cs))])
        (collect-context! (naturals->fixnum* d [c color-code-size]))))
    (collect-context! (naturals->fixnum* [rowg (board-n-rows dots)] [colg (board-n-cols dots)]))
    (tiling! 4 4 3 3)
    (tiling! 4 4 2 2)
    (tiling! 1 1 2 1)
    (tiling! 1 1 1 2))

  (define w0 (spec->witness '((4 4) (0 0) (4 4) (1 2 1 0 0 1 2 2 1 0 0 3 3 3 0 1))))
  (for ([w (in-list (list w0
                          (do-action w0 2)
                          (do-action (do-action w0 2) 3)
                          (do-action (do-action (do-action w0 2) 3) 2)))])
    (define ref '())
    (define fast '())
    (ref-collect-contexts w (λ (c) (set! ref (cons c ref))))
    (collect-contexts w #f (λ (c) (set! fast (cons c fast))))
    (check-equal? fast ref))

  (define spec1 '((4 4) (0 0) (4 2) (4 2 0 0 4 0 2 2 0 0 2 2 0 0 0 0)))
  (define (sym->act sym)
    (case sym [(up) 0] [(left) 1] [(down) 2] [(right) 3]))

  (for ([(sol? acts)
         (in-dict (list '(#true  down down right up up right right down down down left down)
                        '(#false down down right up up right right down down down left down right)
                        '(#false down down right up up right right down down down left)
                        '(#true  right down down down down right)
                        '(#false right right down down down down)))])
    (define wit (spec->witness spec1))
    (for ([act (map sym->act acts)])
      (move! wit act))
    (check-equal? (witness-solution? wit) sol?))

  (let ()
    (define wit (spec->witness spec1))
    (define acts '(down right down left down right right up
                        left up left right right up left down up
                        left down left down left))
    (define rc-seq
      (for/list ([act acts])
        (move! wit (sym->act act))
        (list (witness-row0 wit) (witness-col0 wit))))
    (check-equal? rc-seq
                  '((1 0) (1 1) (2 1) (2 0) (3 0) (3 1) (3 2) (2 2)
                          (2 2) (1 2) (1 2) (1 3) (1 4) (0 4) (0 3) (0 3) (0 3)
                          (0 2) (0 2) (0 1) (0 1) (0 1)))))
