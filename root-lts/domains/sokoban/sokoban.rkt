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

(require racket/performance-hint
         racket/list
         racket/string
         racket/fixnum
         "../../from-lts-cm/byte-board.rkt"
         "../../misc.rkt"
         "../../domain.rkt"
         define2)

(provide (all-defined-out)
         domain:sokoban
         (rename-out [domain:sokoban the-domain]))

;***************************************************************************************;
;****                                    Sokoban                                    ****;
;***************************************************************************************;

(define n-actions 4) ; 0=up 1=left 2=down 3=right

(define empty-cell  #b0000)
(define goal        #b0001)
(define box         #b0010)
(define goal+box    #b0011)
(define player      #b0100)
(define goal+player #b0101)
(define wall        #b1000)

(define max-cell (max empty-cell wall goal box player goal+box goal+player))

(define-inline (has-goal? c)
  (bitwise-bit-set? c 0))
(define-inline (has-box? c)
  (bitwise-bit-set? c 1))
(define-inline (has-player? c)
  (bitwise-bit-set? c 2))

;; undo-action: (or/c 0 1 2 3 4)
;; 4 is for no inverse/undo action. Playing this action undoes the previous action.
(struct sokoban board ([player-row #:mutable]
                       [player-col #:mutable]
                       [n-solved #:mutable]
                       n-boxes
                       [undo-action #:mutable])
  #:transparent)

(define (sokoban-copy soko)
  (sokoban (bytes-copy (board-vec soko))
           (board-n-rows        soko)
           (board-n-cols        soko)
           (sokoban-player-row  soko)
           (sokoban-player-col  soko)
           (sokoban-n-solved    soko)
           (sokoban-n-boxes     soko)
           (sokoban-undo-action soko)))

(define (normalize-line line n-cols)
  (define m (regexp-match-positions #px"^ *(#.*#) *$|^ *(#) *$" line))
  (define p (and m (or (second m) (third m))))
  (unless p (error 'normalize-line "Cannot normalize sokoban line: ~v (n-cols: ~a)" line n-cols))
  (string-append
   (make-string (car p) #\#)
   (substring line (car p) (cdr p))
   (make-string (- n-cols (cdr p)) #\#)))

;; Builds a sokoban struct from a string representing a sokoban level in standard notation,
;; and normalizes the lines by padding the lhs and rhs with walls.
(define (string->sokoban str)
  (define l (string-split (string-trim str #px" *\n") "\n"))
  (when (null? l)
    (error 'string->sokoban "Empty sokoban level string"))
  (define n-rows (length l))
  (define n-cols (apply max (map string-length l)))
  (define vec
    (apply
     bytes
     (for*/list ([row (in-list l)]
                 #:do [(define row2 (normalize-line row n-cols))]
                 [c (in-string row2)])
       (case c
         [(#\space) empty-cell]
         [(#\#) wall]
         [(#\$) box]
         [(#\@) player]
         [(#\.) goal]
         [(#\*) goal+box]
         [(#\+) goal+player]
         [else (error "Unknown character:" c)]))))
  (define n-players
    (for/sum ([c (in-bytes vec)])
      (if (has-player? c) 1 0)))
  (unless (= n-players 1)
    (error 'string->sokoban "Expected exactly 1 player in sokoban level, found ~a" n-players))
  (define n-boxes
    (for/sum ([c (in-bytes vec)])
      (if (has-box? c) 1 0)))
  (define n-solved
    (for/sum ([c (in-bytes vec)])
      (if (fx= c goal+box) 1 0)))

  (define soko (sokoban vec n-rows n-cols 0 0 n-solved n-boxes n-actions))
  (define-values (prow pcol) (find-player soko))
  (unless (and prow pcol)
    (error 'string->sokoban "Player position not found in sokoban level"))
  (set-sokoban-player-row! soko prow)
  (set-sokoban-player-col! soko pcol)
  soko)

(define (sokoban->string soko)
  (string-join
   (for/list ([row (in-range (board-n-rows soko))])
     (apply
      string
      (for/list ([col (in-range (board-n-cols soko))])
        (define c (board-ref soko row col))
        (cond [(= c empty-cell)  #\space]
              [(= c wall)        #\#]
              [(= c box)         #\$]
              [(= c player)      #\@]
              [(= c goal)        #\.]
              [(= c goal+box)    #\*]
              [(= c goal+player) #\+]
              [else (error 'sokoban->string "Invalid sokoban cell value: ~v" c)]))))
   "\n"))

(define (find-player soko)
  (define-values (r c) (board-find soko player))
  (if r
      (values r c)
      (board-find soko goal+player)))

(define (sokoban-solution? soko)
  (fx= (sokoban-n-boxes soko)
       (sokoban-n-solved soko)))

;; Modifies the soko board by moving the player by drow rows and dcol cols if possible.
;; Returns 'box if a box is moved, #false if the player is hitting a wall (no movement),
;; and #true if the player is moving freely (action can be undone).
(define (move! soko drow dcol)
  (define row (sokoban-player-row soko))
  (define col (sokoban-player-col soko))
  (define row2 (+ row drow))
  (define col2 (+ col dcol))
  (define c2 (board-ref soko row2 col2))
  (cond
    [(has-box? c2)
     ;; Cannot be out of bounds as boards MUST have a layer of surrounding walls.
     (define row3 (+ row2 drow))
     (define col3 (+ col2 dcol))
     (define c3 (board-ref soko row3 col3))
     (cond [(or (fx= c3 wall) (has-box? c3))
            #false]
           [else
            (define dscore
              (- (if (has-goal? c3) 1 0)
                 (if (has-goal? c2) 1 0)))
            (define c (board-ref soko row col))
            (board-set! soko row  col  (bitwise-xor c  player))
            (board-set! soko row2 col2 (bitwise-xor c2 player box))
            (board-set! soko row3 col3 (bitwise-xor c3 box))
            (set-sokoban-player-row! soko row2)
            (set-sokoban-player-col! soko col2)
            (set-sokoban-n-solved! soko (+ (sokoban-n-solved soko) dscore))
            'box])]
    [(fx= c2 wall)
     #false]
    [else
     (define c (board-ref soko row col))
     (board-set! soko row  col  (bitwise-xor c  player))
     (board-set! soko row2 col2 (bitwise-xor c2 player))
     (set-sokoban-player-row! soko row2)
     (set-sokoban-player-col! soko col2)
     #true]))

;; Like move! but returns a state copy. The undo action is recorded in the new state.
(define (do-action soko act)
  (define soko2 (sokoban-copy soko))
  (define drow (list-ref drows act))
  (define dcol (list-ref dcols act))
  (define trace (move! soko2 drow dcol))
  (define new-undo-action
    (if (eq? trace #true)
        (modulo (+ act 2) 4)
        n-actions))
  (set-sokoban-undo-action! soko2 new-undo-action)
  soko2)

;; Returns the minimum information of the state of the sokoban board: position of the player
;; and sorted positions of the boxes (invariant to box labels, up to 65535 cells).
(define (sokoban->compact-state soko)
  (define n (+ 1 (sokoban-n-boxes soko))) ; player at pos 0
  (define bts (make-bytes (* 2 n) 0))
  (for/fold ([box-id 2])
            ([c (in-bytes (board->bytes soko))] [i (in-naturals)])
    (cond [(has-player? c)
           (define low (bitwise-and i 255))
           (define high (arithmetic-shift i -8))
           (bytes-set! bts 0 low)
           (bytes-set! bts 1 high)
           box-id]
          [(has-box? c)
           (define low (bitwise-and i 255))
           (define high (arithmetic-shift i -8))
           (bytes-set! bts box-id low)
           (bytes-set! bts (+ box-id 1) high)
           (+ box-id 2)]
          [else box-id]))
  bts)

(define (get-visited-key soko _nd)
  (sokoban->compact-state soko))

;================;
;=== Contexts ===;
;================;

;; Single-pass unrolled equivalent of `lts-cm`'s 6 relative tilings (~8.9x faster, 0 GC).
(define (collect-contexts soko _nd collect-context!)
  (collect-context! (sokoban-undo-action soko))
  (board-relative-tiling/collect* soko
                                  #:collect! collect-context!
                                  #:row (sokoban-player-row soko)
                                  #:col (sokoban-player-col soko)
                                  #:max-value max-cell #:pad-value wall
                                  #:tilings ([4 4 3 3]
                                             [3 2 4 2]
                                             [2 3 2 4]
                                             [2 2 2 2]
                                             [1 1 1 2]
                                             [1 1 2 1])))

(define domain:sokoban
  (domain/kw #:state? sokoban?
             #:n-actions n-actions
             #:transition do-action
             #:solved? sokoban-solution?
             #:state->string sokoban->string
             #:serialize sokoban->string
             #:deserialize string->sokoban
             #:get-visited-key (λ (soko) (get-visited-key soko #f))
             #:file-prefix "sokoban"))

;=============;
;=== Tests ===;
;=============;

(module+ test
  (require rackunit)

  (define (ref-collect-contexts soko collect-context!)
    (define row0 (sokoban-player-row soko))
    (define col0 (sokoban-player-col soko))
    (collect-context! (sokoban-undo-action soko))
    (for ([t (in-list '((4 4 3 3) (3 2 4 2) (2 3 2 4) (2 2 2 2) (1 1 1 2) (1 1 2 1)))])
      (board-relative-tiling/collect soko
                                     #:collect! collect-context!
                                     #:row-dist (first t) #:col-dist (second t)
                                     #:row-span (third t) #:col-span (fourth t)
                                     #:row row0 #:col col0 #:max-value max-cell #:pad-value wall)))

  (define s0 (string->sokoban "#######\n#  .  #\n#  $  #\n#  @  #\n#######"))
  (for ([s (in-list (list s0
                          (do-action s0 0)
                          (do-action s0 1)
                          (do-action (do-action s0 1) 0)))])
    (define ref '())
    (define fast '())
    (ref-collect-contexts s (λ (c) (set! ref (cons c ref))))
    (collect-contexts s #f (λ (c) (set! fast (cons c fast))))
    (check-equal? fast ref))

  (let ()
    (define soko1 (string->sokoban "###########\n# $ $ @$. #\n###########"))
    (check = (sokoban-n-boxes soko1) 3)
    (check = (sokoban-n-solved soko1) 0)
    (check eq? 'box (move! soko1 0 1))
    (check = (sokoban-n-solved soko1) 1)
    (check eq? 'box (move! soko1 0 1))
    (check = (sokoban-n-solved soko1) 0)
    (check eq? #f (move! soko1 1 0))
    (check equal? (sokoban->string soko1) "###########\n# $ $   +$#\n###########")
    (check eq? #t (move! soko1 0 -1))
    (check eq? #t (move! soko1 0 -1))
    (check eq? #t (move! soko1 0 -1))
    (check eq? 'box (move! soko1 0 -1))
    (check eq? #f (move! soko1 0 -1))
    (check equal? (sokoban->string soko1) "###########\n# $$@   .$#\n###########"))

  (let ()
    (define soko1 (string->sokoban "###########\n# $ $ @$. #\n###########"))
    (check equal? (bytes->list (sokoban->compact-state soko1)) '(17 0 13 0 15 0 18 0))))
