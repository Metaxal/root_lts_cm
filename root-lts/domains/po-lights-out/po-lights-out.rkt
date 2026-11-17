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

(require racket/match
         "../../from-lts-cm/byte-board.rkt"
         (only-in "../../from-lts-cm/misc.rkt" ids->assoc)
         assert2
         "../../domain.rkt"
         "../../misc.rkt"
         define2/struct2
         (only-in "../../root-lts.rkt" node node-act)
         define2)

(provide domain:po-lights-out
         (rename-out [domain:po-lights-out the-domain])
         collect-contexts
         (struct-out lights)
         (all-defined-out))

;***************************************************************************************;
;****          Partially Observable Lights Out (Board: 19×19, Vision: 5×5)          ****;
;***************************************************************************************;

;;; Partially Observable Lights Out (POLO):
;;; The agent only observes and acts within a 5x5 local window centered on its
;;; previous action (row0, col0), and tracks its position (row0, col0) via odometry.
;;; Because the full board outside the 5x5 window is unobserved, duplicate detection
;;; uses the partial state (row0, col0, 5x5 window).
;;;
;;; Lights Out: https://en.wikipedia.org/wiki/Lights_Out_(game)
;;; No domain-specific group/linear-algebraic knowledge is used.

(define window-width 5) ; odd window size
(define window-height 5)
(define row-dist (quotient window-height 2)) ; 2
(define col-dist (quotient window-width 2))  ; 2
(define n-actions (* window-width window-height)) ; 25

;; row0, col0: row and column of the center of the agent's 5x5 window (0 <= row0, col0 < 32)
;; n-on: total number of lit cells on the board (used only by `lights-solution?` = (= n-on 0))
(struct2 lights board ([n-on #:mutable] [row0 #:mutable] [col0 #:mutable])
         #:transparent)

(define lights-width board-n-cols)
(define lights-height board-n-rows)

(define lights->string board->string)

;; NOTICE: Does NOT copy the board; wraps a `lights` struct around `brd`.
(define (board->lights brd)
  (define n-on (for/sum ([b (in-bytes (board-vec brd))]) b))
  (lights/kw brd #:n-on n-on #:row0 0 #:col0 0))

(define (make-solved-lights #:! width #:! height)
  (board->lights (make-board height width 0)))

(define (make-random-lights #:! width #:! height #:! scrambles)
  (define lo (make-solved-lights #:width width #:height height))
  (for ([i (in-range scrambles)]) (do-action! lo (random n-actions)))
  (set-lights-row0! lo 0)
  (set-lights-col0! lo 0)
  lo)

;; proba-switch: [0, 1]
(define (make-uniform-random-lights #:! width #:! height #:! proba-switch)
  (define lo (make-solved-lights #:width width #:height height))
  (for* ([row (in-range height)]
         [col (in-range width)])
    (when (< (random) proba-switch)
      (press-switch! lo row col)))
  (set-lights-row0! lo 0)
  (set-lights-col0! lo 0)
  lo)

;; Flips a light and its 4 orthogonal neighbors, maintaining `n-on` and updating `(row0, col0)`.
(define (press-switch! lo row col)
  (define n-rows (board-n-rows lo))
  (define n-cols (board-n-cols lo))
  (when (and (< -1 row n-rows)
             (< -1 col n-cols))
    (define bts (board-vec lo))
    (define idx0 (+ (* row n-cols) col))
    (define-syntax-rule (flip idx)
      (let ([new-on (- 1 (bytes-ref bts idx))])
        (bytes-set! bts idx new-on)
        (- (* new-on 2) 1)))
    (define d0 (flip idx0))
    (define d1 (if (> row 0)            (flip (- idx0 n-cols)) 0))
    (define d2 (if (> col 0)            (flip (- idx0 1))      0))
    (define d3 (if (< (+ col 1) n-cols) (flip (+ idx0 1))      0))
    (define d4 (if (< (+ row 1) n-rows) (flip (+ idx0 n-cols)) 0))
    (set-lights-n-on! lo (+ (lights-n-on lo) d0 d1 d2 d3 d4))
    (set-lights-row0! lo row)
    (set-lights-col0! lo col)))

(define (action->row+col lo act)
  (unless (and (exact-integer? act) (<= 0 act (- n-actions 1)))
    (raise-argument-error 'action->row+col "integer in [0, 24]" act))
  (define-values (drow dcol) (quotient/remainder act window-width))
  (values (+ (lights-row0 lo) drow (- row-dist))
          (+ (lights-col0 lo) dcol (- col-dist))))

(define (do-action! lo act)
  (define-values (row col) (action->row+col lo act))
  (press-switch! lo row col))

(define do-action
  (case-lambda
    [(lo act)
     (define lo2
       (lights (bytes-copy (board-vec lo))
               (board-n-rows lo)
               (board-n-cols lo)
               (lights-n-on lo)
               (lights-row0 lo)
               (lights-col0 lo)))
     (do-action! lo2 act)
     lo2]
    [(lo . acts)
     (define lo2
       (lights (bytes-copy (board-vec lo))
               (board-n-rows lo)
               (board-n-cols lo)
               (lights-n-on lo)
               (lights-row0 lo)
               (lights-col0 lo)))
     (for ([act (in-list acts)]) (do-action! lo2 act))
     lo2]))

(define (lights-solution? lo)
  (= (lights-n-on lo) 0))

(define (lights->serial lo)
  (struct->vector lo))

;; NOTICE: Resets the agent's position to (0, 0) unless `keep-pos?` is #true.
(define (serial->lights s #:? [keep-pos? #false])
  (match s
    [(vector 'struct:lights bts n-rows n-cols n-on row0 col0)
     (unless (and (bytes? bts)
                  (exact-positive-integer? n-rows)
                  (exact-positive-integer? n-cols)
                  (= (bytes-length bts) (* n-rows n-cols)))
       (error 'serial->lights "Invalid board bytes/dimensions in serialized lights: ~v" s))
     (lights/kw (board (bytes-copy bts) n-rows n-cols)
                #:n-on n-on #:row0 (if keep-pos? row0 0) #:col0 (if keep-pos? col0 0))]
    [else
     (error 'serial->lights "cannot deserialize to lights: ~v" s)]))

;================;
;=== Contexts ===;
;================;

;; 10 mutex sets for the 5x5 window:
;; 9 overlapping 3x3 tiles (with out-of-bounds cells padded as 2) + 1 last-action context.
(define (collect-contexts lo nd collect-context!)
  (board-relative-tiling/collect* lo
                                  #:collect! collect-context!
                                  #:row (lights-row0 lo) #:col (lights-col0 lo)
                                  #:row-dist 2 #:col-dist 2
                                  #:row-span 3 #:col-span 3
                                  #:max-value 2 #:pad-value 2)
  (collect-context! (or (node-act nd) n-actions)))

;===================================;
;=== Partial-State Visited Key   ===;
;===================================;

;; Packs the 25 in-bounds light bits of the 5x5 window centered at (row0, col0)
;; into a 25-bit non-negative fixnum (out-of-bounds cells contribute 0 bits).
(define (lights->window-bits25 lo)
  (define bts (board-vec lo))
  (define n-rows (board-n-rows lo))
  (define n-cols (board-n-cols lo))
  (define r-start (- (lights-row0 lo) row-dist))
  (define c-start (- (lights-col0 lo) col-dist))
  (for/fold ([acc 0])
            ([dr (in-range 5)])
    (define r (+ r-start dr))
    (if (< -1 r n-rows)
        (let ([r-off (* r n-cols)])
          (for/fold ([acc acc])
                    ([dc (in-range 5)])
            (define c (+ c-start dc))
            (bitwise-ior (arithmetic-shift acc 1)
                         (if (< -1 c n-cols)
                             (bytes-ref bts (+ r-off c))
                             0))))
        (arithmetic-shift acc 5))))

;; Partial-state key: (row0, col0) + 5x5 local window packed into a 35-bit non-negative fixnum
;; (5-bit row0 + 5-bit col0 + 25 window bits; supports board dimensions up to 32x32).
(define (lights->pos+window-fixnum lo)
  (define row0 (lights-row0 lo))
  (define col0 (lights-col0 lo))
  (unless (and (<= 0 row0 31) (<= 0 col0 31))
    (error 'lights->pos+window-fixnum
           "Expected 0 <= row0, col0 < 32 for 35-bit fixnum key, got (~a, ~a)" row0 col0))
  (define pos10 (bitwise-ior (arithmetic-shift row0 5) col0))
  (bitwise-ior (arithmetic-shift pos10 25)
               (lights->window-bits25 lo)))

;================;
;=== Datasets ===;
;================;

(define (generate-hard-file #:! n-problems #:! min-size #:! max-size #:! proba-switch #:? [dir "data"] #:? [exists 'skip])
  (assert (<= 0. proba-switch 1.))
  (define (get-problems)
    (for/list ([i (in-range n-problems)])
      (define width  (+ min-size (random (+ 1 (- max-size min-size)))))
      (define height (+ min-size (random (+ 1 (- max-size min-size)))))
      (make-uniform-random-lights #:width width #:height height #:proba-switch proba-switch)))
  (define fname (format "po-lights-out-~a-size~a-~a-random~a.rktd"
                        n-problems min-size max-size proba-switch))
  (define fpath (build-path dir fname))
  (domain-write-problems-to-file domain:po-lights-out
                                 #:get-problems get-problems
                                 #:file fpath
                                 #:exists exists)
  fpath)

;==============;
;=== Domain ===;
;==============;

(define domain:po-lights-out
  (domain/kw #:state? lights?
             #:n-actions n-actions
             #:transition do-action
             #:solved? lights-solution?
             #:make-solved-state (λ () (make-solved-lights #:width 19 #:height 19))
             #:state->string lights->string
             #:serialize lights->serial
             #:deserialize serial->lights
             #:get-visited-key lights->pos+window-fixnum
             #:file-prefix "po-lights-out"))

;=============;
;=== Tests ===;
;=============;

;; Given a position relative to (row0, col0), return the corresponding action in 0..24.
(define (rel-action->action drow dcol)
  (+ (* (+ row-dist drow) window-width)
     (+ col-dist dcol)))

(module+ test
  (require rackunit)

  (define lo (make-random-lights #:width 10 #:height 10 #:scrambles 10))
  (check-equal? lo (serial->lights (lights->serial lo)))

  (let ()
    (define lo (make-random-lights #:width 3 #:height 3 #:scrambles 100))
    (define lo2 (do-action lo
                           (rel-action->action 1 2)
                           (rel-action->action 0 0)))
    (check-equal? (board->bytes lo) (board->bytes lo2)))

  (let ()
    (define lo (serial->lights #(struct:lights #"\0\0\0\1\1\0\0\1\1" 3 3 4 0 0)))
    (define lo2 (do-action lo
                           (rel-action->action 0 0)
                           (rel-action->action 2 2)
                           (rel-action->action 0 -1)
                           (rel-action->action -1 0)
                           (rel-action->action 0 0)))
    (check-equal? lo2 (serial->lights #(struct:lights #"\1\1\0\0\0\1\1\1\1" 3 3 6 1 1)
                                      #:keep-pos? #true)))

  ;; Verify exact injectivity of lights->pos+window-fixnum and 10-mutex-set context count
  (let ()
    (define (ternary-window lo)
      (define n-rows (board-n-rows lo))
      (define n-cols (board-n-cols lo))
      (define r0 (lights-row0 lo))
      (define c0 (lights-col0 lo))
      (for*/vector ([dr (in-range -2 3)]
                    [dc (in-range -2 3)])
        (define r (+ r0 dr))
        (define c (+ c0 dc))
        (if (and (<= 0 r (- n-rows 1)) (<= 0 c (- n-cols 1)))
            (board-ref lo r c)
            2)))
    (define samples
      (for/list ([i (in-range 400)])
        (define sz (list-ref '(3 5 7 11 19) (modulo i 5)))
        (define lo (make-uniform-random-lights #:width sz #:height sz #:proba-switch 0.3))
        (set-lights-row0! lo (random sz))
        (set-lights-col0! lo (random sz))
        lo))
    (define empty-a (make-solved-lights #:width 19 #:height 19))
    (set-lights-row0! empty-a 5)
    (set-lights-col0! empty-a 5)
    (define empty-b (make-solved-lights #:width 19 #:height 19))
    (set-lights-row0! empty-b 12)
    (set-lights-col0! empty-b 14)
    (check-not-equal? (lights->pos+window-fixnum empty-a) (lights->pos+window-fixnum empty-b))

    ;; Same (row0, col0) and same 5x5 window, different lights outside 5x5 window => equal partial-state key
    (define aliased-a (make-solved-lights #:width 19 #:height 19))
    (define aliased-b (make-solved-lights #:width 19 #:height 19))
    (press-switch! aliased-b 18 18)
    (set-lights-row0! aliased-a 5)
    (set-lights-col0! aliased-a 5)
    (set-lights-row0! aliased-b 5)
    (set-lights-col0! aliased-b 5)
    (check-equal? (lights->pos+window-fixnum aliased-a) (lights->pos+window-fixnum aliased-b))

    (define pos-hash (make-hasheq))
    (define root-nd (node #f 0 #f 0.0 '() 0))
    (for ([s (in-list (list* empty-a empty-b samples))])
      (define pk (lights->pos+window-fixnum s))
      (check-true (and (fixnum? pk) (>= pk 0)))
      (when (= (board-n-rows s) 19)
        (define pt (list (lights-row0 s) (lights-col0 s) (ternary-window s)))
        (if (hash-has-key? pos-hash pk)
            (check-equal? (hash-ref pos-hash pk) pt)
            (hash-set! pos-hash pk pt)))
      (define ctxs '())
      (collect-contexts s root-nd (λ (c) (set! ctxs (cons c ctxs))))
      (check-equal? (length ctxs) 10))))

(module+ drracket
  (require "../../context-model.rkt")
  (define lo (make-random-lights #:width 19 #:height 19 #:scrambles 100))
  (print-n-mutex-sets-table
   #:collect-contexts-dict (ids->assoc collect-contexts)
   #:domain-state lo))
