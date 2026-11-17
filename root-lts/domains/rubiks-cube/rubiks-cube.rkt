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

(require racket/dict
         racket/list
         racket/unsafe/ops
         "../../from-lts-cm/byte-board.rkt"
         "../../from-lts-cm/encode.rkt"
         "../../from-lts-cm/misc.rkt"
         (only-in "../../root-lts.rkt" node-act)
         "../../domain.rkt"
         define2)

(provide (all-defined-out)
         domain:rubiks-cube
         (rename-out [domain:rubiks-cube the-domain]
                     [collect-contexts2 collect-contexts]
                     [collect-contexts2 ctx-all-pairs]))

;**************************************************************************************;
;****                                 Rubik's Cube                                 ****;
;**************************************************************************************;

#|
The state is a single vector of 20 elements.
Each of the first 8 elements is a corner index and its orientation (1 in 3).
Each of the last 12 elements is a side index with its orientation (1 in 2).

            /  4 16  5/
       4   / 12    13/      5
   12 19  / 0  8  1 /   13 17
 0     7  ———————— /  1     6
11 15    | 0  8  1 |  9 14
 3       |11     9 |  2
         | 3 10  2 |
          —————————
            7 18  6
          15    14
         3 10  2
|#

(define n-actions 12)
(define n-cubies 20)
(define n-corners 8)
(define n-sides 12)

(define (reverse-action act)
  (modulo (+ act 6) 12))

(define (reverse-act-seq acts)
  (map reverse-action (reverse acts)))

;; single byte vector of length 20
(struct cube (bytes)
  #:transparent)

(define (bytes->cube bts)
  (unless (and (bytes? bts) (= (bytes-length bts) n-cubies))
    (raise-argument-error 'bytes->cube "20-byte string" bts))
  (cube bts))

(define (cubie+orientation->number c o)
  ;; For simplicity we also consider 3 orientations for sides, even though one is not used.
  (naturals->fixnum* [c n-cubies] [o 3]))

(define (number->cubie+orientation n)
  (apply values (fixnum->naturals n '(20 3))))

(define (make-solved-cube)
  (define bts (make-bytes n-cubies 0))
  (for ([c (in-range n-cubies)])
    ;; Initially all orientations are 0
    (bytes-set! bts c (cubie+orientation->number c 0)))
  (cube bts))

(define (cube-copy cub)
  (cube (bytes-copy (cube-bytes cub))))

(define all-transf
  #(#(#(#(4 5 1 0 4) #(16 13 8 12 16))  #(#(0 2 1) #(1 0)))
    #(#(#(0 1 2 3 0) #(8 9 10 11 8))    #(#(2 1 0) #(1 0)))
    #(#(#(1 5 6 2 1) #(13 17 14 9 13))  #(#(1 0 2) #(1 0)))
    #(#(#(7 6 5 4 7) #(19 18 17 16 19)) #(#(2 1 0) #(1 0)))
    #(#(#(0 3 7 4 0) #(12 11 15 19 12)) #(#(1 0 2) #(1 0)))
    #(#(#(6 7 3 2 6) #(14 18 15 10 14)) #(#(0 2 1) #(1 0)))))

(define all-idx-transf
  (for/vector ([x all-transf])
    (vector-ref x 0)))

;; Precomputed orientation transformation matrix.
(define vtrans
  (let ()
    (define vtrans (make-board (* 20 3) 6 0))
    (for ([cubie (in-range 20)]
          #:when #t
          [orien (if (< cubie 8) (in-range 3) (in-range 2))]
          #:when #t
          [face-to-rotate (in-range 6)])
      (define transf (vector-ref all-transf face-to-rotate))
      (define n (cubie+orientation->number cubie orien))
      (define or2 (vector-ref (vector-ref (vector-ref transf 1)
                                          (if (< cubie 8) 0 1))
                              orien))
      (define n2 (cubie+orientation->number cubie or2))
      (board-set! vtrans n face-to-rotate n2))
    vtrans))

;; Returns cub2, which by default is a copy of cub.
;; `cub2` MUST NOT be eq? to `cub`.
(define (do-action cub action #:cube2 [cub2 (cube-copy cub)])
  (unless (and (exact-integer? action) (<= 0 action (- n-actions 1)))
    (raise-argument-error 'do-action "integer in [0, 11]" action))
  (define bts-from (cube-bytes cub))
  (define bts-to   (cube-bytes cub2))

  (define-values (face-to-rotate clockwise?)
    (if (>= action 6)
        (values (- action 6) #false)
        (values action #true)))

  (define idx-transf (vector-ref all-idx-transf face-to-rotate))

  (for ([idxs  (in-vector idx-transf)])
    (for ([idx1 (in-vector idxs)]
          [idx2 (in-vector idxs 1)])
      (define-values (idx-from idx-to)
        (if clockwise? (values idx1 idx2) (values idx2 idx1)))
      (define n (bytes-ref bts-from idx-from))
      (define n2 (board-ref vtrans n face-to-rotate))
      (bytes-set! bts-to idx-to n2)))

  cub2)

(define (move* cub acts)
  (for/fold ([cub cub])
            ([act (in-list acts)])
    (do-action cub act)))

(define (scramble-cube cub n)
  (move* cub (build-list n (λ (i) (random n-actions)))))

(define (make-random-cube n-scrambles)
  (scramble-cube (make-solved-cube) n-scrambles))

(define solved-cube-bytes (cube-bytes (make-solved-cube)))

(define (cube-solution? cub)
  (bytes=? (cube-bytes cub) solved-cube-bytes))

(define (get-visited-key cub _nd)
  (cube-bytes cub))

;==============;
;=== Domain ===;
;==============;

(define domain:rubiks-cube
  (domain/kw #:state? cube?
             #:n-actions n-actions
             #:transition do-action
             #:solved? cube-solution?
             #:make-solved-state make-solved-cube
             #:state->string (λ (cub) (bytes->string/utf-8 (cube-bytes cub)))
             #:serialize cube-bytes
             #:deserialize bytes->cube
             #:get-visited-key (λ (state) (get-visited-key state #f))
             #:file-prefix "rubiks-cube"))

;================;
;=== Contexts ===;
;================;

(define (collect-contexts2 cub nd collect-context!)
  (define bts (cube-bytes cub))
  (define max-val (cubie+orientation->number (- n-cubies 1) 2))
  (define size (+ max-val 1)) ; = 60 = 20×3
  (for* ([idx1 (in-range n-cubies)]
         [idx2 (in-range (+ idx1 1) n-cubies)])
    (define b1 (unsafe-bytes-ref bts idx1))
    (define b2 (unsafe-bytes-ref bts idx2))
    (define enc (naturals->fixnum* [b1 size] [b2 size]))
    (collect-context! enc))
  ;; Last action
  (collect-context! (or (node-act nd) n-actions)))

;================;
;=== For Pict ===;
;================;

;; The order of the corners matches the 8 first cubies in a cube bytes.
;; The first position is the default orientation, then it goes in clockwise order.
(define corners
  '((ufl . ((0 6) (1 0) (4 2)))
    (urf . ((0 8) (2 0) (1 2)))
    (dfr . ((5 2) (1 8) (2 6)))
    (dlf . ((5 0) (4 8) (1 6)))
    (ulb . ((0 0) (4 0) (3 2)))
    (ubr . ((0 2) (3 0) (2 2)))
    (drb . ((5 8) (2 8) (3 6)))
    (dbl . ((5 6) (3 8) (4 6)))))

;; The order of the edges matches the 12 last cubies in a cube bytes.
(define edges
  '((uf . ((0 7) (1 1)))
    (fr . ((1 5) (2 3)))
    (df . ((5 1) (1 7)))
    (fl . ((1 3) (4 5)))
    (ul . ((4 1) (0 3)))
    (ur . ((2 1) (0 5)))
    (dr . ((2 7) (5 5)))
    (dl . ((4 7) (5 3)))
    (ub . ((0 1) (3 1)))
    (br . ((3 3) (2 5)))
    (db . ((5 7) (3 7)))
    (bl . ((3 5) (4 3)))))

(define cubicles (append corners edges))

;; Converts a `cube` into a representation suitable for pict
(define (cube->face-boards cub)
  (define face-boards (build-list 6 (λ (face) (make-board 3 3 face))))
  (for ([cubie+or (in-bytes (cube-bytes cub))]
        [(name stickers) (in-dict cubicles)])
    (define-values (cubie orientation) (number->cubie+orientation cubie+or))
    (define towards (vector-ref #((0 5) (1 3) (2 4)) orientation))
    (define colors (map car (cdr (list-ref cubicles cubie))))
    (define ordered-stickers
      (if (< cubie 8)
          (memf (λ (st) (member (first st) towards))
                (append stickers stickers))
          (if (= 0 orientation) stickers (reverse stickers))))
    (assert ordered-stickers cubie orientation towards colors stickers)
    (for ([face+pos (in-list ordered-stickers)]
          [color (in-list colors)])
      (define bts (board-vec (list-ref face-boards (first face+pos))))
      (bytes-set! bts (second face+pos) color)))
  face-boards)

;=============;
;=== Tests ===;
;=============;

(module+ test
  (require rackunit)
  (define init-cube (make-random-cube (random 100)))

  ;; Check all reverse actions
  (for ([i 12])
    (check-equal? (do-action (do-action init-cube i) (modulo (+ i 6) 12))
                  init-cube
                  (format "action: ~a" i)))

  ;; Check random action sequences and their inverses
  (let ()
    (define acts (build-list (+ 1 (random 20)) (λ _ (random n-actions))))
    (check-equal? (move* (move* init-cube acts) (reverse-act-seq acts))
                  init-cube))

  ;; Check the final state of a fixed sequence of actions
  (check-equal?
   (move* (make-solved-cube) '(6 1 7 3 5 4 8 4 7 7 6 9 1 7 5 3 9 11 6 7 0 1 2 3 4 5 6 7 8 9 10 11))
   (cube #"\20\2\5\r\27\6\v\23\0344\31+!\37%(1:7-")))

(module+ drracket
  (require "../../context-model.rkt")
  (print-n-mutex-sets-table
   #:collect-contexts-dict (ids->assoc collect-contexts2)
   #:domain-state (make-solved-cube)))
