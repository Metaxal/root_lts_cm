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

(require racket/fixnum
         racket/format
         racket/list
         text-table
         "../../from-lts-cm/byte-board.rkt"
         "../../from-lts-cm/encode.rkt"
         "../../root-lts.rkt"
         "../../domain.rkt"
         "../../misc.rkt"
         define2)

(provide (all-defined-out)
         domain:stp
         (rename-out [domain:stp the-domain]
                     [collect-contexts-orig ctx-orig]
                     [collect-contexts-gulp ctx-gulp]
                     [collect-contexts-gulp collect-contexts])) ; default

;***************************************************************************************;
;****                              Sliding Tile Puzzle                              ****;
;***************************************************************************************;

(define n-actions 4)

(struct stp-state board ([row0 #:mutable] [col0 #:mutable] [n-solved #:mutable])
  #:transparent)

(define stp->list board->list)

(define (stp-n-solved aboard)
  (for/sum ([x (in-bytes (board-vec aboard))] [i (in-naturals)])
    (if (= x i) 1 0)))

(define (move aboard row col row2 col2 #:? [update!? #f])
  (define c  (board-ref aboard row  col))
  (define c2 (board-ref aboard row2 col2))
  (when update!?
    (board-set! aboard row  col  c2)
    (board-set! aboard row2 col2 c))
  (define idx  (board-index aboard row  col))
  (define idx2 (board-index aboard row2 col2))
  (+ (cond [(= idx   c) -1] [(= idx c2) 1] [else 0])
     (cond [(= idx2 c2) -1] [(= idx2 c) 1] [else 0])))

(define (scramble! aboard row0 col0 scrambles)
  (for/fold ([row row0] [col col0])
            ([i (in-range scrambles)])
    (define j (random n-actions))
    (define drow (list-ref drows j))
    (define dcol (list-ref dcols j))
    (define row2 (+ row drow))
    (define col2 (+ col dcol))
    (cond [(and (< -1 row2 (board-n-rows aboard))
                (< -1 col2 (board-n-cols aboard)))
           (move aboard row col row2 col2 #:update!? #t)
           (values row2 col2)]
          [else (values row col)])))

(define (list->stp lst #:? [n-scrambles 0])
  (define len (length lst))
  (define-values (N rem) (integer-sqrt/remainder len))
  (unless (and (> N 0) (zero? rem))
    (error 'list->stp "Expected non-empty square puzzle list length, got ~a" len))
  (define aboard (list->board lst N))
  (define-values (row0 col0) (board-find aboard 0))
  (unless (and row0 col0)
    (error 'list->stp "Blank tile (0) not found in puzzle list: ~v" lst))
  (define-values (new-row0 new-col0)
    (scramble! aboard row0 col0 n-scrambles))
  (stp-state (board-vec aboard) (board-n-rows aboard) (board-n-cols aboard)
             new-row0 new-col0 (stp-n-solved aboard)))

(define (make-stp N #:? [n-scrambles 0])
  (list->stp (build-list (* N N) values) #:n-scrambles n-scrambles))

;; Returns whether the stp problem (given as a list) is solvable, using an inversion parity check.
(define (valid-stp-list? lst)
  (define size (length lst))
  (define-values (width rem) (integer-sqrt/remainder size))
  (unless (and (> width 0) (zero? rem))
    (error 'valid-stp-list? "Expected non-empty square puzzle list length, got ~a" size))
  (define positions (make-vector size 0))
  (for ([x (in-list lst)] [pos (in-naturals)])
    (vector-set! positions x pos))
  (define (position n) (vector-ref positions n))
  (define t 0)
  (when (= (modulo width 2) 0)
    (set! t (quotient (position 0) width)))
  (for* ([i (range 2 size)]
         [j (range 1 i)])
    (when (< (position i) (position j))
      (set! t (+ t 1))))
  (= 0 (modulo t 2)))

;; Returns a truly random solvable puzzle.
(define (make-random-stp N)
  (define lst (shuffle (range (* N N))))
  (if (valid-stp-list? lst)
      (list->stp lst)
      (make-random-stp N)))

(define (stp->string stp)
  (table->string
   (for/list ([row (in-range (board-n-rows stp))])
     (for/list ([col (in-range (board-n-cols stp))])
       (define c (board-ref stp row col))
       (if (= c 0) " " (~a c #:width 3 #:align 'center))))))

(define (stp-state-copy stp)
  (stp-state (bytes-copy (board-vec stp))
             (board-n-rows       stp)
             (board-n-cols       stp)
             (stp-state-row0     stp)
             (stp-state-col0     stp)
             (stp-state-n-solved stp)))

(define (do-action stp act)
  (define row (stp-state-row0 stp))
  (define col (stp-state-col0 stp))
  (define drow (list-ref drows act))
  (define dcol (list-ref dcols act))
  (define row2 (+ row drow))
  (define col2 (+ col dcol))
  (cond [(board-in-bounds? stp row2 col2)
         (define stp2 (stp-state-copy stp))
         (define solved-diff (move stp2 row col row2 col2 #:update!? #t))
         (set-stp-state-n-solved! stp2 (+ (stp-state-n-solved stp) solved-diff))
         (set-stp-state-row0! stp2 row2)
         (set-stp-state-col0! stp2 col2)
         stp2]
        [else
         stp]))

(define (stp-solution? stp)
  (= (stp-state-n-solved stp)
     (bytes-length (board-vec stp))))

(define (get-visited-key stp _nd)
  (board->bytes stp))

;==============;
;=== Domain ===;
;==============;

(define domain:stp
  (domain/kw #:state? stp-state?
             #:n-actions n-actions
             #:transition do-action
             #:solved? stp-solution?
             #:make-solved-state #f ;; specified in xp files for each width
             #:state->string stp->string
             #:serialize stp->list
             #:deserialize list->stp
             #:get-visited-key (λ (stp) (get-visited-key stp #f))
             #:file-prefix "stp"))

;=====================;
;=== Context Model ===;
;=====================;

;; Single-pass unrolled equivalent of `lts-cm`'s 4 relative tilings (~5.3x faster, 0 GC).
(define (collect-contexts-orig stp nd collect-context!)
  (define N² (* (board-n-rows stp) (board-n-cols stp)))
  (board-relative-tiling/collect* stp
                                  #:collect! collect-context!
                                  #:row (stp-state-row0 stp)
                                  #:col (stp-state-col0 stp)
                                  #:max-value N² #:pad-value N²
                                  #:tilings ([3 3 2 2]
                                             [2 2 2 1]
                                             [2 2 1 2]
                                             [2 2 1 1]))
  (collect-context! (or (node-act nd) n-actions)))

;; Global Unary, Local Pairs (GULP).
;; Out-of-bounds indices around the blank fall back to 0 (the blank's value at `idx0`).
(define (collect-contexts-gulp stp nd collect-context!)
  (define n-rows (board-n-rows stp))
  (define n-cols (board-n-cols stp))
  (define row0 (stp-state-row0 stp))
  (define col0 (stp-state-col0 stp))
  (define N² (* n-rows n-cols))
  (define enc0-base (* (+ (* row0 n-cols) col0) N²))
  (define bts (board-vec stp))

  ;; Global Unary
  (for ([b (in-bytes bts)])
    (collect-context! (+ enc0-base b)))

  ;; 3x3 window around blank (matching `(< -1 idx N²)` fallback to blank = 0)
  (define-syntax-rule (cell dr dc)
    (let ([idx (+ (* (+ row0 dr) n-cols) (+ col0 dc))])
      (if (< -1 idx N²) (bytes-ref bts idx) 0)))
  (define v0 (cell -1 -1))
  (define v1 (cell -1  0))
  (define v2 (cell -1  1))
  (define v3 (cell  0 -1))
  (define v4 (cell  0  0))
  (define v5 (cell  0  1))
  (define v6 (cell  1 -1))
  (define v7 (cell  1  0))
  (define v8 (cell  1  1))
  (define-syntax-rule (pair! a b)
    (collect-context! (+ (* a N²) b)))
  (pair! v0 v1) (pair! v0 v2) (pair! v0 v3) (pair! v0 v4) (pair! v0 v5) (pair! v0 v6) (pair! v0 v7) (pair! v0 v8)
  (pair! v1 v2) (pair! v1 v3) (pair! v1 v4) (pair! v1 v5) (pair! v1 v6) (pair! v1 v7) (pair! v1 v8)
  (pair! v2 v3) (pair! v2 v4) (pair! v2 v5) (pair! v2 v6) (pair! v2 v7) (pair! v2 v8)
  (pair! v3 v4) (pair! v3 v5) (pair! v3 v6) (pair! v3 v7) (pair! v3 v8)
  (pair! v4 v5) (pair! v4 v6) (pair! v4 v7) (pair! v4 v8)
  (pair! v5 v6) (pair! v5 v7) (pair! v5 v8)
  (pair! v6 v7) (pair! v6 v8)
  (pair! v7 v8)

  ;; Last action context
  (collect-context! (or (node-act nd) n-actions)))

;==========================;
;=== Problem generation ===;
;==========================;

(define (generate-test-file #:! size #:! n-problems #:? [dir "data"] #:? [exists 'skip])
  (define serialize (domain-serialize domain:stp))
  (define (get-problems)
    (for/list ([i n-problems])
      (serialize (make-random-stp size))))
  (define name (format "stp~ax~a-~a-random.rktd" size size n-problems))
  (define fpath (build-path dir name))
  (write-thunk-to-file get-problems fpath #:exists exists)
  fpath)

;=============;
;=== Tests ===;
;=============;

(module+ test
  (require rackunit)

  (for ([i 100])
    (define s (make-random-stp 2))
    (check member
           (stp->list s)
           '((0 1 2 3) (1 0 2 3) (1 3 2 0) (1 3 0 2)
             (0 3 1 2) (3 0 1 2) (3 2 1 0) (3 2 0 1)
             (0 2 3 1) (2 0 3 1) (2 1 3 0) (2 1 0 3))))

  (for ([i 100])
    (define lst (board->list (make-stp 4 #:n-scrambles (random 1000))))
    (check-pred valid-stp-list? lst)
    (define lst2 (board->list
                  (list->stp '(0 2 1 3 4 5 6 7 8 9 10 11 12 13 14 15)
                             #:n-scrambles (random 10000))))
    (check-false (valid-stp-list? lst2)))

  (define (ref-orig stp nd collect-context!)
    (define row0 (stp-state-row0 stp))
    (define col0 (stp-state-col0 stp))
    (define N² (* (board-n-rows stp) (board-n-cols stp)))
    (for ([t (in-list '((3 3 2 2) (2 2 2 1) (2 2 1 2) (2 2 1 1)))])
      (board-relative-tiling/collect stp
                                     #:collect! collect-context!
                                     #:row row0 #:col col0 #:pad-value N² #:max-value N²
                                     #:row-dist (first t) #:col-dist (second t)
                                     #:row-span (third t) #:col-span (fourth t)))
    (collect-context! (or (node-act nd) n-actions)))

  (define (ref-gulp stp nd collect-context!)
    (define row0 (stp-state-row0 stp))
    (define col0 (stp-state-col0 stp))
    (define idx0 (board-index stp row0 col0))
    (define enc0 (naturals->fixnum* [row0 (board-n-rows stp)] [col0 (board-n-cols stp)]))
    (define N² (* (board-n-rows stp) (board-n-cols stp)))
    (define bts (board-vec stp))
    (for ([b (in-bytes bts)])
      (collect-context! (naturals->fixnum* enc0 [b N²])))
    (define is
      (for*/vector #:length 9
        ([r (in-vector (vector (- row0 1) row0 (+ row0 1)))]
         [c (in-vector (vector (- col0 1) col0 (+ col0 1)))])
        (define idx (board-index stp r c))
        (if (< -1 idx N²) idx idx0)))
    (define idxs (fxvector 0 0))
    (define max-val (- N² 1))
    (for ([idx1 (in-vector is)]
          [j (in-naturals 1)]
          #:when #t
          [idx2 (in-vector is j)])
      (fxvector-set! idxs 0 idx1)
      (fxvector-set! idxs 1 idx2)
      (collect-context! (bytes-context/encode bts idxs #:max-value max-val)))
    (collect-context! (or (node-act nd) n-actions)))

  (for* ([sz '(5 6 7)]
         [t (in-range 30)])
    (define stp (make-stp sz #:n-scrambles 40))
    (define act (if (zero? (modulo t 5)) #f (modulo t 4)))
    (define nd (node #f 1 act 0.0 '() 1))
    (define o1 '()) (define o2 '())
    (ref-orig stp nd (λ (c) (set! o1 (cons c o1))))
    (collect-contexts-orig stp nd (λ (c) (set! o2 (cons c o2))))
    (check-equal? o2 o1)
    (define g1 '()) (define g2 '())
    (ref-gulp stp nd (λ (c) (set! g1 (cons c g1))))
    (collect-contexts-gulp stp nd (λ (c) (set! g2 (cons c g2))))
    (check-equal? g2 g1)))

(module+ drracket
  (require "../../context-model.rkt"
           "../../from-lts-cm/misc.rkt")
  (for ([N '(5 6 7)])
    (printf "STP ~ax~a:" N N)
    (print-n-mutex-sets-table
     #:collect-contexts-dict
     (ids->assoc collect-contexts-orig collect-contexts-gulp)
     #:domain-state (make-stp N #:n-scrambles 0))))
