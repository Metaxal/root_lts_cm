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

(require racket/dict
         racket/list
         racket/string
         racket/unsafe/ops
         "../../from-lts-cm/encode.rkt"
         (only-in "../../from-lts-cm/misc.rkt" ids->assoc)
         assert2
         "../../from-lts-cm/byte-board.rkt"
         text-block
         text-table
         text-table/utils
         "../../domain.rkt"
         "../../misc.rkt"
         "../../context-model.rkt"
         (only-in "../../root-lts.rkt" node-act)
         define2)

(provide (all-defined-out)
         collect-contexts
         domain:rubiks-revenge
         (rename-out [domain:rubiks-revenge the-domain]
                     [collect-contexts  ctx-all-pairs]
                     [collect-contexts2 ctx-prime-offsets]))

;**************************************************************************************;
;****                              Rubik's Revenge                                  ****;
;**************************************************************************************;

#|
https://en.wikipedia.org/wiki/Rubik%27s_Revenge
There are 7.4e45 combinations (the 3x3 has 4.3e19 combinations, that the 4x4 has more
than the square of the number of combinations of the 3x3)



The state is a single vector of 56 elements.
Each of the first 8 elements is a corner index and its orientation (1 in 3).
Each of the next 24 elements is a edge index and its orientation (1 in 2).
Each of the last 24 elements is a center index.
Each pair of edges is of the form (n, n+1) where n is even, with n ∈ {8, 10, … 30}.
  Visually, these pairs cannot be distinguished, even though they are different internally,
  leading to parity difficulties when solving the cube.
  To reflect this, the edge n+1 is encoded as n, leading to feature ambiguity for the solver.
Each quartet of center cubies are of the form (n, …n+3) with n ∈ {32,36,40,44,48,52}.
  Each cubie n+{0,1,2,3} of a quartet is encoded as n.

             ┌───────────┐
             │5  29 28  4│
             │23 48 49 17│
             │22 51 50 16│
             │ 0  8  9  1│
             └───────────┘
┌───────────┐┌───────────┐┌───────────┐┌───────────┐
│ 5 23 22  0││ 0  8  9  1││ 1 16 17  4││ 4 28 29  5│      U
│24 44 45 15││15 32 33 10││10 36 37 18││18 40 41 24│    L F R B
│25 47 46 14││14 35 34 11││11 39 38 19││19 43 42 25│      D
│ 6 26 27  3││ 3 13 12  2││ 2 21 20  7││ 7 31 30  6│
└───────────┘└───────────┘└───────────┘└───────────┘
             ┌───────────┐
             │ 3 13 12  2│
             │27 52 53 21│
             │26 55 54 20│
             │ 6 30 31  7│
             └───────────┘
F rotation: (0 8 9 1 10 11 2 12 13 3 14 15) (33 34 35 32)
First list is corner+edge permutation, second list is center permutation.
Corner+edge permutation:
 for i in [0..15]:
   src = permutation[i]
   dst = permutation[i+4 % 12]
   cubies[dst] = cubies[src]  ; but in parallel
Center permutation:
 Same, but i+1 mod 4 instead

Middle ring rotation require only a single list of 12 elements.

NOTICE: This representation tells the parity of the cubies,
  but the *state* uses the same codes for identical cubies
  (but the permutation matrices use all distinct indices)

Orientations:
* Initially, all orientations are 0
  * Corners are facing up or down
  * Centers have no orientation
  * Edges are a bit more arbitrary (see below)
* Every rotation changes the orientation of edges
* Corners:
  * {Up,Down} preserve orientation 0 (and swaps the other two)
  * {Front,Back} preserve orientation 1 (and swaps the other two)
  * {Left,Right} preserve orientation 2 (and swaps the other two)

|#
(define permutations
  #(#(U #(5 29 28 4 17 16 1 9 8 0 22 23)   #(48 49 50 51) #(0 2 1))
    #(F #(0 8 9 1 10 11 2 12 13 3 14 15)   #(33 34 35 32) #(2 1 0))
    #(R #(1 16 17 4 18 19 7 20 21 2 11 10) #(36 37 38 39) #(1 0 2))
    #(D #(3 13 12 2 21 20 7 31 30 6 26 27) #(52 53 54 55) #(0 2 1))
    #(B #(4 28 29 5 24 25 6 30 31 7 19 18) #(40 41 42 43) #(2 1 0))
    #(L #(5 23 22 0 15 14 3 27 26 6 25 24) #(44 45 46 47) #(1 0 2))
    #(MU #(45 44 24 41 40 18 37 36 10 33 32 15) #f #f) ; look from above, clockwise rotation
    #(MF #(22 51 50 16 36 39 21 53 52 27 46 45) #f #f)
    #(MR #(40 43 31 54 53 12 34 33  9 50 49 28) #f #f)
    #(MD #(25 47 46 14 35 34 11 39 38 19 43 42) #f #f)
    #(MB #(26 55 54 20 38 37 17 49 48 23 44 47) #f #f)
    #(ML #(29 48 51  8 32 35 13 52 55 30 42 41) #f #f)))
    ; MU= when looking at the UP face, instead of turning the layer in front of
    ; you clockwise, turn the  second layer clockwise. This doesn't turn the
    ; face itself, but only a ring.

(define main-permutation-length 12)

;; U' is not a valid Racket symbol. |U'| would work but is cumbersome. Up is ambiguous.
;; So we write U3, which is equivalent to U U U.
;; This notation is easy to read, parse, and represent as a list of symbols, but is not standard.
(define action-names
  (append
   (for/list ([perm (in-vector permutations)])
    (vector-ref perm 0))
   (for/list ([perm (in-vector permutations)])
    (string->symbol (format "~a3" (vector-ref perm 0))))))

(define current-action-names (make-parameter action-names))

(define (action-name->action name)
  (or (index-of (current-action-names) name)
      (error "unknown action name" name)))

(define (action->action-name act)
  (list-ref (current-action-names) act))

(module+ test
  (require rackunit)
  ;; Each cubie must appear 3 times?
  (define occs (make-hash))
  (for ([perm (in-vector permutations)]
        #:when #t
        [v (in-vector perm 0 3)]
        #:when (vector? v)
        [n (in-vector v)])
    (hash-update! occs n add1 0))
  (check-equal? (sort (hash-keys occs) <)
                (range 56))
  (check-equal? (hash-values occs)
                (make-list 56 3)))

(define n-actions 24)
(define n-actions-clockwise 12)
(define n-cubies 56)
(define n-corners 8)
(define n-edges 24)
(define n-centers 24)

;; c is a cubie number without its orientation
(define (corner? c) (<=  0 c  7))
(define (edge?   c) (<=  8 c 31))
(define (center? c) (<= 32 c 55))

(define (reverse-action act)
  (modulo (+ act n-actions-clockwise) n-actions))

(define (reverse-act-seq acts)
  (map reverse-action (reverse acts)))

;; single byte vector of length 56
(struct cube (bytes)
  #:transparent)

;; NOTICE: Does not copy (this is fine because actions do not mutate)
(define (bytes->cube bts)
  (unless (and (bytes? bts) (= (bytes-length bts) n-cubies))
    (raise-argument-error 'bytes->cube "56-byte string" bts))
  (cube bts))

(define (cubie+orientation->number c o)
  (bitwise-ior (arithmetic-shift c 2) o)) ; still fits within 1 byte

;; 56*4 < 256, so we could use the 2 lower bits for the orientation.
(define (number->cubie+orientation n)
  (define o (bitwise-and n 3))
  (define c (arithmetic-shift n -2))
  (values c o))

;; Cubies with visual ambiguity for edge pairs and center quartets
;; So there are only 6 different centers, and 8 different edges.
#;'(0 1 2 3 4 5 6 7 ; corners
      8 8 10 10 12 12 14 14 16 16 18 18 20 20 22 22 24 24 26 26 28 28 30 30 ; edges
      32 32 32 32 36 36 36 36 40 40 40 40 44 44 44 44 48 48 48 48 52 52 52 52) ; centers
(define solved-cubies
  (apply vector
         (append (range 8)
                 (for/list ([i (in-range 8 32)]) (if (odd? i) (- i 1) i))
                 (for/list ([i (in-range 32 56)]) (* 4 (quotient i 4))))))

(define (make-solved-cube)
  (define bts (make-bytes n-cubies 0))
  (for ([c (in-vector solved-cubies)]
        [i (in-naturals)])
    ;; Initially all orientations are 0
    (bytes-set! bts i (cubie+orientation->number c 0)))
  (cube bts))

;; A cube with additional information about the positions. Makes it easy/easier to solve,
;; but useful for debugging.
(define (make-cheat-cube)
  (cube (apply bytes (build-list n-cubies (λ (c) (cubie+orientation->number c 0))))))

;; Performs only some simple checks
(define (valid-cube? cub)
  (for/and ([c+o (in-bytes (cube-bytes cub))]
            [pos (in-naturals)])
    (define-values (cubie orien) (number->cubie+orientation c+o))
    (cond [(corner? pos) (and (corner? cubie) (<= 0 orien 2))]
          [(edge?   pos) (and (edge?   cubie) (<= 0 orien 1))]
          [(center? pos) (and (center? cubie) (= 0 orien))])))

(define (cube-copy cub)
  (cube (bytes-copy (cube-bytes cub))))

;; Returns a new cube with `action` applied to `cub`.
(define (do-action cub action)
  (unless (and (exact-integer? action) (<= 0 action (- n-actions 1)))
    (raise-argument-error 'do-action "integer in [0, 23]" action))
  (define cub2 (cube-copy cub))
  (define bts-from (cube-bytes cub))
  (define bts-to   (cube-bytes cub2))

  ;; The action is the face to rotate + clockwise or not
  (define-values (base-action clockwise?)
    (if (>= action n-actions-clockwise) ; basically quotient/remainder
        (values (- action n-actions-clockwise) #false)
        (values action #true)))

  (define perms (vector-ref permutations base-action))
  (define main-perm   (vector-ref perms 1))
  (define center-perm (vector-ref perms 2)) ; in case of F,R,U,…
  (define orien-trans (vector-ref perms 3))

  ;; Main permutation
  (let ()
    (define offset (if clockwise? 3 -3))
    (define perm-length (vector-length main-perm))
    (for ([src-pos (in-vector main-perm)]
          [idx (in-naturals)])
      (define dst-pos (vector-ref main-perm (modulo (+ idx offset)
                                                    perm-length)))
      (define-values (cubie orien) (number->cubie+orientation (bytes-ref bts-from src-pos)))
      (define new-orien
        (cond [(corner? cubie) (vector-ref orien-trans orien)]
              [(edge? cubie) (- 1 orien)] ; unconditional change of orientation
              [else 0]))
      (bytes-set! bts-to dst-pos (cubie+orientation->number cubie new-orien))))

  ;; Center permutation
  (when center-perm
    (define offset (if clockwise? 1 -1))
    (define perm-length (vector-length center-perm))
    (for ([src-pos (in-vector center-perm)]
          [idx (in-naturals)])
      (define dst-pos (vector-ref center-perm (modulo (+ idx offset) perm-length)))
      ;; No change of orientation
      (bytes-set! bts-to dst-pos (bytes-ref bts-from src-pos))))

  cub2)

(define solved-cube-bytes (cube-bytes (make-solved-cube)))

(define (cube-solution? cub)
  (bytes=? (cube-bytes cub) solved-cube-bytes))

(define (cube-board->string bd)
  (table->string (board->table bd)
                 #:col-sep? #f
                 #:row-sep? #f
                 #:->string (~r* #:min-width 2)))

;; type: (one-of 'color 'cubie 'orientation)
(define (cube->string cub #:? [type 'color])
  (define bts (cube-bytes cub))

  (define (@ face)
    (define l
      (for/list ([pos (in-list (dict-ref face-positions face))])
        ;; pos corresponds to the cubie number in the solved position
        (define-values (cubie orien) (number->cubie+orientation (bytes-ref bts pos)))
        (case type
          [(color) (->color face pos cubie orien)]
          [(cubie) cubie]
          [(orientation) orien]
          [else (error 'cube->string "Unknown display type: ~v (expected 'color, 'cubie, or 'orientation)" type)])))
    (cube-board->string (list->board l 4)))

  (tblock->string
   (happend (@'L) (vappend (@ 'U)
                           (@ 'F)
                           (@ 'D)) (@ 'R) (@ 'B) #:align 'center)))

(define (convert-action-string str)
  (with str (string-replace str "'" "3") ; convert F' to F3
        (regexp-replace* #px"([^ ]*)2" str "\\1 \\1") ; convert F2 to F F
        (regexp-replace* #px"(.)w3" str (λ (all s1) (format "M~a3 ~a3" s1 s1))) ; convert Fw3 to MF3 F3
        (regexp-replace* #px"(.)w" str (λ (all s1) (format "M~a ~a" s1 s1))) ; convert Fw to MF F
        (regexp-replace* #px"([udlrfb])" str (λ (all s1) (format "M~a" (string-upcase s1)))) ; convert f to MF
        (string-split str)
        (map string->symbol str)))

;================;
;=== Contexts ===;
;================;

;; All unordered pairs of cubie positions (56 * 55 / 2 = 1540) + 1 last-action context = 1541 mutex sets.
(define (collect-contexts cub nd collect-context!)
  (define bts (cube-bytes cub))

  (define max-val (cubie+orientation->number (- n-cubies 1) 2))
  (define size (+ max-val 1))
  (for* ([idx1 (in-range n-cubies)]
         [idx2 (in-range (+ idx1 1) n-cubies)])
    (define b1 (unsafe-bytes-ref bts idx1))
    (define b2 (unsafe-bytes-ref bts idx2))
    (define enc (naturals->fixnum* [b1 size] [b2 size]))
    (collect-context! enc))

  ;; Last action
  (collect-context! (or (node-act nd) n-actions)))

;; Prime-offset subset of cubie pairs (6 * 56 = 336) + 1 last-action context = 337 mutex sets.
(define (collect-contexts2 cub nd collect-context!)
  (define bts (cube-bytes cub))

  (define last-act (or (node-act nd) n-actions))
  (define offsets #(1 2 3 5 7 11))
  (define max-val (cubie+orientation->number (- n-cubies 1) 2))
  (define n-bytes (bytes-length bts))
  (for ([offset (in-vector offsets)])
    (for ([i (in-range n-bytes)])
      (define b0 (bytes-ref bts (modulo (+ i 0) n-bytes)))
      (define b1 (bytes-ref bts (modulo (+ i offset) n-bytes)))
      (collect-context! (naturals->fixnum* [b0 (+ max-val 1)]
                                           [b1 (+ max-val 1)]))))

  ;; Last action
  (collect-context! last-act))

(module+ drracket
  (print-n-mutex-sets-table
   #:collect-contexts-dict
   (ids->assoc collect-contexts
               collect-contexts2)
   #:domain-state (make-solved-cube)))

;==============;
;=== Domain ===;
;==============;

(define domain:rubiks-revenge
  (domain/kw #:state? cube?
               #:n-actions n-actions
               #:transition do-action
               #:solved? cube-solution?
               #:make-solved-state make-solved-cube
               #:state->string cube->string
               #:serialize cube-bytes
               #:deserialize bytes->cube
               #:get-visited-key cube-bytes
               #:file-prefix "rubiks-revenge"))

(define move* (domain-transition* domain:rubiks-revenge))

(define (make-random-cube n-scrambles)
  (domain-scramble domain:rubiks-revenge (make-solved-cube) n-scrambles))


;=================;
;=== Rotations ===;
;=================;

;;; Notice: These tools are not used during search.

;; Rotates the *actions* (not the faces)
;; Returns a sequence of actions that is equivalent to
;; [whole-cube U rotation] acts [whole-cube U' rotation]
;; but has the same length as acts.
(define (z-rotation acts)
  (map
   (λ (act)
     (define-values (q r) (quotient/remainder act 6))
     (+ (* q 6) ; preserves cw/ccw,
        #;(           U F R D B L)
        #;(           0 1 2 3 4 5)
        (vector-ref #(0 2 4 3 5 1) r))) ; Up and Down are preserved
   acts))

(define (x-rotation acts)
  (map
   (λ (act)
     (define-values (q r) (quotient/remainder act 6))
     (+ (* q 6) ; preserves cw/ccw,
        #;(           U F R D B L)
        #;(           0 1 2 3 4 5)
        (vector-ref #(5 1 0 2 4 3) r)))
   acts))

;; = (z x z') or (x z' x')
(define (y-rotation acts)
  (map
   (λ (act)
     (define-values (q r) (quotient/remainder act 6))
     (+ (* q 6) ; preserves cw/ccw,
        #;(           U F R D B L)
        #;(           0 1 2 3 4 5)
        (vector-ref #(1 3 2 4 0 5) r)))
   acts))

;; Given a sequence of actions, returns the list of all 24 rotations applied to this sequence.
(define (all-rotations acts)
  (define (xyz->rotation r)
    (case r
      [(x) x-rotation]
      [(y) y-rotation]
      [(z) z-rotation]
      [else (error 'all-rotations "Unknown rotation axis: ~v" r)]))
  (for*/list ([up-face-trans    '(() (x) (x x) (x x x) (y) (y y y))]
              [front-face-trans '(() (z) (z z) (z z z))])
    (define up-front-trans (append up-face-trans front-face-trans))
    (define rotations (map xyz->rotation up-front-trans))
    (for/fold ([acts acts])
              ([rotation (in-list (reverse rotations))]) ; NOTICE: reverse!
      (rotation acts))))

;================;
;=== For Pict ===;
;================;

;; NOTICE: Currently coloring and actions use different orders.
;; This one seems to be the more standard order:
(define faces '(U F R B L D))
(define (face->number f) (index-of faces f))

(define face-positions ; in (row, col) order, row major
  '((U 5 29 28 4 23 48 49 17 22 51 50 16 0 8 9 1)
    (F 0 8 9 1 15 32 33 10 14 35 34 11 3 13 12 2)
    (R 1 16 17 4 10 36 37 18 11 39 38 19 2 21 20 7)
    (B 4 28 29 5 18 40 41 24 19 43 42 25 7 31 30 6)
    (L 5 23 22 0 24 44 45 15 25 47 46 14 6 26 27 3)
    (D 3 13 12 2 27 52 53 21 26 55 54 20 6 30 31 7)))

;; Orientation 0 is either U or D, then clockwise
(define oriented-colors
  (make-hasheq
   '((0 U F L) ; orientation 0 then clockwise order
     (1 U R F)
     (2 D F R)
     (3 D L F)
     (4 U B R)
     (5 U L B)
     (6 D B L)
     (7 D R B)
     ( 8 U F) ; Oriented U (arbitrary)
     (10 F R) ; Oriented R (move cubie 8 in place 10 in even number of moves and look where U is facing)
     (12 D F) ; ...
     (14 F L) ;
     (16 R U) ;
     (18 B R) ;
     (20 R D) ;
     (22 L U) ;
     (24 B L) ;
     (26 L D) ;
     (28 U B) ;
     (30 D B) ;
     (32 F)
     (36 R)
     (40 B)
     (44 L)
     (48 U)
     (52 D)
     )))

;; Makes sure cubies that look alike have the same number.
;; Double application = single application
(define (cubie->ambiguous-cubie c)
  (cond [(corner? c) c]
        [(edge? c)   (* 2 (quotient c 2))]
        [(center? c) (* 4 (quotient c 4))]
        [else (error "unknown cubie" c)]))

(module+ test
  (define (number->cubie n)
    (define-values (c or) (number->cubie+orientation n))
    c)
  (check-equal? (map number->cubie (bytes->list (cube-bytes (make-solved-cube))))
                (map cubie->ambiguous-cubie (range n-cubies))))

;; Similar to `cube->string`
(define (cube->face-boards cub)
  (define bts (cube-bytes cub))
  (for/list ([face (in-list faces)])
    (define l
      (for/list ([pos (in-list (dict-ref face-positions face))])
        ;; pos corresponds to the cubie number in the solved position
        (define-values (cubie orien) (number->cubie+orientation (bytes-ref bts pos)))
        (->color face pos cubie orien)))
    (list->board l 4)))

;; Returns the color to display on `face` at cubie location loc for the (possibly ambiguous) cubie
;; and its orientation.
;; face: (or 'U 'F 'R 'B 'L 'D) ; face of the cube we want the color for
;; loc: {0..55} ; the location of the cubie
;; cubie: {0..55}, possibly ambiguous
;; orien: {0,1,2} (corners) or {0,1} (edges), or {0} (centers)
(define (->color face loc cubie orien)
  ;; Corners:
  ;; If the orientation is 0, then color U or D must appear on face U or D, because U and D
  ;; preserve orientation 0.
  ;; If the orientation is 1, then color U or D must appear on face F or B.
  ;; If the orientation is 2, then color U or D must appear on face L or R.

  (define loc-colors   (hash-ref oriented-colors (cubie->ambiguous-cubie loc)))
  (define cubie-colors (hash-ref oriented-colors (cubie->ambiguous-cubie cubie)))
  (cond [(corner? cubie)
         (define faces-for-UD (list-ref '((U D) (F B) (L R)) orien))
         ;; The color U or D must appear on face-for-UD
         (define offset (index-where loc-colors (λ (color) (memq color faces-for-UD))))
         ;; In the `oriented-colors` table, the color U and D always appear at index 0 for cubie.
         ;; So we shift from U by -offset to find the color
         (define color-idx (modulo (- (index-of loc-colors face) offset) 3))
         (define face-color (list-ref cubie-colors color-idx))
         (face->number face-color)]
        [(edge? cubie)
         (define color-idx (modulo (+ (index-of loc-colors face) orien)
                                   (length cubie-colors)))
         (face->number (list-ref cubie-colors color-idx))]
        [else ; center
         (face->number (first cubie-colors))]))

(module+ test
  (check-equal? (list-ref faces (->color 'B 5 1 1)) 'U)
  (check-equal? (list-ref faces (->color 'L 5 1 1)) 'F)
  (check-equal? (list-ref faces (->color 'U 5 1 1)) 'R))

(module+ drracket
  (displayln (cube->string (make-solved-cube)))
  (assert (equal? (cube->string (make-cheat-cube))
                  (cube->string (make-solved-cube))))
  (newline)
  (displayln (cube->string (make-solved-cube) #:type 'cubie))
  (newline))

(module+ test
  (define (check-cubie cubie #:is-in-cubie-location loc #:has-orientation orien #:after-actions acts)
    (define cub (move* (make-solved-cube) (map action-name->action acts)))
    (define-values (c or) (number->cubie+orientation (bytes-ref (cube-bytes cub) loc)))
    (assert (= c cubie) cubie loc orien acts)
    (assert (= or orien) cubie loc orien acts))
  (check-cubie 0 #:is-in-cubie-location 1 #:has-orientation 0 #:after-actions '(U3))
  (check-cubie 0 #:is-in-cubie-location 1 #:has-orientation 2 #:after-actions '(F))
  (check-cubie 0 #:is-in-cubie-location 1 #:has-orientation 1 #:after-actions '(F F R))
  (check-cubie 1 #:is-in-cubie-location 0 #:has-orientation 0 #:after-actions '(U))
  (check-cubie 1 #:is-in-cubie-location 0 #:has-orientation 2 #:after-actions '(F3))
  (check-cubie 1 #:is-in-cubie-location 0 #:has-orientation 1 #:after-actions '(F F L3))
  (check-cubie 1 #:is-in-cubie-location 5 #:has-orientation 1 #:after-actions '(R B))

  ;; Full test after random scrambling
  ;; Uw = U wide = U + MU
  (let ()
    (define str "R' L B' D2 R U F' L U L2 U2 B2 D B2 L2 D F2 R2 U2 F' U' Uw2 Rw2 D' U' B U L2 B Uw2 Fw2 U Rw2 U2 Rw' Uw2 R' F' U Rw' Fw' Rw' B2 Uw' Fw' B' D'")
    (define names (convert-action-string str))
    (define act-seq (map action-name->action names))
    (define cub-str (cube->string (move* (make-solved-cube) act-seq) #:type 'color))
    (assert
     (string=?
      cub-str
      (string-join
       '("             ┌───────────┐                          "
         "             │ 2  5  1  0│                          "
         "             │ 3  1  3  1│                          "
         "             │ 3  3  0  0│                          "
         "             │ 5  1  4  5│                          "
         "             └───────────┘                          "
         "┌───────────┐┌───────────┐┌───────────┐┌───────────┐"
         "│ 1  0  2  2││ 1  2  5  4││ 3  4  2  3││ 4  4  1  0│"
         "│ 2  1  4  2││ 0  1  4  1││ 5  5  5  0││ 1  2  3  5│"
         "│ 0  2  1  5││ 3  2  3  0││ 1  2  0  3││ 4  4  0  2│"
         "│ 2  4  3  4││ 1  4  5  3││ 5  3  3  4││ 0  3  2  3│"
         "└───────────┘└───────────┘└───────────┘└───────────┘"
         "             ┌───────────┐                          "
         "             │ 5  0  4  2│                          "
         "             │ 0  5  0  5│                          "
         "             │ 1  4  5  4│                          "
         "             │ 0  5  2  1│                          "
         "             └───────────┘                          ")
       "\n"))))

  (check-pred valid-cube? (make-solved-cube))
  (define init-cube (make-random-cube (random 100)))
  (check-pred valid-cube? init-cube)

  ;; Check all reverse actions
  (for ([act (in-range n-actions)])
    (define cub2 (do-action init-cube act))
    (check-pred valid-cube? cub2)
    (check-equal? (do-action cub2 (reverse-action act))
                  init-cube
                  (format "action: ~a" act)))

  ;; Check random actions sequences and their inverses
  (let ()
    (define acts (build-list (+ 1 (random 20)) (λ _ (random n-actions))))
    (check-equal? (move* (move* init-cube acts) (reverse-act-seq acts))
                  init-cube))
  )

(define (action-string->actions str)
  (map action-name->action (convert-action-string str)))

(define parity-algorithms
  (map action-string->actions
       '("r' U2 l F2 l' F2 r2 U2 r U2 r' U2 F2 r2 F2" ; length 25 QTM
         "L2 D Fw2 Lw2 F2 l2 F2 Lw2 Fw2 D' L2" ; length 28 QTM
         "r2 U2 r2 Uw2 r2 u2" ; length 14 QTM
         "Uw2 Lw2 U2 l2 U2 Lw2 Uw2 F' U' F U F R' F2 U F U F' U' F R" ; length 37 QTM
         "Uw2 Lw2 U2 l2 U2 Lw2 Uw2 R U' L U2 R' U R L' U' L U2 R' U L' U" ; length 39 QTM
         )))


