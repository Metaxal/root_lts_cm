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
         (except-in racket/list permutations)
         racket/match
         racket/string
         racket/format
         racket/math
         racket/fixnum
         racket/dict
         racket/class
         racket/file
         racket/sequence
         "../../from-lts-cm/show-world.rkt"
         search-list-box
         timev
         pict
         "rubiks-revenge.rkt"
         "pict.rkt"
         "result-viz.rkt"
         (only-in "../../misc.rkt" false-or-existing-file?)
         define2)

(provide (all-defined-out))

;==================;
;=== Misc utils ===;
;==================;

;; equivalent to (take (reverse l) (min (length l) n)) but faster
(define (reverse-and-take-at-most l n)
  (let loop ([l l] [n n] [res '()] [n-res 0])
    (if (or (= n 0) (null? l))
        (values res n-res)
        (loop (cdr l) (- n 1) (cons (car l) res) (+ n-res 1)))))


;; Gather all subsequences of length in {min-length .. max-length} and count their occurrences.
(define (gather-subsequences act-seq #:hash [h (make-hash)] #:! min-length #:! max-length)

  ;; The *last* element of l is part of every gathered subsequence
  (define (gather-suffixes l len)
    (when (fx>= len min-length)
      (hash-set! h l (fx+ 1 (hash-ref h l 0)))
      (gather-suffixes (cdr l) (fx- len 1))))

  (for/fold ([rev-left '()])
            ([elt act-seq])
    (define rev-left* (cons elt rev-left))
    (define-values (subleft len-subleft) (reverse-and-take-at-most rev-left* max-length))
    (gather-suffixes subleft len-subleft)
    rev-left*)
  h)

;; Fast multi-sequence subsequence gathering with MSD radix-tree pruning by min-occs.
;; Avoids generating and hashing millions of subsequences whose prefix already occurs < min-occs times.
(define (gather-subsequences* act-seqs
                              #:hash [h (make-hash)]
                              #:min-occs [min-occs 1]
                              #:! min-length
                              #:! max-length)
  (cond
    [(<= min-occs 1)
     (for ([act-seq (in-list act-seqs)]
           #:when act-seq)
       (gather-subsequences act-seq #:min-length min-length #:max-length max-length #:hash h))
     h]
    [else
     (define seq-lists
       (for/list ([seq (in-list act-seqs)]
                  #:when seq)
         (if (list? seq) seq (sequence->list seq))))
     (define total-len
       (for/sum ([seq (in-list seq-lists)])
         (+ (length seq) 1)))
     (define buf (make-fxvector total-len -1))
     (define max-act 23)
     (define-values (start-indices n-starts)
       (let ([pos 0] [acc '()] [cnt 0])
         (for ([seq (in-list seq-lists)])
           (for ([act (in-list seq)])
             (when (fx> act max-act) (set! max-act act))
             (fxvector-set! buf pos act)
             (set! acc (cons pos acc))
             (set! cnt (fx+ cnt 1))
             (set! pos (fx+ pos 1)))
           (fxvector-set! buf pos -1)
           (set! pos (fx+ pos 1)))
         (values acc cnt)))
     (define n-buckets (fx+ max-act 1))
     (define (dfs indices count depth rev-prefix)
       (when (fx>= depth min-length)
         (hash-set! h (reverse rev-prefix) count))
       (when (fx< depth max-length)
         (define buckets (make-vector n-buckets '()))
         (define counts (make-fxvector n-buckets 0))
         (for ([idx (in-list indices)])
           (define act (fxvector-ref buf (fx+ idx depth)))
           (when (fx>= act 0)
             (vector-set! buckets act (cons idx (vector-ref buckets act)))
             (fxvector-set! counts act (fx+ (fxvector-ref counts act) 1))))
         (for ([act (in-range n-buckets)])
           (define c (fxvector-ref counts act))
           (when (fx>= c min-occs)
             (dfs (vector-ref buckets act) c (fx+ depth 1) (cons act rev-prefix))))))
     (when (fx>= n-starts min-occs)
       (dfs start-indices n-starts 0 '()))
     h]))

;=============================;
;=== Rubik's Revenge Utils ===;
;=============================;

(define cheat-cube0 (make-cheat-cube))

;; Compute the exact period of a cube state relative to `cheat-cube0` via cycle decomposition
;; of its 56 cubies and their orientations.
(define (cube-period cub1 #:max [pmax +inf.0])
  (define bts (cube-bytes cub1))
  (define visited (make-bytes 56 0))
  (let loop ([pos 0] [p 1])
    (cond
      [(> p pmax) #false]
      [(fx= pos 56) p]
      [(not (fx= 0 (bytes-ref visited pos)))
       (loop (fx+ pos 1) p)]
      [(fx< pos 8) ; corner: orientation in S_3, parity matches corner index parity
       (let cycle-loop ([curr pos] [len 0] [a 0] [s 1])
         (bytes-set! visited curr 1)
         (define val (bytes-ref bts curr))
         (define src (fxrshift val 2))
         (define orien1 (fxand val 3))
         (define s-step (if (fx= (fxand src 1) (fxand curr 1)) 1 -1))
         (define a* (fxmodulo (fx+ a (fx* s orien1)) 3))
         (define s* (fx* s s-step))
         (define len* (fx+ len 1))
         (if (fx= src pos)
             (loop (fx+ pos 1) (lcm p (if (fx= a* 0) len* (fx* 3 len*))))
             (cycle-loop src len* a* s*)))]
      [(fx< pos 32) ; edge: orientation in Z_2
       (let cycle-loop ([curr pos] [len 0] [o 0])
         (bytes-set! visited curr 1)
         (define val (bytes-ref bts curr))
         (define src (fxrshift val 2))
         (define orien1 (fxand val 3))
         (define o* (fxxor o orien1))
         (define len* (fx+ len 1))
         (if (fx= src pos)
             (loop (fx+ pos 1) (lcm p (if (fx= o* 0) len* (fx* 2 len*))))
             (cycle-loop src len* o*)))]
      [else ; center: 1 orientation
       (let cycle-loop ([curr pos] [len 0])
         (bytes-set! visited curr 1)
         (define val (bytes-ref bts curr))
         (define src (fxrshift val 2))
         (define len* (fx+ len 1))
         (if (fx= src pos)
             (loop (fx+ pos 1) (lcm p len*))
             (cycle-loop src len*)))])))

(define (ring-action? act)
  (fx>= (fxmodulo act 12) 6))

;::::::::::::::;
;:: Contents ::;
;::::::::::::::;

;; modifs: number of cubies that are not in their original location or orientation at the end of the algorithm
(struct content (period occs length ring-turns n-modifs corners edges centers acts) #:transparent)

(define (actions->content acts occs #:! max-period)
  (define cub1 (move* cheat-cube0 acts))
  (define-values (corners edges centers modifs)
    (cubes-differences cheat-cube0 cub1))
  (content (cube-period cub1 #:max max-period)
           occs
           (length acts)
           (count ring-action? acts)
           modifs
           corners
           edges
           centers
           acts))

(define pad2-vec (for/vector ([i (in-range 100)]) (~a i #:min-width 2)))
(define pad3-vec (for/vector ([i (in-range 1000)]) (~a i #:min-width 3)))
(define (pad2 n) (if (and (fixnum? n) (fx>= n 0) (fx< n 100)) (vector-ref pad2-vec n) (~a n #:min-width 2)))
(define (pad3 n) (if (and (fixnum? n) (fx>= n 0) (fx< n 1000)) (vector-ref pad3-vec n) (~a n #:min-width 3)))
(define action-num-strs (for/vector ([i (in-range n-actions)]) (number->string i)))
(define default-action-name-strs (for/vector ([nm (in-list action-names)]) (symbol->string nm)))

(define (acts->num-string acts)
  (string-append "(" (string-join (for/list ([a (in-list acts)]) (vector-ref action-num-strs a)) " ") ")"))

(define (acts->alg-string acts)
  (define cur-names (current-action-names))
  (if (eq? cur-names action-names)
      (string-append "(" (string-join (for/list ([a (in-list acts)]) (vector-ref default-action-name-strs a)) " ") ")")
      (~a (map action->action-name acts))))

(define (content->string ctnt max-period #:? [acts? #t] #:? [alg? #t])
  (match-define (content period occs len ring-turns modifs corners edges centers acts) ctnt)
  (string-append
   "occs: "       (pad3 occs)
   " modifs: "    (pad2 modifs)
   " corners: "   (number->string corners)
   " edges: "     (pad2 edges)
   " centers: "   (pad2 centers)
   " length: "    (pad2 len)
   " period: "    (if period (pad3 period) (~a (format ">~a" max-period) #:min-width 3))
   " ring-turns: " (pad2 ring-turns)
   (if acts? (string-append " acts: " (acts->num-string acts)) "")
   (if alg?  (string-append " alg: "  (acts->alg-string acts)) "")))

;============;
;=== Pict ===;
;============;

(define (play-algorithm acts [cub (make-solved-cube)])
  (define nms (map action->action-name acts))
  (for/fold ([p (blank)]
             [cub cub]
             #:result p)
            ([act acts]
             [name nms]
             [i (in-naturals 1)])
    (define cub2 (do-action cub act))
    (values
     (vl-append p
                (text (format "step ~a: ~a" i name))
                (cube->pict cub2))
     cub2)))

;===========;
;=== GUI ===;
;===========;

(define (play-algorithm/frame acts)
  (define pic
    (vl-append (text (~a (map action->action-name acts)))
               (play-algorithm acts)))
  (show-world #:pict-init (freeze pic)
              #:width (+ 100 (exact-ceiling (pict-width pic))) ; +20 for potential scrollbar
              #:height (min (exact-ceiling (pict-height pic)) 1000)))

(define (content-period* ctnt)
  (or (content-period ctnt) +inf.0))

(define (default-content<? a b)
  (define occs-a (content-occs a))
  (define occs-b (content-occs b))
  (cond
    [(not (= occs-a occs-b)) (> occs-a occs-b)]
    [else
     (define mod-a (content-n-modifs a))
     (define mod-b (content-n-modifs b))
     (cond
       [(not (= mod-a mod-b)) (< mod-a mod-b)]
       [else
        (define per-a (content-period* a))
        (define per-b (content-period* b))
        (cond
          [(not (= per-a per-b)) (< per-a per-b)]
          [else (< (content-length a) (content-length b))])])]))

(define (make-algorithm-navigator-frame contents #:! max-period #:? [max-display 1000])

  ;; Default sorting order
  (set! contents (sort contents default-content<?))

  (printf "n contents: ~a\n" (length contents))

  (define fr (new frame% [label "Rubik's Revenge Discovered Algorithms"] [height 800] [width 1000]))
  (define sl
    (new search-list-box%
         [parent fr]
         [label "Double-click to open algorithm"]
         [contents contents]
         [max-display max-display]
         [list-box-mixin
          (λ (alist-box%)
            (class alist-box%
              (super-new [font (make-object font% (send view-control-font get-size) 'modern)])))]
         [key (λ (ctnt) (content->string ctnt max-period))]
         [callback
          (λ (idx lbl ctnt)
            (when ctnt
              (define acts (content-acts ctnt))
              (define str (format "~a ; ~a" acts (content->string ctnt max-period #:acts? #f)))
              (newline)
              (displayln str)
              (send the-clipboard set-clipboard-string str 0)
              (play-algorithm/frame acts)))]))
  (define sort-hp (new horizontal-panel% [parent fr] [stretchable-height #f]))
  (new message% [parent sort-hp] [label "Sort:"])
  (define last-sort-cmp <)
  (define last-sort-key #f)
  (for ([label '("Occs" "Modifs" "Corners" "Edges" "Centers" "Length" "Period" "Ring Turns")]
        [key  (list content-occs
                    content-n-modifs
                    content-corners
                    content-edges
                    content-centers
                    content-length
                    content-period*
                    content-ring-turns)])
    (new button% [parent sort-hp] [label label]
         [callback
          (λ (bt ev)
            (define cmp (if (and (eq? key last-sort-key) (eq? last-sort-cmp <)) > <))
            (set! last-sort-cmp cmp)
            (set! last-sort-key key)
            (set! contents (sort contents cmp #:key key))
            (send sl set-contents contents))]))

  (send fr show #t))


;=====================================;
;=== Discovered Algorithm Catalogs ===;
;=====================================;

;; A minimal, universal 3-stage strategy extracted from discovered √LTS solution trajectories:
;; 1. Solve corners (like a 2x2x2 cube, ignoring edges and centers; no parity issues).
;; 2. Solve edges (fixing parity first if needed, then swapping edge pairs without disturbing corners).
;; 3. Solve centers (a single 8-move 3-center cycle suffices to place all centers).
(define universal-strategy-algorithms
  '(
    ;; 1. Corners (2x2x2 Rubik's cube, since we don't care about edges and centers). No parity problem.
    ;;
    ;; (L3 ML3 MR) could be simplified (and ring turns are useless for corners)
    (3 2 3 1 15 17 23 8 13 14) ; occs: 6   modifs: 35 corners: 3 edges: 12 centers: 20 length: 10 period: >30 ring-turns: 2  alg: (D R D F D3 L3 ML3 MR F3 R3)
    ;; Same, but z-rotated for clarity:
    (3 5 3 4 15 14 20 11 16 17) ; (D L D B D3 R3 MR3 ML B3 L3)
    ;;
    ;; 2 corners only! (period 2 for the corners only)
    ;; With 1 more move, would even keep the centers on the correct face (but possibly swapped within the face)
    ;; Also doesn't break pairs of edges
    (15 15 4 3 7 22 16 3 3 4 17 3 12 10 19 15 7 22 0 3 2 3 3 14 5) ; occs: 5   modifs: 32 corners: 2 edges: 10 centers: 20 length: 25 period: 20  ring-turns: 6  alg: (D3 D3 B D MF MB3 B3 D D B L3 D U3 MB MF3 D3 MF MB3 U D R D D R3 L)

    ;; 2. Edges:
    ;; Fix parity easily by destroying centers (not solved yet)
    (15 10 3) ; occs: 133 modifs: 12 corners: 0 edges: 4  centers: 8  length: 3  period: 4   ring-turns: 1  alg: (D3 MB D)
    ;; Can fix parity easily with 8 moves (+ pre/post positioning)
    ;; If wrong parity, and 2 cubies end up flipped, they can be brought in front of each other
    (2 13 20 1 14 13 8 12 22 0 1) ; occs: 11  modifs: 10 corners: 0 edges: 2  centers: 8  length: 11 period: 4   ring-turns: 3  alg: (R F3 MR3 F R3 F3 MR U3 MB3 U F)
    ;; z-rotated for clarity (UNIVERSAL!):
    (5 16 23 4 17 16 11 12 19 0 4) ; (L B3 ML3 B L3 B3 ML U3 MF3 U B)
    ;; At the end, if just 2 cubies need to be exchanged (parity issue), the same move can be applied
    ;; with pre/post-positioning: if 2 wrong edges are on Up-Front, pre/post-pos: (MR MR D3) (...) (D MR MR)
    ;;
    ;; Nicer (more intuitive for pre/post-positioning) but longer: swaps on same face:
    (4 5 4 23 8 2 15 11 3 17 15 20 14 13 11 16 1) ; occs: 10  modifs: 10 corners: 0 edges: 2  centers: 8  length: 17 period: 4   ring-turns: 5  alg: (B L B ML3 MR R D3 ML D L3 D3 MR3 R3 F3 ML B3 F)

    ;; 3. Centers:
    ;; Up:bottom-right-center -> Front:bottom-right-center -> Front:bottom-left-center (-> Up:bottom-right-center)
    ;; This single algorithm is enough to fix all the faces (~ 6×4 × 8 moves = 184 moves)
    (20 9 14 21 8 9 2 21) ; occs: 50  modifs: 3  corners: 0 edges: 0  centers: 3  length: 8  period: 3   ring-turns: 6  alg: (MR3 MD R3 MD3 MR MD R MD3)
    ))

;; Notable algorithms discovered across √LTS solution trajectories:
(define noteworthy-algorithms
  '(
    ;; Corners:
    ;; 2 corners only! (period 2 for the corners only)
    ;; With 1 more move, would even keep the centers on the correct face (but possibly swapped within the face)
    ;; Also doesn't break pairs of edges
    (15 15 4 3 7 22 16 3 3 4 17 3 12 10 19 15 7 22 0 3 2 3 3 14 5) ; occs: 5   modifs: 32 corners: 2 edges: 10 centers: 20 length: 25 period: 20  ring-turns: 6  alg: (D3 D3 B D MF MB3 B3 D D B L3 D U3 MB MF3 D3 MF MB3 U D R D D R3 L)
    ;; 3 corners
    (3 2 3 1 15 17 23 8 13 14) ; occs: 6   modifs: 35 corners: 3 edges: 12 centers: 20 length: 10 period: >30 ring-turns: 2  alg: (D R D F D3 L3 ML3 MR F3 R3)
    (2 3 20 15 14 3 8 2 3 1 15 17 23 8 13 14 1 11 20 3 19 10 15 13) ; occs: 6   modifs: 29 corners: 3 edges: 10 centers: 16 length: 24 period: 12  ring-turns: 8  alg: (R D MR3 D3 R3 D MR R D F D3 L3 ML3 MR F3 R3 F ML MR3 D MF3 MB D3 F3)

    ;; Whole-cube rotations (useful for symmetries):
    (16 7 1 22)  ; occs: 49  modifs: 56 corners: 8 edges: 24 centers: 24 length: 4  period: 4   ring-turns: 2  alg: (B3 MF F MB3)
    (20 5 14 11) ; occs: 13  modifs: 56 corners: 8 edges: 24 centers: 24 length: 4  period: 4   ring-turns: 2  alg: (MR3 L R3 ML)
    (9 18 3 12)  ; occs: 12  modifs: 56 corners: 8 edges: 24 centers: 24 length: 4  period: 4   ring-turns: 2  alg: (MD MU3 D U3)

    ;; Edge swaps (corners are unchanged):
    ;; Changes centers, changes parity. Universal when combined with pre/post face rotations.
    (2 13 20 1 14 13 8 12 22 0 1) ; occs: 11  modifs: 10 corners: 0 edges: 2  centers: 8  length: 11 period: 4   ring-turns: 3  alg: (R F3 MR3 F R3 F3 MR U3 MB3 U F)
    ;; Longer, but the two swapped cubies are facing each other:
    (2 4 2 22 7 1 15 10 3 16 15 19 13 17 10 14 5) ; occs: 10  modifs: 10 corners: 0 edges: 2  centers: 8  length: 17 period: 4   ring-turns: 5  alg: (R B R MB3 MF F D3 MB D B3 D3 MF3 F3 L3 MB R3 L)
    ;; Edge 3-cycles (no change in parity, centers unchanged):
    (4 2 22 7 1 15 10 3 16 15 19 13)      ; occs: 77  modifs: 3  corners: 0 edges: 3  centers: 0  length: 12 period: 3   ring-turns: 4  alg: (B R MB3 MF F D3 MB D B3 D3 MF3 F3)
    (2 4 2 22 7 1 15 10 3 16 15 19 13 14) ; occs: 24  modifs: 3  corners: 0 edges: 3  centers: 0  length: 14 period: 3   ring-turns: 4  alg: (R B R MB3 MF F D3 MB D B3 D3 MF3 F3 R3)
    (1 4 0 7 12 16 0 19 12 13)            ; occs: 8   modifs: 3  corners: 0 edges: 3  centers: 0  length: 10 period: 3   ring-turns: 2  alg: (F B U MF U3 B3 U MF3 U3 F3)
    ;; Same face:
    (7 2 2 2 1 2 19 14 13 2)              ; occs: 6   modifs: 3  corners: 0 edges: 3  centers: 0  length: 10 period: 3   ring-turns: 2  alg: (MF R R R F R MF3 R3 F3 R)
    ;; Bottom face to top ring:
    (17 12 20 0 5 12 8 0)                 ; occs: 10  modifs: 3  corners: 0 edges: 3  centers: 0  length: 8  period: 3   ring-turns: 2  alg: (L3 U3 MR3 U L U3 MR U)

    ;; Center swaps (3-cycles of centers across 2 faces):
    (20 15 11 15 15 15 8 15 23 3)          ; occs: 72  modifs: 3  corners: 0 edges: 0  centers: 3  length: 10 period: 3   ring-turns: 4  alg: (MR3 D3 ML D3 D3 D3 MR D3 ML3 D)
    (20 21 21 21 14 21 8 9 2 21)           ; occs: 50  modifs: 3  corners: 0 edges: 0  centers: 3  length: 10 period: 3   ring-turns: 8  alg: (MR3 MD3 MD3 MD3 R3 MD3 MR MD R MD3)
    (19 15 10 3 7 15 22 3)                 ; occs: 39  modifs: 3  corners: 0 edges: 0  centers: 3  length: 8  period: 3   ring-turns: 4  alg: (MF3 D3 MB D MF D3 MB3 D)
    (19 6 16 7 1 22 4 20 10 13 4 6 16 18)  ; occs: 33  modifs: 3  corners: 0 edges: 0  centers: 3  length: 14 period: 3   ring-turns: 8  alg: (MF3 MU B3 MF F MB3 B MR3 MB F3 B MU B3 MU3)
    ;; Simplified 8-move 3-center cycle (Up:bottom-right -> Front:bottom-right -> Front:bottom-left):
    (20 9 14 21 8 9 2 21)                  ; occs: 50  modifs: 3  corners: 0 edges: 0  centers: 3  length: 8  period: 3   ring-turns: 6  alg: (MR3 MD R3 MD3 MR MD R MD3)

    ;; Swaps centers within the same face:
    (23 23 7 7 23 23 8 11 19 19 23 20)     ; occs: 22  modifs: 8  corners: 0 edges: 0  centers: 8  length: 12 period: 2   ring-turns: 12 alg: (ML3 ML3 MF MF ML3 ML3 MR ML MF3 MF3 ML3 MR3)
    ;; (Can be reduced to length 10 with MU3 instead of MU MU MU):
    (18 18 20 20 6 6 6 9 20 20 18 21)      ; occs: 11  modifs: 8  corners: 0 edges: 0  centers: 8  length: 12 period: 2   ring-turns: 12 alg: (MU3 MU3 MR3 MR3 MU MU MU MD MR3 MR3 MU3 MD3)

    ;; Rotates 4 pairs of centers:
    (23 10 10 9 11 21 22 22 20 18 22 6 10 8)             ; occs: 10  modifs: 8  corners: 0 edges: 0  centers: 8  length: 14 period: 4   ring-turns: 14 alg: (ML3 MB MB MD ML MD3 MB3 MB3 MR3 MU3 MB3 MU MB MR)
    (22 6 6 10 10 18 18 22 22 8 10 20 22 20 18 8 6 10)   ; occs: 10  modifs: 8  corners: 0 edges: 0  centers: 8  length: 18 period: 4   ring-turns: 18 alg: (MB3 MU MU MB MB MU3 MU3 MB3 MB3 MR MB MR3 MB3 MR3 MU3 MR MU MB)

    ;; Moves corners and edges without disturbing centers:
    (22 14 16 2 10 4) ; occs: 10  modifs: 10 corners: 4 edges: 6  centers: 0  length: 6  period: 6   ring-turns: 2  alg: (MB3 R3 B3 R MB B)

    ;; Parity change (swaps edges at the expense of centers, changes parity):
    (15 10 3)         ; occs: 133 modifs: 12 corners: 0 edges: 4  centers: 8  length: 3  period: 4   ring-turns: 1  alg: (D3 MB D)
    ))

;============;
;=== Main ===;
;============;

(module+ main
  (require global)

  (define-global:natural0 *max-period* 30 "max period to check (does not filter out algorithms)")
  (define-global:natural0 *min-length* 3 "minimum length. Filters out algorithms.") ; there are noteworthy 3-move algs!
  (define-global:natural0 *max-length* 30 "maximum length. Filters out algorithms.")
  (define-global:natural0 *min-occs* 4 "minimum number of occurrences. Filters out algorithms.")
  (define-global:natural0 *max-display* 1000 "maximum number of algorithms displayed in the list box at once")
  (define-global:category *preset* 'noteworthy '(universal noteworthy)
    "Preset algorithm catalog to display when neither --act-seqs nor --test-results is given")
  (define-global *act-seqs* #f "File containing the action sequences to analyze" false-or-existing-file? values)

  ;; Example usage with test results:
  ;;   racket -l- root-lts/xps/rubiks-revenge --log <log.rktd> --save-results results.rktd
  ;;   racket -l- root-lts/domains/rubiks-revenge/algorithm-navigator --test-results results.rktd --min-occs 100
  (define-global *test-results* #f "File containing result dictionaries" false-or-existing-file? values)

  (void (globals->command-line #:globals (list *max-period* *min-length* *max-length* *min-occs* *max-display* *preset* *act-seqs* *test-results*)))

  (define h (make-hash))

  (cond
    [(or (*test-results*) (*act-seqs*))
     (define act-seqs
       (cond [(*test-results*)
              (filter-map (λ (d) (dict-ref d 'act-seq #f)) (file->list (*test-results*)))]
             [else
              (define act-seqs (file->list (*act-seqs*)))
              (match act-seqs
                [(list (list (? fxvector?) ...))
                 (first act-seqs)]
                [else act-seqs])]))
     (timev
      "gather-subsequences"
      (void
       (gather-subsequences* act-seqs
                             #:min-length (*min-length*)
                             #:max-length (*max-length*)
                             #:min-occs (*min-occs*)
                             #:hash h)))]
    [else
     (define preset-algs
       (case (*preset*)
         [(universal) universal-strategy-algorithms]
         [else noteworthy-algorithms]))
     (for ([acts (in-list preset-algs)])
       (hash-set! h acts (*min-occs*)))])

  ;; Convert the hash table to a list of content structs.
  (define contents
    (timev
     "make contents"
     (for/list ([(acts occs) (in-hash h)]
                #:when (>= occs (*min-occs*)))
       (actions->content acts occs #:max-period (*max-period*)))))

  (make-algorithm-navigator-frame contents
                                  #:max-period (*max-period*)
                                  #:max-display (*max-display*)))
