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

(require "../../from-lts-cm/byte-board.rkt"
         pict
         "rubiks-revenge.rkt"
         define2)

(provide (all-defined-out))

;==================;
;=== pict utils ===;
;==================;

(define (hflip p)
  (inset (scale p -1. 1.)
         (pict-width p)
         0.))

(define (vflip p)
  (inset (scale p 1. -1.)
         0.
         (pict-height p)))

;=================;
;=== Cube pict ===;
;=================;

(define cube-size 4)
(define cubie-width 20)
(define cube-style (make-parameter #;'shade 'cube)) ; (or 'shade 'dashed-lines 'cube)

;; stickers: board of size 4x4 of stickers as seen when looking at the face
(define (make-face stickers #:? [border-color "black"])
    (define colors #("white" "red" "blue" "orange" "green" "yellow"))
    (apply vc-append
           (for/list ([r cube-size])
             (apply hc-append
                    (for/list ([c cube-size])
                      (define color (vector-ref colors (board-ref stickers r c)))
                      (filled-rectangle cubie-width cubie-width #:color color #:border-width 1. #:border-color border-color))))))

;; On the left are the left, back and down faces seen through the cube (and not by rotating the cube)
;; On the right are the up, front, right faces.
(define (faces->pict faces)
  (unless (and (list? faces) (= (length faces) 6))
    (raise-argument-error 'faces->pict "list of 6 face boards" faces))
  (define-values (up front right back left down) (apply values faces))

  (define front-pict (make-face front))
  (define up-pict (make-face up))
  (define right-pict (make-face right))

  (define fur-pict
    (lb-superimpose
     (vl-append
      (scale (shear up-pict -.5 0.) 1. .5) ; up
      (blank (pict-width front-pict) (pict-height front-pict)))
     (hb-append
      front-pict
      (scale (shear right-pict 0. -.5) .5 1.)))) ; right

  (define border-color-back "darkgray")

  (define back-pict (hflip (make-face back #:border-color border-color-back)))
  (define down-pict (make-face down #:border-color border-color-back))

  (define left-pict (scale (shear (hflip (make-face left #:border-color border-color-back)) 0. -.5) .5 1.))

  (define bdl-pict
    (lb-superimpose
     (rt-superimpose
      (vr-append
       (blank (pict-width back-pict) (pict-height back-pict))
       (scale (shear (vflip down-pict) -.5 0.)
              1. .5)) ; down
      (ht-append left-pict back-pict))))

  (define (dashed-line width) (linewidth width (hline (+ 3 (pict-width bdl-pict)) 1 #:segment 5)))

  (case (cube-style)
    [(cube)
     (define rect (rectangle (* cubie-width cube-size) (* cubie-width cube-size) #:border-width 3))
     (hc-append
      3
      (lb-superimpose
       bdl-pict
       (vl-append (scale (shear rect -.5 0.) 1. .5)
                  rect))
      fur-pict)]
    [(dashed-lines)
     (lb-superimpose (hc-append 3 bdl-pict fur-pict)
                     (vl-append (hc-append (blank (pict-width left-pict) 0) (dashed-line 3))
                                (blank 0 (+ -2 (pict-height bdl-pict)))
                                (dashed-line 3))
                     (vl-append (dashed-line 2)
                                (blank 0 (+ -2 (pict-height front-pict)))))]
    [(shade)
     (define p (hc-append 3 bdl-pict fur-pict))
     (define (centered-at p x y)
       (ht-append (blank (- x (* 0.5 (pict-width p)))
                         (+ y (* 0.5 (pict-height p))))
                  p))
     (apply lb-superimpose
            p
            (for/list ([i 10])
              (centered-at (cellophane (disk (* i 0.4 cubie-width)) 0.07)
                           (* 2. cubie-width) (* 2 cubie-width))))]
    [(none) (hc-append 3 bdl-pict fur-pict)]
    [else (error 'faces->pict "Unknown cube-style: ~v (expected 'cube, 'dashed-lines, 'shade, or 'none)" (cube-style))]))

(define (cube->pict cub)
  (faces->pict (cube->face-boards cub)))

(module+ drracket
  (define cube1 (make-solved-cube))
  (cube->pict cube1)
  ;; Check all single rotations:
  (displayln "All primitive actions")
  (for ([act (in-range n-actions)])
    (println (cube->pict (do-action cube1 act))))

  (displayln "\nCanonical parity problems")
  (for ([alg parity-algorithms])
    (printf "Number of actions (QTM): ~a\n" (length alg))
    (println (cube->pict (move* cube1 alg))))

  ;; Test visual
  (let ([scram (make-random-cube 10)])
    (apply
     vr-append
     20
     (for/list ([style '(cube shade dashed-lines none)])
       (parameterize ([cube-style style])
         (hc-append 10
                    (text (format "~a:" style) '() 20)
                    (cube->pict (make-solved-cube))
                    (blank 30)
                    (cube->pict scram)))))))
