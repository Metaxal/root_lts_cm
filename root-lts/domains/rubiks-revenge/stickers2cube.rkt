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

(require (except-in racket/list permutations)
         racket/dict
         "../../from-lts-cm/byte-board.rkt"
         "rubiks-revenge.rkt")

(provide stickers->cube
         stickers->face-boards
         face-boards->cube)

;; A single list of 6×16 sticker colors.
;; The first 16 stickers are for face U, then F, R, B, L, D.
;; Within each face, the stickers are in row-major:
;;  0  1  2  3
;;  4  5  6  7
;;  8  9 10 11
;; 12 13 14 15
(define (stickers->face-boards stickers)
  (unless (and (list? stickers) (= (length stickers) 96))
    (error 'stickers->face-boards "Expected a list of 96 stickers (6x16), got ~v"
           (if (list? stickers) (length stickers) stickers)))
  (for/list ([i 6])
    (list->board (take (drop stickers (* 16 i)) 16) 4)))

;; Notice: necessarily returns a visually ambigous cube.
(define (face-boards->cube face-boards)
  (unless (and (list? face-boards)
               (= (length face-boards) 6)
               (for/and ([fb (in-list face-boards)])
                 (and (board? fb) (= (board-n-rows fb) 4) (= (board-n-cols fb) 4))))
    (error 'face-boards->cube "Expected 6 face boards of size 4x4, got: ~v" face-boards))
  ;; For each cubie location, collect the colors and the faces,
  ;; then for each location, find the cubie and orientation that matches
  (define vec (make-vector 56 '()))
  (for ([face (in-list face-boards)]
        [f.locations (in-list face-positions)]
        [face-name (in-list (map first face-positions))]
        #:when #t
        [color (in-bytes (board-vec face))]
        [loc (in-list (rest f.locations))])
    (vector-set! vec loc (cons (cons face-name color) (vector-ref vec loc))))

  ;; For each location, look at the colors we have for each face, and find the ambiguous cubie and orientation
  ;; that match.
  (define c+o-list
    (for/list ([color-dict (in-vector vec)]
               [loc (in-naturals)])
      ;; Find the cubie and orientation that match
      (define matched
        (for/or ([(ambiguous-cubie cubie-faces) (in-hash oriented-colors)]
                 #:when (= (length cubie-faces) (length color-dict)) ; equivalent to filtering by corners, edges, centers.
                 [orien (in-range (length cubie-faces))])
          (and
           ;; Check we have the correct cubie and orientation
           (for/and ([(face-name color) (in-dict color-dict)])
             (= (->color face-name loc ambiguous-cubie orien)
                color))
           (cubie+orientation->number ambiguous-cubie orien))))
      (unless matched
        (error 'face-boards->cube
               "No valid cubie/orientation matches stickers at location ~a: ~v"
               loc color-dict))
      matched))

  (bytes->cube (apply bytes c+o-list)))

;; Given a list of stickers (see stickers->face-boards), returns a cube.
(define (stickers->cube stickers)
  (face-boards->cube (stickers->face-boards stickers)))

(module+ test
  (require rackunit)
  (define cub (make-random-cube 100))
  (check-equal? (face-boards->cube (cube->face-boards cub))
                cub))
