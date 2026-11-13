#lang racket/base
#| Copyright 2023 DeepMind Technologies Limited.

Licensed under the Apache License, Version 2.0 (the "License");
you may not use this file except in compliance with the License.
You may obtain a copy of the License at

https://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.|#

;; Adapted from https://github.com/google-deepmind/levintreesearch_cm (commit 53354f0).

(require racket/string
         pict
         "witness.rkt"
         define2)

(provide witness->pict)

(define cell-size 32)

(define empty-cell-pict
  (filled-rectangle cell-size cell-size #:color "white" #:border-color "white" #:border-width 1))

(define colors '("white" "red" "green" "blue" "orange" "cyan" "purple" "magenta" "lightgreen"))

(define (witness->pict wit)
  (define rows (string-split (witness->string wit) "\n"))
  (frame
   (apply
    vl-append
    (for/list ([row (in-list rows)])
      (apply
       ht-append
       (for/list ([c (in-string row)])
         (case c
           [(#\space) empty-cell-pict]
           [(#\│) (cc-superimpose empty-cell-pict
                                  (filled-rectangle 2 cell-size #:color "black"))]
           [(#\─) (cc-superimpose empty-cell-pict
                                  (filled-rectangle cell-size 2 #:color "black"))]
           [(#\┘) (ct-superimpose
                   (lc-superimpose empty-cell-pict
                                   (filled-rectangle (/ cell-size 2) 2 #:color "black"))
                   (filled-rectangle 2 (/ cell-size 2) #:color "black"))]
           [(#\┐) (cb-superimpose
                   (lc-superimpose empty-cell-pict
                                   (filled-rectangle (/ cell-size 2) 2 #:color "black"))
                   (filled-rectangle 2 (/ cell-size 2) #:color "black"))]
           [(#\┌) (cb-superimpose
                   (rc-superimpose empty-cell-pict
                                   (filled-rectangle (/ cell-size 2) 2 #:color "black"))
                   (filled-rectangle 2 (/ cell-size 2) #:color "black"))]
           [(#\└) (ct-superimpose
                   (rc-superimpose empty-cell-pict
                                   (filled-rectangle (/ cell-size 2) 2 #:color "black"))
                   (filled-rectangle 2 (/ cell-size 2) #:color "black"))]
           [(#\*) (cc-superimpose empty-cell-pict
                                  (text "*"))]
           [else (cc-superimpose empty-cell-pict
                                 (filled-rectangle cell-size cell-size
                                                   #:color (list-ref colors
                                                                     (- (char->integer c)
                                                                        (char->integer #\0)))
                                                   #:border-color "white"
                                                   #:border-width 1))])))))))
