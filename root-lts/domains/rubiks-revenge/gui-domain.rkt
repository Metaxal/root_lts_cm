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

(require "../../gui-domain.rkt"
         (only-in "rubiks-revenge.rkt" the-domain action-names)
         "pict.rkt"
         "result-viz.rkt"
         racket/file
         racket/list
         racket/dict
         racket/runtime-path)

(provide the-gui-domain)

(define-runtime-path keymap-file "keymap.rktd")

;; Custom key bindings can be placed in a local `keymap.rktd` file in this directory
;; using the same s-expression format as `default-keymap` below.
(define default-keymap
  '(("qwer" (U MU MD3 D3))
    ("QWER" (U3 MU3 MD D))
    ("asdf" (L ML MR3 R3))
    ("ASDF" (L3 ML3 MR R))
    ("zxcv" (F MF MB3 B3))
    ("ZXCV" (F3 MF3 MB B))))

(define action-codes
  (let ()
    (define corrs
      (if (file-exists? keymap-file)
          (file->value keymap-file)
          default-keymap))
    (define dico
      (apply append
             (for/list ([pair (in-list corrs)])
               (map cons (second pair) (string->list (first pair))))))
    (for/list ([name (in-list action-names)])
      (dict-ref dico name))))

(define the-gui-domain
  (gui-domain/kw the-domain
                   #:label "Rubik's Revenge"
                   #:state->pict cube->pict
                   #:action-codes action-codes
                   #:result-viz-plots result-viz-plots))
