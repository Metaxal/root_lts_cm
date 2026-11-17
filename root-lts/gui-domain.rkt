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

(require "domain.rkt"
         define2/struct2
         racket/list
         racket/path
         assert2
         define2)

(provide (all-defined-out))

;; dom : domain?
;; label : string?
;; state->pict : state of domain? -> pict?
;; action-codes : (or/c #f (listof any/c)) ; key codes matching `(send key-event get-key-code)`, length = n-actions
;; mouse-event->action : state? mouse-event? real? real? -> (or/c #f exact-nonnegative-integer?)
;; result-viz-plots : result? #:state state? -> (listof snip?) ; to be displayed in particular in
;;   replay-gui with --viz. Can be plots, but also snips, more generally, like string-snip%.
(struct2 gui-domain domain (label
                            state->pict
                            [action-codes #f]
                            [mouse-event->action #f]
                            [result-viz-plots (λ (result #:? [state #f]) '())])
         #:fender
         (when action-codes
           (assert (= (length action-codes) (domain-n-actions super))
                   action-codes
                   (domain-n-actions super)))
         #:transparent)


;; domain-path: path to the directory containing the gui-domain file or collection module symbol
(define (dynamic-require-gui-domain domain-path)
  (cond
    [(symbol? domain-path)
     (dynamic-require domain-path 'the-gui-domain)]
    [else
     (define resolved (resolve-domain-file domain-path))
     (unless resolved
       (raise-argument-error 'dynamic-require-gui-domain "(or/c symbol? path-string?)" domain-path))
     (define gui-file (build-path (path-only resolved) "gui-domain.rkt"))
     (unless (file-exists? gui-file)
       (error 'dynamic-require-gui-domain "GUI domain file not found: ~a" gui-file))
     (dynamic-require gui-file 'the-gui-domain)]))

