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

(require racket/file
         "../search-and-learn-server.rkt"
         "../domain.rkt"
         "../domains/rubiks-cube/main.rkt"
         "../misc.rkt"
         "../xp-base.rkt"
         global)

(provide (all-defined-out))

(*collect-contexts* 'ctx-all-pairs)

(define-global *problems* #f "Training set file" false-or-existing-file? values)
(define-global:natural0 *walk-min* 5 "walk-min")
(define-global:natural0 *walk-max* 40 "walk-max")
(define-global:natural0 *n-problems* 100000 "number of training problems")

(define (start)

  ; ————————————————————————————————————————————————————–––––––––––––––––––––––––––––––––––
  (server-command-line #:more-globals (list *problems* *n-problems* *walk-max* *walk-min*))
  ; ————————————————————————————————————————————————————–––––––––––––––––––––––––––––––––––

  (define generate
    (domain-generate-random-problems-file the-domain #:dir problems-dir))
  (define problems-file
    (or (*problems*)
        (call-with-random-seed
         data-gen-seed
         (λ ()
           (generate #:n-problems (*n-problems*)
                     #:walk-min (*walk-min*)
                     #:walk-max (*walk-max*))))))
  (define test-file
    (call-with-random-seed
     (+ data-gen-seed 1)
     (λ ()
       (generate #:n-problems 1000 #:walk-min 900 #:walk-max 1000))))

  (search-and-learn-server
   #:domain-file (build-path domains-dir "rubiks-cube")
   #:problems-file problems-file
   #:test-file test-file))

(module+ main
  (start))
