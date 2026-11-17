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
         "../domains/rubiks-revenge/main.rkt"
         "../domain.rkt"
         (only-in "../misc.rkt" id->symbol call-with-random-seed false-or-existing-file?)
         "../xp-base.rkt"
         global)

(provide (all-defined-out))

(*expansions-power* 0.5)
(*max-visits* 20000)
(*max-visits-test* 300000) ; to avoid OOM on bad runs
(*bootstrap-iterations* 8)
(*test-after-bootstrap-iteration* 2)
(*collect-contexts* (id->symbol ctx-all-pairs)) ; see also rubiks-revenge-prime-offsets.rkt

(define-global *problems* #f "File containing the problems" false-or-existing-file? values)
(define-global *test* #f "File containing test problems" false-or-existing-file? values '("--test-problems"))
(define-global:natural0 *walk-min* 5 "Walk min")
(define-global:natural0 *walk-max* 25 "Walk max")
(define-global:natural0 *n-problems* 1000000 "Number of problems")

(define (start)
  ;———————————————————————————————————————————————————————————————————————————————————————————————
  (server-command-line #:more-globals (list *problems* *test* *walk-min* *walk-max* *n-problems*))
  ;———————————————————————————————————————————————————————————————————————————————————————————————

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
    (or (*test*)
        (call-with-random-seed
         (+ data-gen-seed 1)
         (λ ()
           (generate #:n-problems 1000 #:walk-min 900 #:walk-max 1000)))))

  (search-and-learn-server
   #:domain-file (build-path domains-dir "rubiks-revenge")
   #:problems-file problems-file
   #:test-file test-file))

(module+ main
  (start))
