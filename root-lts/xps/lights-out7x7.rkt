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

(require "../search-and-learn-server.rkt"
         "../domain.rkt"
         "../domains/lights-out/main.rkt"
         "../misc.rkt"
         "../xp-base.rkt")

(module+ main

  ; ———————————————————
  (server-command-line)
  ; ———————————————————

  ;; Generate the datasets with independent seeds so `:exists 'skip` on one never shifts the other
  (define pdir problems-dir)
  (define problems-file
    (call-with-random-seed
     data-gen-seed
     (λ ()
       (define generate
         (domain-generate-random-problems-file the-domain #:dir pdir))
       (generate #:n-problems 100000 #:walk-min 2 #:walk-max 40))))
  (define test-file
    (call-with-random-seed
     (+ data-gen-seed 1)
     (λ ()
       (generate-hard-file #:n-problems 1000 #:proba-switch 0.5 #:dir pdir))))

  (search-and-learn-server
   #:domain-file (build-path domains-dir "lights-out")
   #:problems-file problems-file
   #:test-file test-file))
