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
         (only-in "../misc.rkt" false-or-existing-file?)
         "../xp-base.rkt"
         "../from-lts-cm/data.rkt")

(module+ main
  (require global)
  (define-global *problems* #f "Training set file" false-or-existing-file? values)
  (define-global *test* #f "Test set file" false-or-existing-file? values)

  ; ————————————————————————————————————————————————————
  (server-command-line #:more-globals (list *problems* *test*))
  ; ————————————————————————————————————————————————————

  ;; The Witness
  (search-and-learn-server
   #:domain-file (build-path domains-dir "witness")
   #:problems-file (or (*problems*)
                       (ensure-lts-cm-data-file problems-dir "witness" "puzzles_50000.rktd"))
   #:test-file (or (*test*)
                   (ensure-lts-cm-data-file problems-dir "witness" "puzzles_1000_test.rktd"))))
