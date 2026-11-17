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
         racket/path
         racket/string
         "../from-lts-cm/data.rkt"
         "../search-and-learn-server.rkt"
         "../domains/tsp/main.rkt"
         "../misc.rkt"
         "../xp-base.rkt")

(provide parse-tsp-lines
         get-problems)

#| Grid TSP (12 cities)

Grid-based Travelling Salesperson Problem benchmark from Tuero et al. (2025),
"Subgoal-Guided Policy Heuristic Search with Learned Subgoals":
https://proceedings.mlr.press/v267/tuero25a.html
https://github.com/tuero/tsp_cpp

Unlike the reversible puzzle benchmarks, Grid TSP has sparse solutions at small search budgets
when starting from a uniform policy. Here we train with a budget of 500,000 node visits
(`--max-visits 500000`) and batch size 250 across 3 bootstrap iterations.
|#

;; Dataset is in Apache 2.0 license (pinned to upstream commit SHA for reproducibility).
(define tsp-commit "73e3dd4427fc641e1e80cf5d8a531dffbc51058e")
(define train-url
  (string-append "https://raw.githubusercontent.com/tuero/tsp_cpp/" tsp-commit "/problems/train.txt"))
(define test-url
  (string-append "https://raw.githubusercontent.com/tuero/tsp_cpp/" tsp-commit "/problems/test_100.txt"))

;; Parse downloaded TSP problem file, stripping blank lines and `;` / `#` header comments.
(define (parse-tsp-lines str)
  (for*/list ([raw-line (in-list (string-split str #rx"\r?\n"))]
              [line (in-value (string-trim raw-line))]
              #:when (and (not (string=? line ""))
                          (not (string-prefix? line ";"))
                          (not (string-prefix? line "#"))))
    line))

(define (get-problems src dst-name)
  (define dst (build-path problems-dir dst-name))
  (unless (file-exists? dst)
    (define raw-dst (path-add-extension dst #".raw"))
    (download-url-to-file! src raw-dst)
    (write-to-file (parse-tsp-lines (file->string raw-dst)) dst #:exists 'replace)
    (delete-file raw-dst))
  dst)

(module+ main
  (require global)

  (*bootstrap-iterations* 3)
  (*test-after-bootstrap-iteration* 1)
  (*batch-size* 250)
  (*max-visits* 500000)
  (*collect-contexts* (id->symbol collect-contexts))

  (define-global *problems* #f "File containing the training set" false-or-existing-file? values)
  (define-global *test* #f "File containing the test set" false-or-existing-file? values)

  ; ———————————————————————————————————————————————————————————
  (server-command-line #:more-globals (list *problems* *test*))
  ; ———————————————————————————————————————————————————————————

  (search-and-learn-server
   #:domain-file (build-path domains-dir "tsp")
   #:problems-file
   (or (*problems*)
       (get-problems train-url "tsp-train.rktd"))
   #:test-file
   (or (*test*)
       (get-problems test-url "tsp-test.rktd"))))
