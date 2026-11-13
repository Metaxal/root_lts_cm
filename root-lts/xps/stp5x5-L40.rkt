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
         "stp5x5.rkt")

;; Length generalization: train on scrambles of length 3..40, test on random solvable 5x5 boards.
;; Uses expansions^0.5 problem weighting (`--expansions-power 0.5`) and 3 bootstrap iterations
;; (note: test solve rate peaks at 100% after iteration 2, with mild overfitting by iteration 3).
(*expansions-power* 0.5)
(*walk-max* 40)

(module+ main
  (start))
