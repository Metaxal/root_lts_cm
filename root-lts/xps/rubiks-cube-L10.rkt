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
         "rubiks-cube.rkt")

;; Length generalization: train on scrambles of length 5..10, test on 900..1000.
;; Uses expansions^0.5 problem weighting (`--expansions-power 0.5`) and 1 bootstrap
;; iteration (additional bootstrap passes over short 10-move scrambles exhibit mild overfitting).
(*expansions-power* 0.5)
(*bootstrap-iterations* 1)
(*walk-max* 10)

(module+ main
  (start))
