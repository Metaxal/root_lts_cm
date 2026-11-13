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

(*batch-size* 250)
(*n-problems* 3000)
(*bootstrap-iterations* 6)
(*test-after-bootstrap-iteration* 6)

(module+ main
  (start))
