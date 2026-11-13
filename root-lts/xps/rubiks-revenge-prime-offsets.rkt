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
         "../domains/rubiks-revenge/main.rkt"
         (only-in "../misc.rkt" id->symbol)
         "rubiks-revenge.rkt")

#| Rubik's Revenge (4×4×4) with `ctx-prime-offsets`

While `rubiks-revenge.rkt` (`ctx-all-pairs`) extracts all C(56, 2) = 1,540 cubie pairs per state,
`ctx-prime-offsets` samples only 6 cyclic prime offsets #(1 2 3 5 7 11) per cubie (6 × 56 = 336 pairs,
or ~4.6× fewer contexts per state).

Because context lookup and parameter updates scale linearly with the number of active contexts per state,
`ctx-prime-offsets` cuts per-node evaluation and total training wall time by ~2.5× while still solving
100% of test cubes with only ~1.4× more expansions and ~10% longer solutions.

Note: `wη = 0.5` (`*rerooter-η0* = 0.5`) is used instead of the global default `wη = 1.0`.
`wη = 1.0` also works (solves 100% of test cubes), but once the training solve rate exceeds ~95%
it enters bounded limit-cycle oscillations in the rerooter weights (~10-batch cycles dipping to
~75–80% solved as collective negative/positive rerooter updates overshoot back and forth),
whereas `wη = 0.5` remains smooth and stable.
|#

(*collect-contexts* (id->symbol ctx-prime-offsets))
(*rerooter-η0* 0.5)

(module+ main
  (start))
