#lang info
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

(define collection "root-lts")
(define deps '("assert2"
               "snip-lib"
               "progress-bar"
               "draw-lib"
               "pict-snip-lib"
               "search-list-box"
               "data-lib"
               ("define2" #:version "0.2")
               "global"
               "gui-lib"
               "jobsched"
               "pict-lib"
               "plot-gui-lib"
               "plot-lib"
               "shm"
               "text-block"
               "text-table"
               "timev"
               "base"))
(define implies '("assert2" "progress-bar" "shm"))
(define build-deps '("scribble-lib" "racket-doc" "rackunit-lib"))
(define scribblings '(("scribblings/root-lts.scrbl" ())))
(define pkg-desc "Root-LTS (√LTS)")
(define version "0.1")
(define pkg-authors '(lorseau))
(define license 'Apache-2.0)
(define pre-install-collection "pre-installer.rkt")
(define compile-omit-paths '("clib"))
(define test-omit-paths
  '("clib"
    "pre-installer.rkt"
    ;; GUI modules require an active graphics display (tested via `make test-all`):
    #px"gui-domain\\.rkt$"
    #px"result-viz\\.rkt$"
    "domains/rubiks-revenge/algorithm-navigator.rkt"
    "gui/log-navigator.rkt"
    "gui/pasteboard.rkt"
    "gui/report.rkt"
    "log-analysis.rkt"
    "replay-gui.rkt"))
