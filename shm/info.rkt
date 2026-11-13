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

(define collection "shm")
(define deps '("assert2"
               ("define2" #:version "0.2")
               "base"))
(define build-deps '("scribble-lib" "racket-doc" "rackunit-lib"))
(define scribblings '(("scribblings/shm.scrbl" (multi-page))))
(define pkg-desc "Shared memory vectors, hash tables, and IPC for Racket")
(define version "0.1")
(define pkg-authors '(lorseau))
(define license 'Apache-2.0)
