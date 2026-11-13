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

(require racket/runtime-path
         (for-syntax racket/base))

(provide base-xp-dir
         domains-dir
         log-dir
         cdb-dir
         problems-dir
         data-gen-seed
         current-output-dir)

(define current-output-dir (make-parameter #f))

(define-runtime-path root-dir "..")

(define (resolve-paths)
  (define base
    (or (current-output-dir)
        (getenv "ROOT_LTS_OUTPUT_DIR")
        (simplify-path (build-path root-dir "xp_results"))))
  (values base (build-path base "logs") (build-path base "cdbs")))

(define-syntax base-xp-dir
  (syntax-id-rules ()
    [_ (let-values ([(base log cdb) (resolve-paths)]) base)]))

(define-syntax log-dir
  (syntax-id-rules ()
    [_ (let-values ([(base log cdb) (resolve-paths)]) log)]))

(define-syntax cdb-dir
  (syntax-id-rules ()
    [_ (let-values ([(base log cdb) (resolve-paths)]) cdb)]))

(define-syntax problems-dir
  (syntax-id-rules ()
    [_ (build-path base-xp-dir "problems")]))

(define-runtime-path domains-dir "domains")

(define data-gen-seed 12345) ; fixed for reproducibility
