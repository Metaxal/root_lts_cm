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
         "../domains/stp/main.rkt"
         "../domain.rkt"
         "../misc.rkt"
         "../xp-base.rkt"
         "../from-lts-cm/data.rkt"
         global)

(provide (all-defined-out))

(*collect-contexts* (id->symbol ctx-gulp))

(define-global:natural1 *size* 5 "Width and height of the board")
(define-global:natural0 *walk-min* 3 "Walk min")
(define-global:natural0 *walk-max* 1000 "Walk max")
(define-global:natural0 *n-problems* 50000 "Number of problems")
(define-global *problems* #f "File containing the training set" false-or-existing-file? values)
(define (get-test-orig pdir) ; Original test file
  (ensure-lts-cm-data-file pdir "stp" "puzzles-test-1000.rktd"))
(define-global *test* #f "File containing test problems" false-or-existing-file? values '("--test-problems"))

(define (start)

  ;———————————————————————————————————————————————————————————————————————————————————————————————
  (server-command-line #:more-globals (list *size* *problems* *test* *walk-min* *walk-max* *n-problems*))
  ;———————————————————————————————————————————————————————————————————————————————————————————————

  (define pdir problems-dir)
  (define problems-file
    (or (*problems*)
        (call-with-random-seed
         data-gen-seed
         (λ ()
           (define (get-problems)
             (domain-generate-random-problems the-domain
                                              #:make-solved-state (λ () (make-stp (*size*)))
                                              #:n-problems (*n-problems*)
                                              #:walk-min (*walk-min*)
                                              #:walk-max (*walk-max*)))
           (define name (format "stp~ax~a-~a-walk~a-~a.rktd" (*size*) (*size*) (*n-problems*) (*walk-min*) (*walk-max*)))
           (define fpath (build-path pdir name))
           (domain-write-problems-to-file the-domain #:get-problems get-problems #:file fpath #:exists 'skip)))))
  (define test-file
    (and (or (*test-only?*)
             (<= (*test-after-bootstrap-iteration*) (*bootstrap-iterations*)))
         (or (*test*)
             (and (= (*size*) 5)
                  (get-test-orig pdir))
             (call-with-random-seed
              (+ data-gen-seed 1)
              (λ ()
                (generate-test-file #:size (*size*) #:n-problems 1000 #:dir pdir))))))

  (search-and-learn-server
   #:domain-file (build-path domains-dir "stp")
   #:problems-file problems-file
   #:test-file test-file))

(module+ main
  (start))
