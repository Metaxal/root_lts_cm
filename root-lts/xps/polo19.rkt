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
         racket/match
         "../search-and-learn-server.rkt"
         "../misc.rkt"
         "../domain.rkt"
         "../domains/po-lights-out/main.rkt"
         "../xp-base.rkt")

;; Partially Observable Lights Out 19x19 (POLO-19):
;; 5x5 local observation/action window, partial-state key (row0, col0, 5x5 window),
;; 100,000 random-walk (5..500) training problems x 3 bootstrap iterations,
;; 1,000 uniformly random solvable 19x19 test problems (budget 300k).
;; Defaults to √LTS with soft pruning (--algo root-lts-soft-pruning).
(module+ main
  (require global)

  (*pruning?* #false)
  (*soft-pruning?* #true)
  (*bootstrap-iterations* 3)
  (*test-after-bootstrap-iteration* 3)
  (*max-visits* 20000)
  (*max-visits-test* 300000)

  ;; (name lts? pruning? soft-pruning?)
  (define polo19-algo-presets
    '((root-lts-soft-pruning  #false #false #true)
      (root-lts-local-pruning #false #true  #false)
      (lts-local-pruning      #true  #true  #false)
      (root-lts-no-pruning    #false #false #false)
      (lts-no-pruning         #true  #false #false)))

  (define-global *algo* 'root-lts-soft-pruning
    '("Algorithm preset:"
      "  root-lts-soft-pruning  : √LTS with soft pruning vt' = vt / qt(s_hat) (default)"
      "  root-lts-local-pruning : √LTS with partial-state pruning"
      "  lts-local-pruning      : LTS with partial-state pruning"
      "  root-lts-no-pruning    : √LTS without pruning"
      "  lts-no-pruning         : LTS without pruning")
    (λ (s) (and (assq s polo19-algo-presets) #true))
    string->symbol
    '("--algorithm"))
  (define-global *problems* #f "File containing the problems" false-or-existing-file? values)
  (define-global *test* #f "File containing test problems" false-or-existing-file? values '("--test-problems"))
  (define-global:natural0 *walk-min* 5 "Walk min")
  (define-global:natural0 *walk-max* 500 "Walk max")
  (define-global:natural0 *n-problems* 100000 "Number of problems")
  (define-global:natural1 *board-size* 19 "Board width and height (default 19)")

  ; ———————————————————————————————————————————————————————————
  (server-command-line #:more-globals (list *algo* *problems* *test* *walk-min* *walk-max* *n-problems* *board-size*))
  ; ———————————————————————————————————————————————————————————

  (when (cli-has-flag? '("--algo" "--algorithm"))
    (when (cli-has-flag? '("--pruning" "--no-pruning"
                           "--soft-pruning" "--no-soft-pruning"
                           "--lts" "--lts-rerooter" "--no-lts"))
      (error 'polo19
             "Cannot combine --algo / --algorithm with explicit --pruning, --soft-pruning, or --lts flags"))
    (match-define (list _ lts? pruning? soft-pruning?)
      (or (assq (*algo*) polo19-algo-presets)
          (error 'polo19 "Unknown --algo preset: ~v" (*algo*))))
    (*lts?* lts?)
    (*pruning?* pruning?)
    (*soft-pruning?* soft-pruning?)
    (apply-lts-default-policy-η0!))

  (define sz (*board-size*))
  (define gen-domain
    (if (= sz 19)
        the-domain
        (struct-copy domain the-domain
                     [make-solved-state (λ () (make-solved-lights #:width sz #:height sz))]
                     [file-prefix (format "po-lights-out~ax~a" sz sz)])))

  (define pdir problems-dir)
  (define problems-file
    (or (*problems*)
        (call-with-random-seed
         data-gen-seed
         (λ ()
           ((domain-generate-random-problems-file gen-domain #:dir pdir)
            #:n-problems (*n-problems*)
            #:walk-min (*walk-min*)
            #:walk-max (*walk-max*))))))
  (define test-file
    (or (*test*)
        (call-with-random-seed
         (+ data-gen-seed 1)
         (λ ()
           (generate-hard-file #:n-problems 1000 #:min-size sz #:max-size sz #:proba-switch 0.5 #:dir pdir)))))

  (search-and-learn-server
   #:domain-file (build-path domains-dir "po-lights-out")
   #:problems-file problems-file
   #:test-file test-file))
