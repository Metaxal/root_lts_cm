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
         "../domains/stp/deepcubea-data.rkt"
         "../domain.rkt"
         "../misc.rkt"
         "../xp-base.rkt"
         "../from-lts-cm/data.rkt"
         define2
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

(define deepcubea-test-presets
  '(("deepcubea"    . all)
    ("deepcubea200" . 200)
    ("deepcubea500" . 500)))

(define (stp-test-spec? v)
  (or (false-or-existing-file? v)
      (and (assoc v deepcubea-test-presets) #t)))

(define-global *test* #f
  "File containing test problems, or preset: deepcubea / deepcubea200 / deepcubea500 (sizes 4..7)"
  stp-test-spec? values '("--test-problems"))

(define (resolve-stp-test-file #:! spec #:! size #:! pdir)
  (define preset (assoc spec deepcubea-test-presets))
  (cond
    [preset
     (ensure-deepcubea-stp-test-file pdir #:size size #:n-problems (cdr preset))]
    [spec spec]
    [(= size 5)
     (get-test-orig pdir)]
    [else
     (call-with-random-seed
      (+ data-gen-seed 1)
      (λ ()
        (generate-test-file #:size size #:n-problems 1000 #:dir pdir)))]))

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
         (resolve-stp-test-file #:spec (*test*) #:size (*size*) #:pdir pdir)))

  (search-and-learn-server
   #:domain-file (build-path domains-dir "stp")
   #:problems-file problems-file
   #:test-file test-file))

(module+ test
  (require rackunit
           racket/file)

  (check-true (stp-test-spec? #f))
  (check-true (stp-test-spec? "deepcubea"))
  (check-true (stp-test-spec? "deepcubea200"))
  (check-true (stp-test-spec? "deepcubea500"))
  (check-false (stp-test-spec? "deepcubea123"))

  ;; Unsupported size and count > dataset size (puzzle24 has 496) raise errors.
  (check-exn #rx"No DeepCubeA STP test set"
             (λ () (resolve-stp-test-file #:spec "deepcubea200" #:size 8 #:pdir "/tmp")))
  (check-exn #rx"has 496 test problems"
             (λ () (resolve-stp-test-file #:spec "deepcubea500" #:size 5 #:pdir "/tmp")))

  (define tmp-dir (make-temporary-directory "root-lts-stp-preset-test-~a"))
  (dynamic-wind
    void
    (λ ()
      (define cached-5x5 (build-path tmp-dir "stp5x5-deepcubea-test-496.rktd"))
      (define cached-6x6 (build-path tmp-dir "stp6x6-deepcubea-test-200.rktd"))
      (define cached-7x7 (build-path tmp-dir "stp7x7-deepcubea-test-500.rktd"))
      (for ([p (in-list (list cached-5x5 cached-6x6 cached-7x7))])
        (write-to-file '() p #:exists 'truncate/replace))
      (check-true (stp-test-spec? (path->string cached-6x6)))
      (check-equal? (resolve-stp-test-file #:spec "deepcubea" #:size 5 #:pdir tmp-dir)
                    cached-5x5)
      (check-equal? (resolve-stp-test-file #:spec "deepcubea200" #:size 6 #:pdir tmp-dir)
                    cached-6x6)
      (check-equal? (resolve-stp-test-file #:spec "deepcubea500" #:size 7 #:pdir tmp-dir)
                    cached-7x7))
    (λ ()
      (delete-directory/files tmp-dir #:must-exist? #f))))

(module+ main
  (start))
