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
         racket/list
         racket/path
         "../search-and-learn-server.rkt"
         "../xp-base.rkt"
         "../from-lts-cm/data.rkt"
         global)

(provide (all-defined-out))

(*max-visits-test* 3000000)

(define (sokoban-data-file filename)
  (ensure-lts-cm-data-file problems-dir "sokoban" filename))

(define (get-3000-file)
  (define cached-file (build-path problems-dir "sokoban-3000.rktd"))
  (unless (file-exists? cached-file)
    (make-directory* (path-only cached-file))
    (define pbs (file->value (sokoban-data-file "sokoban_50000.rktd")))
    (write-to-file (take pbs 3000) cached-file #:exists 'truncate/replace))
  cached-file)

(define (get-medium-all-file)
  (define cached-file (build-path problems-dir "sokoban" "sokoban_medium_train_all.rktd"))
  (unless (file-exists? cached-file)
    (make-directory* (path-only cached-file))
    (printf "Generating ~a from 9 medium_train_*.rktd files...\n" cached-file)
    (define all-pbs
      (apply append
             (for/list ([i (in-range 9)])
               (file->value
                (sokoban-data-file (format "medium_train_~a.rktd" i))))))
    (write-to-file all-pbs cached-file #:exists 'truncate/replace))
  cached-file)

(define train-categories '(3000 3k 50000 50k medium-all))
(define test-categories '(boxoban boxoban-hard))
(define all-categories (append train-categories test-categories))

(define ((file-or-category? categories) x)
  (if (path-string? x)
      (file-exists? x)
      (and (memv x categories) #true)))

(define (parse-file-or-category str)
  (define maybe-num (string->number str))
  (define maybe-sym (and (not maybe-num) (string->symbol str)))
  (cond
    [(and maybe-num (memv maybe-num all-categories)) maybe-num]
    [(and maybe-sym (memv maybe-sym all-categories)) maybe-sym]
    [else str]))

(define-global *train* '50k
  "Training set"
  (file-or-category? train-categories)
  parse-file-or-category
  '("--problems"))

(define (get-training-file)
  (define train (*train*))
  (case train
    [(3k 3000)   (get-3000-file)]
    [(50k 50000) (sokoban-data-file "sokoban_50000.rktd")]
    [(medium-all) (get-medium-all-file)]
    [else
     (if (and (path-string? train) (file-exists? train))
         train
         (error 'get-training-file "unknown or missing training file: ~a" train))]))

(define-global *test* 'boxoban
  "Test set"
  (file-or-category? test-categories)
  parse-file-or-category)

(define (get-test-file)
  (define test (*test*))
  (case test
    [(boxoban)      (sokoban-data-file "sokoban_test_1000.rktd")]
    [(boxoban-hard) (sokoban-data-file "sokoban_hard.rktd")]
    [else
     (if (and (path-string? test) (file-exists? test))
         test
         (error 'get-test-file "unknown or missing test file: ~a" test))]))

(define (start)
  ;—————————————————————————————————————————————————————————————
  (server-command-line #:more-globals (list *train* *test*))
  ;—————————————————————————————————————————————————————————————

  (search-and-learn-server
   #:domain-file (build-path domains-dir "sokoban")
   #:problems-file (get-training-file)
   #:test-file (get-test-file)))

(module+ main
  (start))
