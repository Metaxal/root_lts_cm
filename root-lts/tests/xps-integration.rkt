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

(require rackunit
         racket/dict
         racket/file
         racket/list
         racket/path
         racket/port
         racket/runtime-path
         racket/system
         racket/tcp
         (only-in "../from-lts-cm/misc.rkt" silent)
         (only-in "../domain.rkt" root-lts-dir)
         (only-in "../relocate-log.rkt" relocate-log-file!)
         (only-in "../search-and-learn-server.rkt" resolve-log-path)
         "../xp-base.rkt"
         "../domains/tsp/main.rkt"
         (only-in "../xps/tsp.rkt" parse-tsp-lines get-problems)
         (only-in "../xps/boxoban.rkt"
                  file-or-category?
                  parse-file-or-category
                  train-categories
                  test-categories
                  *train*
                  *test*
                  get-training-file
                  get-test-file))

(define-runtime-path xps-dir "../xps")

(define racket-exe
  (or (find-executable-path "racket")
      (build-path (find-system-path 'exec-file))))

(define (run-xp script-name . args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define ok?
    (parameterize ([current-output-port out]
                   [current-error-port err])
      (apply system* racket-exe (path->string (build-path xps-dir script-name)) args)))
  (values ok? (get-output-string out) (get-output-string err)))

(module+ test
  ;; 0. Strict path validation tests for search-and-learn-server.rkt
  (let ()
    (check-false (resolve-log-path #f))
    (check-exn exn:fail:contract? (λ () (resolve-log-path "")))
    (check-exn exn:fail:contract? (λ () (resolve-log-path 42))))

  ;; 0a. Unit & local-HTTP download tests for xps/tsp.rkt
  (let ()
    (check-equal?
     (parse-tsp-lines "; python tsp_scenario_create.py --num_test=100\n10|10|02|00\r\n\n# comment\n10|10|01|03\n")
     '("10|10|02|00" "10|10|01|03"))

    (define pb1 (generate-serial-problem 2))
    (define pb2 (generate-serial-problem 3))
    (define body
      (string->bytes/utf-8
       (format "; python tsp_scenario_create.py --export_path=. --num_train=20000 --num_test=100\r\n~a\r\n\r\n~a\r\n"
               pb1 pb2)))
    (define listener (tcp-listen 0 4 #t "127.0.0.1"))
    (define-values (_lh port _rh _rp) (tcp-addresses listener #t))
    (void
     (thread
      (λ ()
        (define-values (in out) (tcp-accept listener))
        (let loop ()
          (define l (read-line in 'any))
          (unless (or (eof-object? l) (equal? l "")) (loop)))
        (fprintf out "HTTP/1.1 200 OK\r\nContent-Length: ~a\r\nConnection: close\r\n\r\n~a"
                 (bytes-length body) body)
        (flush-output out)
        (close-input-port in)
        (close-output-port out)
        (tcp-close listener))))
    (define tsp-tmp (make-temporary-directory "root-lts-tsp-test-~a"))
    (dynamic-wind
      void
      (λ ()
        (parameterize ([current-output-dir tsp-tmp])
          (define url (format "http://127.0.0.1:~a/test_100.txt" port))
          (define dst (silent (get-problems url "tsp-test.rktd")))
          (check-true (file-exists? dst))
          (check-false (file-exists? (path-add-extension dst #".raw")))
          (define parsed (file->value dst))
          (check-equal? parsed (list pb1 pb2))
          (for ([s (in-list parsed)])
            (check-pred tsp? (problem-string->tsp s)))
          (check-equal? (get-problems "http://127.0.0.1:1/unreachable" "tsp-test.rktd") dst)))
      (λ ()
        (delete-directory/files tsp-tmp #:must-exist? #f))))

  ;; 0b. Category parsing & dataset slicing/assembly tests for xps/boxoban.rkt
  (let ()
    (for ([cat '("3000" "3k" "50000" "50k" "medium-all")])
      (check-true ((file-or-category? train-categories) (parse-file-or-category cat))))
    (for ([bad '("" "unknown-cat" "/nonexistent/path/to/pbs.rktd")])
      (check-false ((file-or-category? train-categories) (parse-file-or-category bad))))
    (for ([cat '("boxoban" "boxoban-hard")])
      (check-true ((file-or-category? test-categories) (parse-file-or-category cat))))

    (define soko-tmp (make-temporary-directory "root-lts-sokoban-test-~a"))
    (dynamic-wind
      void
      (λ ()
        (define soko-dir (build-path soko-tmp "problems" "sokoban"))
        (make-directory* soko-dir)
        (write-to-file (range 3010) (build-path soko-dir "sokoban_50000.rktd"))
        (for ([i (in-range 9)])
          (write-to-file (list (* i 10) (+ (* i 10) 1))
                         (build-path soko-dir (format "medium_train_~a.rktd" i))))
        (write-to-file '(test-std) (build-path soko-dir "sokoban_test_1000.rktd"))
        (write-to-file '(test-hard) (build-path soko-dir "sokoban_hard.rktd"))
        (define saved-train (*train*))
        (define saved-test (*test*))
        (dynamic-wind
          void
          (λ ()
            (parameterize ([current-output-dir soko-tmp])
              (*train* '3k)
              (check-equal? (length (file->value (get-training-file))) 3000)
              (*train* 3000)
              (check-equal? (file->value (get-training-file)) (range 3000))
              (*train* 'medium-all)
              (check-equal? (length (file->value (silent (get-training-file)))) 18)
              (*test* 'boxoban)
              (check-equal? (file->value (get-test-file)) '(test-std))
              (*test* 'boxoban-hard)
              (check-equal? (file->value (get-test-file)) '(test-hard))))
          (λ ()
            (*train* saved-train)
            (*test* saved-test))))
      (λ ()
        (delete-directory/files soko-tmp #:must-exist? #f))))

  (define tmp-dir (make-temporary-directory "root-lts-xps-integration-~a"))
  (dynamic-wind
    void
    (λ ()
      ;; 1. polo19.rkt: --algo conflict check + end-to-end train/test + cross-machine --test-from
      (let ()
        (define-values (bad-ok? _bad-out bad-err)
          (run-xp "polo19.rkt" "--algo" "root-lts-no-pruning" "--lts"))
        (check-false bad-ok?)
        (check-regexp-match #rx"Cannot combine --algo" bad-err)

        (define out-dir (build-path tmp-dir "polo"))
        (define-values (ok? out err)
          (run-xp "polo19.rkt"
                  "--output-dir" (path->string out-dir)
                  "--log-file-prefix" "polo-e2e"
                  "--algo" "root-lts-soft-pruning"
                  "--board-size" "3"
                  "--n-problems" "2"
                  "--batch-size" "2"
                  "--bootstrap-iterations" "1"
                  "--test-after-bootstrap-iteration" "1"
                  "--max-visits" "40"
                  "--max-visits-test" "40"
                  "--n-workers" "2"))
        (unless ok? (error 'xps-integration "polo19 failed:\n~a\n~a" out err))
        (check-regexp-match #rx"racket -l- root-lts/replay-gui --log" out)
        (define log-path (build-path out-dir "logs" "polo-e2e.rktd"))
        (define cdb-path (build-path out-dir "cdbs" "polo-e2e.cdb"))
        (define train-pb-path (build-path out-dir "problems" "po-lights-out3x3-2-walk5-500.rktd"))
        (check-true (file-exists? log-path))
        (check-true (file-exists? cdb-path))
        (define entries (file->list log-path))
        (check-equal? (dict-ref (last entries) 'state) 'test)
        (check-equal? (dict-ref (dict-ref (first entries) 'info) 'policy-η0) 2.0)

        ;; Verify --algo lts-no-pruning defaults policy-η0 to 8.0:
        (define-values (lts-ok? lts-out lts-err)
          (run-xp "polo19.rkt"
                  "--output-dir" (path->string out-dir)
                  "--log-file-prefix" "polo-lts-e2e"
                  "--no-save-cdb"
                  "--algo" "lts-no-pruning"
                  "--board-size" "3"
                  "--problems" (path->string train-pb-path)
                  "--test" (path->string train-pb-path)
                  "--batch-size" "2"
                  "--bootstrap-iterations" "1"
                  "--test-after-bootstrap-iteration" "1"
                  "--max-visits" "40"
                  "--max-visits-test" "40"
                  "--n-workers" "2"))
        (unless lts-ok? (error 'xps-integration "polo19 --algo lts-no-pruning failed:\n~a\n~a" lts-out lts-err))
        (define lts-entries (file->list (build-path out-dir "logs" "polo-lts-e2e.rktd")))
        (define lts-info (dict-ref (first lts-entries) 'info))
        (check-true (dict-ref lts-info 'lts?))
        (check-equal? (dict-ref lts-info 'policy-η0) 8.0)
        (check-equal? (dict-ref lts-info '*policy-η0*) 8.0)

        ;; Simulate moving the log from `/home/alice/root-lts/root-lts/...` & `/other/xp_results/...`
        (define foreign-log (build-path out-dir "logs" "polo-foreign.rktd"))
        (define relocated-log (build-path out-dir "logs" "polo-relocated.rktd"))
        (define rewritten
          (for/list ([entry (in-list entries)])
            (if (dict-has-key? entry 'info)
                (dict-set entry 'info
                          (dict-set* (dict-ref entry 'info)
                                     'domain-file "/home/alice/root-lts/root-lts/domains/po-lights-out/main.rkt"
                                     'cdb-out     "/other/host/xp_results/cdbs/polo-e2e.cdb"))
                entry)))
        (with-output-to-file foreign-log
          #:exists 'replace
          (λ () (for-each writeln rewritten)))
        ;; Unconverted foreign log must fail fast instead of guessing paths:
        (define-values (unrel-ok? _unrel-out unrel-err)
          (run-xp "polo19.rkt"
                  "--output-dir" (path->string out-dir)
                  "--log-file-prefix" "polo-unrelocated"
                  "--board-size" "3"
                  "--test" (path->string train-pb-path)
                  "--log" (path->string foreign-log)
                  "--cdb" (path->string cdb-path)
                  "--max-visits-test" "20"
                  "--n-workers" "2"))
        (check-false unrel-ok?)
        (check-regexp-match #rx"relocate-log" unrel-err)
        ;; Explicit conversion via relocate-log-file! fixes both domain-file and cdb-out:
        (relocate-log-file! #:in-file foreign-log
                            #:out-file relocated-log
                            #:overwrite? #false
                            #:target-root-lts-dir root-lts-dir
                            #:target-xp-dir out-dir)
        (define-values (tf-ok? tf-out tf-err)
          (run-xp "polo19.rkt"
                  "--output-dir" (path->string out-dir)
                  "--log-file-prefix" "polo-test-from"
                  "--board-size" "3"
                  "--test" (path->string train-pb-path)
                  "--log" (path->string relocated-log)
                  "--max-visits-test" "20"
                  "--n-workers" "2"))
        (unless tf-ok? (error 'xps-integration "polo19 --log failed:\n~a\n~a" tf-out tf-err)))

      ;; 2. boxoban-3k.rkt & boxoban-hard.rkt: end-to-end train + test on mini fixtures
      (let ()
        (define out-dir (build-path tmp-dir "soko"))
        (define soko-dir (build-path out-dir "problems" "sokoban"))
        (make-directory* soko-dir)
        (define lvl "#######\n#  .  #\n#  $  #\n#  @  #\n#######")
        ;; Pre-stage sokoban-3000.rktd, medium_train_all.rktd, and test files with 2 tiny solvable levels
        (write-to-file (list lvl lvl) (build-path out-dir "problems" "sokoban-3000.rktd"))
        (write-to-file (list lvl lvl) (build-path soko-dir "sokoban_medium_train_all.rktd"))
        (write-to-file (list lvl lvl) (build-path soko-dir "sokoban_test_1000.rktd"))
        (write-to-file (list lvl lvl) (build-path soko-dir "sokoban_hard.rktd"))

        (for ([script '("boxoban-3k.rkt" "boxoban-hard.rkt")])
          (define-values (ok? out err)
            (run-xp script
                    "--output-dir" (path->string out-dir)
                    "--log-file-prefix" (format "~a-e2e" script)
                    "--no-save-cdb"
                    "--batch-size" "2"
                    "--bootstrap-iterations" "1"
                    "--test-after-bootstrap-iteration" "1"
                    "--max-visits" "50"
                    "--max-visits-test" "50"
                    "--n-workers" "2"))
          (unless ok? (error 'xps-integration "~a failed:\n~a\n~a" script out err))
          (check-false (regexp-match? #rx"replay-gui" out))
          (define entries (file->list (build-path out-dir "logs" (format "~a-e2e.rktd" script))))
          (check-equal? (dict-ref (last entries) 'state) 'test)
          (check-equal? (dict-ref (last entries) 'n-solved-now) 2)))

      ;; 3. tsp.rkt: end-to-end train + worker solve-test on 1-city TSP problems
      (let ()
        (define out-dir (build-path tmp-dir "tsp"))
        (define pdir (build-path out-dir "problems"))
        (make-directory* pdir)
        (define pbs (list (generate-serial-problem 1) (generate-serial-problem 1)))
        (write-to-file pbs (build-path pdir "tsp-train.rktd"))
        (write-to-file pbs (build-path pdir "tsp-test.rktd"))
        (define-values (ok? out err)
          (run-xp "tsp.rkt"
                  "--output-dir" (path->string out-dir)
                  "--log-file-prefix" "tsp-e2e"
                  "--no-save-cdb"
                  "--batch-size" "2"
                  "--bootstrap-iterations" "1"
                  "--max-visits" "200"
                  "--max-visits-test" "200"
                  "--n-workers" "2"))
        (unless ok? (error 'xps-integration "tsp.rkt failed:\n~a\n~a" out err))
        (define entries (file->list (build-path out-dir "logs" "tsp-e2e.rktd")))
        (check-equal? (dict-ref (last entries) 'state) 'test)))
    (λ ()
      (delete-directory/files tmp-dir #:must-exist? #f))))
