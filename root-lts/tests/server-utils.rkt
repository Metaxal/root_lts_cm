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

(module+ test
  (require rackunit
           racket/dict
           racket/flonum
           racket/list
           racket/port
           racket/string
           "../from-lts-cm/misc.rkt"
           "../server-utils.rkt")

  (check-not-exn
   (λ ()
     (silent
      (print-results `(((vt-seq . ,(flvector))
                        (replay-time-ms . 0)
                        (status . SOLVED)
                        (step-seq . #f)
                        (wt-seq . #f)
                        (w<t-seq . #f)
                        (v<t-seq . #f)
                        (p-act-seq . #f)
                        (lg_cost-seq . #f)
                        (depth . 0)
                        (iter . 1)
                        (visited . 1)
                        (expansions . 1)
                        (n-skipped . 0)
                        (visited-hash-count . 0)
                        (w1 . #f)
                        (v1 . #f)
                        (w<T . 0.0)
                        (v<T . 0.0)
                        (log-u<T . -inf.0)
                        (avg-n-cfs . 1.0)
                        (time-ms . 0)))
                     #:n-total 1
                     #:long? #t))))

  ;; Verify exact column alignment of compact training summary header and lines
  (let ()
    (define s
      (with-output-to-string
        (λ ()
          (print-train-summary-header #:max-batch-size 1000)
          (print-train-summary-line #:bootstrap-iter 1 #:optim-iter 1
                                    #:solved-pb.results* (hasheq)
                                    #:n-pb-batch 1000 #:max-batch-size 1000 #:seconds 5)
          (print-train-summary-line #:bootstrap-iter 3 #:optim-iter 150
                                    #:solved-pb.results* (hasheq 0 '((depth . 42) (expansions . 1845)))
                                    #:n-pb-batch 1000 #:max-batch-size 1000 #:seconds 3725))))
    (define ls (string-split (string-trim s) "\n"))
    (check-equal? (length ls) 4)
    ;; All rows must have identical total character width and aligned `│` / `┼` separators
    (check-true (apply = (map string-length ls))))

  ;; Verify double-framed test summary card for 0-solved, odd-solved, and even-solved (.5 median) cases,
  ;; including strict ones-digit / decimal alignment across Avg, Med, Q90, and Max rows.
  (let ()
    (check-not-exn
     (λ ()
       (silent
        (print-test-results '(((status . STEP-LIMIT) (visited . 50) (expansions . 50) (depth . #f) (time-ms . 2)))
                            #:n-total 1 #:long? #f #:bootstrap-iter 1 #:test-ms 420 #:total-seconds 12))))
    (define card
      (with-output-to-string
        (λ ()
          (print-test-results
           '(((status . SOLVED) (visited . 40)  (expansions . 35)   (depth . 8) (time-ms . 3))
             ((status . SOLVED) (visited . 100) (expansions . 1200) (depth . 9) (time-ms . 10)))
           #:n-total 2 #:long? #f #:bootstrap-iter 1 #:test-ms 65000 #:total-seconds #f))))
    (define data-rows
      (filter (λ (l) (regexp-match? #rx"^║ (Avg|Med|Q90|Max) │" l))
              (string-split card "\n")))
    (check-equal? (length data-rows) 4)
    ;; In `depth` (8 and 9), Avg is "8.5", Med is "8.5", Q90 is "9  ", Max is "9  ":
    ;; the ones digit (`8`, `8`, `9`, `9`) must sit at the exact same column index across all 4 rows.
    (define ones-cols
      (for/list ([r (in-list data-rows)])
        (caar (regexp-match-positions #px"[0-9](?=(\\.[0-9] |   )│)" r))))
    (check-true (apply = ones-cols)))

  ;; Verify log-results! records Med and Q90 at positions 6 and 7 while keeping Total..Count at 1..5
  (let ()
    (define-values (ns nb tab)
      (log-results!
       '(((status . SOLVED)     (visited . 10)  (expansions . 10)  (depth . 4) (time-ms . 1))
         ((status . SOLVED)     (visited . 20)  (expansions . 20)  (depth . 5) (time-ms . 2))
         ((status . SOLVED)     (visited . 100) (expansions . 100) (depth . 9) (time-ms . 8))
         ((status . STEP-LIMIT) (visited . 500) (expansions . 500) (depth . #f) (time-ms . 50)))
       #:n-total 4
       #:long? #f))
    (check-equal? ns 3)
    (check-equal? nb 4)
    (check-equal? (first tab) '(Name Total Avg Max Min Count Med Q90))
    (define exp-row (dict-ref tab "expansions"))
    (check-equal? (first   exp-row) 130)
    (check-equal? (third   exp-row) 100)
    (check-equal? (fourth  exp-row) 10)
    (check-equal? (fifth   exp-row) 3)
    (check-equal? (sixth   exp-row) 20)
    (check-equal? (seventh exp-row) 100))

  ;; Verify git-current-commit-id returns #f silently outside a git repository
  (let ()
    (define root-dir (car (filesystem-root-list)))
    (unless (in-git-repo? root-dir)
      (define err-port (open-output-string))
      (define res
        (parameterize ([current-directory root-dir]
                       [current-error-port err-port])
          (git-current-commit-id)))
      (check-false res)
      (check-equal? (get-output-string err-port) ""))
    (when (and (find-executable-path "git") (in-git-repo? (current-directory)))
      (define cid (git-current-commit-id))
      (when cid
        (check-regexp-match #px"^[0-9a-f]{40}$" cid)))))
