#lang racket/gui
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

;; report.rkt — Report generator for √LTS experiment comparisons.
;; Reads a comparison file (.cmp.rktd) and produces:
;;   report.md   — Markdown with test results tables + plot references
;;   data.rktd   — Raw structured data for verification
;;   plots/*.svg — Training curve plots (vector graphics)
;;
;; Usage:
;;   racket -l- root-lts/gui/report [-o <dir>] [-f <pattern>] <comparison-file>
;;   racket -l- root-lts/gui/report --no-plots comparison.cmp.rktd
;;   racket -l- root-lts/gui/report --columns "visits,expansions,length" comparison.cmp.rktd

(require "../log-analysis.rkt"
         "../xp-base.rkt"
         plot
         racket/date
         racket/format
         racket/string)

;; ============================================================================
;; Markdown utilities
;; ============================================================================

;; Sanitize a string for use as a filename.
(define (sanitize-filename s)
  (regexp-replace* #rx"[^a-zA-Z0-9._-]+" (string-downcase s) "-"))

;; Generate a GitHub-flavored markdown table with optional per-column alignment.
;; align: 'left, 'right, or a list of per-column alignments.
(define (markdown-table headers rows #:align [align 'left])
  (define n-cols (length headers))
  (define aligns
    (cond [(list? align) align]
          [else (make-list n-cols align)]))
  (define (fmt-val v) (if (string? v) v (~a v)))
  (define str-rows (map (λ (row) (map fmt-val row)) rows))
  (define str-headers (map fmt-val headers))
  ;; Column widths
  (define widths
    (for/list ([i (in-range n-cols)])
      (apply max
             (string-length (list-ref str-headers i))
             (map (λ (row)
                    (if (< i (length row))
                        (string-length (list-ref row i))
                        0))
                  str-rows))))
  (define (pad s w a)
    (case a
      [(right) (~a s #:min-width w #:align 'right)]
      [else    (~a s #:min-width w)]))
  (define (row->line row)
    (string-append
     "| "
     (string-join
      (for/list ([v (in-list row)] [w (in-list widths)] [a (in-list aligns)])
        (pad v w a))
      " | ")
     " |"))
  (define sep-line
    (string-append
     "| "
     (string-join
      (for/list ([w (in-list widths)] [a (in-list aligns)])
        (define dashes (make-string (max 3 w) #\-))
        (case a
          [(right) (string-append dashes ":")]
          [else    (string-append ":" dashes)]))
      " | ")
     " |"))
  (string-join
   (list* (row->line str-headers)
          sep-line
          (map row->line str-rows))
   "\n"))

;; Simple ISO date string.
(define (iso-now)
  (define d (seconds->date (current-seconds)))
  (define (p2 n) (~a n #:min-width 2 #:pad-string "0" #:align 'right))
  (format "~a-~a-~a ~a:~a:~a"
          (date-year d) (p2 (date-month d)) (p2 (date-day d))
          (p2 (date-hour d)) (p2 (date-minute d)) (p2 (date-second d))))

;; ============================================================================
;; Column selection helpers
;; ============================================================================

;; All available test key-infos (non-max, flattened).
(define all-test-kinfos
  (filter key-info? (flatten test-key-infos)))

;; Select test key-infos by label.
;; columns: #f (use defaults), or a list of label strings to include.
;; extra-columns: a list of additional label strings to add to defaults.
(define (select-test-kinfos #:columns [columns #f]
                            #:extra-columns [extra-columns '()])
  (cond
    [columns
     ;; Explicit column list: match by label (case-sensitive)
     (for/list ([col (in-list columns)])
       (or (findf (λ (ki) (equal? (key-info-label ki) col)) all-test-kinfos)
           (error 'select-test-kinfos
                  "Unknown column ~v. Available: ~a"
                  col
                  (string-join (map key-info-label all-test-kinfos) ", "))))]
    [else
     ;; Defaults + any extras
     (define defaults (filter key-info-default? all-test-kinfos))
     (define extras
       (for/list ([col (in-list extra-columns)])
         (or (findf (λ (ki) (equal? (key-info-label ki) col)) all-test-kinfos)
             (error 'select-test-kinfos
                    "Unknown column ~v. Available: ~a"
                    col
                    (string-join (map key-info-label all-test-kinfos) ", ")))))
     (append defaults extras)]))

;; ============================================================================
;; Report generation
;; ============================================================================

(define (generate-report cmp-file out-dir
                         #:filter-pattern [filter-pattern #f]
                         #:moving-average? [moving-average? #true]
                         #:main-x-key [main-x-key 'optim-iter]
                         #:plots? [plots? #true]
                         #:plot-width [report-plot-width 800]
                         #:plot-height [report-plot-height 400]
                         #:columns [columns #f]
                         #:extra-columns [extra-columns '()])

  ;; 1. Load comparison file and apply filter
  (define all-fl (comparison-file->log+labels cmp-file))
  (define file+labels
    (if filter-pattern
        (filter (λ (fl) (regexp-match? (regexp filter-pattern) (second fl))) all-fl)
        all-fl))

  (when (empty? file+labels)
    (eprintf "No logs match filter ~v in ~a\n" filter-pattern cmp-file)
    (exit 1))

  (define files (map first file+labels))
  (define names (map second file+labels))
  (eprintf "Loading ~a log files...\n" (length files))

  ;; 2. Load all log data
  (define dls
    (for/list ([f (in-list files)] [n (in-list names)])
      (eprintf "  ~a (~a)\n" n (file-name-from-path f))
      (log-file->dlist f)))

  (define train-dls (map cons names (map dlist-train-dlist dls)))
  (define test-dls  (map cons names (map dlist-test-dlist dls)))

  ;; 3. Extract and diff hyperparameters
  (define infos
    (for/list ([dl (in-list dls)] [name (in-list names)] [f (in-list files)])
      (define info (dlist-info dl))
      (if info
          (list* (cons 'log-name name) (cons 'file (~a f)) info)
          (list  (cons 'log-name name) (cons 'file (~a f))))))

  (define-values (common differ)
    (if (<= (length infos) 1)
        (values '() infos)
        (split-common-keys infos)))

  ;; 4. Create output directory
  (make-directory* (build-path out-dir "plots"))

  ;; 5. Build test results table
  (define test-kinfos (select-test-kinfos #:columns columns
                                          #:extra-columns extra-columns))
  (define test-headers (cons "name" (map key-info-label test-kinfos)))
  (define test-aligns (cons 'left (make-list (length test-kinfos) 'right)))
  (define test->strings (map key-info-value->string test-kinfos))
  (define test-rows
    (apply append
     (for/list ([(name test-dl) (in-dict test-dls)]
                #:when (not (empty? test-dl)))
       (for/list ([d (in-list test-dl)]
                  [iter (in-naturals)])
         (cons (if (= iter 0) name "")
               (for/list ([info (in-list test-kinfos)]
                          [->str (in-list test->strings)])
                 (->str (dict-ref* d (key-info-extract info)))))))))
  (define test-table-md
    (if (empty? test-rows)
        "*No test results.*"
        (markdown-table test-headers test-rows #:align test-aligns)))

  ;; 6. Generate and save plots
  (define x-key
    (case main-x-key
      [(problems-seen) make-pb-idx-end*bootstrap]
      [else main-x-key]))
  (define xs-transform values)
  (define x-label (~a main-x-key))
  (define ys-transform (if moving-average? 1/√t-moving-average values))
  (define y-transform-label (and moving-average? "1/√t smoothing"))

  (define default-plot-kinfos
    (filter key-info-default?
            (filter key-info? (flatten plot-key-infos))))

  (define plot-files '()) ; (list (cons label filename))

  (when (and plots? (any-non-empty? (map cdr train-dls)))
    (eprintf "Generating ~a plots...\n" (length default-plot-kinfos))
    (parameterize ([line-width 1.5]
                   [plot-width report-plot-width]
                   [plot-height report-plot-height])
      (for ([kinfo (in-list default-plot-kinfos)])
        (define label (key-info-label kinfo))
        (define fname (string-append (sanitize-filename label) ".svg"))
        (define plot-path (build-path out-dir "plots" fname))
        (with-handlers ([exn:fail? (λ (e)
                                     (eprintf "  ✗ ~a: ~a\n" label (exn-message e)))])
          (define plot-proc
            (plot-key train-dls
                      #:x-key x-key
                      #:xs-transform xs-transform
                      #:x-label x-label
                      #:y-key (key-info-extract kinfo)
                      #:ys-transform (compose1 ys-transform (key-info-transform kinfo))
                      #:y-label label
                      #:y-transform-label y-transform-label
                      #:y-log-scale? (key-info-log-scale? kinfo)))
          (plot-proc #:out-file (path->string plot-path))
          (set! plot-files (cons (cons label fname) plot-files))
          (eprintf "  ✓ ~a\n" label)))))

  (set! plot-files (reverse plot-files))

  ;; 7. Write report.md
  (define report-path (build-path out-dir "report.md"))
  (define cmp-name (path->string (file-name-from-path cmp-file)))
  (define title
    (path->string
     (path-replace-extension
      (path-replace-extension (file-name-from-path cmp-file) #"") ; strip .rktd
      #""))) ; strip .cmp

  (with-output-to-file report-path #:exists 'replace
    (λ ()
      ;; Header
      (printf "# ~a\n\n" title)
      (printf "> Generated: ~a  \n" (iso-now))
      (printf "> Source: `~a`  \n" cmp-name)
      (printf "> Logs: ~a\n\n" (length files))

      ;; Training curves (plots first)
      (unless (empty? plot-files)
        (printf "## Training Curves\n\n")
        (for ([(label fname) (in-dict plot-files)])
          (printf "### ~a\n\n" label)
          (printf "![~a](plots/~a)\n\n" label fname)))

      ;; Test results
      (printf "## Test Results\n\n")
      (printf "~a\n\n" test-table-md)

      ;; Common hyperparameters
      (unless (empty? common)
        (printf "## Common Hyperparameters\n\n")
        (printf "~a\n\n"
                (markdown-table
                 '("Parameter" "Value")
                 (for/list ([(k v) (in-dict common)]
                            #:unless (memq k '(log-name file)))
                   (list (~a k) (~v v))))))

      ;; Per-experiment differences
      (unless (empty? differ)
        (printf "## Experiment Details\n\n")
        (for ([d (in-list differ)])
          (printf "### ~a\n\n" (dict-ref d 'log-name "???"))
          (define rows
            (for/list ([(k v) (in-dict d)]
                       #:unless (memq k '(log-name)))
              (list (~a k) (~v v))))
          (unless (empty? rows)
            (printf "~a\n\n" (markdown-table '("Parameter" "Value") rows)))))))

  ;; 8. Write data.rktd (machine-readable audit trail)
  (define data-path (build-path out-dir "data.rktd"))
  (with-output-to-file data-path #:exists 'replace
    (λ ()
      (pretty-write
       `((source . ,cmp-name)
         (filter . ,filter-pattern)
         (generated . ,(iso-now))
         (common . ,common)
         (experiments
          . ,(for/list ([(name test-dl) (in-dict test-dls)]
                        #:when (not (empty? test-dl)))
               `((name . ,name)
                 (test-results
                  . ,(for/list ([d (in-list test-dl)])
                       (for/list ([info (in-list test-kinfos)])
                         (cons (key-info-label info)
                               (dict-ref* d (key-info-extract info)))))))))))))

  (eprintf "\n──────────────────────────────────\n")
  (eprintf "Report: ~a\n" report-path)
  (eprintf "Data:   ~a\n" data-path)
  (eprintf "Plots:  ~a files\n" (length plot-files))
  report-path)

;; ============================================================================
;; CLI
;; ============================================================================

(module+ main
  (define out-dir (make-parameter #f))
  (define filt (make-parameter #f))
  (define smooth? (make-parameter #t))
  (define x-key (make-parameter 'optim-iter))
  (define no-plots? (make-parameter #f))
  (define pw (make-parameter 800))
  (define ph (make-parameter 400))
  (define cols (make-parameter #f))
  (define extra-cols (make-parameter '()))

  (define cmp-file
    (command-line
     #:program "report"
     #:once-each
     [("-o" "--output") dir
      "Output directory (default: <xp-base>/reports/<cmp-name>/)"
      (out-dir dir)]
     [("-f" "--filter") pattern
      "Filter logs by label (regexp)"
      (filt pattern)]
     [("-x" "--x-key") key
      "X-axis: optim-iter, problems-seen, seconds"
      (x-key (string->symbol key))]
     ["--no-smooth"
      "Disable 1/√t smoothing"
      (smooth? #f)]
     ["--no-plots"
      "Skip plot generation"
      (no-plots? #t)]
     ["--width" w
      "Plot width in pixels (default: 800)"
      (pw (string->number w))]
     ["--height" h
      "Plot height in pixels (default: 400)"
      (ph (string->number h))]
     ["--columns" c
      "Comma-separated list of test columns to show (overrides defaults)"
      (cols (string-split c ","))]
     ["--extra-columns" c
      "Comma-separated list of extra columns to add to defaults"
      (extra-cols (string-split c ","))]
     #:args (cmp-file)
     cmp-file))

  ;; Default output dir: <base-xp-dir>/reports/<name>/
  (unless (out-dir)
    (define base
      (regexp-replace #rx"\\.cmp\\.rktd$"
                      (path->string (file-name-from-path cmp-file))
                      ""))
    (out-dir (path->string (build-path base-xp-dir "reports" base))))

  (generate-report (path->complete-path cmp-file)
                   (out-dir)
                   #:filter-pattern (filt)
                   #:moving-average? (smooth?)
                   #:main-x-key (x-key)
                   #:plots? (not (no-plots?))
                   #:plot-width (pw)
                   #:plot-height (ph)
                   #:columns (cols)
                   #:extra-columns (extra-cols)))
