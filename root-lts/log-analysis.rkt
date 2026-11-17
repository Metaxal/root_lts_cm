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

(require "from-lts-cm/date.rkt"
         (only-in "from-lts-cm/misc.rkt" cons! path-string->string)
         plot
         racket/exn
         racket/runtime-path
         text-table
         text-table/utils
         (prefix-in text-block: text-block)
         "gui/pasteboard.rkt"
         "gui/plot-palette.rkt" ; don't remove, registers a color-map
         "assoc-logger.rkt"
         "flonum.rkt"
         "misc.rkt"
         "xp-base.rkt"
         define2/struct2
         define2)

(provide (all-defined-out)
         string->log-path+labels
         log-file->dlist
         dlist-info
         log-file-info
         dlist-train-dlist
         dlist-test-dlist
         filter-key
         dict-ref*)

(define-runtime-path log-navigator.rkt "gui/log-navigator.rkt")
(define-runtime-path report.rkt "gui/report.rkt")

(print-boolean-long-form #true)
(line-width 1.5)
(plot-pen-color-map   'white-palette)
(plot-brush-color-map 'white-palette)

;; Key can be either an actual key, or a procedure (in which case the procedure is merely
;; applied to the input dictionary).
(define (dict-ref* dico key [default (λ () (error 'dict-ref* "unknown key: ~a" key))])
  (if (procedure? key)
      (key dico)
      (dict-ref dico key default)))

(define (any-non-empty? ll)
  (and (not (empty? ll))
       (not (andmap empty? ll))))

;; Returns the list of the elements of l for which the corresponding index in train-dlist
;; is the last element of a bootstrap iteration.
(define (filter-bootstrap-last l train-dlist)
  (unless (= (length l) (length train-dlist))
    (error 'filter-bootstrap-last
           "Length mismatch: got ~a values for ~a train entries"
           (length l) (length train-dlist)))
  (cond
    [(empty? train-dlist)
     '()]
    [else
     (define bootstrap-key
       ;; Find the key used for bootstrap-iteration
       (for/or ([key '(bootstrap bootstrap-iteration bootstrap-iter)])
         (and (dict-has-key? (first train-dlist) key)
              key)))
     (unless bootstrap-key
       (error 'filter-bootstrap-last
              "No bootstrap iteration key found in train entry: ~v"
              (first train-dlist)))
     (for/list ([u (in-list train-dlist)]
                [v (in-list (rest train-dlist))]
                [x (in-list l)]
                #:when (not (= (dict-ref* u bootstrap-key) (dict-ref* v bootstrap-key))))
       x)]))

;; Moving average that preserves +nan.0 positions without corrupting the running state.
;; l : list of numbers.
;; αt : (or procedure-arity-1 number-in-[0,1]) : weight of the past, = 1 - weight of current number.
;;   First element has t-index 1. By default the rolling average is a uniform average of all numbers
;;   up to the current one.
(define (moving-average l #:? [αt (λ (t) (/ (- t 1) t))])
  (let ([αt (if (number? αt) (λ (t) αt) αt)])
    (let loop ([l l]
               [t 1]
               [l2 '()]
               [avg 0.]) ; skipped by default αt
      (cond
        [(empty? l)
         (reverse l2)]
        [(not (non-nan-real? (first l)))
         ;; insert nan in place, but don't modify the average nor t.
         ;; With default αt, if l starts with several nans, the
         ;; first element will have weight of 1.
         (loop (rest l)
               t
               (cons (first l) l2)
               avg)]
        [else
         (define α (αt t))
         (define new-avg (+ (* α avg) (* (- 1 α) (first l))))
         (loop (rest l)
               (+ t 1)
               (cons new-avg l2)
                   new-avg)]))))

(module+ test
  (require rackunit)
  (check-equal? (moving-average '(1 2 3))
                '(1 3/2 2))

  (check-equal? (moving-average '(+nan.0 +nan.0 3))
                '(+nan.0 +nan.0 3)))

;; Sub-exponential adaptive moving average
;; This is a good default for a more adaptive moving average that doesn't require specifying
;; a specific number.
;; Assumes the first index is at t=1, so that the first element is unchanged.
;; At step t, the cumulative weight of all the first t-c√t steps is at most:
;; ∏_{k=t-c√t}^t (1-1/√k) ≤ ∏_{k=t-c√t}^t (1-1/√t) ≤ exp(∑_{k=t-c√t}^t -1/√t) ≤ exp(-c) ,
;; hence the cumulative weight of the most recent c√t step is at least 1 - exp(-c) .
;;  1-e⁻¹ > 0.63, 1-e⁻² > 0.86, 1-e⁻³ > 0.95, 1-e⁻⁴ > 0.98, 1-e⁻⁵ > 0.99, 1-e⁻⁷ > 0.999
;; Similarly, it can be proven that for the first t-n steps to have cumulative weight at most ε,
;; we suffices to have n ≥ ⌈ln(1/ε) √t⌉ .
(define (1/√t-moving-average l)
  (moving-average l #:αt (λ (t) (- 1 (/ 1. (sqrt (+ t 0.)))))))

(module+ test
  (check-equal? (1/√t-moving-average '())
                '())
  (check-equal? (1/√t-moving-average '(3))
                '(3.0))
  (check-equal? (1/√t-moving-average '(3 3))
                '(3.0 3.0)))

(define (all-equal? l)
  (cond [(empty? l) #t]
        [(empty? (rest l)) #t]
        [else
         (define x0 (first l))
         (for/and ([x (in-list (rest l))])
           (equal? x x0))]))

(define (common-keys assocs)
  (define keys (remove-duplicates (map car (apply append assocs))))
  (define absent (string->uninterned-symbol "absent")) ; fine to reuse, since at least 1 is present
  (define common-keys
    (for/fold ([ks '()])
              ([k (in-list keys)])
      (if (all-equal? (map (key-ref k absent) assocs))
          (cons k ks)
          ks)))
  common-keys)

(module+ test
  (require rackunit)
  (check-equal? (common-keys
                 '( ((a . a) (c . c) (b . b))
                    ((a . aa) (b . b) (c . c))
                    ((a . a) (b . b) (c . c))))
                '(b c)))

(define (split-common-keys assocs)
  (define cokeys (common-keys assocs))
  (values
   ;; common values
   (for/list ([k (in-list cokeys)])
     (assoc k (first assocs)))
   ;; differing values
   (for/list ([ass (in-list assocs)])
     (for/list ([p (in-list ass)]
                #:unless (member (car p) cokeys))
       p))))

(module+ test
  (require rackunit)
  (define-values (common differ)
    (split-common-keys
     '( ((a . a) (c . c) (b . b) (d . d))
        ((a . aa) (b . b) (c . c) (d . d))
        ((a . a) (b . b) (c . c))))) ; d missing
  (check set=? common  '((c . c) (b . b)))
  (check-equal? differ
                '( ((a . a) (d . d))
                   ((a . aa) (d . d))
                   ((a . a)))))
;==================;
;=== DList Keys ===;
;==================;

;;; These functions can be used as keys to dict-ref* and friends.

(define (batch-size d)
  (dict-ref d 'n-pb-batch))

(define (batch-n-solved-now d)
  (dict-ref d 'n-solved-now))

(define (%batch-solved-now d)
  (* 100.
     (/ (batch-n-solved-now d)
        (batch-size d))))

(define (batch-max-visits d)
  (dict-ref d 'max-visits))

;; Returns the subset of dl where `key` is paired with `value`
(define (filter-key dl key value [=? equal?])
  (filter (λ (d)
            (define v (dict-ref d key #f))
            (and v (=? v value)))
          dl))

(define search-results-total first)
(define search-results-avg   second)
(define search-results-max   third)
(define (search-results-med row) (if (>= (length row) 6) (sixth row)   +nan.0))
(define (search-results-q90 row) (if (>= (length row) 7) (seventh row) +nan.0))

;; Solved + unsolved expansions
(define (expansions d)
  (dict-ref d 'expansions))

;; Expansions for solved problems
(define (expansions* d)
  (search-results-avg (dict-ref (dict-ref d 'search-results) "expansions")))

(define (med-expansions* d)
  (search-results-med (dict-ref (dict-ref d 'search-results) "expansions")))

(define (q90-expansions* d)
  (search-results-q90 (dict-ref (dict-ref d 'search-results) "expansions")))

(define (max-expansions* d)
  (search-results-max (dict-ref (dict-ref d 'search-results) "expansions")))

(define (sum-expansions* d)
  (search-results-total (dict-ref (dict-ref d 'search-results) "expansions")))

;; Visits for solved problems
(define (visits* d)
  (search-results-avg (dict-ref (dict-ref d 'search-results) "visits")))

(define (med-visits* d)
  (search-results-med (dict-ref (dict-ref d 'search-results) "visits")))

(define (q90-visits* d)
  (search-results-q90 (dict-ref (dict-ref d 'search-results) "visits")))

(define (max-visits* d)
  (search-results-max (dict-ref (dict-ref d 'search-results) "visits")))

;; average visits / average length (≠ average (visit/length))
(define (visits*/length d)
  (/ (visits* d)
     (solution-length d)))

;; Visits average, including unsolved problems (good measure of progress)
(define (visits d)
  (/ (visits-total d)
     1.
     (batch-size d)))

;; NOTICE: May be wrong if pruning leads to emptying the queue
(define (visits-total d)
  (define size (batch-size d))
  (define n-unsolved (- size (batch-n-solved-now d)))
  (+ (* n-unsolved (batch-max-visits d))
     (search-results-total (dict-ref (dict-ref d 'search-results) "visits"))))

(define (solution-length d)
  (search-results-avg (dict-ref (dict-ref d 'search-results) "length")))

(define (solution-length-med d)
  (search-results-med (dict-ref (dict-ref d 'search-results) "length")))

(define (solution-length-q90 d)
  (search-results-q90 (dict-ref (dict-ref d 'search-results) "length")))

(define (solution-length-max d)
  (search-results-max (dict-ref (dict-ref d 'search-results) "length")))

(define (v1 d)
  (search-results-avg (dict-ref (dict-ref d 'search-results) "v1" '(+nan.0 +nan.0))))

(define (∑v* d)
  (search-results-avg (dict-ref (dict-ref d 'search-results) "∑v*" '(+nan.0 +nan.0))))

;; NOTICE: This is (avg v*) / (avg len), which is different from avg (v*/len)
(define (∑v*/len d)
  (/ (∑v* d)
     (solution-length d)))

(define (w<T d)
  (search-results-avg (dict-ref (dict-ref d 'search-results) "w<T" '(+nan.0 +nan.0))))

(define (v<T d)
  (search-results-avg (dict-ref (dict-ref d 'search-results) "v<T" '(+nan.0 +nan.0))))

(define (log-u<T d)
  (search-results-avg (dict-ref (dict-ref d 'search-results) "log-u<T" '(+nan.0 +nan.0))))

;;; Rerooter gradient/params stats

(define (rerooter-sum-abs-g d)
  (dict-ref (dict-ref d 'optim-rerooter '()) 'sum-abs-g +nan.0))

(define (rerooter-max-abs-g d)
  (dict-ref (dict-ref d 'optim-rerooter '()) 'max-abs-g +nan.0))

(define (rerooter-n-params d)
  (dict-ref (dict-ref d 'optim-rerooter '()) 'n-params +nan.0))

(define (rerooter-n-params-used d)
  (dict-ref (dict-ref d 'optim-rerooter '()) 'n-params-pos-abs-g +nan.0))

(define (rerooter-avg-abs-g d)
  (/ (rerooter-sum-abs-g d) (rerooter-n-params d)))

(define (rerooter-sparse-avg-abs-g d)
  (/ (rerooter-sum-abs-g d) (rerooter-n-params-used d)))

;;; Policy gradient/params stats

(define (policy-sum-abs-g d)
  (dict-ref (dict-ref d 'optim-policy '()) 'sum-abs-g +nan.0))

(define (policy-max-abs-g d)
  (dict-ref (dict-ref d 'optim-policy '()) 'max-abs-g +nan.0))

(define (policy-n-params d)
  (dict-ref (dict-ref d 'optim-policy '()) 'n-params +nan.0))

(define (policy-n-params-pos-used d)
  (dict-ref (dict-ref d 'optim-policy '()) 'n-params-pos-abs-g +nan.0))

(define (policy-avg-abs-g d)
  (/ (policy-sum-abs-g d) (policy-n-params d)))

(define (policy-sparse-avg-abs-g d)
  (/ (policy-sum-abs-g d) (policy-n-params-pos-used d)))

;; Fraction of the parameters used in each batch.
;; Same value for policy if they use the same context model.
(define (%params-sparse d)
  (* 100. (/ (rerooter-n-params-used d)
             (rerooter-n-params d))))

(define (optim+extend-ms d)
  (+ (if (zero? (dict-ref d 'n-solved-now))
         0.
         (dict-ref d 'optimize-pair-ms))
     (dict-ref d 'extend-CDB+pair-ms)))

(define (search1+2-ms d)
  (+ (dict-ref d 'search-ms)
     (if (zero? (dict-ref d 'n-solved-now))
         0.
         (dict-ref d 'search2-ms))))

(define (visits/ms d)
  (/ (visits-total d)
     1.
     (dict-ref d 'search-ms)))

(define (make-pb-idx-end*bootstrap _dl)
  (λ (d)
    (+ (* (dict-ref d 'n-total) (- (dict-ref d 'bootstrap-iter) 1))
       (dict-ref d 'pb-idx-end))))

;======================;
;=== Plot utilities ===;
;======================;

(define current-log-warning-handler
  (make-parameter (λ (msg) (displayln msg (current-error-port)))))

(define current-show-plot-errors?
  (make-parameter #true))

(define (log-analysis-warn! msg)
  ((current-log-warning-handler) msg))

(define (key->string key)
  (~a (if (procedure? key) (object-name key) key)))

(define (plot-key name.dlists
                  #:! x-key
                  #:! y-key
                  #:? [x-min #f] #:? [x-max #f]
                  #:? [y-max #f]
                  #:? [xs-transform values]
                  #:? [ys-transform values]
                  #:? [x-label (key->string x-key)]
                  #:? [y-label (key->string y-key)]
                  #:? [x-transform-label #f]
                  #:? [y-transform-label #f]
                  #:? [y-log-scale? #f])
  (define (render out-file)
    (parameterize ([plot-y-transform (if y-log-scale? log-transform (plot-y-transform))]
                   [plot-y-ticks     (if y-log-scale? (log-ticks)   (plot-y-ticks))])
      (plot
       #:out-file out-file
       ;; 'outside-xxx takes room from the plot area to draw the lengend.
       ;; A better idea perhaps is to draw the legend in a separate window if it's too big
       ;; and use 'no-legend.
       #:legend-anchor #;'outside-right #;'outside-global-top 'bottom-right
       #:x-min x-min #:x-max x-max
       #:y-max y-max
       #:width 800
       #:x-label (if x-transform-label (format "~a (~a)" x-label x-transform-label) x-label)
       #:y-label (if y-transform-label (format "~a (~a)" y-label y-transform-label) y-label)
       (list
        ;; Filter out empty dlists (such as test-only results) so as to keep default color ordering.
        (for/list ([(name dlist) (in-dict (filter-not (λ (n.d) (empty? (cdr n.d))) name.dlists))]
                   [i (in-naturals 1)])
          (let ([x-key (if (equal? x-key make-pb-idx-end*bootstrap)
                           (make-pb-idx-end*bootstrap dlist)
                           x-key)])
            (define xs (xs-transform (map (key-ref x-key) dlist)))
            (define ys (ys-transform (map (key-ref y-key) dlist)))
            (define raw-pts
              (for/list ([x (in-list xs)]
                         [y (in-list ys)])
                (and (non-nan-real? x) (non-nan-real? y) (list x y))))
            (define pts (filter values raw-pts))
            (define boot-pts (filter values (filter-bootstrap-last raw-pts dlist)))
            (list
             (lines pts #:color i #:label (~a name))
             (points boot-pts #:color i))))))))
  (λ (#:? [out-file #f])
    (if out-file
        (render out-file)
        (with-handlers ([exn:fail? (λ (e)
                                     (define prefix
                                       (format "Error for x-key: ~a y-key: ~a : "
                                               (key->string x-key) (key->string y-key)))
                                     (display (string-append prefix (exn->string e))
                                              (current-error-port))
                                     (and (current-show-plot-errors?)
                                          (make-object string-snip%
                                                       (string-append prefix (exn-message e)))))])
          (render #f)))))

;===========;
;=== GUI ===;
;===========;

;; extension is inconsistent with `path-has-extension?` and friends, which take bytes string and a
;; leading "."
(define (get/put-file-base
         get/put-file
         message parent directory filename extension filter-name style filters dialog-mixin)
  (when (bytes? extension)
    (set! extension (bytes->string/latin-1 extension)))
  ;; Remove the leading "." if any (because inconsistent with `path-has-extension` and friends)
  (when (and (not (string=? extension ""))
             (char=? (string-ref extension 0) #\.))
    (set! extension (substring extension 1)))
  (when (and extension filter-name)
    (set! filters (list (list filter-name (string-append "*." extension)))))
  (unless filters
    (set! filters '(("Any" "*.*"))))
  (get/put-file message parent directory filename extension style filters #:dialog-mixin dialog-mixin))

;; The macro ensures define2 can check keywords statically
(define-syntax-rule (define-get/put-file* get/put-file* get/put-file)
  (define (get/put-file* #:? [message #f]
                         #:? [parent #f]
                         #:? [directory #f]
                         #:? [filename #f]
                         #:? [extension #f]
                         #:? [filter-name #f] ; if provided with `extension`, `filters` is overridden
                         #:? [style '()]
                         #:? [filters #f]
                         #:? [dialog-mixin (λ (x) x)])
    (get/put-file-base
     get/put-file
     message parent directory filename extension filter-name style filters dialog-mixin)))

(define-get/put-file* get-file* get-file)
(define-get/put-file* put-file* put-file)
(define-get/put-file* get-file-list* get-file-list)

;; Creates a keymap with default bindings for text% objects
(define (make-text-keymap)
  (define kmp (new keymap%))
  (add-text-keymap-functions kmp) ; See `add-text-keymap-functions` for a list of functions
  (send kmp map-function "c:x" "cut-clipboard")
  (send kmp map-function "c:c" "copy-clipboard")
  (send kmp map-function "c:v" "paste-clipboard")
  (send kmp map-function "c:z" "undo")
  (send kmp map-function "c:y" "redo")
  (send kmp map-function "c:a" "select-all")
  (send kmp map-function "home" "beginning-of-line")
  (send kmp map-function "s:home" "select-to-beginning-of-line")
  (send kmp map-function "end" "end-of-line")
  (send kmp map-function "s:end" "select-to-end-of-line")
  (send kmp map-function "c:home" "beginning-of-file")
  (send kmp map-function "c:s:home" "select-to-beginning-of-file")
  (send kmp map-function "c:end" "end-of-file")
  (send kmp map-function "c:s:end" "select-to-end-of-file")
  (send kmp map-function "middlebutton" "paste-x-selection")
  (send kmp map-function "c:left" "backward-word")
  (send kmp map-function "c:right" "forward-word")
  (send kmp map-function "c:s:left" "backward-select-word")
  (send kmp map-function "c:s:right" "forward-select-word")
  (send kmp add-function "backward-delete-word"
        (λ (in ev)
          (send in begin-edit-sequence)
          (send kmp call-function "backward-select-word" in ev)
          (send kmp call-function "delete-selection" in ev)
          (send in end-edit-sequence)))
  (send kmp add-function "forward-delete-word"
        (λ (in ev)
          (send in begin-edit-sequence)
          (send kmp call-function "forward-select-word" in ev)
          (send kmp call-function "delete-selection" in ev)
          (send in end-edit-sequence)))
  (send kmp map-function "c:backspace" "backward-delete-word")
  (send kmp map-function "c:delete" "forward-delete-word")
  kmp)

(define (find-log-file fname #:? [comparison-file #f])
  (unless (path-string? fname)
    (raise-argument-error 'find-log-file "path-string?" fname))
  (define comp-log-dir
    (if comparison-file
        (build-path (path-only (simple-form-path comparison-file)) 'up)
        (current-directory)))
  (define f
    (cond [(not (relative-path? fname)) fname]
          [(file-exists? (build-path comp-log-dir fname))
           (build-path comp-log-dir fname)]
          [(and log-dir (file-exists? (build-path log-dir fname)))
           (build-path log-dir fname)]
          [else fname]))
  (unless (file-exists? f)
    (error 'find-log-file "XP log file not found: ~a" f))
  (path->string (simple-form-path f)))

(define (comparison-file->log+labels comparison-file)
  (string->log-path+labels
   (dict-ref (file->value comparison-file) 'text)
   #:comparison-file comparison-file))

(define (string->fname+label s)
  (define sep " #")
  (define pos (string-find s sep))
  (define fname
    (if pos
        (string-trim (substring s 0 pos))
        (string-trim s)))
  (define label
    (if pos
        (string-trim (substring s (+ pos (string-length sep))))
        (path->string (path-replace-extension (file-name-from-path fname) #""))))
  (values fname label))

;; str: multi-line string
;; Returns (list/c (list/c filename label)) ; filename: string? ; label: string?
(define (string->log-path+labels str #:? [comparison-file #f])
  (for/fold ([fs '()] #:result (reverse fs))
            ([line (in-list (string-split str "\n"))])
    (define s (string-trim line))
    (match s
      [(or "" (regexp "^ *#")) ; = commented out
       fs]
      [else
       (define-values (fname label) (string->fname+label s))
       (define f (find-log-file fname #:comparison-file comparison-file))
       (cons (list f label) fs)])))

(define comparison-dir
  (let ([ld log-dir])
    (and ld (build-path ld "comparisons"))))
(define comparison-extension #".cmp.rktd")

(define (make-log-analysis-frame [fs '()])
  (define fr
    (new (class frame%
           (define/augment (can-close?)
             (cond
               [(and current-file (send this modified))
                (define res (message-box/custom "Save before exit?"
                                                "Save before exit?"
                                                "Save"
                                                "Cancel"
                                                "Exit"
                                                fr
                                                '(caution default=2)
                                                #;close-result: 2))
                (case res
                  [(1) (save-file current-file) #true]
                  [(2) #false]
                  [(3) #true])]
               [else #true]))
           (super-new))
         [label "√LTS Log Analysis"] [width 850] [height 800]))

  (define (set-frame-label f)
    (send fr set-label
          (if (path? f)
              (path->string (file-name-from-path f))
              "Log Analysis")))

  (define current-file #f)
  (define (set-current-file! f)
    (set! current-file f)
    (send cmp-msg set-label
          (format "Comparison file: ~a (saved ~a)"
                  (if f (file-name-from-path current-file) "none")
                  (date-iso-file))))
  (define (load-cmp-file f)
    (define data (file->value f))
    (id-ed-erase!)
    (send id-ed insert (dict-ref data 'text))
    (set-current-file! f)
    (set-frame-label f)
    (send fr modified #false))
  (define (save-file f)
    ;; Ensure extension is correct
    (unless (path-has-extension? f comparison-extension)
      (set! f (path-add-extension f comparison-extension)))
    (set! current-file f)
    (write-to-file
      #:exists 'replace
      (list (cons 'text (send id-ed get-text)))
      f)
    (set-current-file! f)
    (set-frame-label f)
    (send fr modified #false))

  (let ([comp-dir comparison-dir])
    (when comp-dir
      (make-directory* comp-dir)))

  (define menu-bar (new menu-bar% [parent fr]))
  (define file-menu (new menu% [parent menu-bar] [label "&File"]))
  (define new-item
    (new menu-item% [parent file-menu] [label "&New window…"]
         [shortcut #\n] [shortcut-prefix '(ctl)]
         [callback (λ (mi ev)
                     (parameterize ([current-eventspace (make-eventspace)])
                       (send (make-log-analysis-frame) show #t)))]))
  (new separator-menu-item% [parent file-menu])
  (define clear-item
    (new menu-item% [parent file-menu] [label "&Clear comparison"]
         [callback (λ (mi ev)
                     (set-current-file! #f)
                     (set-frame-label #f)
                     (send id-ed erase))]))
  (define open-item
    (new menu-item% [parent file-menu] [label "&Open comparison…"]
         [shortcut #\o] [shortcut-prefix '(ctl)]
         [callback (λ (mi ev)
                     (define f (get-file* #:message "Select a comparison file"
                                          #:parent fr
                                          #:directory comparison-dir
                                          #:extension comparison-extension
                                          #:filter-name "Comparison"))
                     (when f (load-cmp-file f)))]))
  (define (put-save-file-as)
    (define f
      (put-file* #:message "Choose a comparison file name"
                 #:parent fr
                 #:directory comparison-dir
                 #:extension comparison-extension
                 #:filter-name "Comparison"))
    (when f (save-file f))
    f)
  (define save-item
    (new menu-item% [parent file-menu] [label "&Save comparison"]
         [shortcut #\s] [shortcut-prefix '(ctl)]
         [callback (λ (mi ev)
                     (if current-file
                         (save-file current-file)
                         (put-save-file-as)))]))
  (define save-as-item
    (new menu-item% [parent file-menu] [label "&Save comparison as…"]
         [shortcut #\s] [shortcut-prefix '(ctl shift)]
         [callback (λ (mi ev) (put-save-file-as))]))
  (new separator-menu-item% [parent file-menu])
  (new menu-item% [parent file-menu] [label "&Generate report…"]
       [callback (λ (mi ev)
                   (unless current-file
                     (message-box "Report" "Save the comparison file first." fr '(ok caution))
                     (void))
                   (when current-file
                     (define cmp-path (path->string current-file))
                     (eprintf "Generating report for ~a ...\n" cmp-path)
                     (define-values (proc stdout stdin stderr)
                       (subprocess #f #f #f
                                   (find-executable-path "racket")
                                   (path->string report.rkt)
                                   cmp-path))
                     (subprocess-wait proc)
                     (define err (port->string stderr))
                     (close-input-port stdout)
                     (close-input-port stderr)
                     (close-output-port stdin)
                     (if (zero? (subprocess-status proc))
                         (begin
                           (eprintf "~a" err)
                           (message-box "Report" (format "Report generated.\n~a" err) fr '(ok)))
                         (message-box "Report"
                                      (format "Report generation failed:\n~a" err)
                                      fr '(ok stop)))))])
  (new separator-menu-item% [parent file-menu])
  (new menu-item% [parent file-menu] [label "Log navigator (all)…"]
       [callback (λ (mi ev)
                   (parameterize ([current-eventspace (make-eventspace)])
                     (define make-log-navigator-frame
                       (dynamic-require log-navigator.rkt 'make-log-navigator-frame))
                     (send (make-log-navigator-frame) show #t)))])
  (new menu-item% [parent file-menu] [label "Log navigator (subset)…"]
       [callback (λ (mi ev)
                   (define make-log-navigator-frame
                     (dynamic-require log-navigator.rkt 'make-log-navigator-frame))
                   (send (make-log-navigator-frame #:log-paths (get-log-paths)) show #t))])

  ;; kinfos: hierarchical list with submenus
  (define (make-checkboxes-menu kinfos)
    (define menu #f)
    (define menu-items.kinfos '())
    (let loop ([parent menu-bar] [kinfos kinfos])
      (match kinfos
        [(list name sublist ...)
         (define menu2 (new menu% [parent parent] [label name]))
         (unless menu (set! menu menu2))
         (for-each (λ (el) (loop menu2 el)) sublist)]
        [else
         (define kinfo kinfos)
         (cons!
          menu-items.kinfos
          (cons (new checkable-menu-item%
                     [parent parent]
                     [label (key-info-label kinfo)]
                     [callback void]
                     [checked (key-info-default? kinfo)])
                kinfo))]))
    (set! menu-items.kinfos (reverse menu-items.kinfos))

    (define menu-items (map car menu-items.kinfos))
    (new separator-menu-item% [parent menu])
    (new menu-item% [parent menu] [label "&None"]
         [callback (λ (mi ev) (for ([mi menu-items]) (send mi check #false)))])
    (new menu-item% [parent menu] [label "&All"]
         [callback (λ (mi ev) (for ([mi menu-items]) (send mi check #true)))])
    (define (get-key-infos)
      (for/list ([(mi kinfo) (in-dict menu-items.kinfos)]
                 #:when (send mi is-checked?))
        kinfo))
    get-key-infos)

  (define get-plot-key-infos (make-checkboxes-menu (cons "&Plots" plot-key-infos)))
  (define get-test-key-infos (make-checkboxes-menu (cons "&Tests" test-key-infos)))

  (define hp (new horizontal-panel% [parent fr] [stretchable-height #f] [min-height 100]))
  (define bt-panel (new vertical-panel%
                        [parent hp]
                        [stretchable-width #f]
                        [alignment '(left center)]))

  (define (get-log-paths+labels)
    (string->log-path+labels (send id-ed get-text) #:comparison-file current-file))

  (define (get-log-paths)
    (map first (get-log-paths+labels)))

  (define (make-colored-text-snip content color-name)
    (define txt (new text%))
    (define snip (new editor-snip% [editor txt]))
    (send txt set-keymap txt-keymap)
    (send txt change-style (make-object style-delta% 'change-family 'modern))
    (send txt change-style (make-object style-delta% 'change-size 8))
    (define fg-delta (make-object style-delta%))
    (send fg-delta set-delta-foreground color-name)
    (send txt change-style fg-delta)
    (send txt insert content)
    snip)

  (define (parse-optional-real str field-name)
    (define s (string-trim str))
    (cond
      [(string=? s "") #f]
      [else
       (define n (string->number s))
       (unless (and n (real? n) (not (nan? n)) (not (infinite? n)))
         (error 'log-analysis "Invalid numeric value for ~a: ~v" field-name str))
       n]))

  (define (bt-update-callback bt-or-ed ev)
    (send pb erase)
    (define placer (make-snip-placer pb))
    (define warnings '())
    (define (record-warning! msg)
      (displayln msg (current-error-port))
      (set! warnings (cons msg warnings)))

    (with-handlers
      ([exn:fail?
        (λ (e)
          (define err-str (exn->string e))
          (display err-str (current-error-port))
          (when (and (send cb-warnings get-value) (pair? warnings))
            (insert-snip placer
                         (make-colored-text-snip
                          (string-join (reverse warnings) "\n" #:after-last "\n")
                          "chocolate")
                         'below-flushed))
          (when (send cb-errors get-value)
            (insert-snip placer
                         (make-colored-text-snip (string-append "Error during Update:\n" err-str)
                                                 "firebrick")
                         'below-flushed #:dy 10)))])
      ;; Collect the strings and the plots
      (define plot-procs #f)
      (define out-str
        (parameterize ([current-log-warning-handler record-warning!])
          (with-output-to-string
            (λ ()
              (set! plot-procs
                    (analyze-logs (get-log-paths+labels)
                                  #:plot-key-infos (if (send cb-plots get-value) (get-plot-key-infos) '())
                                  #:test-key-infos (get-test-key-infos)
                                  #:common-info?     (send cb-common-info get-value)
                                  #:individual-info? (send cb-indiv-info  get-value)
                                  #:format-info?     (send cb-format-info get-value)
                                  #:moving-average?  (send cb-ema         get-value)
                                  #:main-x-key (string->symbol (send lb-x-key get-string-selection))
                                  #:x-min (parse-optional-real (send tf-xmin get-value) "x-min")
                                  #:x-max (parse-optional-real (send tf-xmax get-value) "x-max")))))))

      (when (and (send cb-warnings get-value) (pair? warnings))
        (insert-snip placer
                     (make-colored-text-snip
                      (string-join (reverse warnings) "\n" #:after-last "\n")
                      "chocolate")
                     'below-flushed))

      (parameterize ([current-show-plot-errors? (send cb-errors get-value)])
        (for ([pl-proc (in-list plot-procs)])
          (define pl (pl-proc))
          (cond
            [(not pl) (void)]
            [(is-a? pl string-snip%)
             (insert-snip placer
                          (make-colored-text-snip (send pl get-text 0 (send pl get-count))
                                                  "firebrick")
                          'below-flushed #:dy 10)]
            [else
             (define bt-png (new my-button-snip% [label "Save PNG…"]
                              [callback (λ (sn ev)
                                          (define f (put-file* #:message "Save plot as PNG"
                                                               #:parent fr
                                                               #:extension "png"
                                                               #:filter-name "PNG image"))
                                          (when f (pl-proc #:out-file f)))]))
             (define bt-pdf (new my-button-snip% [label "Save PDF…"]
                              [callback (λ (sn ev)
                                          (define f (put-file* #:message "Save plot as PDF"
                                                               #:parent fr
                                                               #:extension "pdf"
                                                               #:filter-name "PDF document"))
                                          (when f (pl-proc #:out-file f)))]))
             (insert-snip placer bt-png 'below-flushed #:dy 20)
             (insert-snip placer bt-pdf 'right #:dx 5)
             (insert-snip placer pl 'below-flushed #:dy 5)])))

      (define txt (new text%))
      (define txt-ed (new editor-snip% [editor txt]))
      (send txt set-keymap txt-keymap)
      (send txt change-style (make-object style-delta% 'change-family 'modern))
      (send txt change-style (make-object style-delta% 'change-size 8))
      (send txt insert out-str)
      (insert-snip placer txt-ed 'below-flushed)))

  (define (bt-add-log-callback bt ev)
    (define log-paths (get-log-paths))
    (define init-dir (or (and (not (empty? log-paths))
                              (path-only (last log-paths)))
                         log-dir))
    (define fs (get-file-list* #:message "Choose an XP log file"
                               #:parent fr
                               #:directory init-dir
                               #:extension "rktd"
                               #:filter-name "XP log"))
    (when fs
      (for ([f (in-list (sort fs path<?))])
        (define pos (send id-ed last-position))
        (send id-ed set-position pos)
        ;; Ensure new line
        (unless (= 0 (send id-ed line-length (send id-ed position-line pos)))
          (send id-ed insert "\n"))
        (send id-ed insert (path->string (simple-form-path f))))))

  (define txt-keymap (make-text-keymap))
  (send txt-keymap add-function "update"  bt-update-callback)
  (send txt-keymap add-function "add-log" bt-add-log-callback)
  (send txt-keymap map-function "c:enter" "update")
  (send txt-keymap map-function "c:r"     "update")
  (send txt-keymap map-function "f5"      "update")
  (send txt-keymap map-function "c:O"     "add-log")

  ;; Text field and button to add log files
  (define vp-text (new vertical-panel% [parent hp] [alignment '(left top)]))
  (define cmp-msg (new message% [parent vp-text] [label "Comparison file: none"]))
  (define logs-text-field
    (new text-field%
         [label "Logs:"]
         [parent vp-text]
         [callback
          (λ (tf ev)
            (send fr modified (send (send tf get-editor) is-modified?)))]
         [style '(multiple hscroll)]))
  (define id-ed (send logs-text-field get-editor)) ; text%
  (define (id-ed-erase!)
    (send id-ed erase)
    (send id-ed change-style (make-object style-delta% 'change-family 'modern))
    (send id-ed change-style (make-object style-delta% 'change-size 8)))
  (id-ed-erase!)
  (define full-fs
    (for/list ([s (in-list fs)])
      (define-values (fname label) (string->fname+label s))
      (define full-f (find-log-file fname))
      (if (string-find s " #")
          (format "~a # ~a" full-f label)
          full-f)))
  (send id-ed insert (string-join full-fs "\n" #:after-last "\n"))

  (send id-ed set-keymap txt-keymap)
  (define bt-add-id
    (new button%
         [parent bt-panel]
         [label "Add logs…"]
         [callback bt-add-log-callback]))

  (define pb (new fixed-pasteboard%))
  (define vp (new vertical-panel%
                  [parent fr]
                  [alignment '(left top)]
                  [stretchable-height #t]))
  (define ed (new editor-canvas% [parent vp] [editor pb]))
  (define bt-update
    (new button%
         [label "Update"]
         [parent bt-panel]
         [callback bt-update-callback]))
  (define cb-common-info (new check-box% [parent bt-panel] [label "Common info"]     [value #false]))
  (define cb-indiv-info  (new check-box% [parent bt-panel] [label "Individual info"] [value #true]))
  (define cb-format-info (new check-box% [parent bt-panel] [label "Format info"]     [value #true]))
  (define cb-plots       (new check-box% [parent bt-panel] [label "Plots"]           [value #true]))
  (define cb-ema         (new check-box% [parent bt-panel] [label "1/√t smoothing"]  [value #true]))
  (define cb-warnings    (new check-box% [parent bt-panel] [label "Show warnings"]   [value #true]))
  (define cb-errors      (new check-box% [parent bt-panel] [label "Show errors"]     [value #true]))
  (define lb-x-key (new choice%
                        [parent bt-panel]
                        [label "x key"]
                        [choices '("problems-seen" "optim-iter" "seconds")]
                        [selection 0]
                        [style '(horizontal-label)]
                        [stretchable-height #f]))
  (define xminmax-panel (new horizontal-panel% [parent bt-panel]))
  (define tf-xmin (new text-field% [parent xminmax-panel] [label "x-min:"] [style '(vertical-label single)]))
  (define tf-xmax (new text-field% [parent xminmax-panel] [label "x-max:"] [style '(vertical-label single)]))

  (if (empty? fs)
      (send bt-add-id focus)
      (send bt-update focus))
  fr)

;=================================;
;=== Log Analysis and Plotting ===;
;=================================;

#;(Name Total Avg Max Min Count Med Q90)
(define search-table-avg   second)
(define search-table-max   third)
(define search-table-count fifth)
(define (search-table-med row) (if (>= (length row) 6) (sixth row)   +nan.0))
(define (search-table-q90 row) (if (>= (length row) 7) (seventh row) +nan.0))
(define search-table-unknown-row (cons "???" (make-list 7 +nan.0)))

;; label is used in plots and tables
;; `extract` extracts the value from either the current dict (train state) or the dict
;; and the search table (test set) — although the search table can be obtained from the dict.
;; value->string is to be used used in tables of results, to turn numerical values into strings.
(struct2 key-info (label
                   extract
                   [value->string ~a]
                   [default? #false]
                   [transform values]
                   [log-scale? #false])
         #:transparent)

;; (list (cons symbol-or-string key-info))
(define test-key-infos
  (append
   (list
    ; includes save-cdbs time, but *before* search
    (key-info/kw #:label "seconds"   #:extract 'seconds        #:default? #true)
    (key-info/kw #:label "bootstrap" #:extract 'bootstrap-iter #:default? #true))
   (for/list ([key '("visits" "expansions" "length" "time-ms" "w1" "v1" "∑v*" "w<T" "v<T" "log-u<T")]
              [avg-fmt
               (list (~r* #:precision '(= 0)) ; visits
                     (~r* #:precision '(= 0)) ; expansions
                     (~r* #:precision '(= 2)) ; length
                     (~r* #:precision '(= 0)) ; time-ms
                     (~r* #:precision '(= 2)) ; w1
                     (~r* #:precision '(= 2) #:notation 'exponential) ; v1
                     (~r* #:precision '(= 2) #:notation 'exponential) ; ∑v*
                     (~r* #:precision '(= 2)) ; w<T
                     (~r* #:precision '(= 2) #:notation 'exponential) ; v<T
                     (~r* #:precision '(= 2)) ; log-u<T
                     )]
              [ord-fmt
               (list ~a ; visits
                     ~a ; expansions
                     ~a ; length
                     ~a ; time-ms
                     (~r* #:precision '(= 2)) ; w1
                     (~r* #:precision '(= 2) #:notation 'exponential) ; v1
                     (~r* #:precision '(= 2) #:notation 'exponential) ; ∑v*
                     (~r* #:precision '(= 2)) ; w<T
                     (~r* #:precision '(= 2) #:notation 'exponential) ; v<T
                     (~r* #:precision '(= 2)) ; log-u<T
                     )]
              #:when #t
              [stat     '(avg med q90 max)]
              [prefix   '("" "med-" "q90-" "max-")]
              [selector (list search-table-avg search-table-med search-table-q90 search-table-max)]
              [->string (list avg-fmt ord-fmt ord-fmt ord-fmt)])
     (define label (string-append prefix key))
     (key-info/kw
      #:label label
      #:extract
      (λ (d)
        (define table (dict-ref d 'search-results))
        (selector (dict-ref table key search-table-unknown-row)))
      #:value->string ->string
      #:default? (and (eq? stat 'avg)
                      (not (member key '("w1" "v1" "∑v*" "w<T" "v<T" "log-u<T"))))))
   (list
    (key-info/kw #:label "count"
                   #:extract (λ (d)
                               (define table (dict-ref d 'search-results))
                               (search-table-count (rest (second table))))
                   #:default? #true))))

(define (print-test-results test-dls kinfos)
  (define ->strings (map key-info-value->string kinfos))
  (print-table
   #:framed? #false
   #:row-sep? '(#true #false)
   #:align 'right
   #:->string (cons ~a ->strings)
   (cons
    (cons 'name (map key-info-label kinfos)) ; header
    (for/list ([(name test-dl) (in-dict test-dls)]
               #:when #t
               [d (in-list test-dl)]
               [iter (in-naturals)])
      (cons (if (= iter 0) name "") ; for clarity
            (for/list ([info (in-list kinfos)])
              (dict-ref* d (key-info-extract info))))))))

;; Note: Hovering the menu items and pressing Space doesn't close the menu. Useful to check multiple
;; boxes.
(define plot-key-infos
  (list
   (key-info/kw #:label "%batch solved now"              #:extract %batch-solved-now #:default? #t)
   (key-info/kw #:label "Solution length (avg)"          #:extract solution-length #:default? #t)
   (key-info/kw #:label "Solution length (med)"          #:extract solution-length-med #:default? #f)
   (key-info/kw #:label "Solution length (q90)"          #:extract solution-length-q90 #:default? #f)
   (key-info/kw #:label "Solution length (max)"          #:extract solution-length-max #:default? #f)
   (list
    "Search"
    (key-info/kw #:label "Expansions (avg, solved)"       #:extract expansions* #:default? #t)
    (key-info/kw #:label "Expansions (med, solved)"       #:extract med-expansions* #:default? #f)
    (key-info/kw #:label "Expansions (q90, solved)"       #:extract q90-expansions* #:default? #f)
    (key-info/kw #:label "Expansions (sum, solved)"       #:extract sum-expansions* #:default? #f)
    (key-info/kw #:label "Expansions (cumulative, solved)"       #:extract sum-expansions* #:default? #f #:transform list->cumul-list)
    (key-info/kw #:label "Expansions (max, solved)"       #:extract max-expansions* #:default? #f)
    (key-info/kw #:label "Visits (avg, solved)"           #:extract visits* #:default? #f)
    (key-info/kw #:label "Visits (med, solved)"           #:extract med-visits* #:default? #f)
    (key-info/kw #:label "Visits (q90, solved)"           #:extract q90-visits* #:default? #f)
    (key-info/kw #:label "Visits (max, solved)"           #:extract max-visits* #:default? #f)
    (key-info/kw #:label "Visits/length (avg, solved)"    #:extract visits*/length #:default? #f)
    (key-info/kw #:label "Visits (avg)"                   #:extract visits #:default? #t)
    (key-info/kw #:label "Visits (cumulative)"            #:extract visits-total #:default? #f #:transform list->cumul-list)
    (key-info/kw #:label "Expansions (sum)"               #:extract expansions #:default? #f)
    (key-info/kw #:label "Expansions (sum, cumulative)"   #:extract expansions #:default? #f #:transform list->cumul-list)
    (key-info/kw #:label "Visit budget"                   #:extract (key-ref 'max-visits +nan.0) #:default? #f #:log-scale? #t))
   (list
    "Rerooter"
    (key-info/kw #:label "βw-depth"
                 #:extract (λ (d)
                             (cond [(dict-has-key? d 'βw-depth) (dict-ref d 'βw-depth)]
                                   [(dict-has-key? d 'wt-gamma) (dict-ref d 'wt-gamma)]
                                   [else +nan.0])))
    (key-info/kw #:label "v1"                             #:extract v1)
    (key-info/kw #:label "∑v*"                            #:extract ∑v*)
    (key-info/kw #:label "∑v*/len"                        #:extract ∑v*/len)
    (key-info/kw #:label "w<T"                            #:extract w<T)
    (key-info/kw #:label "v<T"                            #:extract v<T)
    (key-info/kw #:label "log-u<T"                        #:extract log-u<T))
   (list
    "Gradients"
    (key-info/kw #:label "Rerooter ∑|g|"                  #:extract rerooter-sum-abs-g)
    (key-info/kw #:label "Policy ∑|g|"                    #:extract policy-sum-abs-g)
    (key-info/kw #:label "Rerooter ∑|g| / #params"        #:extract rerooter-avg-abs-g)
    (key-info/kw #:label "Policy ∑|g| / #params"          #:extract policy-avg-abs-g)
    (key-info/kw #:label "Rerooter ∑|g| / #params-sparse" #:extract rerooter-sparse-avg-abs-g)
    (key-info/kw #:label "Policy ∑|g| / #params-sparse"   #:extract policy-sparse-avg-abs-g)
    (key-info/kw #:label "Rerooter max-|g|"               #:extract rerooter-max-abs-g)
    (key-info/kw #:label "Policy max-|g|"                 #:extract policy-max-abs-g)
    )
   (list
    "Amount of change"
    (key-info/kw #:label "||βt+1 - βt||_1 rerooter"       #:extract (key-ref 'sum-η×updates-rerooter +nan.0)) ; prior to projection
    (key-info/kw #:label "||βt+1 - βt||_1 policy"         #:extract (key-ref 'sum-η×updates-policy +nan.0)) ; prior to projection
    (key-info/kw #:label "||βt+1 - βt||_1 (avg) rerooter" #:extract (key-ref 'avg-η×updates-rerooter +nan.0))
    (key-info/kw #:label "||βt+1 - βt||_1 (avg) policy"   #:extract (key-ref 'avg-η×updates-policy +nan.0))
    (key-info/kw #:label "||βt+1 - βt||_1 (max) rerooter" #:extract (key-ref 'max-η×update-rerooter +nan.0))
    (key-info/kw #:label "||βt+1 - βt||_1 (max) policy"   #:extract (key-ref 'max-η×update-policy +nan.0)))
   (list
    "Parameters"
    (key-info/kw #:label "Rerooter params"                #:extract rerooter-n-params)
    (key-info/kw #:label "Policy params"                  #:extract policy-n-params)
    (key-info/kw #:label "Rerooter used params"           #:extract rerooter-n-params-used)
    (key-info/kw #:label "Policy used params"             #:extract policy-n-params-pos-used)
    (key-info/kw #:label "% params used"                  #:extract %params-sparse))
   (list
    "Timings"
    (key-info/kw #:label "Search time (ms)"               #:extract (key-ref 'search-ms))
    (key-info/kw #:label "Search time 2nd minipass (ms)"  #:extract (key-ref 'search2-ms +nan.0))
    (key-info/kw #:label "Search time 1+2 (ms)"           #:extract search1+2-ms)
    (key-info/kw #:label "Search time 1+2 (cumul ms)"     #:extract search1+2-ms #:transform list->cumul-list)
    (key-info/kw #:label "Visits/ms (search1, multi-core)" #:extract visits/ms)
    (key-info/kw #:label "Optimize pair (ms)"             #:extract 'optimize-pair-ms)
    ;; Plots don't show much info because every second step is a nan. Instead we should filter out unknow values
    ;; to have a proper plot. Or use `points`. or dashed lines
    (key-info/kw #:label "Extend CDB+pair (ms)"           #:extract (key-ref 'extend-CDB+pair-ms +nan.0))
    (key-info/kw #:label "Optimize + Extend (ms)"         #:extract optim+extend-ms)
    ;; NOTICE: Does *not* include the calculation of the gradient, which is done during the search.
    (key-info/kw #:label "Optimize + Extend (cumul ms)"   #:extract optim+extend-ms #:transform list->cumul-list))))

(define (dlist-train-dlist dl)
  (filter-key dl 'state 'train))

(define (dlist-test-dlist dl)
  (filter-key dl 'state 'test))

;; Returns a list of procedures, that, when applied, produce a plot each.
(define (analyze-logs file+names
                      #:? [common-info? #true]
                      #:? [format-info? #true]
                      #:? [individual-info? #true]
                      #:? [plot-key-infos (flatten plot-key-infos)]
                      #:? [single-log-plots? #true]
                      #:? [test-key-infos (flatten test-key-infos)]
                      #:? [moving-average? #false]
                      #:? [main-x-key 'optim-iter]
                      #:? [x-min #f] #:? [x-max #f])
  (cond
    [(empty? file+names)'()]
    [else
     (define files (map first file+names))
     (define names (map second file+names))

     (define dls (map log-file->dlist files)) ; without name

     (define train-dls ; dict (name . dl)
       (map cons names (map dlist-train-dlist dls)))
     (define test-dls ; dict (name . dl)
       (map cons names (map dlist-test-dlist dls)))
     (define infos
       (for/list ([dl (in-list dls)]
                  [f  (in-list files)])
         (define inf (dlist-info dl))
         (unless inf
           (log-analysis-warn! (format "Warning: missing (state . init) info in ~a" f)))
         (cons (cons 'file f) (or inf '()))))

     (define-values (common differ)
       (if (empty? (rest infos))
           (values '() infos) ; only one log file
           (split-common-keys infos)))
     (when common-info?
       (displayln "Common infos:")
       (define table (for/list ([(k v) (in-dict common)]) (list k v)))
       (if format-info?
           (unless (empty? table) (print-simple-table table #:->string (list ~a ~v)))
           (pretty-print common)))
     (when individual-info?
       (displayln "Log-specific infos:")
       (if format-info?
           (for ([d    (in-list differ)]
                 [name (in-list names)])
             (displayln (text-block:frame name))
             (unless (empty? d)
               (print-simple-table (for/list ([(k v) (in-dict d)]) (list k v))
                                   #:->string (list ~a ~v))))
           (for ([d    (in-list differ)]
                 [name (in-list names)])
             (pretty-print (cons (cons 'log-name name) d)))))

     ;; It would be nice to use the color of the plots for quick ref
     (displayln "\nTest results:")
     (print-test-results test-dls test-key-infos)

     ;; cumu-problems-seen is with repetition
     (define x-key
       (case main-x-key
         [(cumu-problems-seen) batch-size]
         [(problems-seen) make-pb-idx-end*bootstrap]
         [else main-x-key]))
     (define x-label
       (case main-x-key
         [(cumu-problems-seen) "cumu-problems-seen"]
         [(problems-seen) "problems-seen"]
         [else no-value]))
     (define xs-transform (if (eq? main-x-key 'cumu-problems-seen) list->cumul-list values))
     (define x-transform-label #f)
     (define ys-transform (if moving-average? 1/√t-moving-average values))
     (define y-transform-label (and moving-average? "1/√t smoothing"))

     (define (plot-kinfo kinfo)
       (plot-key train-dls
                 #:x-min x-min #:x-max x-max
                 #:x-key x-key #:xs-transform xs-transform
                 #:x-label x-label #:x-transform-label x-transform-label
                 #:y-key (key-info-extract kinfo)
                 #:ys-transform (compose1 ys-transform (key-info-transform kinfo))
                 #:y-label (key-info-label kinfo) #:y-transform-label y-transform-label
                 #:y-log-scale? (key-info-log-scale? kinfo)))

     ;; Return the plots
     (parameterize ([line-width 1.5])
       (if (any-non-empty? (map cdr train-dls))
           (append
            (map plot-kinfo plot-key-infos)
            (if (and (= 1 (length train-dls))
                     single-log-plots?)
                (list
                 ;; Single-log plots (unreadable if more than 1 log)
                 ;; rolling average and seconds make no sense here
                 (plot-key train-dls #:x-key 'pb-idx-end #:y-key %batch-solved-now))
                '()))
           '()))]))

(module+ test
  (require rackunit)

  ;; Duplicate inferred/explicit labels across all logs must not crash `analyze-logs`
  ;; (previously `'log-name` was stripped into `common` by `split-common-keys`).
  (let ([f1 (make-temporary-file "rkttmp~a.rktd")]
        [f2 (make-temporary-file "rkttmp~a.rktd")])
    (dynamic-wind
      void
      (λ ()
        (for ([f (in-list (list f1 f2))]
              [seed (in-list '(101 102))])
          (with-output-to-file f #:exists 'replace
            (λ ()
              (writeln `((state . init) (info . ((seed . ,seed) (domain . "stp")))))
              (writeln `((state . train) (optim-iter . 1) (n-pb-batch . 10) (n-solved-now . 8))))))
        (for ([fmt? (in-list '(#true #false))])
          (define out
            (with-output-to-string
              (λ ()
                (analyze-logs (list (list (path->string f1) "same-label")
                                    (list (path->string f2) "same-label"))
                              #:format-info? fmt?
                              #:plot-key-infos '()
                              #:test-key-infos '()))))
          (check-true (string-contains? out "same-label"))))
      (λ ()
        (when (file-exists? f1) (delete-file f1))
        (when (file-exists? f2) (delete-file f2)))))

  ;; Missing log files raise an immediate error instead of being silently dropped,
  ;; while empty logs missing `(state . init)` emit a warning through `current-log-warning-handler`.
  (let ([f-empty (make-temporary-file "rkttmp~a.rktd")])
    (dynamic-wind
      void
      (λ ()
        (check-exn
         exn:fail?
         (λ ()
           (string->log-path+labels "/nonexistent/log-does-not-exist.rktd\n")))
        (define warnings '())
        (define stdout-str
          (parameterize ([current-log-warning-handler
                          (λ (msg) (set! warnings (cons msg warnings)))])
            (with-output-to-string
              (λ ()
                (define parsed
                  (string->log-path+labels
                   (format "# /nonexistent/commented-out.rktd\n~a # empty-log\n"
                           (path->string f-empty))))
                (check-equal? (length parsed) 1)
                (analyze-logs parsed
                              #:plot-key-infos '()
                              #:test-key-infos '())))))
        (check-false (string-contains? stdout-str "Warning:"))
        (check-equal? (length warnings) 1))
      (λ ()
        (when (file-exists? f-empty) (delete-file f-empty)))))

  ;; `filter-bootstrap-last` enforces equal list lengths and aligns accurately across `#f`/`+nan.0`:
  (check-exn exn:fail?
             (λ () (filter-bootstrap-last '(a) '(((bootstrap-iter . 1)) ((bootstrap-iter . 2))))))
  (check-equal?
   (filter-bootstrap-last '(#f (2 10.0) (3 20.0))
                          '(((bootstrap-iter . 1)) ((bootstrap-iter . 1)) ((bootstrap-iter . 2))))
   '((2 10.0)))

  ;; `plot-key` re-raises exceptions when `#:out-file` is given, while returning `string-snip%` / `#f` in GUI mode:
  (let ([bad-plot (plot-key (list (cons "run1" (list '((optim-iter . 1) (bootstrap-iter . 1)))))
                            #:x-key 'optim-iter
                            #:y-key (λ (d) (dict-ref d 'missing-key)))]
        [tmp-svg (make-temporary-file "bad-plot-~a.svg")])
    (delete-file tmp-svg)
    (check-exn exn:fail? (λ () (bad-plot #:out-file (path->string tmp-svg))))
    (check-false (file-exists? tmp-svg))
    (define err-port (open-output-string))
    (parameterize ([current-error-port err-port]
                   [current-show-plot-errors? #true])
      (check-true (is-a? (bad-plot) string-snip%)))
    (parameterize ([current-error-port err-port]
                   [current-show-plot-errors? #false])
      (check-false (bad-plot)))))

;=============;
;=== Mains ===;
;=============;

(module+ drracket
  (send (make-log-analysis-frame) show #t))

(module+ main
  (require global)

  ;; Trailing arguments: list of log files
  (define fs (globals->command-line #:globals '()))

  (send (make-log-analysis-frame fs) show #t))
